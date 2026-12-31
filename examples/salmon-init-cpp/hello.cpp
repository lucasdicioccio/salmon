// A small HTTP service that boots: the example of resources/init-cpp-service.md.
//
//   g++ -std=c++17 -O2 -Wall -Wextra -static -o hello hello.cpp
//   hello PORT [--address A.B.C.D/N [--gateway A.B.C.D]]
//
// It answers GET /health and GET /, and ends on SIGTERM. With --address it first brings the
// network card up itself, which takes root: only where nobody else in the machine does it.
#include <arpa/inet.h>
#include <cerrno>
#include <chrono>
#include <csignal>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <net/if.h>
#include <net/route.h>
#include <poll.h>
#include <string>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <unistd.h>
#include <vector>

using Clock = std::chrono::steady_clock;

static volatile std::sig_atomic_t ending = 0;

[[noreturn]] static void fail(const std::string& what) {
    std::fprintf(stderr, "hello: %s: %s\n", what.c_str(), std::strerror(errno));
    std::exit(1); // whoever started it starts it again
}

[[noreturn]] static void usage() {
    std::fprintf(stderr, "usage: hello PORT [--address A.B.C.D/N [--gateway A.B.C.D]]\n");
    std::exit(2);
}

// A whole number from low to high, and nothing after it.
static int number(const std::string& text, int low, int high) {
    if (text.empty() || text.size() > 5 || text.find_first_not_of("0123456789") != std::string::npos) usage();
    const int n = std::stoi(text);
    if (n < low || n > high) usage();
    return n;
}

static sockaddr_in ipv4(const std::string& text) {
    sockaddr_in a{};
    a.sin_family = AF_INET;
    if (inet_pton(AF_INET, text.c_str(), &a.sin_addr) != 1) usage();
    return a;
}

// ---- the network card, for a machine where this is all there is -----------------------------

static void bring_up(const std::string& address, const std::string& gateway) {
    const auto slash = address.find('/');
    if (slash == std::string::npos) usage();
    const sockaddr_in own = ipv4(address.substr(0, slash));
    const int prefix = number(address.substr(slash + 1), 1, 32);

    const int s = socket(AF_INET, SOCK_DGRAM | SOCK_CLOEXEC, 0);
    if (s < 0) fail("socket");
    ifreq card{};
    std::strcpy(card.ifr_name, "eth0"); // the first card: nothing here gives it another name
    std::memcpy(&card.ifr_addr, &own, sizeof own);
    if (ioctl(s, SIOCSIFADDR, &card) != 0) fail("the address of eth0");
    sockaddr_in mask{};
    mask.sin_family = AF_INET;
    mask.sin_addr.s_addr = htonl(~0u << (32 - prefix));
    std::memcpy(&card.ifr_netmask, &mask, sizeof mask);
    if (ioctl(s, SIOCSIFNETMASK, &card) != 0) fail("the netmask of eth0");
    if (ioctl(s, SIOCGIFFLAGS, &card) != 0) fail("the flags of eth0");
    card.ifr_flags |= IFF_UP;
    if (ioctl(s, SIOCSIFFLAGS, &card) != 0) fail("bringing eth0 up");
    if (!gateway.empty()) {
        const sockaddr_in through = ipv4(gateway);
        sockaddr_in anywhere{};
        anywhere.sin_family = AF_INET;
        rtentry route{};
        std::memcpy(&route.rt_dst, &anywhere, sizeof anywhere);
        std::memcpy(&route.rt_genmask, &anywhere, sizeof anywhere);
        std::memcpy(&route.rt_gateway, &through, sizeof through);
        route.rt_flags = RTF_UP | RTF_GATEWAY;
        // it is there already when this is not the first start
        if (ioctl(s, SIOCADDRT, &route) != 0 && errno != EEXIST) fail("the default route");
    }
    close(s);
    std::fprintf(stderr, "hello: eth0 is up with %s\n", address.c_str());
}

// ---- the service ----------------------------------------------------------------------------

struct Client {
    int fd;
    Clock::time_point until; // it has this long to say what it wants
    std::string said;
};

static constexpr size_t max_clients = 64;
static constexpr size_t max_request = 8192;
static constexpr auto patience = std::chrono::seconds(5);

static std::string reply(const std::string& status, const std::string& body) {
    return "HTTP/1.1 " + status + "\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: " +
           std::to_string(body.size()) + "\r\nConnection: close\r\n\r\n" + body;
}

static std::string answer(const std::string& request) {
    static const auto started = Clock::now();
    static unsigned long pages = 0;
    const std::string line = request.substr(0, request.find("\r\n"));
    const auto one = line.find(' '), two = line.rfind(' ');
    if (one == std::string::npos || one == two || line.compare(two, 6, " HTTP/") != 0)
        return reply("400 Bad Request", "not a request\n");
    if (line.substr(0, one) != "GET") return reply("405 Method Not Allowed", "only GET\n");
    std::string path = line.substr(one + 1, two - one - 1);
    path = path.substr(0, path.find('?'));
    if (path == "/health") return reply("200 OK", "ok\n");
    if (path != "/") return reply("404 Not Found", "there is / and /health\n");
    const auto up = std::chrono::duration_cast<std::chrono::seconds>(Clock::now() - started).count();
    return reply("200 OK", "Hello from C++.\nuser " + std::to_string(getuid()) + ", process " +
                               std::to_string(getpid()) + ", up " + std::to_string(up) + " s, page " +
                               std::to_string(++pages) + "\n");
}

// Whether this client is done with: answered, gone or too long.
static bool serve(Client& c) {
    char bytes[4096];
    const ssize_t n = recv(c.fd, bytes, sizeof bytes, 0);
    if (n < 0) return errno != EAGAIN && errno != EINTR;
    if (n == 0) return true;
    c.said.append(bytes, static_cast<size_t>(n));
    std::string out;
    if (c.said.find("\r\n\r\n") != std::string::npos) out = answer(c.said);
    else if (c.said.size() > max_request) out = reply("431 Request Header Fields Too Large", "too long\n");
    else return false;
    // an answer is smaller than any socket's buffer: one send is all of it
    if (send(c.fd, out.data(), out.size(), MSG_NOSIGNAL) < 0) std::perror("hello: send");
    return true;
}

int main(int argc, char** argv) {
    if (argc < 2 || argc % 2 != 0) usage();
    const int port = number(argv[1], 1, 65535);
    std::string address, gateway;
    for (int i = 2; i < argc; i += 2) {
        const std::string option = argv[i];
        if (option == "--address") address = argv[i + 1];
        else if (option == "--gateway") gateway = argv[i + 1];
        else usage();
    }
    if (address.empty() && !gateway.empty()) usage();

    // SIGTERM needs a handler: in a machine this can be process 1 of its own namespace, for which
    // the kernel ignores a signal that has none. It is let in only while ppoll waits, so none is missed.
    sigset_t term, before;
    sigemptyset(&term);
    sigaddset(&term, SIGTERM);
    sigprocmask(SIG_BLOCK, &term, &before);
    sigdelset(&before, SIGTERM);
    struct sigaction action {};
    action.sa_handler = [](int) { ending = 1; };
    sigaction(SIGTERM, &action, nullptr);

    if (!address.empty()) bring_up(address, gateway);

    const int door = socket(AF_INET, SOCK_STREAM | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
    if (door < 0) fail("socket");
    const int yes = 1;
    setsockopt(door, SOL_SOCKET, SO_REUSEADDR, &yes, sizeof yes); // or a second start waits a minute
    sockaddr_in here{};
    here.sin_family = AF_INET;
    here.sin_port = htons(static_cast<uint16_t>(port));
    here.sin_addr.s_addr = htonl(INADDR_ANY);
    if (bind(door, reinterpret_cast<sockaddr*>(&here), sizeof here) != 0) fail("bind");
    if (listen(door, 64) != 0) fail("listen");
    std::fprintf(stderr, "hello: listening on %d as user %u\n", port, getuid());

    std::vector<Client> clients; // the longest here first
    while (!ending) {
        std::vector<pollfd> fds{{door, POLLIN, 0}};
        for (const auto& c : clients) fds.push_back({c.fd, POLLIN, 0});
        const timespec second{1, 0};
        if (ppoll(fds.data(), fds.size(), &second, &before) < 0 && errno != EINTR) fail("ppoll");
        if (ending) break;

        const auto now = Clock::now();
        for (size_t i = clients.size(); i-- > 0;) {
            const bool done = fds[i + 1].revents != 0 ? serve(clients[i]) : now > clients[i].until;
            if (!done) continue;
            close(clients[i].fd);
            clients.erase(clients.begin() + static_cast<std::ptrdiff_t>(i));
        }
        if (fds[0].revents == 0) continue;
        const int fd = accept4(door, nullptr, nullptr, SOCK_NONBLOCK | SOCK_CLOEXEC);
        if (fd < 0) continue;
        // silent clients must not keep the others, and the health check, out
        if (clients.size() == max_clients) {
            close(clients.front().fd);
            clients.erase(clients.begin());
        }
        clients.push_back({fd, now + patience, {}});
    }
    std::fprintf(stderr, "hello: SIGTERM, ending\n");
    return 0;
}
