// Stands where salmon-init looks for the console's login (/sbin/agetty), in the images of
// Test.InitCppVmSpec alone: root's hand in a machine that has no shell. A line on the console:
//
//   kill NAME SIGNAL    every process of that name
//   find NAME           their process ids
//   unaddress CARD      takes its address away
#include <cerrno>
#include <csignal>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <dirent.h>
#include <fstream>
#include <iostream>
#include <net/if.h>
#include <netinet/in.h>
#include <sstream>
#include <string>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <unistd.h>
#include <vector>

static std::vector<int> named(const std::string& name) {
    std::vector<int> found;
    DIR* proc = opendir("/proc");
    if (proc == nullptr) return found;
    while (const dirent* e = readdir(proc)) {
        const int pid = std::atoi(e->d_name);
        std::string comm;
        std::ifstream file("/proc/" + std::string(e->d_name) + "/comm");
        if (pid > 0 && std::getline(file, comm) && comm == name) found.push_back(pid);
    }
    closedir(proc);
    return found;
}

int main() {
    std::string line;
    std::printf("hand: ready\n");
    std::fflush(stdout);
    while (std::getline(std::cin, line)) {
        std::istringstream words(line);
        std::string what, whom, out = "hand: ";
        int signal = 0;
        words >> what >> whom >> signal;
        if (what == "kill" || what == "find") {
            out += what + " " + whom + ":";
            for (const int pid : named(whom)) {
                out += " " + std::to_string(pid);
                if (what == "kill" && kill(pid, signal) != 0) out += "(" + std::string(std::strerror(errno)) + ")";
            }
        } else if (what == "unaddress") {
            const int s = socket(AF_INET, SOCK_DGRAM | SOCK_CLOEXEC, 0);
            ifreq card{};
            std::strncpy(card.ifr_name, whom.c_str(), IFNAMSIZ - 1);
            card.ifr_addr.sa_family = AF_INET; // 0.0.0.0: the address goes
            const bool ok = ioctl(s, SIOCSIFADDR, &card) == 0;
            out += "unaddress " + whom + ": " + (ok ? "ok" : std::strerror(errno));
            close(s);
        } else {
            out += "not known: " + what;
        }
        out += " .\n";
        std::fputs(out.c_str(), stdout);
        std::fflush(stdout);
    }
}
