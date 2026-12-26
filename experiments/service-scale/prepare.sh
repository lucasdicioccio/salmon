#!/bin/bash
# Inside the throw-away machine, once, as root, while it still has a network:
# what salmon-sites expects to find, and the stand-ins. Nothing here is real:
# the certificate is self-signed for apps.example.org, the secrets are zeroes.
set -euo pipefail
export DEBIAN_FRONTEND=noninteractive
apt-get update -q
apt-get install -yq nginx podman openssl wireguard nftables iproute2 curl python3
# every container's unit wants the network to be online, which a machine without one never is
systemctl mask systemd-networkd-wait-online
systemctl disable --now nginx apt-daily.timer apt-daily-upgrade.timer unattended-upgrades || true

mkdir -p /root/scale/tiny
printf 'FROM docker.io/library/busybox:musl\nRUN mkdir /www && echo hello > /www/index.html\nSTOPSIGNAL SIGKILL\nCMD ["httpd","-f","-p","8080","-h","/www"]\n' > /root/scale/tiny/Containerfile
podman build --network host -t localhost/tiny:1 /root/scale/tiny
podman pull -q quay.io/oauth2-proxy/oauth2-proxy:v7.12.0
podman tag quay.io/oauth2-proxy/oauth2-proxy:v7.12.0 localhost/oauth2-proxy:1

# a certificate where the recipe looks for one, so that it orders none
state=/var/lib/scale/projects/ca.example.org_9443_directory
install -d -m 700 /var/lib/scale "$state" "$state/key" "$state/cert" /var/lib/scale-in
openssl req -x509 -newkey rsa:2048 -nodes -days 90 -subj '/CN=*.apps.example.org' \
    -addext 'subjectAltName=DNS:*.apps.example.org' -keyout "$state/key/wildcard.key" -out "$state/cert/wildcard.pem"
cp "$state/cert/wildcard.pem" /var/lib/scale-in/dns.pem
echo 00000000 > /var/lib/scale-in/dns.secret
echo 00000000 > /var/lib/scale-in/client.secret

# a stand-in for the certificate authority: each apply registers its account
# with it again, so without one nothing is applied. It signs nothing.
openssl req -x509 -newkey rsa:2048 -nodes -days 90 -subj /CN=ca.example.org -addext subjectAltName=DNS:ca.example.org \
    -keyout /var/lib/scale-in/ca.key -out /usr/local/share/ca-certificates/scale.crt
update-ca-certificates
echo '127.0.0.1 ca.example.org' >> /etc/hosts

# and for everybody's machine: 3500 ports that answer
cat > /etc/scale-standin.conf <<'CONF'
daemon off; pid /run/scale-standin.pid; error_log stderr; worker_processes 1; worker_rlimit_nofile 20000;
events { worker_connections 12000; }
http { access_log off;
  server {
    listen 127.0.0.1:9443 ssl; ssl_certificate /usr/local/share/ca-certificates/scale.crt; ssl_certificate_key /var/lib/scale-in/ca.key;
    add_header Replay-Nonce aaaa always; add_header Location https://ca.example.org:9443/account/1 always;
    location = /directory { default_type application/json; return 200 '{"newNonce":"https://ca.example.org:9443/nonce","newAccount":"https://ca.example.org:9443/account","newOrder":"https://ca.example.org:9443/no","keyChange":"https://ca.example.org:9443/no","renewalInfo":"https://ca.example.org:9443/no","revokeCert":"https://ca.example.org:9443/no"}'; }
    location = /nonce { return 200; }
    location = /account { default_type application/json; return 200 '{"status":"valid"}'; }
    location / { return 404; }
  }
  server { listen 127.0.0.1:10000-13499; location / { return 200 "hello\n"; }
  location /slow { limit_rate 50; return 200 "SLOW"; } } }
CONF
sed -i "s/SLOW/$(head -c 3000 /dev/zero | tr '\0' x)/" /etc/scale-standin.conf # an answer that takes a minute
cat > /etc/systemd/system/scale-standin.service <<'UNIT'
[Service]
ExecStart=/usr/sbin/nginx -c /etc/scale-standin.conf
LimitNOFILE=20000
[Install]
WantedBy=multi-user.target
UNIT
systemctl daemon-reload
systemctl enable --now scale-standin
sleep 1
curl -s http://127.0.0.1:13499/
