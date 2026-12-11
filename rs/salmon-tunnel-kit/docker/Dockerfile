# The join kit as an image: a static (musl) binary on an empty base.
#
#   podman build -f salmon-tunnel-kit/docker/Dockerfile -t salmon-tunnel-kit rs/
#   docker build -f salmon-tunnel-kit/docker/Dockerfile -t salmon-tunnel-kit rs/
#
# The context is the `rs/` workspace (its .dockerignore leaves `target/` out).
# Run it as a sidecar (compose.yaml beside this file) or copy the binary into a
# service image (Dockerfile.wrapper). It needs no capability, no /dev/net/tun
# and no kernel module.
FROM docker.io/library/rust:1-alpine AS build
RUN apk add --no-cache musl-dev
WORKDIR /src
COPY . .
RUN cargo build --release --locked -p salmon-tunnel-kit

FROM scratch
COPY --from=build /src/target/release/salmon-tunnel-kit /salmon-tunnel-kit
ENTRYPOINT ["/salmon-tunnel-kit"]
