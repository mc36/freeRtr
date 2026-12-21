FROM ubuntu:26.04
RUN apt-get update && apt-get install -y --no-install-recommends \
    openjdk-25-jdk-headless clang llvm libc6-dev libpcap-dev libbpf-dev libssl-dev \
    iproute2 ethtool procps zip unzip && rm -rf /var/lib/apt/lists/*
