# BMv2 image used by the PolKA functional tests, plus iproute2 and scapy for packet I/O.
# Pinned to the digest the tests were validated with.
FROM p4lang/behavioral-model@sha256:e3a58e833414934c9254b45ab8f0b8036789cda11f44360cf9bfe22022b290fd
RUN apt-get update && apt-get install -y --no-install-recommends iproute2 && rm -rf /var/lib/apt/lists/* \
 && /root/p4-python-venv/bin/pip install --no-cache-dir scapy
