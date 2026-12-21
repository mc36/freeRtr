#!/bin/sh
# Phase F1: PolKA forwarding through the full router.p4 on BMv2.
# Usage, from misc/p4bmv2/test/polka after compiling router.p4 (see README):
#   ./run_forwarding.sh
set -e
cd "$(dirname "$0")"
docker build -q -t vixesrtr/bmv2-polka-test . >/dev/null
work=$(mktemp -d "$PWD/polka-f1-XXXXXX")
cp ../../forwarder.py ../../router.json ../../router.txtpb test_forwarding.py polka_vectors.txt "$work/"
cp -r ../../p4runtime_lib "$work/"
rm -rf "$work/p4runtime_lib/__pycache__"
docker run --rm --privileged -v "$work:/w" -w /w vixesrtr/bmv2-polka-test \
  /root/p4-python-venv/bin/python -u test_forwarding.py polka_vectors.txt
