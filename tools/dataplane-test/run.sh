#!/bin/sh
###############################################################################
#
# Copyright 2026-present VixESrtr contributors
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.
#
###############################################################################
#
# Build a version on the test machine and run the p4lang self tests on it:
#   TEST_HOST=user@host tools/dataplane-test/run.sh <git ref> <pcap|xdp> [test prefix] [tester args]
# Runs in a container without network, so it does not touch the host interfaces or ports.
# AppArmor is off for xdp only, because iproute2 has to mount a bpffs to load the xdp program.
set -e
[ -n "$TEST_HOST" ] && [ $# -ge 2 ] || { sed -n '/^# Build/,/^#   TEST/p' "$0"; exit 2; }
ref=$(git rev-parse --short=10 "$1") kind=$2 tests=${3:-p4lang-}
shift 2; [ $# -gt 0 ] && shift
case $kind in
  pcap) caps="--cap-add NET_ADMIN" ;;
  xdp) caps="--cap-add NET_ADMIN --cap-add SYS_ADMIN --cap-add BPF --cap-add PERFMON --security-opt apparmor=unconfined" ;;
  *) echo "unknown dataplane $kind"; exit 2 ;;
esac
dir=vixesrtr-tests/$ref-$kind
git archive "$ref" | ssh "$TEST_HOST" "rm -rf $dir && mkdir -p $dir && tar x -C $dir --exclude=third_party"
ssh "$TEST_HOST" "cd $dir && docker build -q -t vixesrtr/dataplane-test tools/dataplane-test && \
  docker run --rm -i --name vixesrtr-$ref-$kind --network none --memory ${TEST_MEM:-3g} \
    $caps --sysctl net.ipv6.conf.default.disable_ipv6=1 \
    -v \$PWD:/v -w /v/src vixesrtr/dataplane-test sh /v/tools/dataplane-test/inside.sh $kind '$tests' $*"
