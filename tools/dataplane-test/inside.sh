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
# Container side of run.sh: build, then run the self tests.
kind=$1 tests=$2
shift 2
trap 'chown -R "$(stat -c %u:%g /v)" /v' EXIT
mkdir -p ../binTmp ../binOut
{ ./cj.sh && ./cp.sh; (cd ../misc/iface && ./c.sh); (cd ../misc/forward && ./c.sh); } > build.log 2>&1
for f in rtr.jar ../binTmp/p4emu.bin ../binTmp/p4xdp_user.bin ../binTmp/p4xdp_kern.bin ../binTmp/p4xdp_pass.bin ../binTmp/rawInt.bin; do
  [ -s $f ] || { echo "MISSING $f"; tail -n 50 build.log; exit 1; }
done
# the tester stops when stdin ends
sleep infinity | java -Xmx1024m -jar rtr.jar test tester "$tests" other "p4lang-$kind.ini" "$@" > tester.log 2>&1 &
pid=$!
while kill -0 $pid 2> /dev/null && ! grep -q 'summary: .* cases' tester.log; do sleep 2; done
# a config error only counts as a trace there
grep 'summary: .* cases' tester.log | grep -q ' 0 traces' || { cat ../binTmp/*.err | head -n 50; exit 1; }
sh ../.github/scripts/tester-result.sh tester.log
