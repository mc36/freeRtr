#!/bin/bash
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
# Tests only the Tofino P4 code: compiles bf_router.p4 with open-p4studio and
# runs it on tofino-model, driven by bf_forwarder.py and fakectl.py.
# usage: TEST_HOST=user@host run.sh [tofino|tofino2]
# The host needs >= 196 free 2M huge pages (sysctl vm.nr_hugepages=256).
set -e
target=${1:-tofino}
img=${TOFINO_IMAGE:-fihle/open-p4studio}
top=$(cd "$(dirname "$0")/../.." && pwd)
dir=vixesrtr-tests/tofino
ssh "$TEST_HOST" "mkdir -p $dir/out"
rsync -a --delete --exclude __pycache__ "$top/misc/p4bf/" "$TEST_HOST:$dir/p4bf/"
rsync -a "$top/tools/tofino-model-test/" "$TEST_HOST:$dir/"
# SYS_ADMIN: bf_switchd reads /proc/self/pagemap for the DMA addresses, they read as 0 without it
ssh "$TEST_HOST" "cd $dir && docker run --rm --network none --memory 3g -v \$PWD:/w $img bash /w/compile.sh $target && \
  timeout 900 docker run --rm --name vixesrtr-tofino --network none --memory 3g --cap-add NET_ADMIN --cap-add SYS_ADMIN --cap-add IPC_LOCK \
  --ulimit memlock=-1 -v /dev/hugepages:/dev/hugepages -v \$PWD:/w $img bash /w/inside.sh $target"
