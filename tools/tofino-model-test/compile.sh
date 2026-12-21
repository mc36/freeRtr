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
# usage: compile.sh <tofino|tofino2>, runs in the open-p4studio image
target=${1:-tofino}
case $target in tofino) arch=tna ;; tofino2) arch=t2na ;; esac
cd /w/p4bf
rm -rf /w/out/$target
$SDE_INSTALL/bin/bf-p4c -b $target -a $arch -I. -Iprofiles -DHAVE_MPLS -DHAVE_POLKA -DHAVE_MPOLKA -DHAVE_NSH -DHAVE_LOCONN \
  -Xp4c=--disable-parse-depth-limit -o /w/out/$target bf_router.p4 > /w/out/$target.log 2>&1 || { tail -n 20 /w/out/$target.log; exit 1; }
