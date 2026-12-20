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

# Compile the RARE P4 dataplane for Tofino 1 or Tofino 2.
# usage: tools/build-tofino.sh <tofino|tofino2> [profile.p4 ...]   (needs $SDE set, SDE 9.13.x)
set -e
T="${1:-tofino}"; shift || true
[ -n "$SDE" ] || { echo "SDE is not set" >&2; exit 1; }
case "$T" in
  tofino)  ARCH=tna  ;;
  tofino2) ARCH=t2na ;;
  *) echo "target must be tofino or tofino2" >&2; exit 1 ;;
esac
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT/misc/p4bf"
rm -rf "bf_router.$T"
"$SDE/install/bin/bf-p4c" -b "$T" -a "$ARCH" -I. -I./profiles "$@" \
  -Xp4c="--disable-parse-depth-limit" --create-graphs --display-power-budget bf_router.p4
