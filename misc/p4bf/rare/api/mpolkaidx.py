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

from ..bf_gbl_env.cst_env import *

# M-POLKA on Tofino
#
# The crc result of a node is a bitmap. bit0 means "deliver locally", bit
# (i+1) means "send a copy to the i-th neighbor of the vrf", where neighbors
# are ordered by their polka index (same as the software dataplanes).
# Tofino cannot replicate per bit, so for every non empty subset of the
# neighbors one multicast group is pre-built:
#   ingress tbl_mpolka  (vrf, bitmap)       -> act_mpolka_repl(mgid, sess)
#   pre node            (mgid, position)    -> rid=position, port of neighbor
#   egress tbl_mcast    (sess, rid=index)   -> act_neigh(nexthop), counted
# Version 1 limits: at most MPOLKA_MAX neighbors per vrf (extra ones are
# ignored) and bit0 combined with other bits only replicates (the local copy
# is not delivered), because that would need a recirculated copy.

MPOLKA_MAX = 8
MPOLKA_VRF_MAX = 128  # mgid = 0x8000 | vrf<<8 | subset
# node id = bit31 | (mgid & 0x7fff) << 16 | polka index; mcast uses (sess<<16)|rid
# with sess < 0x8000, so bit31 keeps them apart.  The index is in the id because
# the PRE keeps the old rid when a node is modified: a new index is a new node.
MPOLKA_NODE_BASE = 0x80000000


def writeMpolkaIndexRules(self, op_type, idx, vrf, hop):
    if self.mpolka == False:
        return
    tab = self.mpolka_idx.setdefault(vrf, {})
    if op_type == DELETE:
        tab.pop(idx, None)
    else:
        tab[idx] = hop
    self._mpolkaSync(vrf)


def mpolkaNhopPort(self, op_type, nhop, port):
    """called on nhop2port: neighbors learn their ports"""
    if self.mpolka == False:
        return
    if op_type == DELETE:
        self.mpolka_nhp.pop(nhop, None)
    else:
        self.mpolka_nhp[nhop] = port
    for vrf in list(self.mpolka_idx.keys()):
        self._mpolkaSync(vrf)


def _mpolkaWant(self, vrf):
    """desired state of one vrf: (ingress, egress, nodes, mgids)"""
    ing = {}
    egr = {}
    nodes = {}
    mgids = {}
    if vrf < 0 or vrf >= MPOLKA_VRF_MAX:
        return ing, egr, nodes, mgids
    pairs = sorted(self.mpolka_idx.get(vrf, {}).items())
    if len(pairs) > MPOLKA_MAX:
        logger.warning(
            "mpolka vrf %d: %d neighbors, only first %d used"
            % (vrf, len(pairs), MPOLKA_MAX)
        )
        pairs = pairs[:MPOLKA_MAX]
    idxs = [i for (i, _) in pairs]
    hops = [h for (_, h) in pairs]
    base = 0x8000 | (vrf << 8)
    ok = [h in self.mpolka_nhp for h in hops]
    for p, h in enumerate(hops):
        if ok[p]:
            egr[(base, idxs[p])] = h  # rid = polka index, counted per neighbor
    for subset in range(1, 1 << len(hops)):
        pos = [p for p in range(len(hops)) if (subset >> p) & 1]
        if not all(ok[p] for p in pos):
            continue
        mgid = base | subset
        nlist = []
        for p in pos:
            nid = MPOLKA_NODE_BASE | ((mgid & 0x7FFF) << 16) | (idxs[p] & 0xFFFF)
            nodes[nid] = (idxs[p], self.hairpin2recirc(self.mpolka_nhp[hops[p]]))
            nlist.append(nid)
        mgids[mgid] = tuple(nlist)
        # with or without the local bit; the local copy is not delivered
        ing[(vrf, subset << 1)] = (mgid, base)
        ing[(vrf, (subset << 1) | 1)] = (mgid, base)
    return ing, egr, nodes, mgids


def _mpolkaSync(self, vrf):
    new = _mpolkaWant(self, vrf)
    old = self.mpolka_inst.get(vrf, ({}, {}, {}, {}))
    self.mpolka_inst[vrf] = new

    def delta(o, n):
        add = [k for k in n if k not in o]
        mod = [k for k in n if k in o and o[k] != n[k]]
        rem = [k for k in o if k not in n]
        return add, mod, rem

    ing_t = "ig_ctl.ig_ctl_polka.tbl_mpolka"
    ing_a = "ig_ctl.ig_ctl_polka.act_mpolka_repl"
    egr_t = "eg_ctl.eg_ctl_mcast.tbl_mcast"
    egr_a = "eg_ctl.eg_ctl_mcast.act_neigh"

    def ingress(op, key, val):
        mgid, sess = val
        self._processEntryFromControlPlane(
            op, ing_t,
            [gc.KeyTuple("ig_md.vrf", key[0]), gc.KeyTuple("ig_md.polka_next", key[1])],
            [gc.DataTuple("mgid", mgid), gc.DataTuple("sess", sess)],
            ing_a, {}, {},
        )

    def egress(op, key, val):
        self._processEntryFromControlPlane(
            op, egr_t,
            [gc.KeyTuple("hdr.internal.clone_session", key[0]),
             gc.KeyTuple("eg_intr_md.egress_rid", key[1])],
            [gc.DataTuple("nhop", val)],
            egr_a, {}, {},
        )

    def node(op, key, val):
        self._processMcastNodeFromControlPlane(op, key, val[0], val[1])

    def mgid(op, key, val):
        self._processMcastMgidFromControlPlane(op, key, list(val), [0] * len(val))

    # (old, new, writer) in dependency order: nodes, mgids, egress, ingress
    steps = [
        (old[2], new[2], node),
        (old[3], new[3], mgid),
        (old[1], new[1], egress),
        (old[0], new[0], ingress),
    ]
    for o, n, fn in steps:
        add, mod, _ = delta(o, n)
        for k in add:
            fn(WRITE, k, n[k])
        for k in mod:
            fn(UPDATE, k, n[k])
    for o, n, fn in reversed(steps):
        _, _, rem = delta(o, n)
        for k in rem:
            fn(DELETE, k, o[k])
