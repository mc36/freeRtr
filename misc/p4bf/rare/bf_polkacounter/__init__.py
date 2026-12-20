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

from ..bf_gbl_env.var_env import *


def _Exception():
    exc_type, exc_obj, tb = sys.exc_info()
    f = tb.tb_frame
    lineno = tb.tb_lineno
    filename = f.f_code.co_filename
    linecache.checkcache(filename)
    line = linecache.getline(filename, lineno, f.f_globals)
    return 'Exception in ({},\n line {} "{}"): {}'.format(
        filename, lineno, line.strip(), exc_obj
    )


class BfPolkaCounter(Thread):
    """reports polka_cnt / mpolka_cnt lines: <vrf> <index> <packets> <bytes>

    polka : ingress tbl_polka (vrf, polka_next=index) direct counter
    mpolka: egress  tbl_mcast (sess, rid=index) direct counter, one count per
            replica sent towards that neighbor; sess = 0x8000 | vrf << 8
    """

    def __init__(
        self,
        threadID,
        name,
        bfgc,
        sck_file,
        pipe_name,
        polka=True,
        mpolka=False,
        polka_counter_interval=30,
    ):
        self.class_name = type(self).__name__
        Thread.__init__(self)
        self.threadID = threadID
        self.name = name
        self.bfgc = bfgc
        self.file = sck_file
        self.die = False
        self.polka = polka
        self.mpolka = mpolka
        self.polka_counter_interval = polka_counter_interval
        self.pipe_name = pipe_name

    def run(self):
        try:
            logger.debug("%s - main" % (self.class_name))
            while not self.die:
                logger.debug("%s - Sending polka counters ..." % self.name)
                if self.polka:
                    self.getPolkaCounter()
                if self.mpolka:
                    self.getMpolkaCounter()
                sleep(self.polka_counter_interval)
        except Exception as e:
            logger.warning("%s - %s" % (self.class_name, _Exception()))
            self.tearDown()

    def _read(self, tbl_name, key_a, key_b):
        """yield (key_a, key_b, packets, bytes) of every real entry"""
        tbl = self.bfgc.bfrt_info.table_get(tbl_name)
        resp = tbl.entry_get(
            self.bfgc.target, [], {"from_hw": True}, p4_name=self.bfgc.p4_name
        )
        for d, k in resp:
            key_fields = k.to_dict()
            data_fields = d.to_dict()
            if key_fields == {}:
                continue
            yield (
                key_fields[key_a]["value"],
                key_fields[key_b]["value"],
                data_fields["$COUNTER_SPEC_PKTS"],
                data_fields["$COUNTER_SPEC_BYTES"],
            )

    def getPolkaCounter(self):
        tbl_name = "%s.ig_ctl.ig_ctl_polka.tbl_polka" % self.pipe_name
        try:
            for vrf, idx, pkts, byts in self._read(
                tbl_name, "ig_md.vrf", "ig_md.polka_next"
            ):
                if idx == 0:  # local delivery entry, not a tunnel hop
                    continue
                data = "polka_cnt %s %s %s %s \n" % (vrf, idx, pkts, byts)
                logger.debug("tx: %s" % data.split(" "))
                self.file.write(data)
                self.file.flush()
        except:
            logger.warning(_Exception())
            logger.warning("%s - %s request problem" % (self.class_name, tbl_name))

    def getMpolkaCounter(self):
        tbl_name = "%s.eg_ctl.eg_ctl_mcast.tbl_mcast" % self.pipe_name
        try:
            for sess, rid, pkts, byts in self._read(
                tbl_name, "hdr.internal.clone_session", "eg_intr_md.egress_rid"
            ):
                if sess < 0x8000 or (sess & 0xFF) != 0:  # not an mpolka session
                    continue
                vrf = (sess >> 8) & 0x7F
                data = "mpolka_cnt %s %s %s %s \n" % (vrf, rid, pkts, byts)
                logger.debug("tx: %s" % data.split(" "))
                self.file.write(data)
                self.file.flush()
        except:
            logger.warning(_Exception())
            logger.warning("%s - %s request problem" % (self.class_name, tbl_name))

    def tearDown(self):
        os._exit(0)
        self.die = True
