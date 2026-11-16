from ..bf_gbl_env.var_env import *


def writeMpolkaOwnRules(self, op_type, vrf):
    """bitmap 0b1: deliver locally (decapsulate and route the inner packet)"""
    if self.mpolka == False:
        return
    tbl_global_path = "ig_ctl.ig_ctl_polka"
    tbl_name = "%s.tbl_mpolka" % (tbl_global_path)
    tbl_action_name = "%s.act_mpolka_route" % (tbl_global_path)
    key_fields = [
        gc.KeyTuple("ig_md.vrf", vrf),
        gc.KeyTuple("ig_md.polka_next", 1),
    ]
    self._processEntryFromControlPlane(
        op_type, tbl_name, key_fields, [], tbl_action_name, {}, {},
    )
