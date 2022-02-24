#!/usr/bin/env python3

###############################################################################
#
# Copyright 2019-present GEANT RARE project
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed On an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.
#
###############################################################################

from rare.bf_gbl_env.cst_env import *
from rare.bf_grpc_client import BfRuntimeGrpcClient
from rare.bf_ifstatus import BfIfStatus
from rare.bf_ifcounter import BfIfCounter
from rare.bf_subifcounter import BfSubIfCounter
from rare.bf_natcounter import BfNatCounter
from rare.bf_bridgecounter import BfBridgeCounter
from rare.bf_inspectcounter import BfInspectCounter
from rare.bf_flowspeccounter import BfFlowspecCounter
from rare.bf_nshcounter import BfNshCounter
from rare.bf_aclcounter import BfAclCounter
from rare.bf_snmp_client import BfIfSnmpClient
from rare.bf_forwarder import BfForwarder
from rare.bf_forwarder.opt_parser import get_opt_parser

try:
    from salgrpcclient import SalGrpcClient
except ImportError:
    logger.warning("SAL import failed")

next_thread_id = 0
ALL_THREADS = []

if __name__ == "__main__":

    args = get_opt_parser()

    try:

        if args.platform == "stordis_bf2556x_1t":
            # start TOFINO via SAL GRPC client
            logger.warning("Starting TOFINO via SAL")
            sal_client = SalGrpcClient(args.sal_grpc_server_address)
            sal_client.TestConnection()
            sal_client.GetSwitchModel()
            sal_client.StartTofino()
            sal_client.StartGearBox()
        else:
            sal_client = None

        logger.warning("%s running on: %s" % (PROGRAM_NAME, args.platform.upper()))

        sck = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        while True:
            try:
                sck.connect((args.freerouter_address, args.freerouter_port))
            except socket.error as e:
                logger.error(
                    "Failed to connect to control plane process: %s, retrying" % e
                )
                sleep(2)
                continue
            else:
                logger.warning(
                    "Connected to control plane %s:%s"
                    % (args.freerouter_address, args.freerouter_port)
                )
                break

        sckr_file = sck.makefile("r")
        sckw_file = sck.makefile("w")

        def newClient(bind = False):
            global next_thread_id
            thread_id = next_thread_id
            client = BfRuntimeGrpcClient(
                args.bfruntime_address,
                args.p4_program_name,
                args.client_id + thread_id,
                args.pipe_name,
                bind,
            )
            next_thread_id += 1
            return client, thread_id

        bf_client, bf_client_id = newClient(bind = True)
        bf_ifstatus_c, bf_ifstatus_id = newClient()
        bf_ifcounter_c, bf_ifcounter_id = newClient()
        bf_subifcounter_c, bf_subifcounter_id = newClient()
        bf_forwarder = BfForwarder(
            bf_client_id,
            "bf_forwarder",
            args.platform,
            bf_client,
            sal_client,
            sckr_file,
            sckw_file,
            args.no_log_keepalive,
        )

        bf_forwarder.daemon = True
        bf_forwarder.start()
        ALL_THREADS.append(bf_forwarder)

        bf_ifstatus = BfIfStatus(bf_ifstatus_id, "bf_ifstatus", bf_ifstatus_c, sckw_file, 1)

        bf_ifstatus.daemon = True
        bf_ifstatus.start()
        ALL_THREADS.append(bf_ifstatus)

        bf_ifcounter = BfIfCounter(
            bf_ifcounter_id, "bf_ifcounter", bf_ifcounter_c, sckw_file, args.pipe_name, 5
        )

        bf_ifcounter.daemon = True
        bf_ifcounter.start()
        ALL_THREADS.append(bf_ifcounter)

        bf_subifcounter = BfSubIfCounter(
            bf_subifcounter_id, "bf_subifcounter", bf_subifcounter_c, sckw_file, args.pipe_name, 5
        )

        bf_subifcounter.daemon = True
        bf_subifcounter.start()
        ALL_THREADS.append(bf_subifcounter)

        if bf_forwarder.dp_capabilities["nat"] == True:

            bf_natcounter_c, id = newClient()
            bf_natcounter = BfNatCounter(
                id, "bf_natcounter", bf_natcounter_c, sckw_file, args.pipe_name, 30
            )
            bf_natcounter.daemon = True
            bf_natcounter.start()
            ALL_THREADS.append(bf_natcounter)
        else:
            logging.warning("%s - nat not supported" % PROGRAM_NAME)

        if bf_forwarder.dp_capabilities["bridge"] == True:

            bf_bridgecounter_c, id = newClient()
            bf_bridgecounter = BfBridgeCounter(
                id, "bf_bridgecounter", bf_bridgecounter_c, sckw_file, args.pipe_name, 30
            )
            bf_bridgecounter.daemon = True
            bf_bridgecounter.start()
            ALL_THREADS.append(bf_bridgecounter)
        else:
            logging.warning("%s - bridge not supported" % PROGRAM_NAME)

        if (
            bf_forwarder.dp_capabilities["inspect_in"] == True
            or bf_forwarder.dp_capabilities["inspect_out"] == True
        ):

            bf_inspectcounter_c, id = newClient()
            bf_inspectcounter = BfInspectCounter(
                id,
                "bf_inspectcounter",
                bf_inspectcounter_c,
                sckw_file,
                args.pipe_name,
                30,
            )
            bf_inspectcounter.daemon = True
            bf_inspectcounter.start()
            ALL_THREADS.append(bf_inspectcounter)
        else:
            logging.warning("%s - inspect not supported" % PROGRAM_NAME)

        if bf_forwarder.dp_capabilities["flowspec"] == True:

            bf_flowspeccounter_c, id = newClient()
            bf_flowspeccounter = BfFlowspecCounter(
                id,
                "bf_flowspeccounter",
                bf_flowspeccounter_c,
                sckw_file,
                args.pipe_name,
                30,
            )
            bf_flowspeccounter.daemon = True
            bf_flowspeccounter.start()
            ALL_THREADS.append(bf_flowspeccounter)
        else:
            logging.warning("%s - flowspec not supported" % PROGRAM_NAME)

        if bf_forwarder.dp_capabilities["nsh"] == True:

            bf_nshcounter_c, id = newClient()
            bf_nshcounter = BfNshCounter(
                id, "bf_nshcounter", bf_nshcounter_c, sckw_file, args.pipe_name, 30
            )
            bf_nshcounter.daemon = True
            bf_nshcounter.start()
            ALL_THREADS.append(bf_nshcounter)
        else:
            logging.warning("%s - nsh not supported" % PROGRAM_NAME)

        if (
            bf_forwarder.dp_capabilities["inacl"] == True
            and bf_forwarder.dp_capabilities["outacl"] == True
        ):

            bf_aclcounter_c, id = newClient()
            bf_aclcounter = BfAclCounter(
                id, "bf_aclcounter", bf_aclcounter_c, sckw_file, args.pipe_name, 30
            )
            bf_aclcounter.daemon = True
            bf_aclcounter.start()
            ALL_THREADS.append(bf_aclcounter)
        else:
            logging.warning("%s - acl not supported" % PROGRAM_NAME)

        if args.snmp:
            bf_snmp_c, id = newClient()
            bf_snmp = BfIfSnmpClient(
                id,
                "bf_snmp",
                bf_snmp_c,
                args.ifmibs_dir,
                args.stats_interval,
                args.ifindex,
                args.pipe_name,
            )
            bf_snmp.daemon = True
            bf_snmp.start()
            ALL_THREADS.append(bf_snmp)
            logger.warning("bf_switchd started with SNMP export")
        else:
            logger.warning("bf_switchd started with no SNMP export")

        while is_any_thread_alive(ALL_THREADS):
            [t.join(1) for t in ALL_THREADS if t is not None and t.is_alive()]

    except KeyboardInterrupt:
        logger.warning("\n%s - Received signal 2 ..." % PROGRAM_NAME)
        for t in ALL_THREADS:
            t.die = True
        logger.warning("%s - Quitting !" % PROGRAM_NAME)
        graceful_exit(bf_client, sck)
