#! /usr/bin/env python2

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

from threading import Thread
import argparse, grpc, os, sys, socket, logging, mib, re, linecache, shutil
from time import sleep

import requests

SDE = os.environ.get("SDE", "~/bf-sde-9.2.0")
SDE_INSTALL = os.environ.get("SDE_INSTALL", SDE + "/install")
BF_RUNTIME_LIB = SDE_INSTALL + "/lib/python2.7/site-packages/tofino/"
BSP_FILE_PATH = SDE_INSTALL + "/lib/libpltfm_mgr.so"

# set our lib path
sys.path.append(
    os.path.join(os.path.dirname(os.path.abspath(__file__)), "./", BF_RUNTIME_LIB)
)
import bfrt_grpc.client as gc
from sal_services_pb2 import (
    UNDEFINED_SPEED,
    SPEED_NONE,
    SPEED_1G,
    SPEED_2P5G,
    SPEED_5G,
    SPEED_10G,
    SPEED_25G,
    SPEED_40G,
    SPEED_50G,
    SPEED_100G,
)
from sal_services_pb2 import UNDEFINED_FEC, FEC_NONE, FEC_FC, FEC_RS
from sal_services_pb2 import UNDEFINED_FC, FC_NONE, FC_PAUSE, FC_PFC
from sal_services_pb2 import UNDEFINED_AN, AN_OFF, AN_ON
from salgrpcclient import SalGrpcClient, SAL_PORT_ID

MODEL = 0
WEDGEBF10032X = 1
SESSION_TYPE = ["MODEL", "WEDGEBF10032X"]

PROGRAM_NAME = os.path.basename(sys.argv[0])
ALL_THREADS = []

if os.path.exists(BSP_FILE_PATH):
    SESSION_ID = WEDGEBF10032X
    CPU_PORT = 192
else:
    SESSION_ID = MODEL
    CPU_PORT = 64

log_level = logging.WARNING

logger = logging.getLogger(PROGRAM_NAME)
if not len(logger.handlers):
    logger.addHandler(logging.StreamHandler())
    logger.setLevel(log_level)

for idx, path in enumerate(sys.path, 1):
    logger.debug("%s - %s" % (idx,path))

logger.debug("\nrequests module location - %s" % (requests.__file__))

op_type = None

WRITE = 1
UPDATE = 2
DELETE = 3

# p4_program_name = "bf_router"


def _Exception():
    exc_type, exc_obj, tb = sys.exc_info()
    f = tb.tb_frame
    lineno = tb.tb_lineno
    filename = f.f_code.co_filename
    linecache.checkcache(filename)
    line = linecache.getline(filename, lineno, f.f_globals)
    return 'EXCEPTION IN ({}, LINE {} "{}"): {}'.format(filename, lineno, line.strip(), exc_obj)

class BfRuntimeGrpcClient:
    def __init__(self, grpc_addr, p4_program_name, client_id, pipe_name):
        self.class_name = type(self).__name__
        self.grpc_addr = grpc_addr # "localhost:50052"
        self.p4_name = p4_program_name
        self.client_id = client_id
        self.pipe_name = pipe_name
        logger.warn("GRPC_ADDRESS: %s" % self.grpc_addr)
        logger.warn("P4_NAME: %s" % self.p4_name)
        logger.warn("CLIENT_ID: %s" % self.client_id)

        try:
            self.interface = gc.ClientInterface(
                self.grpc_addr, client_id=self.client_id, device_id=0, is_master=False
            )
        # except RuntimeError as e:
        except Exception as e:
            logger.error("[setUp error]: %s" % e)
            logger.error(
                "RuntimeError: Cannot connect grpc server: Is bf_switch running ?"
            )
            sys.exit(1)

        self.bfrt_info = self.interface.bfrt_info_get(self.p4_name)
        self.port_table = self.bfrt_info.table_get("$PORT")
        self.port_str_info_table = self.bfrt_info.table_get("$PORT_STR_INFO")
        self.stat_table = self.bfrt_info.table_get("$PORT_STAT")
        self.target = gc.Target(device_id=0, pipe_id=0xFFFF)
        self.client_id = int(client_id)
        #self.interface.bind_pipeline_config(self.p4_name)

    def tearDown(self):
        self.interface._tear_down_stream()

class BfIfSnmpClient(Thread):
    def __init__(self, threadID, name, bfgc, ifmibs_dir,stats_interval,ifindex):
        self.class_name = type(self).__name__
        Thread.__init__(self)
        self.threadID = threadID
        self.name = name
        self.bfgc = bfgc
        self.ifmibs = {}
        self.ifmibs_dir = ifmibs_dir
        self.stats_interval = stats_interval
        self.die=False
        self.snmp_ports=[]
        self.snmp_subifs=[]
        self.ifindex_offset = 1000
        self.ifindex = ifindex

        ## Remove all MIBs to get rid of left-overs from previous runs
        for root, dirs, files in os.walk(self.ifmibs_dir):
            for file in files:
                os.unlink(self.ifmibs_dir + "/" + file)

    def run(self):
        logger.warn("%s - main" % (self.class_name))
        self.getAllActivePorts()
        try:
            # re-initialize ifindex file
            shutil.copy("%s.init" % self.ifindex,self.ifindex)
            while not self.die:
                if len(ACTIVE_PORTS.keys())==0:
                    logger.warn("%s - No active ports" % (self.class_name))
                else:
                    for port in ACTIVE_PORTS.keys():
                        if port not in self.snmp_ports:
                            self.addSnmpPort(port,ACTIVE_PORTS[port])
                            self.snmp_ports.append(port)
                            logger.warn("%s - added stats for port %s" % (self.class_name,port))
                    for subif in ACTIVE_SUBIFS.keys():
                        if subif not in self.snmp_subifs:
                                self.addSnmpSubIf(subif)
                                self.snmp_subifs.append(subif)
                                logger.warn("%s - added stats for sub-interface %s" % (self.class_name,subif))
                    for port in self.snmp_ports:
                        if port not in ACTIVE_PORTS.keys():
                            self.deleteSnmpPort(port,0)
                            self.snmp_ports.remove(port)
                            logger.warn("%s - removing stats for port %s" % (self.class_name,port))
                    for subif in self.snmp_subifs:
                        if subif not in ACTIVE_SUBIFS.keys():
                            self.deleteSnmpPort(subif,1)
                            self.snmp_subifs.remove(subif)
                            logger.warn("%s - removing stats for sub-interface %s" % (self.class_name,subif))

                    self.updateStats()

                sleep(self.stats_interval)

        except Exception as e:
            e = sys.exc_info()[0]
            logger.warn("%s - exited with code [%s]" % (self.class_name,_Exception()))
            self.tearDown()

    def getAllActivePorts(self):
        resp = self.bfgc.port_table.entry_get(self.bfgc.target, [], {"from_hw": False})
        for d, k in resp:
            key_fields = k.to_dict()
            data_fields = d.to_dict()
            print(key_fields[b'$DEV_PORT']['value'], data_fields[b'$PORT_NAME'])

    def addSnmpSubIf(self, port_id):
        if (ACTIVE_SUBIFS[port_id][0] in ACTIVE_PORTS.keys()):
            port_entry = self.bfgc.port_table.entry_get(
                self.bfgc.target,
                [self.bfgc.port_table.make_key([gc.KeyTuple("$DEV_PORT", ACTIVE_SUBIFS[port_id][0])])],
                {"from-hw": False},
            )
            port_name = next(port_entry)[0].to_dict()["$PORT_NAME"]
            port_massaged = re.sub("/", "_", port_name)
            port_speed = ACTIVE_PORTS[ACTIVE_SUBIFS[port_id][0]]
        else:
            port_name = "%s" % ACTIVE_SUBIFS[port_id][0]
            port_massaged = port_name
            # temporary while determining the best way to retrieve "bundle speed"
            port_speed = 10
        mib_file = "%s/%s.%s" % (self.ifmibs_dir,port_massaged,ACTIVE_SUBIFS[port_id][1])
        ## TODO: we should get the MTU and the ifAlias (interface
        ## description) from the control-plane
        ## Also consider to use logical port names (e.g. "1/0" in the
        ## control-plane and translate them to pyhiscal port ids here)
        self.ifmibs[self.ifindex_offset + port_id] = mib.ifmib(
            mib_file,
            {
                "ifDescr": "%s.%s" % (port_name,ACTIVE_SUBIFS[port_id][1]),
                "ifName": "%s.%s" % (port_name,ACTIVE_SUBIFS[port_id][1]),
                "ifAlias": "Sub-interface %s.%s" % (port_name,ACTIVE_SUBIFS[port_id][1]),
                "ifMtu": 0,
                "speed": port_speed * 1000000000,
            },
        )
        self.updateIndex(WRITE, "%s.%s" % (port_name,ACTIVE_SUBIFS[port_id][1]), port_id)
        logger.debug("Port[%s] added IF MIB", mib_file)

    def addSnmpPort(self, port_id, port_speed):
        port_entry = self.bfgc.port_table.entry_get(
            self.bfgc.target,
            [self.bfgc.port_table.make_key([gc.KeyTuple("$DEV_PORT", port_id)])],
            {"from-hw": False},
        )
        port_name = next(port_entry)[0].to_dict()["$PORT_NAME"]
        port_massaged = re.sub("/", "_", port_name)
        mib_file = "%s/%s" % (self.ifmibs_dir, port_massaged)
        ## TODO: we should get the MTU and the ifAlias (interface
        ## description) from the control-plane
        ## Also consider to use logical port names (e.g. "1/0" in the
        ## control-plane and translate them to pyhiscal port ids here)
        self.ifmibs[port_id] = mib.ifmib(
            mib_file,
            {
                "ifDescr": port_name,
                "ifName": port_name,
                "ifAlias": "Port {0:s}".format(port_name),
                "ifMtu": 0,
                "speed": port_speed * 1000000000,
            },
        )
        logger.debug("Port[%s] added IF MIB", mib_file)

    def deleteSnmpPort(self, port_id, if_type):
        if if_type == 0:
            port_entry = self.bfgc.port_table.entry_get(
                self.bfgc.target,
                [self.bfgc.port_table.make_key([gc.KeyTuple("$DEV_PORT", port_id)])],
                {"from-hw": False},
            )
            port_name = next(port_entry)[0].to_dict()["$PORT_NAME"]
            port_massaged = re.sub("/", "_", port_name)
            mib_file = "%s/%s" %(self.ifmibs_dir, port_massaged)
        else:
            port_entry = self.bfgc.port_table.entry_get(
                self.bfgc.target,
                [self.bfgc.port_table.make_key([gc.KeyTuple("$DEV_PORT", ACTIVE_SUBIFS[subif][0])])],
                {"from-hw": False},
            )
            port_name = next(port_entry)[0].to_dict()["$PORT_NAME"]
            port_massaged = re.sub("/", "_", port_name)
            mib_file = "%s/%s.%s" % (self.ifmibs_dir, port_massaged,ACTIVE_SUBIFS[subif][1])
            self.updateIndex(DELETE, "%s.%s" % (port_name,ACTIVE_SUBIFS[port_id][1], port_id))

        # try to unlink file
        # if file exist
        try:
            if os.path.exists(mib_file):
                os.unlink(mib_file)
            # if not do nothing
            logger.debug("Port[%s] removed", mib_file)

        except Exception as e:
            logger.debug("Error removing %s" % mib_file)
            logger.debug("Exception: %s" % (e))

    def updateStats(self):
        for port_id, ifTable in self.ifmibs.items():
            if ACTIVE_PORTS.has_key(port_id):
                port_entry = self.bfgc.port_table.entry_get(
                    self.bfgc.target,
                    [self.bfgc.port_table.make_key([gc.KeyTuple("$DEV_PORT", port_id)])],
                    {"from-hw": False},
                )
                port = next(port_entry)[0].to_dict()
                stat_entry = self.bfgc.stat_table.entry_get(
                    self.bfgc.target,
                    [self.bfgc.stat_table.make_key([gc.KeyTuple("$DEV_PORT", port_id)])],
                    {"from-hw": False},
                )
                stat = next(stat_entry)[0].to_dict()
                ifTable.update(port, stat)
                logger.debug("Update Port SNMP stats for %s with %s" % (port_id,stat))
            else:
                port = {}
                port['$PORT_ENABLE']=True
                port['$PORT_UP']=True
                stat = self.createSubIfStatsFromCounters(port_id - self.ifindex_offset)
                ifTable.update(port, stat)
                logger.debug("Update Sub-interface SNMP stats for %s" % (port_id - self.ifindex_offset))

    def createSubIfStatsFromCounters(self, port_id):
        try:
            stat = {}
            logger.debug(" SUBIF_COUNTERS[port_id]: %s" % SUBIF_COUNTERS[port_id])
            if SUBIF_COUNTERS.has_key(port_id):
                stat['$OctetsReceivedinGoodFrames']=SUBIF_COUNTERS[port_id][1]
                stat['$FramesReceivedOK']=SUBIF_COUNTERS[port_id][0]
                stat['$FramesDroppedBufferFull']=0
                stat['$FrameswithanyError']=0
                stat['$OctetsTransmittedwithouterror']=SUBIF_COUNTERS[port_id][3]
                stat['$FramesTransmittedOK']=SUBIF_COUNTERS[port_id][2]
                stat['$FramesTransmittedwithError']=0
                stat['$FramesReceivedwithMulticastAddresses']=0
                stat['$FramesReceivedwithBroadcastAddresses']=0
                stat['$FramesTransmittedMulticast']=0
                stat['$FramesTransmittedBroadcast']=0
                return stat
            else:
                return None

        except Exception as e:
            logger.warn("Error cleaning up: {}".format(e))

    def updateIndex(self,op_type, mib_file,mib_ifindex):
        if op_type == WRITE:
            # copy current ifindex file
            shutil.copy(self.ifindex,"%s.prev" % self.ifindex)
            with open(self.ifindex, "a+") as output:
                output.write("%s %s\n" % (mib_file,self.ifindex_offset + mib_ifindex))
                #output.close()
        if op_type == DELETE:
            logger.warn("updateIndex:DELETE")
            shutil.copy(self.ifindex,"%s.prev" % self.ifindex)
            with open("%s.prev" % self.ifindex, "r") as input:
                with open(self.ifindex, "w") as output:
                    for line in input:
                        if line.strip("\n") != "%s %s" % (mib_file,self.ifindex_offset + mib_ifindex):
                            output.write(line)
                    #output.close()
                #input.close()

        # reload if-snmp-agent with new ifindex with systemd
        # TBD

    def tearDown(self):
        self.die=True


def str2bool(v):
    if isinstance(v, bool):
       return v
    if v.lower() in ('yes', 'true', 't', 'y', '1'):
        return True
    elif v.lower() in ('no', 'false', 'f', 'n', '0'):
        return False
    else:
        raise argparse.ArgumentTypeError('Boolean value expected.')

def is_any_thread_alive(threads):
    return True in [t.isAlive() for t in threads]

def graceful_exit(bf_client):
    bf_client.interface._tear_down_stream()
    sys.exit(0)

if __name__ == "__main__":
    parser = argparse.ArgumentParser(description="BfRuntime controller")

    parser.add_argument(
        "--bfruntime-address",
        help="BfRuntime address",
        type=str,
        action="store",
        required=False,
        default="127.0.0.1:50052",
    )
    parser.add_argument(
        "--p4-program-name",
        help="run bf_forwarder.py agaisnt p4 program",
        type=str,
        action="store",
        required=False,
        default="bf_router",
    )
    parser.add_argument(
        "--client-id",
        help="bf_forwarder.py gprc client-id",
        type=int,
        action="store",
        required=False,
        default=0,
    )
    parser.add_argument(
        "--pipe-name",
        help="bf_forwarder.py grpc pipe-name",
        type=str,
        action="store",
        required=False,
        default="pipe",
    )
    parser.add_argument(
        "--ifmibs-dir",
        help="Path to the directory where the interface MIBs are stored",
        type=str,
        action="store",
        required=False,
        default="/home/p4/floui/rare-run/log",
    )
    parser.add_argument(
        "--stats-interval",
        help="Interval in seconds between updates of the MIB objects",
        type=int,
        action="store",
        required=False,
        default=5,
    )
    parser.add_argument(
        "--ifindex",
        help="Path to the ifindex MIB file definition",
        type=str,
        action="store",
        required=False,
        default="/home/p4/floui/rare-run/snmp/ifindex",
    )
    parser.add_argument(
        "--platform",
        help="Platform used: wedge100bf32x, bf2556x1t ",
        type=str,
        action="store",
        required=False,
        default="wedge100bf32x",
    )
    args = parser.parse_args()

    try:
        ACTIVE_PORTS = {}
        PORTS_OPER_STATUS = {}
        ACTIVE_SUBIFS = {}
        SUBIF_COUNTERS = {}
        SUBIF_COUNTERS_IN = {}
        SUBIF_COUNTERS_OUT = {}

        logger.warn("%s running on: %s" % (PROGRAM_NAME,args.platform.upper()))

        bf_client = BfRuntimeGrpcClient(args.bfruntime_address,
                                    args.p4_program_name,
                                    args.client_id,
                                    args.pipe_name,)

        bf_snmp = BfIfSnmpClient(1,
                             "bf_snmp",
                             bf_client,
                             args.ifmibs_dir,
                             args.stats_interval,
                             args.ifindex)
        bf_snmp.daemon=True
        bf_snmp.start()
        logger.warn("bf_switchd started with SNMP export")

        ALL_THREADS = [bf_snmp]

        while is_any_thread_alive(ALL_THREADS):
            [t.join(1) for t in ALL_THREADS
                         if t is not None and t.isAlive()]

    except KeyboardInterrupt:
        logger.warn("\n%s - Received signal 2 ..." % PROGRAM_NAME)
        for t in ALL_THREADS:
            t.die = True
        logger.warn("%s - Quitting !" % PROGRAM_NAME)
        graceful_exit(bf_client)
