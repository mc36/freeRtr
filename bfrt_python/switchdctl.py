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

import argparse, grpc, os, sys, socket, logging, mib, re, linecache, shutil, inspect
from time import sleep

SDE = os.environ.get("SDE", "/opt/bf-sde-9.3.0")
SDE_INSTALL = os.environ.get("SDE_INSTALL", SDE + "/install")
BF_RUNTIME_LIB = SDE_INSTALL + "/lib/python2.7/site-packages/tofino/"
BSP_FILE_PATH = SDE_INSTALL + "/lib/libpltfm_mgr.so"

# set our lib path
sys.path.append(
    os.path.join(os.path.dirname(os.path.abspath(__file__)), "./", BF_RUNTIME_LIB)
)

import bfrt_grpc.bfruntime_pb2 as bfruntime_pb2
import bfrt_grpc.client as gc

PROGRAM_NAME = os.path.basename(sys.argv[0])

log_level = logging.WARNING

logger = logging.getLogger(PROGRAM_NAME)
if not len(logger.handlers):
    logger.addHandler(logging.StreamHandler())
    logger.setLevel(log_level)

class BfRuntimeGrpcClient:
    def __init__(self, grpc_addr, p4_base, p4_program_name, device_id, client_id, profile_name):
        self.class_name = type(self).__name__
        self.grpc_addr = grpc_addr # "localhost:50052"
        self.p4_base = p4_base
        self.p4_name = p4_program_name
        self.device_id = device_id
        self.client_id = client_id
        self.profile_name = profile_name
        self.notification = None
        self.is_master = True
        self.interface = None
        logger.warn("GRPC_ADDRESS: %s" % self.grpc_addr)
        logger.warn("P4_BASE: %s" % self.p4_base)
        logger.warn("P4_NAME: %s" % self.p4_name)
        logger.warn("DEVICE_ID: %s" % self.device_id)
        logger.warn("CLIENT_ID: %s" % self.client_id)
        logger.warn("PROFILE_NAME: %s" % self.profile_name)

        try:
            logger.info("Sending Verify and warm_init_begin and warm_init_end for %s", self.p4_name)
            self.interface = gc.ClientInterface(self.grpc_addr, client_id=self.client_id,
                             device_id=self.device_id, is_master=self.is_master, notifications=self.notification)
            logger.debug("self.cxt_fp(self.p4_base, self.p4_name, self.profile_name) = %s" % self.cxt_fp(self.p4_base, self.p4_name, self.profile_name))
            logger.debug("self.tna_fp(self.p4_base, self.p4_name, self.profile_name) = %s" % self.tna_fp(self.p4_base, self.p4_name, self.profile_name))

            action = bfruntime_pb2.SetForwardingPipelineConfigRequest.VERIFY_AND_WARM_INIT_BEGIN_AND_END

            success = self.interface.send_set_forwarding_pipeline_config_request(
                action,
                self.p4_base,
                [gc.ForwardingConfig(self.p4_name,
                                     self.bfrt_fp(self.p4_base,self.p4_name),
                                     [gc.ProfileInfo(self.profile_name,
                                                     self.cxt_fp(self.p4_base, self.p4_name, self.profile_name),
                                                     self.tna_fp(self.p4_base, self.p4_name, self.profile_name),
                                                     [0,1,2,3])]
                                                     )])

            if not success:
                raise RuntimeError("Failed to load p4 configuration to %s" % self.grpc_addr)

            self.interface.bind_pipeline_config(self.p4_name)
            logger.warn("p4 program %s uploaded to %s", self.p4_name,self.grpc_addr)

            self.tearDown()



        except Exception as e:
            logger.error("[setUp error]: %s" % e)
            logger.error(
                "RuntimeError: Cannot connect grpc server: Is bf_switch running ?"
            )
            if self.interface is not None:
                self.tearDown()
            sys.exit(1)

    def tearDown(self):
        self.interface._tear_down_stream()

    def bfrt_fp(self, base_path, p4_name):
        return base_path + "/" + p4_name + "/bf-rt.json"

    def cxt_fp(self, base_path, p4_name, profile_name):
        return base_path + "/" + p4_name + "/" + profile_name + "/context.json"

    def tna_fp(self, base_path, p4_name, profile_name):
        return base_path + "/" + p4_name + "/" + profile_name + "/" + "tofino" + ".bin"


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description="BfRuntime controller")

    parser.add_argument(
        "--platform",
        help="Platform used: wedge100bf32x, bf2556x1t ",
        type=str,
        action="store",
        required=False,
        default="wedge100bf32x",
    )

    parser.add_argument(
        "--bfruntime-address",
        help="BfRuntime address",
        type=str,
        action="store",
        required=False,
        default="localhost:50052",
    )
    parser.add_argument(
        "--p4-program-name",
        help="P4 program to load",
        type=str,
        action="store",
        required=False,
        default="bf_router",
    )
    parser.add_argument(
        "--p4-base",
        help="P4 program base directory",
        type=str,
        action="store",
        required=False,
        default="/opt/bf-sde-9.3.0/install/share/tofinopd/",
    )
    parser.add_argument(
        "--device-id",
        help="p4 switch device-id",
        type=int,
        action="store",
        required=False,
        default=0,
    )
    parser.add_argument(
        "--client-id",
        help="grpc client-id",
        type=int,
        action="store",
        required=False,
        default=0,
    )
    parser.add_argument(
        "--profile-name",
        help="TOFINO profile name",
        type=str,
        action="store",
        required=False,
        default="pipe",
    )

    args = parser.parse_args()

    try:

        logger.warn("%s running on: %s" % (PROGRAM_NAME,args.platform.upper()))

        bf_client = BfRuntimeGrpcClient(args.bfruntime_address,
                                    args.p4_base,
                                    args.p4_program_name,
                                    args.device_id,
                                    args.client_id,
                                    args.profile_name,)
    except Exception as e:
        logger.error("[setUp error]: %s" % e)
        logger.error(
            "RuntimeError: Cannot connect grpc server: Is bf_switch running ?"
        )
        sys.exit(1)

