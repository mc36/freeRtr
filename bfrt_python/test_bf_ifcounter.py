#!/usr/bin/python3

import  os,sys,logging

SDE = os.environ.get("SDE", "~/bf-sde-9.7.1")
SDE_INSTALL = os.environ.get("SDE_INSTALL", SDE + "/install")
BF_RUNTIME_LIB = SDE_INSTALL + "/lib/python3.9/site-packages/tofino/"
BSP_FILE_PATH = SDE_INSTALL + "/lib/libpltfm_mgr.so"

# set our lib path 
sys.path.append(os.path.join(os.path.dirname(os.path.abspath(__file__)), "./", BF_RUNTIME_LIB))
sys.path.append(os.path.join(os.path.dirname(os.path.abspath(__file__)), "./", BF_RUNTIME_LIB+"bfrt_grpc"))
import bfrt_grpc.client as gc
import bfrt_grpc.bfruntime_pb2 as bfrt_pb2

#from rare.api import RareApi
from rare.bf_grpc_client import BfRuntimeGrpcClient
from rare.bf_ifcounter import BfIfCounter

bfruntime_address = '127.0.0.1:50052'
p4_program_name = 'bf_router'
client_id = 3 
pipe_name = 'pipe'

PROGRAM_NAME = os.path.basename(sys.argv[0])
log_level = logging.DEBUG
logger = logging.getLogger(PROGRAM_NAME)

ALL_THREADS = []

def is_any_thread_alive(threads):
    return True in [t.is_alive() for t in threads]

try:
    bf_client = BfRuntimeGrpcClient(bfruntime_address,
                                p4_program_name,
                                client_id,
                                pipe_name,
                                logger)

    logger.warning('bf_client: initialized !')

    bf_if_counter = BfIfCounter(1,
                        "bf_if_counter",
                        bf_client,
                        pipe_name,
                        5)
    bf_if_counter.daemon = True
    bf_if_counter.start()

    ALL_THREADS.append(bf_if_counter)

    while is_any_thread_alive(ALL_THREADS):
        [t.join(1) for t in ALL_THREADS
                     if t is not None and t.is_alive()]

except KeyboardInterrupt:
    logger.warning("\n%s - Received signal 2 ..." % PROGRAM_NAME)
    for t in ALL_THREADS:
        t.die = True
    logger.warning("%s - Quitting !" % PROGRAM_NAME)
    bf_client.tearDown()
    logger.warning('bf_client: bye !')
