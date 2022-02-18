#!/bin/sh
cd /home/sysadmin/dev/20220214/rare/p4src
export SDE=/opt/bf_switchd
export SDE_INSTALL=$SDE/install
$SDE/install/bin/bf-p4c -I. -I../profiles $@ -Xp4c="--disable-parse-depth-limit" bf_router.p4
#$SDE/install/bin/bf-p4c -I. -I../profiles $@ bf_router.p4
if [ -f bf_router.tofino/pipe/tofino.bin ] ; then
  echo "******* compilation finished successfully *******"
  fi
rm -rf $SDE/install/bf_router.tofino
mv bf_router.tofino/bf_router.conf $SDE/install/share/p4/targets/tofino/
mv bf_router.tofino $SDE/install/
