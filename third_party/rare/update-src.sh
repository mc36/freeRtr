#!/bin/bash
git pull
wget src.mchome.nop.hu/rtr.zip
mkdir a
unzip -d a/ rtr.zip
rm rtr.zip
#rm -rf p4src/include/
#rm -rf bfrt_python/rare/
#rm profiles/*
mv a/misc/p4bf/*.p4 p4src/
mv a/misc/p4bf/include p4src/
#mv a/misc/p4bf/profiles/* ./profiles/
#mv a/misc/p4bf/*.py bfrt_python/
#mv a/misc/p4bf/rare bfrt_python/
#mv a/misc/p4bf/snmp/* snmp/
rm -Rf a
git add .
git commit -m "updating p4 sources"
git push
