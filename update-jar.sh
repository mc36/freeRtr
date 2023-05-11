#!/bin/bash
git pull
wget src.mchome.nop.hu/src/rtr.jar
mv rtr.jar REFERENCE-LAB-MODEL/0000-topology-A/bin/
git add .
git commit -m "updating jar"
git push
