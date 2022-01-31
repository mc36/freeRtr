#!/bin/sh
javac -source 11 -target 11 -Xlint:all -deprecation *.java
java optimizer profile-bng
rm *.class 2> /dev/null
