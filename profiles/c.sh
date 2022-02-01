#!/bin/sh
javac -source 11 -target 11 -Xlint:all -deprecation *.java
java optimizer profile-bng
java optimizer profile-bras
rm *.class 2> /dev/null
echo "#undef _TABLE_SIZE_P4_" > ../p4src/rare_profiles.p4
cat *.p4 >> ../p4src/rare_profiles.p4
