wget src.nop.hu/rtr.zip
mkdir a
unzip -d a/ rtr.zip
rm rtr.zip
mv a/misc/p4bf/*.py bfrt_python/
mv a/misc/p4bf/*.p4 p4src/
mv a/misc/p4bf/include/* p4src/include/
rm -Rf a
