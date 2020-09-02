BASE_DIR=$(PWD)
BIN_DIR=$(BASE_DIR)/bin

all: 
	-sudo $(BIN_DIR)/setup_core1.sh

clean: 
	-sudo killall pcapInt.bin
	-sudo killall java
	-sudo $(BIN_DIR)/teardown_core1.sh

