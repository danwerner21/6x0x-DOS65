all:
	$(MAKE) --directory dos65_os
	$(MAKE) --directory 6x0x_firmware
	$(MAKE) --directory 6502PC_firmware
	$(MAKE) --directory nhyodyne_firmware
	$(MAKE) --directory duodyne_firmware
	$(MAKE) --directory duodyne02_firmware
	$(MAKE) --directory dos65_utilities
	$(MAKE) --directory software/ZMachine
	$(MAKE) --directory software/dbasic
	$(MAKE) --directory software/speedscript
	$(MAKE) --directory software/wyrmhold
	$(MAKE) --directory software/bitsweep
	$(MAKE) --directory software/swarmfall
	$(MAKE) --directory software/waypoint
	$(MAKE) --directory software/vanguard
	$(MAKE) --directory software/skywatch

pretty:
	$(MAKE) --directory 6x0x_firmware pretty
	$(MAKE) --directory 6502PC_firmware pretty
	$(MAKE) --directory nhyodyne_firmware pretty
	$(MAKE) --directory dos65_os pretty
	$(MAKE) --directory dos65_utilities pretty
	$(MAKE) --directory duodyne_firmware pretty
	$(MAKE) --directory duodyne02_firmware pretty
	$(MAKE) --directory software/ZMachine pretty
	$(MAKE) --directory software/dbasic pretty
	$(MAKE) --directory software/speedscript pretty
	$(MAKE) --directory software/wyrmhold pretty
	$(MAKE) --directory software/bitsweep pretty
	$(MAKE) --directory software/swarmfall pretty
	$(MAKE) --directory software/waypoint pretty
	$(MAKE) --directory software/vanguard pretty
	$(MAKE) --directory software/skywatch pretty

clean:
	$(MAKE) --directory 6x0x_firmware clean
	$(MAKE) --directory 6502PC_firmware clean
	$(MAKE) --directory nhyodyne_firmware clean
	$(MAKE) --directory dos65_os clean
	$(MAKE) --directory dos65_utilities clean
	$(MAKE) --directory duodyne_firmware clean
	$(MAKE) --directory duodyne02_firmware clean
	$(MAKE) --directory software/ZMachine clean
	$(MAKE) --directory software/dbasic clean
	$(MAKE) --directory software/speedscript clean
	$(MAKE) --directory software/wyrmhold clean
	$(MAKE) --directory software/bitsweep clean
	$(MAKE) --directory software/swarmfall clean
	$(MAKE) --directory software/waypoint clean
	$(MAKE) --directory software/vanguard clean
	$(MAKE) --directory software/skywatch clean
