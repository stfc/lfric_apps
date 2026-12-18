##############################################################################
# (c) Crown copyright 2025 Met Office. All rights reserved.
# The file LICENCE, distributed with this code, contains details of the terms
# under which the code may be used.
##############################################################################
jules_interface = $(APPS_ROOT_DIR)/interfaces/jules_interface
PROJECT_SOURCE = $(APPS_ROOT_DIR)/interfaces/jules_interface/source

.PHONY: import-jules_interface
import-jules_interface:
    # Get a copy of the source code from the JULES repository,
    # and copy the files to extract into $WORKING_DIR
	python $(APPS_ROOT_DIR)/build/extract/extract_science.py \
        -d $(APPS_ROOT_DIR)/dependencies.yaml \
        -w $(WORKING_DIR)/ \
        -e $(jules_interface)/build/extract.yaml

	# Extract the interface code
	$Q$(MAKE) $(QUIET_ARG) -f $(LFRIC_BUILD)/extract.mk \
	          SOURCE_DIR=$(jules_interface)/source
