##############################################################################
# (c) Crown copyright 2025 Met Office. All rights reserved.
# The file LICENCE, distributed with this code, contains details of the terms
# under which the code may be used.
##############################################################################
socrates_interface = $(APPS_ROOT_DIR)/interfaces/socrates_interface

.PHONY: import-socrates_interface
import-socrates_interface:
	# Get a copy of the source code from the SOCRATES repository
	python $(APPS_ROOT_DIR)/build/extract/extract_science.py \
	    -d $(APPS_ROOT_DIR)/dependencies.yaml \
	    -w $(WORKING_DIR) \
	    -e $(socrates_interface)/build/extract.yaml

	# Extract the interface code
	$Q$(MAKE) $(QUIET_ARG) -f $(LFRIC_BUILD)/extract.mk \
	          SOURCE_DIR=$(socrates_interface)/source
