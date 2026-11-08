.PHONY: run run-x86

# Native Apple Silicon build: Clozure CL 1.13 arm64 pre-release 2.
CCL_ARM64_DIR ?= $(HOME)/common-lisp/ccl-1.13-arm64-pre2
# Intel build, run under Rosetta 2: Clozure CL 1.12.2.
CCL_X86_DIR ?= $(HOME)/common-lisp/ccl

run:
	$(CCL_ARM64_DIR)/darm64cl --no-init --batch --load run.lisp

run-x86:
	CCL_DEFAULT_DIRECTORY=$(CCL_X86_DIR) $(CCL_X86_DIR)/dx86cl64 --image-name $(CCL_X86_DIR)/dx86cl64.image --no-init --batch --load run.lisp
