#!/bin/sh
# The test controller supplies the external GCC source directory and tools.
set -eu
exec "${PYTHON3:-python3}" ./check.py "$1"
