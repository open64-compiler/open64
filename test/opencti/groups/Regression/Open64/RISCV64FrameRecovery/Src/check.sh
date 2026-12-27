#!/bin/sh
# Run this scalar test with the staged SDK and the enrollment selected by CTI.
set -eu
exec "${PYTHON3:-python3}" -B ./check.py "$1"
