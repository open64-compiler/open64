#!/bin/sh
set -eu
exec "${PYTHON3:-python3}" -B ./check.py "$1"
