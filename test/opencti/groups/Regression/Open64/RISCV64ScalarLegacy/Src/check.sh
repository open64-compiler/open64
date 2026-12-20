#!/bin/sh
set -eu
exec "${PYTHON3:-python3}" -B ./legacy.py "$1"
