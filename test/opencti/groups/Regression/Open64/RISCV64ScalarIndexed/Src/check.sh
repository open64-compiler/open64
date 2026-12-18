#!/bin/sh
# The script driver stages each unit independently. Use the same scalar tools
# from the adjacent rounding unit or an explicitly supplied checkout.
set -eu
rounding=${OPEN64_RV64_ROUNDING_DIR:-$CTI_GROUPS/Regression/Open64/RISCV64ScalarRounding}
test -f "$rounding/Src/check.py"
export PYTHONPATH="$rounding/Src${PYTHONPATH:+:$PYTHONPATH}"
exec "${PYTHON3:-python3}" -B ./indexed.py "$1"
