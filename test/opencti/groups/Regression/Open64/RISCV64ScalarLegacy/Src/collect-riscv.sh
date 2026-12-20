#!/bin/sh
set -eu

export LC_ALL=C
for input in "$1"/*.case; do
    [ -f "$input" ] || continue
    printf '%s\n' "${input##*/}"
done
