#!/bin/sh
set -eu

case "${1##*/}" in
    target-config-*) exec ./configure-check.sh "$1" ;;
    target-options-*) exec ./driver-options-check.sh "$1" ;;
    target-tables-*) exec ./target-tables-check.sh "$1" ;;
    atomic-rv64ima-fetch-add.case) exec ./atomic-fetch-add-check.sh "$1" ;;
    lp64d-scalar.case) exec ./lp64d-scalar-check.sh "$1" ;;
    lp64d-hosted.case) exec ./lp64d-hosted-check.sh "$1" ;;
    lp64d-frontend.case) exec ./lp64d-frontend-check.sh "$1" ;;
    frontend-accept-lp64d.case|frontend-accept-ilp32d.case|frontend-reject-*.case) exec ./frontend-abi-check.sh "$1" ;;
    asm-rvv-*.case|qemu-rvv-*.case|reject-rvv-*.case) exec ./rvv-array-check.sh "$1" ;;
    opt-rv64-*.case) exec ./optimized-native-check.sh "$1" ;;
    asm-add64-formals.case|asm-add64-locals.case)
        exec sh ./add64-cxx-check.sh "$1" ;;
    asm-shared-op-allocation.case) exec ./shared-op-allocation-check.sh ;;
    asm-leaf.case|qemu-leaf.case|asm-add64.case|qemu-add64-*.case|\
    asm-u32-to-u64.case|qemu-u32-to-u64.case|\
    asm-signed-branch.case|qemu-signed-branch.case|asm-unsigned-branch.case|qemu-unsigned-branch.case|\
    asm-counted-loop.case|qemu-counted-loop.case|asm-mul64.case|qemu-mul64.case|\
    asm-div64.case|qemu-div64.case|asm-udiv64.case|qemu-udiv64.case|\
    asm-rem64.case|qemu-rem64.case|asm-urem64.case|qemu-urem64.case)
        exec ./scalar-leaf-check.sh "$1" ;;
    asm-unaligned-load.case|asm-unaligned-store.case|\
    asm-offset-load.case|asm-offset-store.case|qemu-offset-load.case|qemu-offset-store.case)
        exec ./memory-offset-check.sh "$1" ;;
    asm-complex-globals.case|qemu-complex-globals.case) exec sh ./complex-globals-check.sh "$1" ;;
    qemu-zbb-ctz-*.case) exec sh ./zbb-ctz-check.sh "$1" ;;
    qemu-scalar-semantics.case) exec sh ./scalar-semantics-check.sh "$1" ;;
    asm-large-constant.case|qemu-large-constant.case|asm-stack-spill.case|qemu-stack-spill.case)
        exec ./stack-constant-check.sh "$1" ;;
    asm-scalar-call.case|qemu-scalar-call.case) exec ./scalar-call-check.sh "$1" ;;
    lp64-interop-*-calls-gcc.case|lp64-interop-*gcc-calls-open64.case)
        exec ./scalar-call-check.sh "$1" ;;
    asm-indirect-call.case|qemu-indirect-call.case) exec ./indirect-call-check.sh "$1" ;;
    asm-pcrel-data.case|qemu-pcrel-data.case|reject-pcrel-anchor.case|reject-pcrel-range.case) exec ./pcrel-data-check.sh "$1" ;;
    asm-branch-*.case|qemu-branch-*.case) exec ./branch-reach-check.sh "$1" ;;
    reject-elf-abi.case) exec ./scalar-leaf-check.sh "$1" ;;
    reject-*.case) exec ./rejection-check.sh "$1" ;;
    whirl-*|backend-*) exec ./whirl-check.sh "$1" ;;
    *) printf 'Unrecognized OpenCTI case: %s\n' "$1" >&2; exit 1 ;;
esac
