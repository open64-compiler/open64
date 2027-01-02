#!/usr/bin/env bash
#
# Check the legacy REGION substrate and its existing pre-LNO lowering boundary.
# Keep the builder's nested prefill image separate from the same-PU mixed-tree
# before/after pair. No producer migration or EH/MP lifetime claim is made.
# Design: doc/AI-COMPILER-DSL-REGION-COMPAT-CLEANUP-v0.1.md.

set -euo pipefail

script_dir="$(cd "$(dirname "$0")" && pwd)"
repo_root="$(cd "$script_dir/../../../.." && pwd)"
contract_test="${OPEN64_DSL_CONTRACT_TEST:-$repo_root/build/osprey/targdir/ir_tools/dsl_builder_contract_test}"
lower_test="${OPEN64_DSL_LOWER_TEST:-$repo_root/build/osprey/targdir/ir_tools/dsl_lower_contract_test}"
ir_b2a="${OPEN64_IR_B2A:-$repo_root/build/osprey/targdir/ir_tools/ir_b2a}"
artifact_dir="${OPEN64_DSL_REGION_ARTIFACT_DIR:-${TMPDIR:-/tmp}/open64-region-substrate.$$}"

# Fail before producing evidence when a required linked tool is unavailable.
require_executable()
{
  if [[ ! -x "$1" ]]; then
    echo "missing executable: $1" >&2
    exit 1
  fi
}

# Inspect literal logical evidence; private physical carriers are never an ABI.
require_text()
{
  local file="$1"
  local pattern="$2"

  if ! grep -Fq "$pattern" "$file"; then
    echo "missing REGION evidence '$pattern' in $file" >&2
    exit 1
  fi
}

# Keep the existing logical-printer compatibility check for every fresh dump.
reject_private_escape()
{
  local file="$1"

  if grep -Eq '(^|[[:space:]])(OPR_DSL|MDSL)([[:space:]]|$)' "$file"; then
    echo "private physical DSL escape leaked into $file" >&2
    exit 1
  fi
}

require_executable "$contract_test"
require_executable "$lower_test"
require_executable "$ir_b2a"

mkdir -p "$artifact_dir"
if [[ -n "$(find "$artifact_dir" -mindepth 1 -maxdepth 1 -print -quit)" ]]; then
  echo "REGION evidence directory must be empty: $artifact_dir" >&2
  exit 1
fi
artifact_dir="$(cd "$artifact_dir" && pwd)"

region_image="$artifact_dir/region_substrate.B"
region_trace="$artifact_dir/region_substrate.T"
lower_trace="$artifact_dir/region_substrate.vho.t"
before_image="$artifact_dir/region_substrate.before.B"
after_image="$artifact_dir/region_substrate.after.B"

(cd "$(dirname "$contract_test")" && \
  OPEN64_DSL_LLAMA2_REGIONS_ONLY=1 \
  OPEN64_DSL_LLAMA2_REGION_ARTIFACT="$region_image" \
    "./$(basename "$contract_test")")

(cd "$(dirname "$ir_b2a")" && \
  "./$(basename "$ir_b2a")" -st -src "$region_image") \
  > "$region_trace"

for evidence in \
  "DSL REGION TABLE:" \
  "contract=transformer.prefill.v1" \
  "contract=transformer.decoder_layer.v1" \
  "METADATA module_path:TinyLlama.forward" \
  "VALUE ordinal=0" \
  "roles=0x1" \
  "roles=0xa"; do
  require_text "$region_trace" "$evidence"
done
reject_private_escape "$region_trace"

# The producer uses __LINE__ rather than synthetic line 40. Derive the expected
# outer REGION location from that source assignment and require real interleave.
prefill_line="$(awk '
  /position.line = __LINE__ \+ 1;/ { location = NR + 1 }
  /!DSL_Builder_Set_Region_Source_Position\(prefill, &position\)/ {
    print location; exit
  }
' "$repo_root/osprey/common/com/tests/dsl_builder_contract_test.cxx")"
if [[ -z "$prefill_line" ]] ||
   ! grep -Eq "REGION [0-9]+ .*line: [1-9][0-9]*/$prefill_line}" "$region_trace" ||
   ! grep -Eq "LOC [1-9][0-9]* $prefill_line([[:space:]]|$)" "$region_trace"; then
  echo "missing actual prefill source location: $prefill_line" >&2
  exit 1
fi
require_text "$region_trace" 'dsl_builder_contract_test.cxx'
require_text "$region_trace" "$(sed -n "${prefill_line}p" \
  "$repo_root/osprey/common/com/tests/dsl_builder_contract_test.cxx")"

(cd "$(dirname "$lower_test")" && \
  OPEN64_DSL_REGION_SUBSTRATE_ONLY=1 \
  OPEN64_DSL_REGION_BEFORE_ARTIFACT="$before_image" \
  OPEN64_DSL_REGION_AFTER_ARTIFACT="$after_image" \
  OPEN64_DSL_REGION_LOWER_TRACE="$lower_trace" \
    "./$(basename "$lower_test")")

require_text "$lower_trace" "WHIRL after managed DSL REGION body splicing"
require_text "$lower_trace" \
  "managed_regions=0 canonical_regions=1 WT_REGIONS=missing"
require_text "$lower_trace" "REGION"
reject_private_escape "$lower_trace"

for stage in before after; do
  image="$artifact_dir/region_substrate.$stage.B"
  trace="$artifact_dir/region_substrate.$stage.T"
  (cd "$repo_root" && "$ir_b2a" -st -src "$image" "$trace")
  require_text "$trace" 'dsl_managed_region_lowering'
  require_text "$trace" 'ordinary REGION body retained'
  require_text "$trace" 'ordinary_region_scalar'
  require_text "$trace" 'OPAQUE_REGION'
  require_text "$trace" 'dsl_lower_contract_test.cxx'
  reject_private_escape "$trace"
done
require_text "$artifact_dir/region_substrate.before.T" 'contract=test.lowering.v1'
require_text "$artifact_dir/region_substrate.after.T" '__open64_dsl_model_input_v1'
require_text "$artifact_dir/region_substrate.after.T" '__open64_dsl_relu_v1'
if grep -Fq 'contract=test.lowering.v1' "$artifact_dir/region_substrate.after.T" ||
   [[ "$(grep -Ec '^ +REGION [0-9]+ ' "$artifact_dir/region_substrate.before.T")" -ne 2 ]] ||
   [[ "$(grep -Ec '^ +REGION [0-9]+ ' "$artifact_dir/region_substrate.after.T")" -ne 1 ]]; then
  echo 'mixed REGION mapped census changed' >&2
  exit 1
fi
diff_status=0
diff -u "$artifact_dir/region_substrate.before.T" \
        "$artifact_dir/region_substrate.after.T" \
  > "$artifact_dir/region_substrate.before-after.diff" || diff_status=$?
if [[ "$diff_status" -ne 1 ]]; then
  echo "expected a nonempty mapped lowering diff, status=$diff_status" >&2
  exit 1
fi

echo "common REGION substrate compatibility fixture passed"
echo "review artifacts: $artifact_dir"
