#!/usr/bin/env bash
#
# Lightweight syntax regression fixture for the DSL native builder surface.
# This keeps Phase 2/3 checks runnable before a full Open64 toolchain build is
# available in the current worktree.
# Compile relocated services at their owning paths, including each split unit.
# Ownership: doc/DSL-BACKEND-OWNERSHIP-RELOCATION.md.
# Typed entry construction/clone fixture: doc/AI-COMPILER-DSL-REGION-DRR1-A.md.

set -euo pipefail

script_dir="$(cd "$(dirname "$0")" && pwd)"
repo_root="$(cd "$script_dir/../../../.." && pwd)"

if [[ "$(uname -s)" == "Darwin" &&
      -z "${OPEN64_DSL_TEST_ALLOW_DARWIN:-}" ]]; then
  echo "skip: this native builder syntax fixture targets the Linux/Open64 "
  echo "GNU libstdc++ environment; run it in the Open64 Docker image."
  echo "Set OPEN64_DSL_TEST_ALLOW_DARWIN=1 to force a local macOS attempt."
  exit 0
fi

cxx="${CXX:-g++}"
python="${PYTHON:-python3}"
cxxstd="${OPEN64_DSL_TEST_CXXSTD:--std=gnu++98}"
python_include="$("$python" -c 'import sysconfig; print(sysconfig.get_paths()["include"])')"

cxxflags=(
  "$cxxstd"
  -DKEY
  -D__MIPS_AND_IA64_ELF_H
  -fsyntax-only
  -I"$python_include"
  -I"$repo_root/osprey/linux/include"
  -I"$repo_root/osprey/ir_tools"
  -I"$repo_root/osprey/be/opt"
  -I"$repo_root/osprey/be/com"
  -I"$repo_root/osprey/be/vho"
  -I"$repo_root/osprey/ipa/common"
  -I"$repo_root/osprey/ipa/main/optimize"
  -I"$repo_root/osprey/common/com"
  -I"$repo_root/osprey/common/fhe"
  -I"$repo_root/osprey/common/ir_image"
  -I"$repo_root/osprey/common/targ_info/access"
  -I"$repo_root/osprey/common/com/x8664"
  -I"$repo_root/osprey/common/util"
  -I"$repo_root/osprey/include"
  -I"$repo_root/osprey/libdwarf/libdwarf"
  -I"$repo_root/osprey"
  -I"$repo_root/osprey/torch2whirl/python/native"
)

sources=(
  "osprey/be/opt/opt_dsl.cxx"
  "osprey/be/opt/opt_dsl_semantic.cxx"
  "osprey/be/opt/tests/dsl_wopt_bridge_test.cxx"
  "osprey/be/opt/tests/dsl_wopt_semantic_info_test.cxx"
  "osprey/be/vho/dsl_lower.cxx"
  "osprey/be/vho/dsl_pu_specialize.cxx"
  "osprey/be/com/dsl_pu_transaction.cxx"
  "osprey/be/com/tests/dsl_pu_transaction_contract_test.cxx"
  "osprey/be/com/tests/dsl_entry_declarations_contract_test.cxx"
  "osprey/be/vho/dsl_opt.cxx"
  "osprey/be/vho/dsl_opt_plan_opt.cxx"
  "osprey/be/vho/dsl_tensor_evolution_opt.cxx"
  "osprey/be/vho/dsl_tensor_analysis_opt.cxx"
  "osprey/be/vho/dsl_tensor_locality_opt.cxx"
  "osprey/be/vho/dsl_fusion_candidate_opt.cxx"
  "osprey/be/vho/dsl_layout_candidate_opt.cxx"
  "osprey/be/vho/dsl_distributed_candidate_opt.cxx"
  "osprey/be/vho/dsl_residency_candidate_opt.cxx"
  "osprey/be/vho/dsl_tile_candidate_opt.cxx"
  "osprey/be/vho/dsl_fetch_pipeline_opt.cxx"
  "osprey/be/vho/dsl_accumulation.cxx"
  "osprey/be/vho/dsl_compute_model.cxx"
  "osprey/be/vho/dsl_typed_simt.cxx"
  "osprey/be/vho/dsl_physical_plan_opt.cxx"
  "osprey/be/vho/dsl_runtime_variant_opt.cxx"
  "osprey/be/vho/dsl_telemetry_feedback_opt.cxx"
  "osprey/be/vho/dsl_shape_refine.cxx"
  "osprey/be/vho/fhe_checkpoint.cxx"
  "osprey/be/vho/fhe_convert.cxx"
  "osprey/be/vho/fhe_materialize.cxx"
  "osprey/be/vho/fhe_runtime_interface_plan.cxx"
  "osprey/be/vho/fhe_runtime_operation_plan.cxx"
  "osprey/be/vho/fhe_runtime_production.cxx"
  "osprey/be/vho/fhe_runtime_lower.cxx"
  "osprey/be/vho/fhe_standard_whirl.cxx"
  "osprey/be/vho/fhe_unlowered_gate.cxx"
  "osprey/be/vho/fhe_semantic_convert.cxx"
  "osprey/be/vho/fhe_semantic_materialize.cxx"
  "osprey/be/vho/fhe_semantic_runtime_lower.cxx"
  "osprey/be/vho/fhe_ckks_conv_assets.cxx"
  "osprey/be/vho/fhe_ckks_conv_materialize.cxx"
  "osprey/be/vho/fhe_ckks_residual_materialize.cxx"
  "osprey/be/vho/fhe_ckks_relu_recipe.cxx"
  "osprey/be/vho/fhe_ckks_relu_event_plan.cxx"
  "osprey/be/vho/fhe_ckks_tail_plan.cxx"
  "osprey/be/vho/fhe_ckks_tail_materialize.cxx"
  "osprey/be/vho/tests/fhe_ckks_tail_plan_test.cxx"
  "osprey/be/vho/fhe_ckks_relu_materialize.cxx"
  "osprey/be/vho/tests/fhe_ckks_relu_event_plan_test.cxx"
  "osprey/be/vho/tests/fhe_ckks_conv_assets_test.cxx"
  "osprey/be/vho/fhe_ckks_conv_plan.cxx"
  "osprey/be/vho/tests/fhe_ckks_conv_plan_test.cxx"
  "osprey/be/vho/fhe_ckks_conv_expand.cxx"
  "osprey/be/vho/fhe_ckks_conv_context.cxx"
  "osprey/be/vho/fhe_ckks_event_coverage.cxx"
  "osprey/be/vho/fhe_ckks_source_events.cxx"
  "osprey/be/vho/fhe_ckks2c_collect.cxx"
  "osprey/be/vho/fhe_ckks2c_emit.cxx"
  "osprey/be/vho/fhe_ckks2c_lower.cxx"
  "osprey/be/vho/fhe_ckks2c_public_join.cxx"
  "osprey/be/vho/fhe_ckks2c_publish.cxx"
  "osprey/be/vho/fhe_ckks2c_checkpoint.cxx"
  "osprey/be/vho/fhe_ckks_conv_specialize.cxx"
  "osprey/be/vho/fhe_sha256.cxx"
  "osprey/be/vho/tests/dsl_lower_contract_test.cxx"
  "osprey/be/vho/tests/dsl_opt_contract_test.cxx"
  "osprey/be/vho/tests/dsl_shape_refine_contract_test.cxx"
  "osprey/be/vho/tests/fhe_convert_contract_test.cxx"
  "osprey/be/vho/tests/fhe_materialize_contract_test.cxx"
  "osprey/be/vho/tests/fhe_runtime_lower_contract_test.cxx"
  "osprey/be/vho/tests/fhe_semantic_convert_test.cxx"
  "osprey/be/vho/tests/dsl_runtime_abi_contract_test.cxx"
  "osprey/common/com/dsl_builder.cxx"
  "osprey/common/com/dsl_entry_declarations.cxx"
  "osprey/common/fhe/fhe_image.cxx"
  "osprey/common/fhe/fhe_image_print.cxx"
  "osprey/common/fhe/fhe_plan.cxx"
  "osprey/common/fhe/fhe_plan_print.cxx"
  "osprey/common/com/dsl_gatekeeper.cxx"
  "osprey/common/ir_image/dsl_ir_image.cxx"
  "osprey/common/fhe/dsl_ckks_event.cxx"
  "osprey/common/ir_image/dsl_contract.cxx"
  "osprey/be/vho/dsl_opt_plan.cxx"
  "osprey/be/vho/dsl_fusion_candidate.cxx"
  "osprey/be/vho/dsl_layout_candidate.cxx"
  "osprey/be/vho/dsl_distributed_candidate.cxx"
  "osprey/common/targ_info/access/dsl_memory_hierarchy.cxx"
  "osprey/common/targ_info/access/dsl_compute_profile.cxx"
  "osprey/be/vho/dsl_residency_candidate.cxx"
  "osprey/be/vho/dsl_tile_candidate.cxx"
  "osprey/be/vho/dsl_fetch_pipeline.cxx"
  "osprey/be/vho/dsl_compute_realization.cxx"
  "osprey/be/vho/dsl_physical_plan.cxx"
  "osprey/be/vho/dsl_runtime_variant.cxx"
  "osprey/common/com/dsl_telemetry_profile.cxx"
  "osprey/common/com/dsl_shape.cxx"
  "osprey/be/vho/dsl_shape_analysis.cxx"
  "osprey/be/vho/dsl_tensor_analysis.cxx"
  "osprey/be/vho/dsl_tensor_locality.cxx"
  "osprey/be/vho/dsl_tensor_evolution.cxx"
  "osprey/be/com/dsl_tensor_control_snapshot.cxx"
  "osprey/be/com/dsl_ir_lower.cxx"
  "osprey/be/com/dsl_ir_group_lower.cxx"
  "osprey/be/com/dsl_program_interface.cxx"
  "osprey/be/com/dsl_ir_retype.cxx"
  "osprey/be/vho/dsl_ckks_expand.cxx"
  "osprey/be/com/dsl_external_tensor.cxx"
  "osprey/be/com/dsl_pu_interface_verify.cxx"
  "osprey/be/com/dsl_ir_rewrite.cxx"
  "osprey/be/com/dsl_runtime_interface.cxx"
  "osprey/be/com/dsl_region.cxx"
  "osprey/common/ir_image/dsl_region_image.cxx"
  "osprey/common/ir_image/dsl_ir_print.cxx"
  "osprey/common/com/dsl_simp.cxx"
  "osprey/common/com/dsl_tensor_fold.cxx"
  "osprey/common/com/tests/dsl_builder_contract_test.cxx"
  "osprey/common/com/tests/dsl_builder_simplifier_control_test.cxx"
  "osprey/common/com/tests/dsl_canonicalization_contract_test.cxx"
  "osprey/common/com/tests/dsl_common_add_print_test.cxx"
  "osprey/common/com/tests/dsl_common_matmul_print_test.cxx"
  "osprey/common/com/tests/dsl_tensor_fold_contract_test.cxx"
  "osprey/common/com/tests/dsl_tensor_evolution_contract_test.cxx"
  "osprey/common/com/tests/dsl_opt_plan_contract_test.cxx"
  "osprey/common/com/tests/dsl_tensor_analysis_contract_test.cxx"
  "osprey/common/com/tests/dsl_tensor_locality_contract_test.cxx"
  "osprey/common/com/tests/dsl_fusion_candidate_contract_test.cxx"
  "osprey/common/com/tests/dsl_layout_candidate_contract_test.cxx"
  "osprey/common/com/tests/dsl_distributed_candidate_contract_test.cxx"
  "osprey/common/com/tests/dsl_residency_candidate_contract_test.cxx"
  "osprey/common/com/tests/dsl_tile_candidate_contract_test.cxx"
  "osprey/common/com/tests/dsl_fetch_pipeline_contract_test.cxx"
  "osprey/common/com/tests/dsl_physical_plan_contract_test.cxx"
  "osprey/torch2whirl/python/native/open64_dsc_native_bridge.cxx"
)

if [[ -f "$python_include/Python.h" ]]; then
  sources+=("osprey/torch2whirl/python/native/_whirl_module.cxx")
else
  echo "skip: Python.h not found under $python_include"
fi

for source in "${sources[@]}"; do
  "$cxx" "${cxxflags[@]}" "$repo_root/$source"
  echo "syntax ok: $source"
done

"$script_dir/dsl_builder_simplifier_control_test.sh"
"$script_dir/dsl_canonicalization_contract_test.sh"
"$script_dir/dsl_tensor_fold_contract_test.sh"
if [[ -n "${OPEN64_AIO1_TEST:-}" ]]; then
  "$script_dir/dsl_tensor_evolution_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO2_TEST:-}" ]]; then
  "$script_dir/dsl_opt_plan_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO3_TEST:-}" ]]; then
  "$script_dir/dsl_tensor_analysis_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO4_TEST:-}" ]]; then
  "$script_dir/dsl_tensor_locality_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO5_TEST:-}" ]]; then
  "$script_dir/dsl_fusion_candidate_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO6_TEST:-}" ]]; then
  "$script_dir/dsl_layout_candidate_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO7_TEST:-}" ]]; then
  "$script_dir/dsl_distributed_candidate_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO8_TEST:-}" ]]; then
  "$script_dir/dsl_residency_candidate_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO9_TEST:-}" ]]; then
  "$script_dir/dsl_tile_candidate_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO10_TEST:-}" ]]; then
  "$script_dir/dsl_fetch_pipeline_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO11_TEST:-}" ]]; then
  "$script_dir/dsl_physical_plan_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO12_TEST:-}" ]]; then
  "$script_dir/dsl_runtime_variant_contract_test.sh"
fi
if [[ -n "${OPEN64_AIO13_TEST:-}" ]]; then
  "$script_dir/dsl_telemetry_feedback_contract_test.sh"
fi
"$script_dir/dsl_operator_layout_test.sh"
bash "$repo_root/osprey/be/opt/tests/dsl_wopt_semantic_info_test.sh"

echo "DSL native syntax fixture passed"
