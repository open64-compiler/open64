/*
 * Native contract tests for the C++ DSL builder boundary.
 *
 * Fixtures cover canonical/mutable descriptors, malformed inputs and mapped
 * publication without changing production admission or .B compatibility.
 * Design: doc/WHIRL-DSL-INFRASTRUCTURE.md and
 * doc/AI-COMPILER-BUILDER-SEALING-EXPECTATIONS.md; the driver owns PU selection.
 */

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <set>
#include <string>
#include <vector>

#include "defs.h"
#include "mempool.h"
#include "wn.h"
#include "wn_simp.h"
#include "wn_util.h"
#include "stab.h"
#include "elf_stuff.h"
#include <sys/elf_whirl.h>
#include "pu_info.h"
#include "ir_reader.h"
#include "ir_bread.h"
#include "ir_bwrite.h"
#include "glob.h"
#include "erglob.h"
#include "errors.h"
#include "err_host.tab"
#include "config.h"
#include "controls.h"
#include "config_targ_opt.h"
#include "dwarf_DST_mem.h"
#include "dwarf_DST_producer.h"
#include "srcpos.h"
#include "const.h"
#include "../../ir_image/tests/dsl_image_owner_fixture.h"
#include "../../ir_image/dsl_pu_specialize_internal.h"
#include "../../../be/vho/dsl_ckks_expand.h"
#include "../../../be/vho/dsl_ckks_expand_internal.h"
#include "dsl_ckks_event_internal.h"
#include "dsl_contract.h"
#include "../../../be/com/dsl_program_interface_internal.h"
#include "dsl_region_internal.h"
#include "fhe_image.h"
#include "fhe_plan.h"
#include "dsl_gatekeeper.h"
#include "dsl_memory_behavior.h"
#include "dsl_shape.h"
#include "../../../be/vho/dsl_shape_analysis.h"
#include "dsl_simp.h"
#include "dsl_tensor_fold.h"

BOOL Run_vsaopt = FALSE;
INT8 Debug_Level = 0;

void
Signal_Cleanup(INT sig) {}

const char *
Host_Format_Parm(INT kind, MEM_PTR parm)
{
    return "";
}

/* Use native initialization with the configured target ABI. The builder
 * retains program ownership until explicit replacement or abort. */
static void
Initialize_Test_Context(void)
{
    MEM_Initialize();
    Set_Error_Tables(Phases, host_errlist);
    Init_Error_Handler(10);
    Set_Error_File(NULL);
    Set_Error_Line(ERROR_LINE_UNKNOWN);

    Preconfigure();
    Init_Controls_Tbl();
#ifdef TARG_RISCV64
    ABI_Name = "lp64d";
    ISA_Name = "rv64gc";
#else
    ABI_Name = "n64";
#endif
    Configure();
    IR_reader_init();
    Initialize_Symbol_Tables(TRUE);
    DST_Init(NULL, 0);
}

static int
Check_Tensor_Type_And_Descriptor(void)
{
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    TY_TENSOR_CANONICAL_DESCRIPTOR canonical_descriptor;
    TY_IDX tensor_ty;
    TY_IDX extension_ty;
    TY_IDX common_service_ty;
    TY_IDX builder_service_ty;
    TENSOR_DESCRIPTOR_RECORD record;
    int failed = 0;

    memset(&type_core, 0, sizeof(type_core));
    memset(&descriptor, 0, sizeof(descriptor));
    memset(&canonical_descriptor, 0, sizeof(canonical_descriptor));

    type_core.kind = "tensor";
    type_core.dtype = "int32";
    type_core.rank = 2;
    type_core.logical_shape = "[2,2]";

    tensor_ty = DSL_Builder_Create_Tensor_Type_Core("builder_tensor_type",
                                                    MTYPE_To_TY(MTYPE_I4),
                                                    &type_core);
    extension_ty = TY_Create_Tensor_Extension_Type
                       ("builder_tensor_extension",
                        MTYPE_To_TY(MTYPE_F8), 2);

    if (TY_kind(tensor_ty) != KIND_TENSOR ||
        !TY_is_tensor_extension(tensor_ty) ||
        TY_tensor_element_ty(tensor_ty) != MTYPE_To_TY(MTYPE_I4) ||
        TY_tensor_rank(tensor_ty) != 2 ||
        TY_align(tensor_ty) != TY_align(MTYPE_To_TY(MTYPE_I4))) {
        fprintf(stderr, "builder did not create a native tensor type core\n");
        failed = 1;
    }
    if (TY_kind(extension_ty) != KIND_STRUCT ||
        !TY_is_tensor_extension(extension_ty) ||
        TY_tensor_element_ty(extension_ty) != MTYPE_To_TY(MTYPE_F8) ||
        TY_tensor_rank(extension_ty) != 2 ||
        TY_align(extension_ty) != TY_align(MTYPE_To_TY(MTYPE_F8))) {
        fprintf(stderr, "tensor extension did not inherit element alignment\n");
        failed = 1;
    }

    descriptor.type_core = type_core;
    descriptor.traits.traits = "dense";
    descriptor.representation.layout = "row_major";
    descriptor.representation.sharding = "replicated";
    descriptor.representation.placement = "host";
    descriptor.representation.memory = "contiguous";
    descriptor.representation.quantization = "none";
    descriptor.representation.runtime_state = "static";
    descriptor.lineage.lineage = "builder_contract_test";

    if (!DSL_Builder_Attach_Tensor_Descriptor(tensor_ty, &descriptor)) {
        fprintf(stderr, "builder failed to attach tensor descriptor\n");
        failed = 1;
    }

    if (!TY_tensor_attribute_is_bound(tensor_ty, TY_TENSOR_SCHEMA_DTYPE) ||
        strcmp(TY_tensor_attribute(tensor_ty, TY_TENSOR_SCHEMA_DTYPE),
               "int32") != 0 ||
        !TY_tensor_attribute_is_bound(tensor_ty, TY_TENSOR_SCHEMA_LAYOUT) ||
        strcmp(TY_tensor_attribute(tensor_ty, TY_TENSOR_SCHEMA_LAYOUT),
               "row_major") != 0 ||
        !TY_tensor_attribute_is_bound(tensor_ty, TY_TENSOR_SCHEMA_LINEAGE) ||
        strcmp(TY_tensor_attribute(tensor_ty, TY_TENSOR_SCHEMA_LINEAGE),
               "builder_contract_test") != 0) {
        fprintf(stderr, "builder tensor descriptor attributes changed\n");
        failed = 1;
    }

    TENSOR_DESCRIPTOR_RECORD_Init(&record);
    if (!TY_get_tensor_descriptor_record(tensor_ty, &record) ||
        record.rank != 2 ||
        record.attribute_count != TY_tensor_attribute_count(tensor_ty)) {
        fprintf(stderr, "builder tensor descriptor record is inconsistent\n");
        failed = 1;
    }

    canonical_descriptor.kind = descriptor.type_core.kind;
    canonical_descriptor.dtype = descriptor.type_core.dtype;
    canonical_descriptor.rank = descriptor.type_core.rank;
    canonical_descriptor.logical_shape = descriptor.type_core.logical_shape;
    canonical_descriptor.traits = descriptor.traits.traits;
    canonical_descriptor.layout = descriptor.representation.layout;
    canonical_descriptor.sharding = descriptor.representation.sharding;
    canonical_descriptor.placement = descriptor.representation.placement;
    canonical_descriptor.memory = descriptor.representation.memory;
    canonical_descriptor.quantization =
        descriptor.representation.quantization;
    common_service_ty = TY_Intern_Tensor_Type
                            ("common_tensor_intern_contract",
                             MTYPE_To_TY(MTYPE_I4),
                             &canonical_descriptor);
    builder_service_ty = DSL_Builder_Intern_Tensor_Type
                             ("builder_tensor_intern_contract",
                              MTYPE_To_TY(MTYPE_I4), &descriptor);
    if (common_service_ty == TY_IDX_ZERO ||
        builder_service_ty != common_service_ty ||
        !TY_tensor_is_canonical(common_service_ty)) {
        fprintf(stderr, "common and builder tensor interning diverged\n");
        failed = 1;
    }

    if (DSL_Builder_Attach_Tensor_Descriptor(TY_IDX_ZERO, &descriptor)) {
        fprintf(stderr, "builder accepted descriptor for non-tensor type\n");
        failed = 1;
    }

    return failed;
}

static int
Check_DSL_Simplifier_Bridge(void)
{
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_SIMP_BINARY_CANDIDATE candidate;
    DSL_SIMP_BINARY_RESULT result;
    TY_IDX tensor_ty;
    TY_IDX different_tensor_ty;
    WN stack_view;
    WN *variable;
    WN *identity;
    WN *scalar_result;

    scalar_result = WN_SimplifyExp2
                        (OPCODE_make_op(OPR_ADD, MTYPE_I4, MTYPE_V),
                         WN_Intconst(MTYPE_I4, 2),
                         WN_Intconst(MTYPE_I4, 3));
    if (scalar_result == NULL ||
        WN_operator(scalar_result) != OPR_INTCONST ||
        WN_const_val(scalar_result) != 5) {
        fprintf(stderr, "traditional scalar constant folding changed\n");
        return 1;
    }

    variable = WN_LdidPreg(MTYPE_I4, 31);
    scalar_result = WN_SimplifyExp2
                        (OPCODE_make_op(OPR_BAND, MTYPE_I4, MTYPE_V),
                         variable, WN_Intconst(MTYPE_I4, -1));
    if (scalar_result != variable) {
        fprintf(stderr, "traditional scalar bitwise identity changed\n");
        return 1;
    }

    scalar_result = WN_SimplifyExp3
                        (OPCODE_make_op(OPR_SELECT, MTYPE_I4, MTYPE_V),
                         WN_Intconst(MTYPE_I4, 1),
                         WN_Intconst(MTYPE_I4, 7),
                         WN_Intconst(MTYPE_I4, 9));
    if (scalar_result == NULL ||
        WN_operator(scalar_result) != OPR_INTCONST ||
        WN_const_val(scalar_result) != 7) {
        fprintf(stderr, "traditional scalar SELECT folding changed\n");
        return 1;
    }

    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "int32";
    descriptor.type_core.rank = 2;
    descriptor.type_core.logical_shape = "[2,2]";
    descriptor.traits.traits = "dense";
    descriptor.representation.layout = "row_major";
    descriptor.representation.sharding = "replicated";
    descriptor.representation.placement = "host";
    descriptor.representation.memory = "contiguous";
    descriptor.representation.quantization = "none";
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("dsl_simp_tensor", MTYPE_To_TY(MTYPE_I4), &descriptor);
    if (TY_IDX_index(tensor_ty) == 0) {
        fprintf(stderr, "DSL simplifier tensor descriptor setup failed\n");
        return 1;
    }

    variable = WN_LdidPreg(MTYPE_I4, 1);
    identity = WN_Intconst(MTYPE_I4, 0);
    memset(&candidate, 0, sizeof(candidate));
    candidate.dsl_operator = OPR_DSLADD;
    candidate.version = 1;
    candidate.result_ty = tensor_ty;
    candidate.operand_ty[0] = tensor_ty;
    candidate.operand_ty[1] = tensor_ty;
    candidate.projection_kind = DSL_SIMP_PROJECTION_TEST_SCALAR;
    candidate.projected_kid[0] = variable;
    candidate.projected_kid[1] = identity;

    if (DSL_Simp_Binary(&candidate, &result) !=
            DSL_SIMP_ENGINE_REWRITE ||
        result.replacement != DSL_SIMP_REPLACEMENT_KID0 ||
        result.engine_result != variable) {
        DSL_Simp_Trace_Binary(stderr, &result);
        fprintf(stderr, "traditional wn_simp add-zero bridge failed\n");
        return 1;
    }
    DSL_Simp_Trace_Binary(stdout, &result);

    variable = WN_LdidPreg(MTYPE_I4, 2);
    identity = WN_Intconst(MTYPE_I4, 1);
    candidate.dsl_operator = OPR_DSLMUL;
    candidate.projected_kid[0] = variable;
    candidate.projected_kid[1] = identity;
    if (DSL_Simp_Prepare_Binary(&candidate, &stack_view, &result) !=
            DSL_SIMP_NOT_APPLICABLE ||
        WN_operator(&stack_view) != OPR_MPY ||
        DSL_Simp_Apply_Binary(&stack_view, &result) !=
            DSL_SIMP_ENGINE_REWRITE ||
        DSL_Simp_Postprocess_Binary(&result) != DSL_SIMP_ENGINE_REWRITE ||
        result.replacement != DSL_SIMP_REPLACEMENT_KID0) {
        DSL_Simp_Trace_Binary(stderr, &result);
        fprintf(stderr, "three-stage wn_simp multiply-one bridge failed\n");
        return 1;
    }
    DSL_Simp_Trace_Binary(stdout, &result);

    Enable_WN_Simp = FALSE;
    candidate.dsl_operator = OPR_DSLADD;
    candidate.projected_kid[0] = WN_LdidPreg(MTYPE_I4, 3);
    candidate.projected_kid[1] = WN_Intconst(MTYPE_I4, 0);
    if (DSL_Simp_Binary(&candidate, &result) !=
            DSL_SIMP_REJECT_DISABLED) {
        fprintf(stderr, "DSL simplifier bypassed Enable_WN_Simp\n");
        Enable_WN_Simp = TRUE;
        return 1;
    }
    Enable_WN_Simp = TRUE;

    candidate.projection_kind = DSL_SIMP_PROJECTION_NONE;
    if (DSL_Simp_Binary(&candidate, &result) !=
            DSL_SIMP_REJECT_PROJECTION) {
        fprintf(stderr, "production tensor projection became active in M1\n");
        return 1;
    }

    descriptor.type_core.logical_shape = "[4,1]";
    different_tensor_ty = DSL_Builder_Intern_Tensor_Type
                              ("dsl_simp_different_tensor",
                               MTYPE_To_TY(MTYPE_I4), &descriptor);
    candidate.operand_ty[1] = different_tensor_ty;
    if (TY_IDX_index(different_tensor_ty) == 0 ||
        DSL_Simp_Binary(&candidate, &result) !=
            DSL_SIMP_REJECT_DESCRIPTOR) {
        fprintf(stderr, "DSL simplifier accepted mismatched descriptors\n");
        return 1;
    }

    DSL_Simp_Trace_Binary(stdout, &result);
    return 0;
}

static int
Bind_Legacy_Canonical_Tensor
        (TY_IDX ty,
         const TY_TENSOR_CANONICAL_DESCRIPTOR *descriptor,
         const char *extra_key,
         const char *extra_value)
{
    char rank_buf[32];

    if (ty == TY_IDX_ZERO || descriptor == NULL)
        return 0;
    snprintf(rank_buf, sizeof(rank_buf), "%d", descriptor->rank);
    TY_tensor_bind_attribute(ty, TY_TENSOR_SCHEMA_KIND, descriptor->kind);
    TY_tensor_bind_attribute(ty, TY_TENSOR_SCHEMA_DTYPE, descriptor->dtype);
    TY_tensor_bind_attribute(ty, TY_TENSOR_SCHEMA_RANK, rank_buf);
    TY_tensor_bind_attribute
        (ty, TY_TENSOR_SCHEMA_SHAPE, descriptor->logical_shape);
    if (descriptor->traits != NULL)
        TY_tensor_bind_attribute
            (ty, TY_TENSOR_SCHEMA_TRAITS, descriptor->traits);
    if (descriptor->layout != NULL)
        TY_tensor_bind_attribute
            (ty, TY_TENSOR_SCHEMA_LAYOUT, descriptor->layout);
    if (descriptor->sharding != NULL)
        TY_tensor_bind_attribute
            (ty, TY_TENSOR_SCHEMA_SHARDING, descriptor->sharding);
    if (descriptor->placement != NULL)
        TY_tensor_bind_attribute
            (ty, TY_TENSOR_SCHEMA_PLACEMENT, descriptor->placement);
    if (descriptor->memory != NULL)
        TY_tensor_bind_attribute
            (ty, TY_TENSOR_SCHEMA_MEMORY, descriptor->memory);
    if (descriptor->quantization != NULL)
        TY_tensor_bind_attribute
            (ty, TY_TENSOR_SCHEMA_QUANTIZATION, descriptor->quantization);
    if (extra_key != NULL && extra_value != NULL)
        TY_tensor_bind_attribute(ty, extra_key, extra_value);
    return TY_tensor_seal(ty);
}

static int
Check_Upgraded_Ingestion_APIs(void)
{
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_TENSOR_DESCRIPTOR different_descriptor;
    DSL_BUILDER_TENSOR_DESCRIPTOR observed;
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    DSL_BUILDER_COMPILER_METADATA metadata;
    DSL_BUILDER_SOURCE_POSITION source_position;
    DSL_BUILDER_VERIFY_RESULT verify_result;
    DSL_BUILDER_VALUE kids[2];
    DSL_DOMAIN_ID common_id;
    DSL_OPCODE_ID add_id;
    TY_IDX tensor_ty;
    TY_IDX duplicate_ty;
    TY_IDX contextual_duplicate_ty;
    TY_IDX different_ty;
    TY_IDX refined_ty;
    TY_IDX repeated_refined_ty;
    TY_IDX legacy_first_ty;
    TY_IDX legacy_second_ty;
    TY_IDX legacy_interned_ty;
    TY_IDX custom_base_ty;
    TY_IDX custom_refined_ty;
    UINT32 ty_count_before;
    UINT32 ty_count_after_first;
    UINT32 ty_count_after_duplicates;
    UINT32 ty_count_after_different;
    UINT32 ty_count_after_refined;
    BOOL created;
    TY_TENSOR_TYPE_CORE_REFINEMENT refinement;
    TY_TENSOR_CANONICAL_DESCRIPTOR legacy_descriptor;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_VALUE add;
    DSL_IR_VALUE_RECORD add_value;
    DSL_IR_NODE_RECORD add_node;
    DSL_SHAPE_OPERATOR_INPUT shape_input;
    TY_IDX shape_operands[2];
    UINT64 parsed_dimensions[2];
    UINT32 parsed_rank;
    char normalized_shape[32];
    ST_IDX add_st;
    UINT32 file_id;
    char diagnostic[1024];
    USRCPOS observed_position;
    int failed = 0;

    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "int32";
    descriptor.type_core.rank = 2;
    descriptor.type_core.logical_shape = "[2,2]";
    descriptor.traits.traits = "activation";
    descriptor.representation.layout = "row_major";
    descriptor.representation.sharding = "replicated";
    descriptor.representation.placement = "host";
    descriptor.representation.memory = "contiguous";
    descriptor.representation.quantization = "none";
    descriptor.representation.runtime_state = "static";
    descriptor.lineage.lineage = "canonical_contract";

    ty_count_before = Ty_tab.Size();
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("canonical_tensor_a", MTYPE_To_TY(MTYPE_I4),
                     &descriptor);
    ty_count_after_first = Ty_tab.Size();
    duplicate_ty = DSL_Builder_Intern_Tensor_Type
                       ("canonical_tensor_b", MTYPE_To_TY(MTYPE_I4),
                        &descriptor);
    different_descriptor = descriptor;
    different_descriptor.representation.runtime_state = "dynamic";
    different_descriptor.lineage.lineage = "different_value_lineage";
    contextual_duplicate_ty = DSL_Builder_Intern_Tensor_Type
                                  ("canonical_tensor_contextual",
                                   MTYPE_To_TY(MTYPE_I4),
                                   &different_descriptor);
    ty_count_after_duplicates = Ty_tab.Size();
    different_descriptor = descriptor;
    different_descriptor.type_core.logical_shape = "[4,2]";
    different_ty = DSL_Builder_Intern_Tensor_Type
                       ("canonical_tensor_c", MTYPE_To_TY(MTYPE_I4),
                        &different_descriptor);
    ty_count_after_different = Ty_tab.Size();

    refinement.rank = 2;
    refinement.logical_shape = "[8,2]";
    created = FALSE;
    refined_ty = TY_Intern_Refined_Tensor_Type
                     (tensor_ty, &refinement, &created);
    ty_count_after_refined = Ty_tab.Size();
    if (!created)
        failed = 1;
    created = TRUE;
    repeated_refined_ty = TY_Intern_Refined_Tensor_Type
                              (tensor_ty, &refinement, &created);

    TY_Reset_Tensor_Type_Interner();
    TY_Rebuild_Tensor_Type_Interner();
    duplicate_ty = DSL_Builder_Intern_Tensor_Type
                       ("canonical_tensor_after_rebuild",
                        MTYPE_To_TY(MTYPE_I4), &descriptor);

    legacy_descriptor.kind = "tensor";
    legacy_descriptor.dtype = "int32";
    legacy_descriptor.rank = 2;
    legacy_descriptor.logical_shape = "[3,3]";
    legacy_descriptor.traits = "activation";
    legacy_descriptor.layout = "row_major";
    legacy_descriptor.sharding = "replicated";
    legacy_descriptor.placement = "host";
    legacy_descriptor.memory = "contiguous";
    legacy_descriptor.quantization = "none";
    legacy_first_ty = TY_Create_Tensor_Type
                          ("legacy_tensor_first", MTYPE_To_TY(MTYPE_I4), 2);
    legacy_second_ty = TY_Create_Tensor_Type
                           ("legacy_tensor_second", MTYPE_To_TY(MTYPE_I4), 2);
    if (!Bind_Legacy_Canonical_Tensor
             (legacy_first_ty, &legacy_descriptor, NULL, NULL) ||
        !Bind_Legacy_Canonical_Tensor
             (legacy_second_ty, &legacy_descriptor, NULL, NULL))
        failed = 1;
    TY_Rebuild_Tensor_Type_Interner();
    UINT32 legacy_ty_count = Ty_tab.Size();
    legacy_interned_ty = TY_Intern_Tensor_Type
                             ("legacy_tensor_lookup", MTYPE_To_TY(MTYPE_I4),
                              &legacy_descriptor);

    if (tensor_ty == TY_IDX_ZERO || duplicate_ty != tensor_ty ||
        contextual_duplicate_ty != tensor_ty ||
        different_ty == TY_IDX_ZERO || different_ty == tensor_ty ||
        ty_count_after_first != ty_count_before + 1 ||
        ty_count_after_duplicates != ty_count_after_first ||
        ty_count_after_different != ty_count_after_first + 1 ||
        refined_ty == TY_IDX_ZERO || refined_ty == tensor_ty ||
        repeated_refined_ty != refined_ty || created ||
        ty_count_after_refined != ty_count_after_different + 1 ||
        Ty_tab.Size() != legacy_ty_count ||
        legacy_interned_ty != legacy_first_ty ||
        TY_IDX_index(legacy_first_ty) >= TY_IDX_index(legacy_second_ty) ||
        strcmp(TY_tensor_attribute(tensor_ty, TY_TENSOR_SCHEMA_SHAPE),
               "[2,2]") != 0 ||
        !DSL_Builder_Tensor_Type_Is_Canonical(tensor_ty) ||
        !TY_tensor_attributes_are_equivalent(tensor_ty, duplicate_ty) ||
        TY_tensor_attributes_are_equivalent(tensor_ty, different_ty)) {
        fprintf(stderr,
                "canonical tensor interning contract changed: "
                "ty=%u duplicate=%u contextual=%u different=%u "
                "refined=%u repeated=%u created=%d "
                "counts=%u/%u/%u/%u/%u/%u/%u legacy=%u/%u/%u "
                "canonical=%d eq_duplicate=%d eq_different=%d shape=%s\n",
                TY_IDX_index(tensor_ty), TY_IDX_index(duplicate_ty),
                TY_IDX_index(contextual_duplicate_ty),
                TY_IDX_index(different_ty), TY_IDX_index(refined_ty),
                TY_IDX_index(repeated_refined_ty), created,
                ty_count_before, ty_count_after_first,
                ty_count_after_duplicates, ty_count_after_different,
                ty_count_after_refined, legacy_ty_count, Ty_tab.Size(),
                TY_IDX_index(legacy_first_ty),
                TY_IDX_index(legacy_second_ty),
                TY_IDX_index(legacy_interned_ty),
                DSL_Builder_Tensor_Type_Is_Canonical(tensor_ty),
                TY_tensor_attributes_are_equivalent
                    (tensor_ty, duplicate_ty),
                TY_tensor_attributes_are_equivalent
                    (tensor_ty, different_ty),
                TY_tensor_attribute(tensor_ty, TY_TENSOR_SCHEMA_SHAPE));
        failed = 1;
    }

    legacy_descriptor.logical_shape = "[5,5]";
    custom_base_ty = TY_Create_Tensor_Type
                         ("custom_identity_tensor", MTYPE_To_TY(MTYPE_I4), 2);
    if (!Bind_Legacy_Canonical_Tensor
             (custom_base_ty, &legacy_descriptor, "shape_contract", "v1"))
        failed = 1;
    refinement.rank = 2;
    refinement.logical_shape = "[6,5]";
    created = FALSE;
    custom_refined_ty = TY_Intern_Refined_Tensor_Type
                            (custom_base_ty, &refinement, &created);
    if (!created || custom_refined_ty == TY_IDX_ZERO ||
        custom_refined_ty == custom_base_ty ||
        TY_tensor_attribute(custom_refined_ty, "shape_contract") == NULL ||
        strcmp(TY_tensor_attribute(custom_refined_ty, "shape_contract"),
               "v1") != 0 ||
        strcmp(TY_tensor_attribute(custom_base_ty,
                                   TY_TENSOR_SCHEMA_SHAPE),
               "[5,5]") != 0) {
        fprintf(stderr,
                "refined tensor type did not preserve canonical fields\n");
        failed = 1;
    }

    memset(&observed, 0, sizeof(observed));
    if (!DSL_Builder_Get_Tensor_Descriptor(tensor_ty, &observed) ||
        observed.type_core.rank != 2 ||
        observed.type_core.logical_shape == NULL ||
        strcmp(observed.type_core.logical_shape, "[2,2]") != 0 ||
        observed.representation.runtime_state != NULL ||
        observed.lineage.lineage != NULL ||
        DSL_Builder_Attach_Tensor_Descriptor(tensor_ty, &descriptor)) {
        fprintf(stderr, "canonical tensor descriptor query changed\n");
        failed = 1;
    }

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Common_Substrate();
    common_id = DSL_Domain_Find("common");
    add_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_ADD, 1);
    pu = DSL_Builder_Create_Minimal_PU("upgraded_ingestion_contract");
    file_id = DSL_Builder_Register_Source_File(pu, "model.py");

    kids[0] = DSL_Builder_Create_Model_Input("input0", tensor_ty, 0);
    kids[1] = DSL_Builder_Create_Model_Input("input1", tensor_ty, 1);
    attribute.name = "attr.broadcast_rule";
    attribute.value = "none";
    add = DSL_Builder_Create_Operator_With_Result
              (add_id, 1, kids, 2, &attribute, 1, "explicit_add", tensor_ty);
    add_st = DSL_Builder_Get_Value_Result_Symbol(add);

    memset(&add_value, 0, sizeof(add_value));
    memset(&add_node, 0, sizeof(add_node));
    memset(&shape_input, 0, sizeof(shape_input));
    shape_operands[0] = tensor_ty;
    shape_operands[1] = tensor_ty;
    shape_input.dsl_operator = OPR_DSLADD;
    shape_input.version = 1;
    shape_input.operand_types = shape_operands;
    shape_input.operand_count = 2;
    shape_input.result_ty = tensor_ty;
    if (add == NULL ||
        !DSL_IR_Image_Get_Value
             (DSL_Builder_Get_Value_Image_Id(add), &add_value) ||
        !DSL_IR_Image_Get_Node(add_value.producer_node_id, &add_node)) {
        fprintf(stderr, "shape service fixture creation failed\n");
        failed = 1;
    }
    shape_input.node = &add_node;
    UINT32 ty_count_before_shape_check = TY_Table_Size();
    if (!DSL_Shape_Parse_Static_Dimensions
             ("[2, 2]", parsed_dimensions, 2, &parsed_rank) ||
        parsed_rank != 2 || parsed_dimensions[0] != 2 ||
        parsed_dimensions[1] != 2 ||
        !DSL_Shape_Format_Static_Dimensions
             (parsed_dimensions, parsed_rank, normalized_shape,
              sizeof(normalized_shape)) ||
        strcmp(normalized_shape, "[2,2]") != 0 ||
        DSL_Shape_Parse_Static_Dimensions
             ("[2,<pending>]", parsed_dimensions, 2, &parsed_rank) ||
        DSL_Shape_Parse_Static_Dimensions
             ("[0,2]", parsed_dimensions, 2, &parsed_rank) ||
        DSL_Shape_Parse_Static_Dimensions
             ("[18446744073709551616]", parsed_dimensions, 2,
              &parsed_rank)) {
        fprintf(stderr, "static shape parsing or normalization changed\n");
        failed = 1;
    }
    static const struct {
        DSL_OPERATOR dsl_operator;
        UINT16 version;
    } required_shape_rules[] = {
        { OPR_DSLADD, 1 },
        { OPR_DSLMATMUL, 1 },
        { OPR_DSLMATMUL, 2 },
        { OPR_DSLRELU, 2 },
        { OPR_DSLFLATTEN, 2 },
        { OPR_DSLRESIDUALADD, 2 },
        { OPR_DSLLINEAR, 2 },
        { OPR_DSLLINEAR, 3 },
        { OPR_DSLOUTPUTLOGITS, 2 },
        { OPR_DSLOUTPUTLOGITS, 3 },
        { OPR_DSLCONV2D, 2 },
        { OPR_DSLBATCHNORMINFER, 2 },
        { OPR_DSLMAXPOOL2D, 2 },
        { OPR_DSLGLOBALAVGPOOL2D, 2 },
        { OPR_DSLRESHAPE, 1 },
        { OPR_DSLTRANSPOSE, 1 },
        { OPR_DSLTOKENEMBEDDING, 1 },
        { OPR_DSLRMSNORM, 1 },
        { OPR_DSLROTARYEMBEDDING, 1 },
        { OPR_DSLROTARYEMBEDDING, 2 },
        { OPR_DSLATTENTION, 1 },
        { OPR_DSLATTENTION, 2 },
        { OPR_DSLSWIGLU, 1 },
        { OPR_DSLSCATTER, 1 },
        { OPR_DSLMUL, 1 },
        { OPR_DSLDIV, 1 },
        { OPR_DSLREM, 1 }
    };
    for (UINT32 i = 0;
         i < sizeof(required_shape_rules) / sizeof(required_shape_rules[0]);
         ++i) {
        if (!DSL_Shape_Has_Operator_Rule
                 (required_shape_rules[i].dsl_operator,
                  required_shape_rules[i].version)) {
            fprintf(stderr, "required versioned shape rule is absent\n");
            failed = 1;
        }
    }
    if (!DSL_Shape_Has_Operator_Rule(OPR_DSLADD, 1) ||
        !DSL_Shape_Has_Operator_Rule(OPR_DSLADD, 2) ||
        DSL_Shape_Check_Operator(&shape_input) != DSL_SHAPE_CHECK_VALID) {
        fprintf(stderr, "registered common.add.v1 shape rule changed\n");
        failed = 1;
    }
    shape_input.result_ty = different_ty;
    if (DSL_Shape_Check_Operator(&shape_input) != DSL_SHAPE_CHECK_INVALID ||
        TY_Table_Size() != ty_count_before_shape_check) {
        fprintf(stderr, "shape check accepted a mismatch or mutated TY\n");
        failed = 1;
    }
    shape_input.result_ty = tensor_ty;
    shape_input.version = 65535;
    if (DSL_Shape_Check_Operator(&shape_input) !=
            DSL_SHAPE_CHECK_UNREGISTERED) {
        fprintf(stderr, "shape service borrowed a rule from another version\n");
        failed = 1;
    }
    shape_input.dsl_operator = OPR_DSLTENSORCONST;
    shape_input.version = 1;
    if (DSL_Shape_Check_Operator(&shape_input) !=
            DSL_SHAPE_CHECK_UNREGISTERED ||
        TY_Table_Size() != ty_count_before_shape_check) {
        fprintf(stderr, "unregistered shape rule contract changed\n");
        failed = 1;
    }

    metadata.name = "source_layer_name";
    metadata.value = "residual_add";
    memset(&source_position, 0, sizeof(source_position));
    source_position.file_id = file_id;
    source_position.line = 27;
    source_position.column = 9;
    source_position.statement_begin = 1;

    if (pu == NULL || file_id == 0 || kids[0] == NULL || kids[1] == NULL ||
        add == NULL || DSL_Builder_Get_Value_Type(add) != tensor_ty ||
        ST_IDX_index(add_st) == 0 ||
        !DSL_Builder_Attach_Value_Metadata(add, &metadata, 1) ||
        !DSL_Builder_Attach_Value_Lineage(add, "residual_path") ||
        !DSL_Builder_Set_Value_Source_Position(add, &source_position)) {
        fprintf(stderr, "upgraded value-oriented builder API failed\n");
        failed = 1;
    }

    observed_position.srcpos = WN_Get_Linenum(add);
    USRCPOS observed_symbol_position;
    observed_symbol_position.srcpos = ST_Srcpos(add_st);
    if (USRCPOS_filenum(observed_position) != file_id ||
        USRCPOS_linenum(observed_position) != 27 ||
        USRCPOS_column(observed_position) != 9 ||
        !USRCPOS_stmt_begin(observed_position) ||
        USRCPOS_filenum(observed_symbol_position) != file_id ||
        USRCPOS_linenum(observed_symbol_position) != 27 ||
        USRCPOS_column(observed_symbol_position) != 9 ||
        !USRCPOS_stmt_begin(observed_symbol_position) ||
        !ST_tensor_metadata_is_bound(add_st, "source_layer_name") ||
        strcmp(ST_tensor_metadata(add_st, "source_layer_name"),
               "residual_add") != 0 ||
        !ST_tensor_attribute_is_bound
             (add_st,
              TY_tensor_schema_key_name(TY_TENSOR_SCHEMA_LINEAGE)) ||
        strcmp(ST_tensor_attribute
                   (add_st,
                    TY_tensor_schema_key_name(TY_TENSOR_SCHEMA_LINEAGE)),
               "residual_path") != 0) {
        fprintf(stderr, "value source position or metadata changed\n");
        failed = 1;
    }

    if (!DSL_Builder_Append_PU_Value(pu, kids[0]) ||
        !DSL_Builder_Append_PU_Value(pu, kids[1]) ||
        !DSL_Builder_Append_PU_Value(pu, add)) {
        fprintf(stderr, "upgraded program construction failed\n");
        failed = 1;
    }

    memset(&verify_result, 0, sizeof(verify_result));
    verify_result.diagnostic = diagnostic;
    verify_result.diagnostic_capacity = sizeof(diagnostic);
    if (!DSL_Builder_Verify_Program(&verify_result) ||
        verify_result.native_node_count != 3 ||
        verify_result.result_symbol_count != 3 ||
        verify_result.error_count != 0 || diagnostic[0] != '\0') {
        fprintf(stderr, "structured builder verification failed: %s\n",
                diagnostic);
        failed = 1;
    }

    DSL_Builder_Abort_Program();
    memset(&verify_result, 0, sizeof(verify_result));
    verify_result.diagnostic = diagnostic;
    verify_result.diagnostic_capacity = sizeof(diagnostic);
    if (DSL_Builder_Get_Value_Type(add) != TY_IDX_ZERO ||
        DSL_Builder_Verify_Program(&verify_result) ||
        verify_result.error_count != 1 ||
        strstr(diagnostic, "no program unit") == NULL) {
        fprintf(stderr, "builder abort did not isolate program state\n");
        failed = 1;
    }

    DSL_Builder_Begin_Program();
    pu = DSL_Builder_Create_Minimal_PU("second_ingestion_contract");
    kids[0] = DSL_Builder_Create_Model_Input("second_input", tensor_ty, 0);
    memset(&verify_result, 0, sizeof(verify_result));
    verify_result.diagnostic = diagnostic;
    verify_result.diagnostic_capacity = sizeof(diagnostic);
    if (pu == NULL || kids[0] == NULL ||
        !DSL_Builder_Append_PU_Value(pu, kids[0]) ||
        !DSL_Builder_Verify_Program(&verify_result) ||
        verify_result.native_node_count != 1 ||
        verify_result.result_symbol_count != 1 ||
        verify_result.error_count != 0) {
        fprintf(stderr, "second builder program inherited stale state\n");
        failed = 1;
    }
    DSL_Builder_Abort_Program();

    return failed;
}

static int
Check_Symbol_Metadata(void)
{
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;
    DSL_BUILDER_COMPILER_METADATA metadata[2];
    TY_IDX tensor_ty;
    ST_IDX st;
    int failed = 0;

    memset(&type_core, 0, sizeof(type_core));
    type_core.kind = "tensor";
    type_core.dtype = "int32";
    type_core.rank = 2;
    type_core.logical_shape = "[2,2]";

    tensor_ty = DSL_Builder_Create_Tensor_Type_Core("builder_symbol_type",
                                                    MTYPE_To_TY(MTYPE_I4),
                                                    &type_core);
    st = DSL_Builder_Create_Symbol("builder_tensor", tensor_ty, CLASS_VAR,
                                   SCLASS_UGLOBAL, EXPORT_LOCAL);

    metadata[0].name = TY_tensor_schema_key_name
                           (TY_TENSOR_SCHEMA_SOURCE_LAYER_NAME);
    metadata[0].value = "builder_contract_test";
    metadata[1].name = TY_tensor_schema_key_name
                           (TY_TENSOR_SCHEMA_LOWERING_HINT);
    metadata[1].value = "native_builder";

    if (!DSL_Builder_Attach_Metadata(st, metadata, 2)) {
        fprintf(stderr, "builder failed to attach compiler metadata\n");
        failed = 1;
    }

    if (!ST_tensor_metadata_is_bound(st, TY_TENSOR_SCHEMA_SOURCE_LAYER_NAME) ||
        strcmp(ST_tensor_metadata(st, TY_TENSOR_SCHEMA_SOURCE_LAYER_NAME),
               "builder_contract_test") != 0 ||
        !ST_tensor_metadata_is_bound(st, TY_TENSOR_SCHEMA_LOWERING_HINT) ||
        strcmp(ST_tensor_metadata(st, TY_TENSOR_SCHEMA_LOWERING_HINT),
               "native_builder") != 0) {
        fprintf(stderr, "builder compiler metadata changed\n");
        failed = 1;
    }

    if (DSL_Builder_Attach_Metadata(ST_IDX_ZERO, metadata, 2) ||
        DSL_Builder_Attach_Metadata(st, NULL, 1)) {
        fprintf(stderr, "builder accepted invalid metadata request\n");
        failed = 1;
    }

    return failed;
}

static int
Check_Device_Symbol_Attribute(void)
{
    DSL_BUILDER_PROGRAM_UNIT host_pu;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    const char *artifact = getenv("OPEN64_DEVICE_SYMBOL_ARTIFACT");
    ST *kernel;
    ST *global;
    ST *shared;
    ST_ATTR_IDX attr_idx;

    DSL_Builder_Begin_Program();
    host_pu = DSL_Builder_Create_Minimal_PU("host_symbol_contract");
    if (host_pu == NULL ||
        ST_device_symbol_kind(St_Table[PU_Info_proc_sym(host_pu)]) !=
            DEVICE_SYMBOL_NONE)
        return 1;
    if (getenv("OPEN64_DEVICE_HOST_ONLY") != NULL) {
        if (artifact == NULL || artifact[0] == '\0')
            return 1;
        request.path = artifact;
        request.flags = 0;
        if (!DSL_Builder_Finalize_Mapped_Image(&request))
            return 1;
        DSL_Builder_Abort_Program();
        printf("host-only symbol attribute contract passed\n");
        return 0;
    }
    pu = DSL_Builder_Create_Minimal_PU("device_symbol_contract");
    if (pu == NULL)
        return 1;
    kernel = &St_Table[PU_Info_proc_sym(pu)];
    global = New_ST(GLOBAL_SYMTAB);
    ST_Init(global, Save_Str("device_global_contract"), CLASS_VAR,
            SCLASS_UGLOBAL, EXPORT_LOCAL, MTYPE_To_TY(MTYPE_I4));
    shared = New_ST(CURRENT_SYMTAB);
    ST_Init(shared, Save_Str("device_shared_contract"), CLASS_VAR,
            SCLASS_AUTO, EXPORT_LOCAL, MTYPE_To_TY(MTYPE_I4));

    if (ST_device_symbol_kind(*kernel) != DEVICE_SYMBOL_NONE ||
        ST_device_symbol_kind(*global) != DEVICE_SYMBOL_NONE ||
        ST_device_symbol_kind(*shared) != DEVICE_SYMBOL_NONE)
        return 1;
    Set_ST_device_symbol_kind(*kernel, DEVICE_SYMBOL_KERNEL);
    Set_ST_device_symbol_kind(*global, DEVICE_SYMBOL_GLOBAL);
    Set_ST_device_symbol_kind(*shared, DEVICE_SYMBOL_SHARED);
    PREG_NUM base = Create_Preg(MTYPE_I4, "device_tile_base");
    WN *index = WN_CreateIdname(base, MTYPE_To_PREG(MTYPE_I4));
    WN *start = WN_StidPreg(MTYPE_I4, base, WN_Intconst(MTYPE_I4, 0));
    WN *end = WN_LT(MTYPE_I4, WN_LdidPreg(MTYPE_I4, base),
                    WN_Intconst(MTYPE_I4, 16));
    WN *step = WN_StidPreg
                   (MTYPE_I4, base,
                    WN_Add(MTYPE_I4, WN_LdidPreg(MTYPE_I4, base),
                           WN_Intconst(MTYPE_I4, 4)));
    WN *loop_body = WN_CreateBlock();
    WN_INSERT_BlockLast(loop_body,
        WN_Stid(MTYPE_I4, 0, shared, ST_type(shared),
                WN_LdidPreg(MTYPE_I4, base)));
    WN_INSERT_BlockLast(WN_func_body(PU_Info_tree_ptr(pu)),
                        WN_CreateDO(index, start, end, step, loop_body, NULL));
    if (ST_device_symbol_kind(*kernel) != DEVICE_SYMBOL_KERNEL ||
        ST_device_symbol_kind(*global) != DEVICE_SYMBOL_GLOBAL ||
        ST_device_symbol_kind(*shared) != DEVICE_SYMBOL_SHARED)
        return 1;
    for (attr_idx = 1; attr_idx < ST_ATTR_Table_Size(CURRENT_SYMTAB);
         ++attr_idx)
        St_Attr_Table(CURRENT_SYMTAB, attr_idx).Verify(CURRENT_SYMTAB);
    for (attr_idx = 1; attr_idx < ST_ATTR_Table_Size(GLOBAL_SYMTAB);
         ++attr_idx)
        St_Attr_Table(GLOBAL_SYMTAB, attr_idx).Verify(GLOBAL_SYMTAB);
    if (artifact != NULL && artifact[0] != '\0') {
        request.path = artifact;
        request.flags = 0;
        if (!DSL_Builder_Finalize_Mapped_Image(&request))
            return 1;
    }
    DSL_Builder_Abort_Program();
    printf("device symbol attribute contract passed\n");
    return 0;
}

static int
Check_Operator_Creation(void)
{
    DSL_DOMAIN_ID common_id;
    DSL_OPCODE_ID add_id;
    DSL_OPCODE_ID matmul_id;
    DSL_BUILDER_VALUE kids[2];
    DSL_BUILDER_OPERATOR_ATTRIBUTE attrs[1];
    DSL_BUILDER_OPERATOR op;
    DSL_BUILDER_OPERATOR matmul;
    DSL_BUILDER_OPERATOR legacy_eval;
    DSL_OPCODE_ANNOTATION annotation;
    DSL_WHIRL_NODE_RECORD op_record;
    DSL_WHIRL_NODE_RECORD marker_record;
    DSL_WHIRL_NODE_RECORD recreated_record;
    DSL_WHIRL_NODE_RECORD projected_record;
    DSL_WHIRL_NODE_RECORD xpragma_record;
    DSL_WHIRL_OPERAND_RECORD operand_record;
    DSL_BUILDER_VALUE_INFO operand_info;
    int failed = 0;

    DSL_Opcode_Register_Common_Substrate();
    common_id = DSL_Domain_Find("common");
    add_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_ADD, 1);
    matmul_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_MATMUL, 1);

    kids[0] = DSL_WN_Create_Tensor_Const("kid_lhs", "int32", 2, "[2,2]",
                                         "splat", "0");
    kids[1] = DSL_WN_Create_Tensor_Const("kid_rhs", "int32", 2, "[2,2]",
                                         "splat", "1");
    attrs[0].name = "attr.broadcast_rule";
    attrs[0].value = "none";

    op = DSL_Builder_Create_Operator(add_id, 1, kids, 2, attrs, 1);

    if (op == NULL || !DSL_WN_Get_Opcode_Annotation(op, &annotation)) {
        fprintf(stderr, "builder failed to create annotated DSL value\n");
        return 1;
    }

    if (WN_operator(op) == OPR_COMMENT ||
        !DSL_WN_Is_Opcode_Node(op) ||
        DSL_WN_Is_Opcode_Marker(op) ||
        DSL_WN_Opcode_Carrier_Kind(op) != DSL_OPCODE_CARRIER_XPRAGMA ||
        strcmp(DSL_WN_Opcode_Carrier_Name
                   (DSL_WN_Opcode_Carrier_Kind(op)),
               "xpragma_lda_string") != 0) {
        fprintf(stderr, "builder did not create a non-eval DSL node\n");
        failed = 1;
    }

    if (WN_operator(op) != OPR_XPRAGMA ||
        WN_kid_count(op) != 1 ||
        WN_kid0(op) == NULL ||
        WN_operator(WN_kid0(op)) != OPR_COMMA ||
        DSL_WN_Opcode_Operand_Count(op) != 2) {
        fprintf(stderr, "builder DSL node carrier shape changed\n");
        failed = 1;
    }

    WN *xpragma_operand_block =
        WN_kid0(op) != NULL && WN_operator(WN_kid0(op)) == OPR_COMMA ?
        WN_kid0(WN_kid0(op)) : NULL;
    if (xpragma_operand_block == NULL ||
        WN_operator(xpragma_operand_block) != OPR_BLOCK ||
        WN_first(xpragma_operand_block) == NULL ||
        WN_operator(WN_first(xpragma_operand_block)) != OPR_XPRAGMA ||
        WN_next(WN_first(xpragma_operand_block)) == NULL ||
        WN_operator(WN_next(WN_first(xpragma_operand_block))) != OPR_XPRAGMA) {
        fprintf(stderr, "migrated operand evidence still uses EVAL\n");
        failed = 1;
    }

    if (WN_operator(kids[0]) != OPR_XPRAGMA ||
        WN_operator(kids[1]) != OPR_XPRAGMA ||
        !DSL_WN_Is_Opcode_Node(kids[0]) ||
        !DSL_WN_Is_Opcode_Node(kids[1]) ||
        DSL_WN_Opcode_Carrier_Kind(kids[0]) !=
            DSL_OPCODE_CARRIER_XPRAGMA ||
        DSL_WN_Opcode_Carrier_Kind(kids[1]) !=
            DSL_OPCODE_CARRIER_XPRAGMA ||
        DSL_WN_Opcode_Operand_Count(kids[0]) != 0 ||
        DSL_WN_Opcode_Operand_Count(kids[1]) != 0) {
        fprintf(stderr, "builder tensor value carrier is not non-eval\n");
        failed = 1;
    }

    matmul = DSL_Builder_Create_Operator(matmul_id, 1, kids, 2, NULL, 0);
    if (matmul == NULL || WN_operator(matmul) != OPR_XPRAGMA ||
        DSL_WN_Opcode_Carrier_Kind(matmul) !=
            DSL_OPCODE_CARRIER_XPRAGMA ||
        !DSL_WN_Verify_Opcode_Carrier(matmul, NULL)) {
        fprintf(stderr, "builder matmul carrier is not non-eval\n");
        failed = 1;
    }

    WN *matmul_operand_block =
        matmul != NULL && WN_kid0(matmul) != NULL &&
        WN_operator(WN_kid0(matmul)) == OPR_COMMA ?
        WN_kid0(WN_kid0(matmul)) : NULL;
    if (matmul_operand_block == NULL ||
        WN_operator(matmul_operand_block) != OPR_BLOCK ||
        WN_first(matmul_operand_block) == NULL ||
        WN_operator(WN_first(matmul_operand_block)) != OPR_XPRAGMA) {
        fprintf(stderr, "builder matmul operand evidence still uses EVAL\n");
        failed = 1;
    }

    legacy_eval = DSL_WN_Create_Opcode_With_Operands
                      (DSL_OPCODE_COMMON_MATMUL, 1,
                       "kid0=kid_lhs;kid1=kid_rhs", kids, 2);
    WN *eval_operand_block =
        legacy_eval != NULL && WN_kid0(legacy_eval) != NULL &&
        WN_operator(WN_kid0(legacy_eval)) == OPR_COMMA ?
        WN_kid0(WN_kid0(legacy_eval)) : NULL;
    if (legacy_eval == NULL || WN_operator(legacy_eval) != OPR_EVAL ||
        DSL_WN_Opcode_Carrier_Kind(legacy_eval) != DSL_OPCODE_CARRIER_NODE ||
        eval_operand_block == NULL ||
        WN_operator(eval_operand_block) != OPR_BLOCK ||
        WN_first(eval_operand_block) == NULL ||
        WN_operator(WN_first(eval_operand_block)) != OPR_EVAL ||
        !DSL_WN_Decode_Opcode_Operand_Record
             (legacy_eval, 0, &operand_record)) {
        fprintf(stderr, "legacy EVAL operand evidence compatibility changed\n");
        failed = 1;
    }

    if (!DSL_WN_Verify_Opcode_Carrier(op, NULL) ||
        !DSL_WN_Verify_Opcode_Carrier(kids[0], NULL) ||
        !DSL_WN_Verify_Opcode_Carrier(kids[1], NULL)) {
        fprintf(stderr, "builder DSL opcode carrier verifier rejected valid node\n");
        failed = 1;
    }

    WN *bad_carrier = WN_Create(OPC_EVAL, 1);
    WN_kid0(bad_carrier) =
        WN_CreateIntconst(OPR_INTCONST, MTYPE_I4, MTYPE_V, 0);
    if (DSL_WN_Verify_Opcode_Carrier(bad_carrier, NULL)) {
        fprintf(stderr, "builder DSL opcode carrier verifier accepted malformed node\n");
        failed = 1;
    }

    if (annotation.name_len != strlen(DSL_OPCODE_COMMON_ADD) ||
        strncmp(annotation.name, DSL_OPCODE_COMMON_ADD,
                annotation.name_len) != 0 ||
        annotation.version != 1 ||
        strcmp(annotation.payload,
               "kid0=kid_lhs;kid1=kid_rhs;attr.broadcast_rule=none") != 0) {
        fprintf(stderr, "builder common.add annotation changed\n");
        failed = 1;
    }

    if (!DSL_WN_Decode_Opcode_Operand_Record(op, 0, &operand_record) ||
        operand_record.ordinal != 0 ||
        operand_record.opcode_name_len !=
            strlen(DSL_OPCODE_COMMON_TENSOR_CONST) ||
        strncmp(operand_record.opcode_name, DSL_OPCODE_COMMON_TENSOR_CONST,
                operand_record.opcode_name_len) != 0 ||
        operand_record.version != 1 ||
        strstr(operand_record.payload, "name=kid_lhs") == NULL) {
        fprintf(stderr, "builder DSL operand kid0 record changed\n");
        failed = 1;
    }

    if (!DSL_WN_Decode_Opcode_Operand_Record(op, 1, &operand_record) ||
        operand_record.ordinal != 1 ||
        operand_record.opcode_name_len !=
            strlen(DSL_OPCODE_COMMON_TENSOR_CONST) ||
        strncmp(operand_record.opcode_name, DSL_OPCODE_COMMON_TENSOR_CONST,
                operand_record.opcode_name_len) != 0 ||
        operand_record.version != 1 ||
        strstr(operand_record.payload, "name=kid_rhs") == NULL) {
        fprintf(stderr, "builder DSL operand kid1 record changed\n");
        failed = 1;
    }

    if (DSL_WN_Decode_Opcode_Operand_Record(op, 2, &operand_record)) {
        fprintf(stderr, "builder accepted invalid DSL operand record lookup\n");
        failed = 1;
    }

    if (DSL_Builder_Count_Value_Operands(op) != 2 ||
        DSL_Builder_Count_Value_Operands(kids[0]) != 0) {
        fprintf(stderr, "builder DSL operand count API changed\n");
        failed = 1;
    }

    if (!DSL_Builder_Get_Value_Operand(op, 0, &operand_info) ||
        operand_info.opcode_name_len !=
            strlen(DSL_OPCODE_COMMON_TENSOR_CONST) ||
        strncmp(operand_info.opcode_name, DSL_OPCODE_COMMON_TENSOR_CONST,
                operand_info.opcode_name_len) != 0 ||
        operand_info.version != 1 ||
        strstr(operand_info.payload, "name=kid_lhs") == NULL) {
        fprintf(stderr, "builder DSL operand info API changed\n");
        failed = 1;
    }

    if (DSL_Builder_Get_Value_Operand(op, 2, &operand_info) ||
        DSL_Builder_Get_Value_Operand(kids[0], 0, &operand_info) ||
        DSL_Builder_Get_Value_Operand(op, 0, NULL)) {
        fprintf(stderr, "builder accepted invalid DSL operand info lookup\n");
        failed = 1;
    }

    if (DSL_Builder_Create_Operator(DSL_OPCODE_INVALID_ID, 1,
                                    kids, 2, attrs, 1) != NULL) {
        fprintf(stderr, "builder accepted invalid opcode id\n");
        failed = 1;
    }

    WN *compat_marker = DSL_WN_Create_Opcode_Marker
                            (DSL_OPCODE_COMMON_ADD, 1,
                             "kid0=kid_lhs;kid1=kid_rhs;attr.broadcast_rule=none");
    if (!DSL_WN_Is_Opcode_Marker(compat_marker) ||
        WN_operator(compat_marker) != OPR_COMMENT ||
        DSL_WN_Opcode_Carrier_Kind(compat_marker) !=
            DSL_OPCODE_CARRIER_MARKER ||
        !DSL_WN_Get_Opcode_Annotation(compat_marker, &annotation) ||
        annotation.name_len != strlen(DSL_OPCODE_COMMON_ADD)) {
        fprintf(stderr, "compatibility DSL marker no longer decodes\n");
        failed = 1;
    }

    if (!DSL_WN_Verify_Opcode_Carrier(compat_marker, NULL)) {
        fprintf(stderr, "compatibility DSL marker verifier rejected valid marker\n");
        failed = 1;
    }

    if (DSL_WN_Decode_Opcode_Operand_Record(compat_marker, 0,
                                            &operand_record)) {
        fprintf(stderr, "compatibility marker unexpectedly had operand record\n");
        failed = 1;
    }

    if (!DSL_WN_Decode_Opcode_Record(op, &op_record) ||
        !DSL_WN_Decode_Opcode_Record(compat_marker, &marker_record) ||
        !DSL_WN_Opcode_Records_Equivalent(&op_record, &marker_record)) {
        fprintf(stderr, "DSL node and compatibility marker records differ\n");
        failed = 1;
    }

    WN *xpragma_op = DSL_WN_Create_Opcode_Xpragma
                         (DSL_OPCODE_COMMON_ADD, 1,
                          "kid0=kid_lhs;kid1=kid_rhs;attr.broadcast_rule=none",
                          kids, 2);
    if (xpragma_op == NULL ||
        WN_operator(xpragma_op) != OPR_XPRAGMA ||
        WN_operator(xpragma_op) == OPR_EVAL ||
        !DSL_WN_Is_Opcode_Node(xpragma_op) ||
        DSL_WN_Is_Opcode_Marker(xpragma_op) ||
        DSL_WN_Opcode_Carrier_Kind(xpragma_op) !=
            DSL_OPCODE_CARRIER_XPRAGMA ||
        strcmp(DSL_WN_Opcode_Carrier_Name
                   (DSL_WN_Opcode_Carrier_Kind(xpragma_op)),
               "xpragma_lda_string") != 0 ||
        DSL_WN_Opcode_Operand_Count(xpragma_op) != 2 ||
        !DSL_WN_Verify_Opcode_Carrier(xpragma_op, NULL) ||
        !DSL_WN_Decode_Opcode_Record(xpragma_op, &xpragma_record) ||
        !DSL_WN_Opcode_Records_Equivalent(&op_record, &xpragma_record)) {
        fprintf(stderr, "non-eval DSL node carrier changed semantics\n");
        failed = 1;
    }

    if (!DSL_WN_Decode_Opcode_Operand_Record
            (xpragma_op, 1, &operand_record) ||
        operand_record.opcode_name_len !=
            strlen(DSL_OPCODE_COMMON_TENSOR_CONST) ||
        strncmp(operand_record.opcode_name, DSL_OPCODE_COMMON_TENSOR_CONST,
                operand_record.opcode_name_len) != 0 ||
        strstr(operand_record.payload, "name=kid_rhs") == NULL) {
        fprintf(stderr, "non-eval DSL node operand record changed\n");
        failed = 1;
    }

    FILE *xpragma_dump = tmpfile();
    if (xpragma_dump == NULL) {
        fprintf(stderr, "failed to create temporary xpragma dump file\n");
        failed = 1;
    } else {
        char text[4096];
        size_t count;

        fdump_tree(xpragma_dump, xpragma_op);
        rewind(xpragma_dump);
        count = fread(text, 1, sizeof(text) - 1, xpragma_dump);
        text[count] = '\0';
        fclose(xpragma_dump);

        if (strstr(text, "XPRAGMA") == NULL ||
            strstr(text, "EVAL") != NULL ||
            strstr(text, "dsl_node=common.add.v1") == NULL ||
            strstr(text, "dsl_carrier=xpragma_lda_string") == NULL ||
            strstr(text, "dsl_operand_count=2") == NULL ||
            strstr(text, "dsl_comment_projection=OPR_COMMENT") == NULL) {
            fprintf(stderr, "fdump_tree missing non-eval DSL node evidence\n");
            failed = 1;
        }
    }

    WN *recreated = DSL_WN_Create_Opcode_From_Record(&op_record);
    if (recreated == NULL ||
        !DSL_WN_Is_Opcode_Node(recreated) ||
        !DSL_WN_Decode_Opcode_Record(recreated, &recreated_record) ||
        !DSL_WN_Opcode_Records_Equivalent(&op_record, &recreated_record)) {
        fprintf(stderr, "DSL record recreate path changed semantics\n");
        failed = 1;
    }

    WN *projection = DSL_WN_Create_Opcode_Comment_Projection(op);
    if (projection == NULL ||
        WN_operator(projection) != OPR_COMMENT ||
        !DSL_WN_Is_Opcode_Marker(projection) ||
        DSL_WN_Opcode_Carrier_Kind(projection) !=
            DSL_OPCODE_CARRIER_MARKER ||
        !DSL_WN_Decode_Opcode_Record(projection, &projected_record) ||
        !DSL_WN_Opcode_Records_Equivalent(&op_record, &projected_record)) {
        fprintf(stderr, "DSL comment projection changed logical record\n");
        failed = 1;
    }

    DSL_LOGICAL_OPCODE logical_opcode;
    if (!DSL_WN_Get_Logical_Opcode(op, &logical_opcode, NULL) ||
        logical_opcode.dsl_operator != OPR_DSLADD ||
        logical_opcode.source_version != 1 ||
        logical_opcode.effective_version != 1 ||
        logical_opcode.version_disposition != DSL_OPCODE_VERSION_EXACT ||
        logical_opcode.carrier != DSL_OPCODE_CARRIER_XPRAGMA ||
        DSL_Operator_Find_Current(DSL_OPCODE_COMMON_ADD,
                                  strlen(DSL_OPCODE_COMMON_ADD)) !=
            OPR_DSLADD) {
        fprintf(stderr, "logical opcode accessor rejected exact XPRAGMA input\n");
        failed = 1;
    }

    if (!DSL_WN_Get_Logical_Opcode(legacy_eval, &logical_opcode, NULL) ||
        logical_opcode.dsl_operator != OPR_DSLMATMUL ||
        logical_opcode.carrier != DSL_OPCODE_CARRIER_NODE ||
        !DSL_WN_Get_Logical_Opcode(compat_marker, &logical_opcode, NULL) ||
        logical_opcode.dsl_operator != OPR_DSLADD ||
        logical_opcode.carrier != DSL_OPCODE_CARRIER_MARKER) {
        fprintf(stderr, "legacy carriers do not share logical opcode access\n");
        failed = 1;
    }

    WN *older = DSL_WN_Create_Opcode_Marker
                    (DSL_OPCODE_COMMON_ADD, 0, "attr.broadcast_rule=none");
    if (DSL_WN_Get_Logical_Opcode(older, &logical_opcode, NULL) ||
        logical_opcode.dsl_operator != OPR_DSLADD ||
        logical_opcode.source_version != 0 ||
        logical_opcode.effective_version != 2 ||
        logical_opcode.version_disposition !=
            DSL_OPCODE_VERSION_REJECTED_OLDER) {
        fprintf(stderr, "older DSL opcode version was not deterministically rejected\n");
        failed = 1;
    }

    WN *newer = DSL_WN_Create_Opcode
                    (DSL_OPCODE_COMMON_ADD, 65535, "attr.broadcast_rule=none");
    if (DSL_WN_Get_Logical_Opcode(newer, &logical_opcode, NULL) ||
        logical_opcode.dsl_operator != OPR_DSLADD ||
        logical_opcode.source_version != 65535 ||
        logical_opcode.effective_version != 2 ||
        logical_opcode.version_disposition !=
            DSL_OPCODE_VERSION_REJECTED_NEWER) {
        fprintf(stderr, "newer DSL opcode version was not deterministically rejected\n");
        failed = 1;
    }

    WN *unknown = DSL_WN_Create_Opcode_Marker
                      ("example.unknown", 1, "");
    if (DSL_WN_Get_Logical_Opcode(unknown, &logical_opcode, NULL) ||
        logical_opcode.dsl_operator != OPR_DSLUNKNOWN ||
        logical_opcode.version_disposition !=
            DSL_OPCODE_VERSION_REJECTED_UNKNOWN_OPERATOR) {
        fprintf(stderr, "unknown DSL opcode did not receive stable rejection\n");
        failed = 1;
    }

    const char *add_payload =
        "kid0=kid_lhs;kid1=kid_rhs;attr.broadcast_rule=none";
    WN *native_output = DSL_WN_Create_Logical_Opcode
                            (OPR_DSLADD, 1, add_payload, kids, 2,
                             DSL_OPCODE_OUTPUT_NATIVE);
    WN *eval_output = DSL_WN_Create_Logical_Opcode
                          (OPR_DSLADD, 1, add_payload, kids, 2,
                           DSL_OPCODE_OUTPUT_LEGACY_EVAL);
    WN *xpragma_output = DSL_WN_Create_Logical_Opcode
                             (OPR_DSLADD, 1, add_payload, kids, 2,
                              DSL_OPCODE_OUTPUT_LEGACY_XPRAGMA);
    WN *comment_output = DSL_WN_Create_Logical_Opcode
                             (OPR_DSLADD, 1, add_payload, kids, 2,
                              DSL_OPCODE_OUTPUT_COMMENT_PROJECTION);
    if (native_output == NULL || !DSL_WN_Is_Native(native_output) ||
        eval_output == NULL || WN_operator(eval_output) != OPR_EVAL ||
        DSL_WN_Opcode_Operand_Count(eval_output) != 2 ||
        xpragma_output == NULL || WN_operator(xpragma_output) != OPR_XPRAGMA ||
        DSL_WN_Opcode_Operand_Count(xpragma_output) != 2 ||
        comment_output == NULL || WN_operator(comment_output) != OPR_COMMENT ||
        !DSL_WN_Get_Logical_Opcode(native_output, &logical_opcode, NULL) ||
        logical_opcode.dsl_operator != OPR_DSLADD ||
        strcmp(DSL_Opcode_Output_Mode_Name(DSL_OPCODE_OUTPUT_LEGACY_EVAL),
               "legacy_eval") != 0 ||
        strcmp(DSL_Opcode_Version_Disposition_Name
                   (DSL_OPCODE_VERSION_REJECTED_NEWER),
               "rejected_newer") != 0) {
        fprintf(stderr, "explicit DSL compatibility output mode failed\n");
        failed = 1;
    }

    if (DSL_WN_Create_Logical_Opcode
            (OPR_DSLADD, 65535, add_payload, kids, 2,
             DSL_OPCODE_OUTPUT_LEGACY_EVAL) != NULL ||
        DSL_WN_Create_Logical_Opcode
            (OPR_DSLADD, 1, add_payload, kids, 1,
             DSL_OPCODE_OUTPUT_LEGACY_EVAL) != NULL ||
        DSL_WN_Create_Logical_Opcode
            (OPR_DSLADD, 1, add_payload, kids, 2,
             (DSL_OPCODE_OUTPUT_MODE)99) != NULL) {
        fprintf(stderr, "compatibility output accepted invalid policy request\n");
        failed = 1;
    }

    return failed;
}

static int
Check_Program_Unit_Value_Attach(void)
{
    DSL_DOMAIN_ID common_id;
    DSL_OPCODE_ID add_id;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_VALUE kids[2];
    DSL_BUILDER_OPERATOR_ATTRIBUTE attrs[1];
    DSL_BUILDER_OPERATOR op;
    DSL_BUILDER_VALUE_INFO info;
    DSL_BUILDER_VALUE_INFO operand_info;
    int failed = 0;

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Common_Substrate();
    common_id = DSL_Domain_Find("common");
    add_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_ADD, 1);

    kids[0] = DSL_WN_Create_Tensor_Const("pu_lhs", "int32", 2, "[2,2]",
                                         "splat", "0");
    kids[1] = DSL_WN_Create_Tensor_Const("pu_rhs", "int32", 2, "[2,2]",
                                         "splat", "1");
    attrs[0].name = "attr.broadcast_rule";
    attrs[0].value = "none";

    op = DSL_Builder_Create_Operator(add_id, 1, kids, 2, attrs, 1);
    pu = DSL_Builder_Create_Minimal_PU("builder_value_contract");

    if (!DSL_Builder_Append_PU_Value(pu, kids[0]) ||
        !DSL_Builder_Append_PU_Value(pu, op)) {
        fprintf(stderr, "builder failed to append DSL PU values\n");
        return 1;
    }

    if (DSL_Builder_Count_PU_Values(pu) != 2 ||
        DSL_Builder_Count_PU_Markers(pu) != 2) {
        fprintf(stderr, "builder PU value count changed\n");
        failed = 1;
    }

    if (!DSL_Builder_Get_PU_Value(pu, 1, &info) ||
        info.opcode_name_len != strlen(DSL_OPCODE_COMMON_ADD) ||
        strncmp(info.opcode_name, DSL_OPCODE_COMMON_ADD,
                info.opcode_name_len) != 0 ||
        strcmp(info.payload,
               "kid0=pu_lhs;kid1=pu_rhs;attr.broadcast_rule=none") != 0) {
        fprintf(stderr, "builder PU value inspection changed\n");
        failed = 1;
    }

    if (DSL_Builder_Count_Value_Operands(op) != 2 ||
        !DSL_Builder_Get_Value_Operand(op, 1, &operand_info) ||
        operand_info.opcode_name_len !=
            strlen(DSL_OPCODE_COMMON_TENSOR_CONST) ||
        strncmp(operand_info.opcode_name, DSL_OPCODE_COMMON_TENSOR_CONST,
                operand_info.opcode_name_len) != 0 ||
        strstr(operand_info.payload, "name=pu_rhs") == NULL) {
        fprintf(stderr, "builder PU operand inspection changed\n");
        failed = 1;
    }

    FILE *dump = tmpfile();
    if (dump == NULL) {
        fprintf(stderr, "failed to create temporary dump file\n");
        failed = 1;
    } else {
        char text[4096];
        size_t count;

        fdump_tree(dump, op);
        rewind(dump);
        count = fread(text, 1, sizeof(text) - 1, dump);
        text[count] = '\0';
        fclose(dump);

        if (strstr(text, "XPRAGMA") == NULL ||
            strstr(text, "EVAL") != NULL ||
            strstr(text, "LDA") == NULL ||
            strstr(text, "dsl_node=common.add.v1") == NULL ||
            strstr(text, "dsl_carrier=xpragma_lda_string") == NULL ||
            strstr(text, "dsl_operand_count=2") == NULL ||
            strstr(text, "__WHIRL_DSL_OPERAND__:kid0") == NULL ||
            strstr(text, "__WHIRL_DSL_OPERAND__:kid1") == NULL ||
            strstr(text, "dsl_comment_projection=OPR_COMMENT") == NULL ||
            strstr(text, "__WHIRL_DSL__:opcode:common.add:v1") == NULL) {
            fprintf(stderr, "fdump_tree missing non-comment DSL node evidence\n");
            failed = 1;
        }
    }

    return failed;
}

static int
Check_Mapped_Image_Finalizer(void)
{
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    void *input_handle;
    OFFSET_AND_SIZE revision_section(0, 0);
    int failed = 0;

    request.path = "builder_contract_test.B";
    request.flags = 0;

    (void) unlink(request.path);

    if (!DSL_Builder_Finalize_Mapped_Image(&request)) {
        fprintf(stderr, "mapped image finalizer failed valid request\n");
        failed = 1;
    }

    if (access(request.path, F_OK) != 0) {
        fprintf(stderr, "mapped image finalizer did not create output file\n");
        failed = 1;
    }

    input_handle = Open_Input_Info((char *)request.path);
    revision_section = input_handle == NULL ||
        input_handle == (void *)-1 ? OFFSET_AND_SIZE(0, 0) :
        get_section(input_handle, SHT_PROGBITS, 0);
    if (input_handle == NULL || input_handle == (void *)-1 ||
        revision_section.offset == 0 ||
        strcmp((const char *)input_handle + revision_section.offset,
               WHIRL_REVISION) != 0 ||
        get_section(input_handle, SHT_MIPS_WHIRL,
                    WT_DSL_IR_IMAGE).offset != 0 ||
        WN_get_dsl_ir_image(input_handle) != 0 ||
        DSL_IR_Image_Has_Records()) {
        fprintf(stderr, "legacy mapped image unexpectedly has DSL tables\n");
        failed = 1;
    }
    if (input_handle != NULL && input_handle != (void *)-1)
        Free_Input_Info();

    if (DSL_Builder_Finalize_Mapped_Image(NULL)) {
        fprintf(stderr, "mapped image finalizer accepted null request\n");
        failed = 1;
    }

    request.path = NULL;
    if (DSL_Builder_Finalize_Mapped_Image(&request)) {
        fprintf(stderr, "mapped image finalizer accepted null path\n");
        failed = 1;
    }

    request.path = "builder_contract_test.B";
    request.flags = 1;
    if (DSL_Builder_Finalize_Mapped_Image(&request)) {
        fprintf(stderr, "mapped image finalizer accepted unknown flags\n");
        failed = 1;
    }

    (void) unlink("builder_contract_test.B");

    return failed;
}

static int
Check_Pre_PU_Native_Value_Compatibility(void)
{
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Common_Substrate();
    memset(&type_core, 0, sizeof(type_core));
    type_core.kind = "tensor";
    type_core.dtype = "float32";
    type_core.rank = 0;
    type_core.logical_shape = "[]";
    TY_IDX tensor_ty = DSL_Builder_Create_Tensor_Type_Core
                           ("pre_pu_probe_type", MTYPE_To_TY(MTYPE_F4),
                            &type_core);
    DSL_BUILDER_VALUE value = DSL_Builder_Create_Tensor_Constant
                                  ("pre_pu_probe", tensor_ty, "float32", 0,
                                   "[]", "splat", "1.0");
    if (value == NULL ||
        !DSL_Builder_Attach_Value_Lineage(value, "pre_pu_probe")) {
        fprintf(stderr, "pre-PU native value compatibility changed\n");
        return 1;
    }
    DSL_Builder_Begin_Program();
    return 0;
}

/* Finish legacy mutable construction only for native definitions physically
 * present in this fixture tree. Negative mutation tests run before this step;
 * the existing seal service freezes types without changing WN/ST identities.
 * No other PU or unrelated global type is visited, and no image is published.
 */
static BOOL
Seal_Fixture_Native_Types(WN *tree, UINT32 *sealed_count)
{
    if (tree == NULL)
        return TRUE;
    if (WN_operator(tree) == OPR_BLOCK) {
        for (WN *stmt = WN_first(tree); stmt != NULL; stmt = WN_next(stmt)) {
            if (!Seal_Fixture_Native_Types(stmt, sealed_count))
                return FALSE;
        }
        return TRUE;
    }
    if (WN_operator(tree) == OPR_STID && WN_kid0(tree) != NULL &&
        DSL_WN_Is_Native(WN_kid0(tree)) &&
        !TY_tensor_is_canonical(WN_ty(tree))) {
        if (!TY_tensor_seal(WN_ty(tree)))
            return FALSE;
        ++*sealed_count;
    }
    for (INT32 kid = 0; kid < WN_kid_count(tree); ++kid) {
        if (!Seal_Fixture_Native_Types(WN_kid(tree, kid), sealed_count))
            return FALSE;
    }
    return TRUE;
}

/* Check caller-declared canonical/mutable state after restoring negatives.
 * Canonical definitions must admit and sealing must be a no-op; mutable ones
 * must first refuse, then require sealing and admit. Builder driver owns PU
 * selection; late failure blocks publication without undoing sealed types.
 */
static BOOL
Verify_Builder_Program_For_Test(PU_Info *pu, BOOL expect_mutable_types)
{
    char diagnostic[8192];
    DSL_BUILDER_VERIFY_RESULT result;
    memset(&result, 0, sizeof(result));
    result.diagnostic = diagnostic;
    result.diagnostic_capacity = sizeof(diagnostic);
    BOOL valid = DSL_Builder_Verify_Program(&result);
    Is_True(valid, ("restored builder fixture is invalid: %s", diagnostic));
    if (!valid)
        fprintf(stderr, "builder fixture verification failed: %s\n",
                diagnostic);
    DSL_GATEKEEPER_RESULT admission;
    if (!valid || !DSL_Builder_Select_PU(pu))
        return FALSE;
    if (DSL_Gatekeeper_Verify_PU_Mode
            (pu, DSL_GATEKEEPER_ADMISSION, NULL, &admission) == expect_mutable_types) {
        fprintf(stderr, "fixture admission disagrees with declared sealing state\n");
        return FALSE;
    }
    UINT32 sealed_count = 0;
    BOOL sealed = Seal_Fixture_Native_Types
                      (PU_Info_tree_ptr(pu), &sealed_count);
    Is_True(sealed && ((sealed_count != 0) == expect_mutable_types),
            ("builder fixture sealing disagrees with declared starting state"));
    if (!sealed || ((sealed_count != 0) != expect_mutable_types))
        return FALSE;
    BOOL admitted = DSL_Gatekeeper_Verify_PU_Mode
                        (pu, DSL_GATEKEEPER_ADMISSION, stderr, &admission);
    Is_True(admitted,
            ("builder fixture remains inadmissible after sealing"));
    if (!admitted)
        return FALSE;
    printf("fixture admission passed: mutable=%u newly_sealed=%u\n",
           expect_mutable_types ? 1U : 0U, sealed_count);
    return TRUE;
}

/* Exercise canonical native construction and fail-closed mutation checks.
 * After restoration require admission without sealing before mapped output.
 */
static int
Check_Production_Native_Builder(void)
{
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;
    DSL_BUILDER_OPERATOR_ATTRIBUTE add_attr;
    DSL_BUILDER_OPERATOR_ATTRIBUTE matmul_attrs[2];
    DSL_BUILDER_VALUE kids[2];
    DSL_BUILDER_VALUE add;
    DSL_BUILDER_VALUE matmul;
    DSL_BUILDER_VALUE_INFO info;
    DSL_BUILDER_VALUE_INFO operand_info;
    DSL_OPCODE_ANNOTATION annotation;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_DOMAIN_ID common_id;
    DSL_OPCODE_ID add_id;
    DSL_OPCODE_ID matmul_id;
    DSL_IR_IMAGE_HEADER header;
    TY_IDX tensor_ty;
    WN *add_expression;
    WN *matmul_expression;
    DSL_GATEKEEPER_RESULT gatekeeper_result;
    int failed = 0;

    DSL_Builder_Begin_Program();
    pu = DSL_Builder_Create_Minimal_PU("builder_value_contract");
    if (pu == NULL)
        return 1;

    memset(&type_core, 0, sizeof(type_core));
    type_core.kind = "tensor";
    type_core.dtype = "int32";
    type_core.rank = 2;
    type_core.logical_shape = "[2,2]";
    /* Publication admission requires an interned canonical descriptor; the
     * legacy core-only factory intentionally does not establish that fact. */
    DSL_BUILDER_TENSOR_DESCRIPTOR canonical_descriptor;
    memset(&canonical_descriptor, 0, sizeof(canonical_descriptor));
    canonical_descriptor.type_core = type_core;
    canonical_descriptor.representation.layout = "logical";
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("production_native_tensor", MTYPE_To_TY(MTYPE_I4),
                     &canonical_descriptor);

    kids[0] = DSL_Builder_Create_Tensor_Constant
                  ("native_zero", tensor_ty, "int32", 2, "[2,2]",
                   "splat", "0");
    kids[1] = DSL_Builder_Create_Tensor_Constant
                  ("native_one", tensor_ty, "int32", 2, "[2,2]",
                   "splat", "1");

    common_id = DSL_Domain_Find("common");
    add_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_ADD, 1);
    matmul_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_MATMUL, 1);
    add_attr.name = "attr.broadcast_rule";
    add_attr.value = "none";
    matmul_attrs[0].name = "attr.transpose_kid0";
    matmul_attrs[0].value = "false";
    matmul_attrs[1].name = "attr.transpose_kid1";
    matmul_attrs[1].value = "false";
    add = DSL_Builder_Create_Operator(add_id, 1, kids, 2, &add_attr, 1);
    /* The publishable result uses the same canonical typed API as ingestion;
     * legacy inferred core-only result types are covered by creation tests. */
    matmul = DSL_Builder_Create_Operator_With_Result
                 (matmul_id, 1, kids, 2, matmul_attrs, 2,
                  "native_matmul", tensor_ty);

    if (kids[0] == NULL || kids[1] == NULL || add == NULL || matmul == NULL) {
        fprintf(stderr, "production native builder rejected valid values\n");
        return 1;
    }

    add_expression = WN_kid0(add);
    matmul_expression = WN_kid0(matmul);
    if (WN_operator(kids[0]) != OPR_STID ||
        WN_operator(kids[1]) != OPR_STID ||
        WN_operator(add) != OPR_STID ||
        WN_operator(matmul) != OPR_STID ||
        !DSL_WN_Is_Native(WN_kid0(kids[0])) ||
        DSL_WN_operator(WN_kid0(kids[0])) != OPR_DSLTENSORCONST ||
        !DSL_WN_Is_Native(add_expression) ||
        DSL_WN_operator(add_expression) != OPR_DSLADD ||
        !DSL_WN_Is_Native(matmul_expression) ||
        DSL_WN_operator(matmul_expression) != OPR_DSLMATMUL ||
        WN_kid_count(add_expression) != 2 ||
        WN_operator(WN_kid0(add_expression)) != OPR_LDID ||
        WN_operator(WN_kid1(add_expression)) != OPR_LDID ||
        WN_st_idx(WN_kid0(add_expression)) != WN_st_idx(kids[0]) ||
        WN_st_idx(WN_kid1(add_expression)) != WN_st_idx(kids[1])) {
        fprintf(stderr, "production native builder tree shape changed\n");
        failed = 1;
    }

    if (!DSL_Builder_Tensor_Has_Unique_Ownership(WN_st_idx(kids[0])) ||
        !DSL_Builder_Tensor_Has_Unique_Ownership(WN_st_idx(kids[1])) ||
        !DSL_Builder_Tensor_Has_Unique_Ownership(WN_st_idx(add)) ||
        !DSL_Builder_Tensor_Has_Unique_Ownership(WN_st_idx(matmul)) ||
        !ST_is_temp_var(St_Table[WN_st_idx(add)]) ||
        WN_ty(add) != tensor_ty) {
        fprintf(stderr, "production native result ownership changed\n");
        failed = 1;
    }

    if (!DSL_Builder_Get_Value_Operand(add, 1, &operand_info) ||
        operand_info.opcode_name_len !=
            strlen(DSL_OPCODE_COMMON_TENSOR_CONST) ||
        strncmp(operand_info.opcode_name, DSL_OPCODE_COMMON_TENSOR_CONST,
                operand_info.opcode_name_len) != 0 ||
        strstr(operand_info.payload, "name=native_one") == NULL ||
        !DSL_WN_Get_Opcode_Annotation(add_expression, &annotation)) {
        fprintf(stderr, "production native value inspection changed\n");
        failed = 1;
    }

    BOOL append_kid0 = DSL_Builder_Append_PU_Value(pu, kids[0]);
    BOOL append_kid1 = DSL_Builder_Append_PU_Value(pu, kids[1]);
    BOOL append_add = DSL_Builder_Append_PU_Value(pu, add);
    BOOL append_matmul = DSL_Builder_Append_PU_Value(pu, matmul);
    UINT32 pu_value_count = DSL_Builder_Count_PU_Values(pu);
    BOOL got_add = DSL_Builder_Get_PU_Value(pu, 2, &info);
    if (!append_kid0 || !append_kid1 || !append_add || !append_matmul ||
        pu_value_count != 4 || !got_add ||
        info.opcode_name_len != strlen(DSL_OPCODE_COMMON_ADD) ||
        strncmp(info.opcode_name, DSL_OPCODE_COMMON_ADD,
                info.opcode_name_len) != 0) {
        fprintf(stderr,
                "production native PU value API changed: append=%d/%d/%d/%d "
                "count=%u get=%d\n",
                append_kid0, append_kid1, append_add, append_matmul,
                pu_value_count, got_add);
        failed = 1;
    }

    FILE *dump = tmpfile();
    if (dump == NULL) {
        fprintf(stderr, "failed to create production native dump file\n");
        failed = 1;
    } else {
        char text[4096];
        size_t count;

        fdump_tree(dump, add);
        rewind(dump);
        count = fread(text, 1, sizeof(text) - 1, dump);
        text[count] = '\0';
        fclose(dump);
        if (strstr(text, "OPR_DSLADD") == NULL ||
            strstr(text, "dsl_comment_projection=OPR_COMMENT") == NULL ||
            strstr(text, "OPR_DSL ") != NULL ||
            strstr(text, "MDSL ") != NULL) {
            fprintf(stderr, "production native dump exposed storage detail\n");
            failed = 1;
        }
    }

    DSL_IR_Image_Get_Header(&header);
    if (header.opcode_descriptor_count != 3 || header.node_count != 4 ||
        header.attribute_count != 7 || header.value_count != 4 ||
        header.value_reference_count != 4 ||
        !DSL_IR_Image_Validate(stderr)) {
        fprintf(stderr, "production builder DSL image rows changed\n");
        failed = 1;
    }
    FILE *gatekeeper_dump = tmpfile();
    if (!DSL_Gatekeeper_Verify_Program
             (pu, gatekeeper_dump, &gatekeeper_result) ||
        gatekeeper_result.native_node_count != 4 ||
        gatekeeper_result.result_symbol_count != 4 ||
        gatekeeper_result.error_count != 0) {
        fprintf(stderr, "gatekeeper rejected a valid native program\n");
        failed = 1;
    }
    ST_tensor_bind_attribute
        (WN_st_idx(add),
         TY_tensor_schema_key_name(TY_TENSOR_SCHEMA_NO_ALIAS), "false");
    if (DSL_Gatekeeper_Verify_Program
            (pu, gatekeeper_dump, &gatekeeper_result) ||
        gatekeeper_result.error_count == 0) {
        fprintf(stderr, "gatekeeper accepted missing no-alias ownership\n");
        failed = 1;
    }
    ST_tensor_bind_attribute
        (WN_st_idx(add),
         TY_tensor_schema_key_name(TY_TENSOR_SCHEMA_NO_ALIAS), "true");

    DSL_BUILDER_TENSOR_TYPE_CORE incompatible_core = type_core;
    incompatible_core.dtype = "int64";
    TY_IDX incompatible_ty = DSL_Builder_Create_Tensor_Type_Core
                                 ("incompatible_native_tensor",
                                  MTYPE_To_TY(MTYPE_I8), &incompatible_core);
    TY_IDX saved_operand_ty = WN_ty(WN_kid1(add_expression));
    WN_set_ty(WN_kid1(add_expression), incompatible_ty);
    if (DSL_Gatekeeper_Verify_Program
            (pu, gatekeeper_dump, &gatekeeper_result) ||
        gatekeeper_result.error_count == 0) {
        fprintf(stderr, "gatekeeper accepted incompatible tensor operands\n");
        failed = 1;
    }
    WN_set_ty(WN_kid1(add_expression), saved_operand_ty);

    WN *saved_operand = WN_kid1(add_expression);
    WN_kid1(add_expression) = WN_Intconst(MTYPE_I4, 1);
    if (DSL_Gatekeeper_Verify_Program
            (pu, gatekeeper_dump, &gatekeeper_result) ||
        gatekeeper_result.error_count == 0) {
        fprintf(stderr, "gatekeeper accepted a non-LDID native operand\n");
        failed = 1;
    }
    WN_kid1(add_expression) = saved_operand;

    WN_OFFSET saved_record = WN_offset(add_expression);
    WN_offset(add_expression) = Save_Str
        ("__WHIRL_DSL__:opcode:common.add:v65535:attr.broadcast_rule=none");
    if (DSL_Gatekeeper_Verify_Program
            (pu, gatekeeper_dump, &gatekeeper_result) ||
        gatekeeper_result.error_count == 0) {
        fprintf(stderr, "gatekeeper accepted an unsupported operator version\n");
        failed = 1;
    }
    WN_offset(add_expression) = saved_record;

    saved_record = WN_offset(matmul_expression);
    WN_offset(matmul_expression) = Save_Str
        ("__WHIRL_DSL__:opcode:common.matmul:v1:");
    if (DSL_Gatekeeper_Verify_Program
            (pu, gatekeeper_dump, &gatekeeper_result) ||
        gatekeeper_result.error_count == 0) {
        fprintf(stderr, "gatekeeper accepted missing typed attributes\n");
        failed = 1;
    }
    WN_offset(matmul_expression) = saved_record;

    WN *body = WN_func_body(PU_Info_tree_ptr(pu));
    WN *escape = WN_CreateEval
                     (WN_Lda(Pointer_Mtype, 0,
                             &St_Table[WN_st_idx(add)], 0));
    WN_INSERT_BlockLast(body, escape);
    if (DSL_Gatekeeper_Verify_Program
            (pu, gatekeeper_dump, &gatekeeper_result) ||
        gatekeeper_result.error_count == 0) {
        fprintf(stderr, "gatekeeper accepted a tensor-result address escape\n");
        failed = 1;
    }
    WN_EXTRACT_FromBlock(body, escape);

    if (gatekeeper_dump != NULL)
        fclose(gatekeeper_dump);

    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    const char *retained_artifact = getenv("OPEN64_DSL_TEST_ARTIFACT");
    request.path = retained_artifact == NULL || retained_artifact[0] == '\0' ?
                   "gatekeeper_contract_test.B" : retained_artifact;
    request.flags = 0;
    (void) unlink(request.path);
    if (failed || !Verify_Builder_Program_For_Test(pu, FALSE) ||
        !DSL_Builder_Finalize_Mapped_Image(&request) ||
        access(request.path, F_OK) != 0) {
        fprintf(stderr, "gatekeeper blocked valid mapped-image output\n");
        DSL_BUILDER_VERIFY_RESULT verification;
        char detail[8192];
        memset(&verification, 0, sizeof(verification));
        verification.diagnostic = detail;
        verification.diagnostic_capacity = sizeof(detail);
        DSL_Builder_Verify_Program(&verification);
        fprintf(stderr, "%s\n", detail);
        failed = 1;
    }
    if (retained_artifact == NULL || retained_artifact[0] == '\0')
        (void) unlink(request.path);

    return failed;
}

static int
Check_DSL_IR_Image_Tables(void)
{
    DSL_OPERATOR_INFO logical_info;
    DSL_IR_IMAGE_HEADER header;
    DSL_IR_OPCODE_DESCRIPTOR_RECORD descriptor;
    DSL_IR_OPCODE_DESCRIPTOR_RECORD saved_descriptor;
    DSL_IR_NODE_RECORD node;
    DSL_IR_NODE_RECORD saved_node;
    DSL_IR_ATTRIBUTE_RECORD attribute;
    DSL_IR_ATTRIBUTE_RECORD saved_attribute;
    DSL_IR_VALUE_RECORD value;
    DSL_IR_VALUE_RECORD saved_value;
    DSL_IR_VALUE_REFERENCE_RECORD reference;
    DSL_IR_VALUE_REFERENCE_RECORD saved_reference;
    DSL_IR_OPCODE_DESCRIPTOR_ID descriptor_id;
    DSL_IR_NODE_ID node_id;
    DSL_IR_ATTRIBUTE_ID attribute_id;
    DSL_IR_VALUE_ID kid0_value_id;
    DSL_IR_VALUE_ID kid1_value_id;
    DSL_IR_VALUE_ID result_value_id;
    DSL_IR_VALUE_REFERENCE_ID kid0_reference_id;
    DSL_IR_VALUE_REFERENCE_ID kid1_reference_id;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    void *input_handle;
    OFFSET_AND_SIZE revision_section(0, 0);
    int failed = 0;

    DSL_IR_Image_Reset();
    DSL_IR_Image_Get_Header(&header);
    if (header.version != DSL_IR_IMAGE_VERSION ||
        header.record_kind_count != DSL_IR_IMAGE_RECORD_VALUE_REFERENCE ||
        header.opcode_descriptor_count != 0 ||
        header.node_count != 0 ||
        header.attribute_count != 0 ||
        header.value_count != 0 ||
        header.value_reference_count != 0 ||
        (header.capabilities & DSL_IR_IMAGE_CAP_OPCODE_DESCRIPTOR) == 0 ||
        (header.capabilities & DSL_IR_IMAGE_CAP_NODE) == 0 ||
        (header.capabilities & DSL_IR_IMAGE_CAP_TYPED_ATTRIBUTE) == 0 ||
        (header.capabilities & DSL_IR_IMAGE_CAP_VALUE) == 0 ||
        (header.capabilities & DSL_IR_IMAGE_CAP_VALUE_REFERENCE) == 0) {
        fprintf(stderr, "DSL image header initialization changed\n");
        failed = 1;
    }

    if (!DSL_Operator_Get_Info_Version(OPR_DSLADD, 1, &logical_info)) {
        fprintf(stderr, "common.add logical descriptor is unavailable\n");
        return 1;
    }

    DSL_IR_Opcode_Descriptor_Record_Init(&descriptor);
    descriptor.logical_operator = logical_info.dsl_operator;
    descriptor.version = logical_info.version;
    descriptor.operand_count = logical_info.nkids;
    descriptor.category = logical_info.category;
    descriptor.level = logical_info.level;
    descriptor.shape_rule = logical_info.shape_rule;
    descriptor.effect_model = logical_info.effect_model;
    descriptor.lowering_model = logical_info.lowering_model;
    descriptor.logical_name = Save_Str(logical_info.logical_name);
    descriptor.stable_name = Save_Str(logical_info.stable_name);
    descriptor.attribute_schema = Save_Str(logical_info.attribute_schema);
    descriptor.diagnostic_prefix = Save_Str(logical_info.diagnostic_prefix);
    descriptor_id = DSL_IR_Image_Add_Opcode_Descriptor(&descriptor);

    DSL_IR_Node_Record_Init(&node);
    node.opcode_descriptor_id = descriptor_id;
    node.payload = Save_Str("attr.broadcast_rule=none");
    node_id = DSL_IR_Image_Add_Node(&node);

    DSL_IR_Value_Record_Init(&value);
    value.value_kind = DSL_IR_VALUE_CONSTANT;
    value.ty = MTYPE_To_TY(MTYPE_I4);
    value.name = Save_Str("kid0");
    kid0_value_id = DSL_IR_Image_Add_Value(&value);
    value.name = Save_Str("kid1");
    kid1_value_id = DSL_IR_Image_Add_Value(&value);
    value.value_kind = DSL_IR_VALUE_OPERATOR_RESULT;
    value.producer_node_id = node_id;
    value.name = Save_Str("result");
    result_value_id = DSL_IR_Image_Add_Value(&value);

    DSL_IR_Value_Reference_Record_Init(&reference);
    reference.owner_node_id = node_id;
    reference.ordinal = 0;
    reference.value_id = kid0_value_id;
    kid0_reference_id = DSL_IR_Image_Add_Value_Reference(&reference);
    reference.ordinal = 1;
    reference.value_id = kid1_value_id;
    kid1_reference_id = DSL_IR_Image_Add_Value_Reference(&reference);

    DSL_IR_Attribute_Record_Init(&attribute);
    attribute.owner_node_id = node_id;
    attribute.value_kind = DSL_IR_ATTRIBUTE_VALUE_STRING;
    attribute.name = Save_Str("attr.broadcast_rule");
    attribute.value = Save_Str("none");
    attribute_id = DSL_IR_Image_Add_Attribute(&attribute);

    if (!DSL_IR_Image_Set_Node_Links
            (node_id, kid0_reference_id, 2, attribute_id, 1,
             result_value_id)) {
        fprintf(stderr, "DSL image node links were rejected\n");
        failed = 1;
    }

    DSL_IR_Image_Get_Header(&header);
    if (descriptor_id != 1 || node_id != 1 || attribute_id != 1 ||
        kid0_value_id != 1 || kid1_value_id != 2 || result_value_id != 3 ||
        kid0_reference_id != 1 || kid1_reference_id != 2 ||
        header.opcode_descriptor_count != 1 || header.node_count != 1 ||
        header.attribute_count != 1 || header.value_count != 3 ||
        header.value_reference_count != 2 ||
        !DSL_IR_Image_Get_Opcode_Descriptor
             (descriptor_id, &saved_descriptor) ||
        saved_descriptor.id != descriptor_id ||
        strcmp(Index_To_Str(saved_descriptor.stable_name), "common.add") != 0 ||
        !DSL_IR_Image_Get_Node(node_id, &saved_node) ||
        saved_node.first_operand_reference_id != kid0_reference_id ||
        saved_node.operand_count != 2 ||
        saved_node.first_attribute_id != attribute_id ||
        saved_node.attribute_count != 1 ||
        saved_node.result_value_id != result_value_id ||
        !DSL_IR_Image_Get_Attribute(attribute_id, &saved_attribute) ||
        saved_attribute.value_kind != DSL_IR_ATTRIBUTE_VALUE_STRING ||
        !DSL_IR_Image_Get_Value(result_value_id, &saved_value) ||
        saved_value.producer_node_id != node_id ||
        !DSL_IR_Image_Get_Value_Reference
             (kid1_reference_id, &saved_reference) ||
        saved_reference.ordinal != 1 ||
        saved_reference.value_id != kid1_value_id) {
        fprintf(stderr, "DSL fixed-row image table contract changed\n");
        failed = 1;
    }

    DSL_IR_Opcode_Descriptor_Record_Init(&descriptor);
    DSL_IR_Node_Record_Init(&node);
    node.opcode_descriptor_id = 99;
    DSL_IR_Attribute_Record_Init(&attribute);
    attribute.owner_node_id = node_id;
    attribute.name = Save_Str("invalid");
    DSL_IR_Value_Reference_Record_Init(&reference);
    reference.owner_node_id = node_id;
    reference.value_id = 99;
    if (DSL_IR_Image_Add_Opcode_Descriptor(&descriptor) !=
            DSL_IR_OPCODE_DESCRIPTOR_INVALID_ID ||
        DSL_IR_Image_Add_Node(&node) != DSL_IR_NODE_INVALID_ID ||
        DSL_IR_Image_Add_Attribute(&attribute) !=
            DSL_IR_ATTRIBUTE_INVALID_ID ||
        DSL_IR_Image_Add_Value_Reference(&reference) !=
            DSL_IR_VALUE_REFERENCE_INVALID_ID ||
        DSL_IR_Image_Set_Node_Links
            (node_id, kid0_reference_id, 1, attribute_id, 1,
             result_value_id) ||
        DSL_IR_Image_Get_Node(99, NULL)) {
        fprintf(stderr, "DSL image tables accepted an invalid row or range\n");
        failed = 1;
    }

    request.path = "dsl_ir_image_contract_test.B";
    request.flags = 0;
    (void) unlink(request.path);
    Irb_File_Name = (char *)request.path;
    if (Open_Output_Info(Irb_File_Name) == NULL) {
        fprintf(stderr, "DSL image mapped output failed\n");
        failed = 1;
    } else {
        Write_Global_Info(NULL);
        Close_Output_Info();
    }

    DSL_IR_Image_Reset();
    input_handle = Open_Input_Info((char *)request.path);
    revision_section = input_handle == NULL || input_handle == (void *)-1 ?
        OFFSET_AND_SIZE(0, 0) : get_section(input_handle, SHT_PROGBITS, 0);
    if (input_handle == NULL || input_handle == (void *)-1 ||
        revision_section.offset == 0 ||
        strcmp((const char *)input_handle + revision_section.offset,
               WHIRL_DSL_REVISION) != 0 ||
        get_section(input_handle, SHT_MIPS_WHIRL,
                    WT_DSL_IR_IMAGE).offset == 0 ||
        WN_get_dsl_ir_image(input_handle) != 0 ||
        DSL_IR_Image_Opcode_Descriptor_Count() != 1 ||
        DSL_IR_Image_Node_Count() != 1 ||
        DSL_IR_Image_Attribute_Count() != 1 ||
        DSL_IR_Image_Value_Count() != 3 ||
        DSL_IR_Image_Value_Reference_Count() != 2 ||
        !DSL_IR_Image_Get_Node(node_id, &saved_node) ||
        saved_node.result_value_id != result_value_id) {
        fprintf(stderr, "DSL image mapped round trip changed\n");
        failed = 1;
    }
    if (input_handle != NULL && input_handle != (void *)-1)
        Free_Input_Info();
    (void) unlink(request.path);

    DSL_IR_IMAGE_HEADER malformed_header;
    memset(&malformed_header, 0, sizeof(malformed_header));
    malformed_header.version = DSL_IR_IMAGE_VERSION + 1;
    malformed_header.record_kind_count =
        DSL_IR_IMAGE_RECORD_VALUE_REFERENCE;
    malformed_header.capabilities =
        DSL_IR_IMAGE_CAP_OPCODE_DESCRIPTOR |
        DSL_IR_IMAGE_CAP_NODE |
        DSL_IR_IMAGE_CAP_TYPED_ATTRIBUTE |
        DSL_IR_IMAGE_CAP_VALUE |
        DSL_IR_IMAGE_CAP_VALUE_REFERENCE;
    if (DSL_IR_Image_Load_Mapped
            (&malformed_header, sizeof(malformed_header), NULL)) {
        fprintf(stderr, "DSL image accepted an unknown version\n");
        failed = 1;
    }

    DSL_IR_Image_Get_Header(&header);
    if (header.opcode_descriptor_count != 0 || header.node_count != 0 ||
        header.attribute_count != 0 || header.value_count != 0 ||
        header.value_reference_count != 0 ||
        DSL_IR_Image_Get_Node(node_id, NULL)) {
        fprintf(stderr, "DSL image table reset changed\n");
        failed = 1;
    }

    return failed;
}

static int
Check_Algebraic_Canonicalization(void)
{
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    DSL_BUILDER_VALUE_INFO operand_info;
    DSL_BUILDER_VALUE kids[2];
    DSL_BUILDER_VALUE alpha;
    DSL_BUILDER_VALUE zeta;
    DSL_BUILDER_VALUE zero;
    DSL_BUILDER_VALUE canonical;
    DSL_BUILDER_VALUE master_disabled;
    DSL_DOMAIN_ID common_id;
    DSL_OPCODE_ID add_id;
    DSL_OPCODE_ID mul_id;
    TY_IDX tensor_ty;
    BOOL saved_wn_simp = Enable_WN_Simp;
    BOOL saved_canonicalization = DSL_Builder_Canonicalization_Enabled();
    int failed = 0;

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Common_Substrate();
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "int32";
    descriptor.type_core.rank = 2;
    descriptor.type_core.logical_shape = "[2,2]";
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("canonicalization_tensor", MTYPE_To_TY(MTYPE_I4),
                     &descriptor);
    common_id = DSL_Domain_Find("common");
    add_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_ADD, 1);
    mul_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_MUL, 1);
    DSL_Builder_Create_Minimal_PU("algebraic_canonicalization_contract");

    if (tensor_ty == TY_IDX_ZERO || add_id == DSL_OPCODE_INVALID_ID ||
        mul_id == DSL_OPCODE_INVALID_ID) {
        fprintf(stderr, "DSL algebraic operator registration failed\n");
        failed = 1;
    }

    alpha = DSL_Builder_Create_Model_Input("alpha", tensor_ty, 0);
    zeta = DSL_Builder_Create_Model_Input("zeta", tensor_ty, 1);
    zero = DSL_Builder_Create_Tensor_Constant
               ("zero", tensor_ty, "int32", 2, "[2,2]", "splat", "0");
    if (alpha == NULL || zeta == NULL || zero == NULL) {
        fprintf(stderr, "DSL canonicalization operand creation failed\n");
        DSL_Builder_Set_Canonicalization_Enabled(saved_canonicalization);
        Enable_WN_Simp = saved_wn_simp;
        return 1;
    }

    attribute.name = "attr.broadcast_rule";
    attribute.value = "none";
    Enable_WN_Simp = TRUE;
    DSL_Builder_Set_Canonicalization_Enabled(TRUE);

    kids[0] = zeta;
    kids[1] = alpha;
    canonical = DSL_Builder_Create_Operator_With_Result
                    (add_id, 1, kids, 2, &attribute, 1,
                     "canonical_add", tensor_ty);
    if (canonical == NULL ||
        kids[0] != zeta || kids[1] != alpha ||
        !DSL_Builder_Get_Value_Operand(canonical, 0, &operand_info) ||
        operand_info.payload == NULL ||
        strstr(operand_info.payload, "name=alpha") == NULL ||
        !DSL_Builder_Get_Value_Operand(canonical, 1, &operand_info) ||
        operand_info.payload == NULL ||
        strstr(operand_info.payload, "name=zeta") == NULL) {
        fprintf(stderr,
                "DSL deterministic operand order changed: enabled=%d\n",
                DSL_Builder_Canonicalization_Enabled());
        if (canonical != NULL) {
            WN *expression = WN_kid0(canonical);
            fprintf(stderr, "  expression=%s kids=%d\n",
                    OPERATOR_name(WN_operator(expression)),
                    WN_kid_count(expression));
            for (INT32 i = 0; i < WN_kid_count(expression); ++i)
                fprintf(stderr, "  physical kid%d=%s st=%u\n", i,
                        OPERATOR_name(WN_operator(WN_kid(expression, i))),
                        (unsigned int)WN_st_idx(WN_kid(expression, i)));
            fprintf(stderr, "  alpha st=%u zeta st=%u\n",
                    (unsigned int)WN_st_idx(alpha),
                    (unsigned int)WN_st_idx(zeta));
        }
        if (canonical != NULL &&
            DSL_Builder_Get_Value_Operand(canonical, 0, &operand_info))
            fprintf(stderr, "  kid0=%s\n",
                    operand_info.payload == NULL ? "<null>" :
                    operand_info.payload);
        if (canonical != NULL &&
            DSL_Builder_Get_Value_Operand(canonical, 1, &operand_info))
            fprintf(stderr, "  kid1=%s\n",
                    operand_info.payload == NULL ? "<null>" :
                    operand_info.payload);
        failed = 1;
    }

    kids[0] = zero;
    kids[1] = alpha;
    canonical = DSL_Builder_Create_Operator_With_Result
                    (mul_id, 1, kids, 2, &attribute, 1,
                     "canonical_mul", tensor_ty);
    if (canonical == NULL ||
        !DSL_Builder_Get_Value_Info(canonical, &operand_info) ||
        operand_info.opcode_name_len != strlen(DSL_OPCODE_COMMON_MUL) ||
        strncmp(operand_info.opcode_name, DSL_OPCODE_COMMON_MUL,
                operand_info.opcode_name_len) != 0 ||
        !DSL_Builder_Get_Value_Operand(canonical, 0, &operand_info) ||
        operand_info.payload == NULL ||
        strstr(operand_info.payload, "name=alpha") == NULL) {
        fprintf(stderr,
                "DSL constant-to-kid1 normalization changed: enabled=%d\n",
                DSL_Builder_Canonicalization_Enabled());
        if (canonical != NULL &&
            DSL_Builder_Get_Value_Operand(canonical, 0, &operand_info))
            fprintf(stderr, "  kid0=%s\n",
                    operand_info.payload == NULL ? "<null>" :
                    operand_info.payload);
        if (canonical != NULL &&
            DSL_Builder_Get_Value_Operand(canonical, 1, &operand_info))
            fprintf(stderr, "  kid1=%s\n",
                    operand_info.payload == NULL ? "<null>" :
                    operand_info.payload);
        failed = 1;
    }

    Enable_WN_Simp = FALSE;
    kids[0] = zeta;
    kids[1] = alpha;
    master_disabled = DSL_Builder_Create_Operator_With_Result
                          (add_id, 1, kids, 2, &attribute, 1,
                           "master_disabled_add", tensor_ty);
    if (DSL_Builder_Canonicalization_Enabled() ||
        master_disabled == NULL ||
        !DSL_Builder_Get_Value_Operand
             (master_disabled, 0, &operand_info) ||
        operand_info.payload == NULL ||
        strstr(operand_info.payload, "name=zeta") == NULL) {
        fprintf(stderr,
                "Enable_WN_Simp master control was bypassed: enabled=%d\n",
                DSL_Builder_Canonicalization_Enabled());
        if (master_disabled != NULL &&
            DSL_Builder_Get_Value_Operand
                (master_disabled, 0, &operand_info))
            fprintf(stderr, "  kid0=%s\n",
                    operand_info.payload == NULL ? "<null>" :
                    operand_info.payload);
        failed = 1;
    }

    DSL_Builder_Set_Canonicalization_Enabled(saved_canonicalization);
    Enable_WN_Simp = saved_wn_simp;
    if (!failed)
        printf("DSL builder algebraic canonicalization contract passed\n");
    return failed;
}

static BOOL
DSL_Test_Value_Has_Opcode
        (DSL_BUILDER_VALUE value,
         const char *opcode_name)
{
    DSL_BUILDER_VALUE_INFO info;

    return value != NULL && opcode_name != NULL &&
           DSL_Builder_Get_Value_Info(value, &info) &&
           info.opcode_name_len == strlen(opcode_name) &&
           strncmp(info.opcode_name, opcode_name,
                   info.opcode_name_len) == 0;
}

static int
Check_Construction_Tensor_Folding(void)
{
    const char *artifact =
        getenv("OPEN64_DSL_TENSOR_FOLD_M3_ARTIFACT");
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    DSL_BUILDER_COMPILER_METADATA metadata;
    DSL_BUILDER_SOURCE_POSITION source_position;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_BUILDER_VALUE kids[2];
    DSL_BUILDER_VALUE constants[4];
    DSL_BUILDER_VALUE disabled_add;
    DSL_BUILDER_VALUE folded_add;
    DSL_BUILDER_VALUE folded_mul;
    DSL_BUILDER_VALUE folded_parent;
    DSL_BUILDER_VALUE runtime_input;
    DSL_BUILDER_VALUE rejected_add;
    DSL_BUILDER_VALUE master_disabled;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_DOMAIN_ID common_id;
    DSL_OPCODE_ID add_id;
    DSL_OPCODE_ID mul_id;
    TY_IDX tensor_ty;
    BOOL saved_wn_simp = Enable_WN_Simp;
    BOOL saved_canonicalization = DSL_Builder_Canonicalization_Enabled();
    BOOL saved_tensor_folding = DSL_Builder_Tensor_Folding_Enabled();
    UINT32 file_id;
    char diagnostic[1024];
    char saved_add_tcon[32];
    int failed = 0;

    if (artifact == NULL || artifact[0] == '\0')
        artifact = "dsl_tensor_fold_m3.B";

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Common_Substrate();
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "int32";
    descriptor.type_core.rank = 2;
    descriptor.type_core.logical_shape = "[2,2]";
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("tensor_fold_m3_i32_2x2", MTYPE_To_TY(MTYPE_I4),
                     &descriptor);
    common_id = DSL_Domain_Find("common");
    add_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_ADD, 1);
    mul_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_MUL, 1);
    pu = DSL_Builder_Create_Minimal_PU("tensor_fold_m3_contract");
    file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    if (tensor_ty == TY_IDX_ZERO || add_id == DSL_OPCODE_INVALID_ID ||
        mul_id == DSL_OPCODE_INVALID_ID || pu == NULL || file_id == 0) {
        fprintf(stderr, "M3 tensor folding setup failed\n");
        return 1;
    }

    constants[0] = DSL_Builder_Create_Tensor_Constant
                       ("zero", tensor_ty, "int32", 2, "[2,2]",
                        "splat", "0");
    constants[1] = DSL_Builder_Create_Tensor_Constant
                       ("one", tensor_ty, "int32", 2, "[2,2]",
                        "splat", "1");
    constants[2] = DSL_Builder_Create_Tensor_Constant
                       ("three", tensor_ty, "int32", 2, "[2,2]",
                        "splat", "3");
    constants[3] = DSL_Builder_Create_Tensor_Constant
                       ("four", tensor_ty, "int32", 2, "[2,2]",
                        "splat", "4");
    for (UINT32 i = 0; i < 4; ++i) {
        if (constants[i] == NULL) {
            fprintf(stderr, "M3 compact tensor constant creation failed\n");
            return 1;
        }
    }

    attribute.name = "attr.broadcast_rule";
    attribute.value = "none";
    Enable_WN_Simp = TRUE;
    DSL_Builder_Set_Canonicalization_Enabled(TRUE);
    DSL_Builder_Set_Tensor_Folding_Enabled(FALSE);
    kids[0] = constants[0];
    kids[1] = constants[1];
    disabled_add = DSL_Builder_Create_Operator_With_Result
                       (add_id, 1, kids, 2, &attribute, 1,
                        "disabled_add", tensor_ty);

    DSL_Builder_Set_Tensor_Folding_Enabled(TRUE);
    folded_add = DSL_Builder_Create_Operator_With_Result
                     (add_id, 1, kids, 2, &attribute, 1,
                      "folded_add", tensor_ty);
    kids[0] = constants[2];
    kids[1] = constants[3];
    folded_mul = DSL_Builder_Create_Operator_With_Result
                     (mul_id, 1, kids, 2, &attribute, 1,
                      "folded_mul", tensor_ty);
    kids[0] = folded_add;
    kids[1] = folded_mul;
    folded_parent = DSL_Builder_Create_Operator_With_Result
                        (add_id, 1, kids, 2, &attribute, 1,
                         "folded_parent", tensor_ty);

    runtime_input = DSL_Builder_Create_Model_Input
                        ("runtime_input", tensor_ty, 0);
    kids[0] = runtime_input;
    kids[1] = constants[1];
    rejected_add = DSL_Builder_Create_Operator_With_Result
                       (add_id, 1, kids, 2, &attribute, 1,
                        "rejected_add", tensor_ty);

    Enable_WN_Simp = FALSE;
    kids[0] = constants[2];
    kids[1] = constants[3];
    master_disabled = DSL_Builder_Create_Operator_With_Result
                          (add_id, 1, kids, 2, &attribute, 1,
                           "master_disabled_add", tensor_ty);
    Enable_WN_Simp = TRUE;

    if (!DSL_Test_Value_Has_Opcode(disabled_add,
                                   DSL_OPCODE_COMMON_ADD) ||
        !DSL_Test_Value_Has_Opcode(folded_add,
                                   DSL_OPCODE_COMMON_TENSOR_CONST) ||
        !DSL_Test_Value_Has_Opcode(folded_mul,
                                   DSL_OPCODE_COMMON_TENSOR_CONST) ||
        !DSL_Test_Value_Has_Opcode(folded_parent,
                                   DSL_OPCODE_COMMON_TENSOR_CONST) ||
        !DSL_Test_Value_Has_Opcode(rejected_add,
                                   DSL_OPCODE_COMMON_ADD) ||
        !DSL_Test_Value_Has_Opcode(master_disabled,
                                   DSL_OPCODE_COMMON_ADD)) {
        fprintf(stderr, "M3 enabled/disabled operator evidence changed\n");
        failed = 1;
    }

    ST_IDX folded_add_st = DSL_Builder_Get_Value_Result_Symbol(folded_add);
    ST_IDX folded_mul_st = DSL_Builder_Get_Value_Result_Symbol(folded_mul);
    const char *add_tcon =
        ST_tensor_metadata(folded_add_st, "tensor_tcon_idx");
    const char *mul_tcon =
        ST_tensor_metadata(folded_mul_st, "tensor_tcon_idx");
    const char *add_origin =
        ST_tensor_metadata(folded_add_st, "tensor_fold.origin");
    const char *mul_origin =
        ST_tensor_metadata(folded_mul_st, "tensor_fold.origin");
    if (ST_IDX_index(folded_add_st) == 0 ||
        ST_IDX_index(folded_mul_st) == 0 ||
        strcmp(ST_name(St_Table[folded_add_st]), "folded_add") != 0 ||
        strcmp(ST_name(St_Table[folded_mul_st]), "folded_mul") != 0 ||
        add_tcon == NULL || mul_tcon == NULL ||
        add_origin == NULL || strcmp(add_origin, "OPR_DSLADD") != 0 ||
        mul_origin == NULL || strcmp(mul_origin, "OPR_DSLMUL") != 0) {
        fprintf(stderr, "M3 folded result identity was not preserved\n");
        failed = 1;
    }
    snprintf(saved_add_tcon, sizeof(saved_add_tcon), "%s",
             add_tcon == NULL ? "" : add_tcon);
    DSL_BUILDER_VALUE_INFO folded_parent_info;
    if (!DSL_Builder_Get_Value_Info(folded_parent, &folded_parent_info) ||
        folded_parent_info.payload == NULL ||
        strstr(folded_parent_info.payload, "value=13") == NULL) {
        fprintf(stderr, "M3 folded parent was not revisited bottom-up\n");
        failed = 1;
    }

    memset(&source_position, 0, sizeof(source_position));
    source_position.file_id = file_id;
    source_position.line = __LINE__ + 1;
    source_position.column = 1;
    source_position.statement_begin = 1;
    if (!DSL_Builder_Set_Value_Source_Position
             (folded_add, &source_position)) {
        fprintf(stderr, "M3 folded source position was not preserved\n");
        failed = 1;
    }
    metadata.name = "source.expression";
    metadata.value = "zero + one";
    const char *source_expression;
    if (!DSL_Builder_Attach_Value_Metadata(folded_add, &metadata, 1))
        source_expression = NULL;
    else
        source_expression =
            ST_tensor_metadata(folded_add_st, "source.expression");
    if (source_expression == NULL ||
        strcmp(source_expression, "zero + one") != 0) {
        fprintf(stderr, "M3 folded compiler metadata was not preserved\n");
        failed = 1;
    }

    DSL_BUILDER_VALUE values[] = {
        disabled_add, folded_add, folded_mul, folded_parent,
        rejected_add, master_disabled
    };
    for (UINT32 i = 0; i < sizeof(values) / sizeof(values[0]); ++i) {
        if (values[i] == NULL ||
            !DSL_Builder_Append_PU_Value(pu, values[i])) {
            fprintf(stderr, "M3 folded value materialization failed\n");
            failed = 1;
        }
    }

    request.path = artifact;
    request.flags = 0;
    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (!failed && !DSL_Builder_Verify_Program(&verify)) {
        fprintf(stderr, "M3 tensor fold gatekeeper failed: %s\n",
                diagnostic);
        failed = 1;
    }
    if (!failed) {
        ST_tensor_bind_metadata(folded_add_st, "tensor_tcon_idx", "0");
        memset(&verify, 0, sizeof(verify));
        memset(diagnostic, 0, sizeof(diagnostic));
        verify.diagnostic = diagnostic;
        verify.diagnostic_capacity = sizeof(diagnostic);
        if (DSL_Builder_Verify_Program(&verify) ||
            strstr(diagnostic,
                   "folded tensor constant carrier, descriptor, or result "
                   "binding is inconsistent") == NULL) {
            fprintf(stderr,
                    "M7 gatekeeper accepted a corrupt folded TCON binding\n");
            failed = 1;
        }
        ST_tensor_bind_metadata(folded_add_st, "tensor_tcon_idx",
                                saved_add_tcon);
    }
    if (!failed) {
        memset(&verify, 0, sizeof(verify));
        memset(diagnostic, 0, sizeof(diagnostic));
        verify.diagnostic = diagnostic;
        verify.diagnostic_capacity = sizeof(diagnostic);
        if (!DSL_Builder_Verify_Program(&verify)) {
            fprintf(stderr,
                    "M7 gatekeeper did not recover after binding repair: %s\n",
                    diagnostic);
            failed = 1;
        }
    }
    if (!failed && !DSL_Builder_Finalize_Mapped_Image(&request)) {
        fprintf(stderr, "M3 tensor fold mapped-image finalization failed\n");
        failed = 1;
    }

    DSL_Builder_Set_Tensor_Folding_Enabled(saved_tensor_folding);
    DSL_Builder_Set_Canonicalization_Enabled(saved_canonicalization);
    Enable_WN_Simp = saved_wn_simp;
    if (!failed)
        printf("DSL construction tensor folding contract passed\n");
    return failed;
}

static int
Check_CKKS_Logical_Operators(void)
{
    static const DSL_OPERATOR operators[] = {
        OPR_DSLCKKSENCODE, OPR_DSLCKKSADD, OPR_DSLCKKSSUB,
        OPR_DSLCKKSMUL, OPR_DSLCKKSROTATE, OPR_DSLCKKSRESCALE,
        OPR_DSLCKKSMODSWITCH, OPR_DSLCKKSRELIN,
        OPR_DSLCKKSBOOTSTRAP
    };
    static const char *stable_names[] = {
        "ckks.encode", "ckks.add", "ckks.sub", "ckks.mul",
        "ckks.rotate", "ckks.rescale", "ckks.modswitch",
        "ckks.relin", "ckks.bootstrap"
    };
    static const char *attribute_schemas[] = {
        "", "", "", "", "attr.signed_steps;attr.key_id",
        "attr.levels;attr.target_scale_bits", "attr.target_level",
        "attr.key_id", "attr.target_level;attr.reason;attr.key_id"
    };
    static const char *result_names[] = {
        "ckks_encoded", "ckks_added", "ckks_subtracted",
        "ckks_multiplied", "ckks_rotated", "ckks_rescaled",
        "ckks_modswitched", "ckks_relinearized", "ckks_refreshed"
    };
    DSL_BUILDER_OPERATOR_ATTRIBUTE rotate_attrs[2] = {
        { "attr.signed_steps", "-1" }, { "attr.key_id", "rotation_key" }
    };
    DSL_BUILDER_OPERATOR_ATTRIBUTE rescale_attrs[2] = {
        { "attr.levels", "1" }, { "attr.target_scale_bits", "56" }
    };
    DSL_BUILDER_OPERATOR_ATTRIBUTE modswitch_attr =
        { "attr.target_level", "17" };
    DSL_BUILDER_OPERATOR_ATTRIBUTE relin_attr =
        { "attr.key_id", "relin_key" };
    DSL_BUILDER_OPERATOR_ATTRIBUTE bootstrap_attrs[3] = {
        { "attr.target_level", "18" },
        { "attr.reason", "PRE_RELU_REFRESH" },
        { "attr.key_id", "bootstrap_key" }
    };
    const DSL_BUILDER_OPERATOR_ATTRIBUTE *attributes[] = {
        NULL, NULL, NULL, NULL, rotate_attrs, rescale_attrs,
        &modswitch_attr, &relin_attr, bootstrap_attrs
    };
    const UINT32 attribute_counts[] = { 0, 0, 0, 0, 2, 2, 1, 1, 3 };
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_VALUE values[11];
    DSL_BUILDER_VALUE kids[2];
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_DOMAIN_ID ckks_id;
    TY_IDX tensor_ty;
    UINT32 file_id;
    char diagnostic[4096];
    int failed = 0;

    if (!DSL_Builder_Begin_Program() ||
        DSL_Opcode_Register_CKKS_Domain() != 9)
        return 1;
    ckks_id = DSL_Domain_Find("ckks");
    if (ckks_id == DSL_DOMAIN_INVALID_ID ||
        (UINT32)OPR_DSLREMPART != 27 ||
        (UINT32)OPR_DSLCKKSADD != 28 ||
        (UINT32)OPR_DSLCKKSBOOTSTRAP != 36)
        return 1;
    for (UINT32 i = 0; i < 9; ++i) {
        DSL_OPERATOR_INFO info;
        if (!DSL_Operator_Get_Info_Version(operators[i], 1, &info) ||
            strcmp(info.stable_name, stable_names[i]) != 0 ||
            strcmp(info.attribute_schema, attribute_schemas[i]) != 0 ||
            info.nkids != (i == 0 || i >= 4 ? 1 : 2) ||
            info.shape_rule != DSL_SHAPE_RULE_OPAQUE ||
            info.effect_model != DSL_EFFECT_MODEL_PURE ||
            DSL_Operator_Get_Algebraic_Info(operators[i], 1, NULL) ||
            DSL_Operator_Get_Fusibility_Info(operators[i], 1, NULL) ||
            DSL_Operator_Find(stable_names[i], strlen(stable_names[i]), 1) !=
                operators[i] ||
            DSL_Opcode_Find(ckks_id, stable_names[i], 1) ==
                DSL_OPCODE_INVALID_ID) {
            fprintf(stderr, "CKKS logical operator contract changed: %s\n",
                    stable_names[i]);
            return 1;
        }
    }
    if (DSL_Operator_Find("ckks.add", strlen("ckks.add"), 2) !=
        OPR_DSLUNKNOWN)
        return 1;

    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 1;
    descriptor.type_core.logical_shape = "[2]";
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("ckks_roundtrip_tensor", MTYPE_To_TY(MTYPE_F4),
                     &descriptor);
    pu = DSL_Builder_Create_Minimal_PU("ckks_roundtrip");
    if (tensor_ty == TY_IDX_ZERO || pu == NULL)
        return 1;
    file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    values[0] = DSL_Builder_Create_Tensor_Constant
                    ("ckks_zero", tensor_ty, "float32", 1, "[2]",
                     "splat", "0");
    values[1] = DSL_Builder_Create_Tensor_Constant
                    ("ckks_one", tensor_ty, "float32", 1, "[2]",
                     "splat", "1");
    kids[0] = values[0];
    if (DSL_Builder_Create_Operator_With_Result
            (DSL_Opcode_Find(ckks_id, "ckks.rotate", 1), 1,
             kids, 1, rotate_attrs, 1, "missing_key", tensor_ty) != NULL ||
        DSL_Builder_Create_Operator_With_Result
            (DSL_Opcode_Find(ckks_id, "ckks.add", 1), 1,
             values, 2, rotate_attrs, 1, "extra_attribute", tensor_ty) !=
                NULL) {
        fprintf(stderr, "CKKS static attribute schema was not enforced\n");
        return 1;
    }
    for (UINT32 i = 0; i < 9; ++i) {
        DSL_OPCODE_ID id = DSL_Opcode_Find
                               (ckks_id, stable_names[i], 1);
        kids[0] = i == 0 ? values[0] : values[i + 1];
        kids[1] = values[1];
        values[i + 2] = DSL_Builder_Create_Operator_With_Result
                            (id, 1, kids, i == 0 || i >= 4 ? 1 : 2,
                             attributes[i], attribute_counts[i],
                             result_names[i], tensor_ty);
        if (values[i + 2] == NULL ||
            !DSL_WN_Is_Native(WN_kid0(values[i + 2])) ||
            DSL_WN_operator(WN_kid0(values[i + 2])) != operators[i]) {
            fprintf(stderr, "CKKS native expression was not created: %s\n",
                    stable_names[i]);
            return 1;
        }
    }
    for (UINT32 i = 0; i < 11; ++i) {
        DSL_BUILDER_SOURCE_POSITION position;
        memset(&position, 0, sizeof(position));
        position.file_id = file_id;
        position.line = __LINE__;
        position.column = 1;
        position.statement_begin = 1;
        if (values[i] == NULL || !DSL_Builder_Append_PU_Value(pu, values[i]) ||
            !DSL_Builder_Set_Value_Source_Position(values[i], &position)) {
            fprintf(stderr, "CKKS PU value/source registration failed: %u\n",
                    i);
            return 1;
        }
    }
    if (!DSL_IR_Image_Validate(stderr))
        failed = 1;
    memset(&verify, 0, sizeof(verify));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (!DSL_Builder_Verify_Program(&verify)) {
        fprintf(stderr, "CKKS builder gatekeeper failed: %s\n", diagnostic);
        failed = 1;
    }

    const char *artifact = getenv("OPEN64_DSL_CKKS_OPCODE_ARTIFACT");
    request.path = artifact == NULL || artifact[0] == '\0' ?
                   "ckks_opcode_roundtrip.B" : artifact;
    request.flags = 0;
    (void) unlink(request.path);
    if (!DSL_Builder_Finalize_Mapped_Image(&request) ||
        access(request.path, F_OK) != 0) {
        fprintf(stderr, "CKKS mapped-image finalization failed\n");
        failed = 1;
    }
    if (artifact == NULL || artifact[0] == '\0')
        (void) unlink(request.path);
    return failed;
}

static int
Check_Native_DSL_Node_Layout(void)
{
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;
    DSL_OPERATOR_INFO operator_info;
    WN *kids[2];
    WN *node;
    WN *assignment;
    TY_IDX tensor_ty;
    ST_IDX temp_st;
    int failed = 0;

    if (!DSL_Operator_Get_Info_Version(OPR_DSLADD, 1, &operator_info) ||
        operator_info.dsl_operator != OPR_DSLADD ||
        strcmp(operator_info.logical_name, "OPR_DSLADD") != 0 ||
        strcmp(operator_info.stable_name, "common.add") != 0 ||
        operator_info.version != 1 ||
        operator_info.category != DSL_OPCODE_CATEGORY_EXECUTABLE ||
        operator_info.level != DSL_OPCODE_LEVEL_2_NUMERIC ||
        operator_info.nkids != 2 ||
        operator_info.shape_rule != DSL_SHAPE_RULE_BROADCAST ||
        operator_info.effect_model != DSL_EFFECT_MODEL_PURE ||
        operator_info.lowering_model != DSL_LOWERING_MODEL_RUNTIME_CALL ||
        strcmp(operator_info.diagnostic_prefix, "DOPC_COMMON_ADD") != 0 ||
        strcmp(operator_info.attribute_schema,
               "attr.broadcast_rule") != 0 ||
        DSL_Operator_Find("common.add", strlen("common.add"), 1) !=
            OPR_DSLADD ||
        DSL_Operator_Find("common.add", strlen("common.add"), 2) !=
            OPR_DSLADD ||
        DSL_Operator_Get_Info(OPR_DSLUNKNOWN, NULL) ||
        strcmp(DSL_OPERATOR_name((DSL_OPERATOR)99),
               "OPR_DSLUNKNOWN") != 0) {
        fprintf(stderr, "logical DSL operator descriptor changed\n");
        failed = 1;
    }

    DSL_OPERATOR_INFO current_info;
    if (!DSL_Operator_Get_Info(OPR_DSLADD, &current_info) ||
        current_info.version != 2 || current_info.nkids != 2 ||
        current_info.effect_model != DSL_EFFECT_MODEL_PURE ||
        current_info.lowering_model != DSL_LOWERING_MODEL_MARKER_ONLY ||
        strcmp(current_info.attribute_schema, "attr.broadcast_rule;attr.integer_domain") != 0 ||
        (UINT32)OPR_DSLFILLLIKE != 48 || (UINT32)OPR_DSLABS != 49 ||
        (UINT32)OPR_DSLGATHER != 55) {
        fprintf(stderr, "Q1 additive source registry/version contract changed\n");
        failed = 1;
    }

    memset(&type_core, 0, sizeof(type_core));
    type_core.kind = "tensor";
    type_core.dtype = "int32";
    type_core.rank = 2;
    type_core.logical_shape = "[2,2]";

    tensor_ty = DSL_Builder_Create_Tensor_Type_Core
                    ("native_dsl_result_type", MTYPE_To_TY(MTYPE_I4),
                     &type_core);
    temp_st = DSL_Builder_Create_Tensor_Result_Symbol
                  ("native_dsl_temp", tensor_ty, SCLASS_AUTO, EXPORT_LOCAL);
    if (ST_IDX_index(temp_st) == 0) {
        fprintf(stderr, "native DSL result symbol was not created\n");
        failed = 1;
    }

    kids[0] = WN_Intconst(MTYPE_I4, 0);
    kids[1] = WN_Intconst(MTYPE_I4, 1);
    node = DSL_WN_Create_Native
               (OPR_DSLADD, 1, "attr.broadcast_rule=none", kids, 2);
    assignment = WN_CreateStid(OPR_STID, MTYPE_V, MTYPE_M, 0, temp_st,
                               tensor_ty, node);

#ifdef TARG_X8664
    if (OPR_ZDLBR != 147 || OPR_DSL != 148) {
        fprintf(stderr, "native DSL opcode renumbered an existing operator\n");
        failed = 1;
    }
#endif

    if (OPERATOR_nkids(OPR_DSL) != -1 ||
        !OPERATOR_is_expression(OPR_DSL) ||
        OPERATOR_is_stmt(OPR_DSL) ||
        OPERATOR_has_next_prev(OPR_DSL) ||
        OPERATOR_has_sym(OPR_DSL) ||
        !OPERATOR_has_offset(OPR_DSL) ||
        !OPERATOR_is_not_executable(OPR_DSL)) {
        fprintf(stderr, "native DSL operator properties changed\n");
        failed = 1;
    }

    if (node == NULL ||
        WN_operator(node) != OPR_DSL ||
        WN_operator(node) == OPR_COMMENT ||
        WN_operator(node) == OPR_EVAL ||
        !DSL_WN_Is_Native(node) ||
        DSL_WN_operator(node) != OPR_DSLADD ||
        strcmp(DSL_OPERATOR_name(DSL_WN_operator(node)),
               "OPR_DSLADD") != 0 ||
        DSL_WN_Opcode_Carrier_Kind(node) != DSL_OPCODE_CARRIER_NATIVE ||
        WN_rtype(node) != MTYPE_M ||
        WN_desc(node) != MTYPE_V ||
        WN_kid_count(node) != 2 ||
        WN_kid0(node) != kids[0] ||
        WN_kid1(node) != kids[1]) {
        fprintf(stderr, "native DSL WN layout changed\n");
        failed = 1;
    }

    FILE *dump = tmpfile();
    if (dump == NULL) {
        fprintf(stderr, "failed to create native DSL dump file\n");
        failed = 1;
    } else {
        char text[4096];
        size_t count;

        fdump_tree(dump, node);
        rewind(dump);
        count = fread(text, 1, sizeof(text) - 1, dump);
        text[count] = '\0';
        fclose(dump);

        if (strstr(text, "OPR_DSLADD") == NULL ||
            strstr(text, "version=1") == NULL ||
            strstr(text, "payload=attr.broadcast_rule=none") == NULL ||
            strstr(text, "OPR_DSL ") != NULL ||
            strstr(text, "MDSL ") != NULL ||
            strstr(text, "dsl_carrier=native") != NULL) {
            fprintf(stderr, "native DSL dump exposed escape representation\n");
            failed = 1;
        }
    }

    if (assignment == NULL ||
        WN_operator(assignment) != OPR_STID ||
        WN_st_idx(assignment) != temp_st ||
        WN_ty(assignment) != tensor_ty ||
        WN_kid0(assignment) != node) {
        fprintf(stderr, "native DSL expression assignment shape changed\n");
        failed = 1;
    }

    if (!DSL_Builder_Tensor_Has_Unique_Ownership(temp_st) ||
        ST_class(St_Table[temp_st]) != CLASS_VAR ||
        !ST_is_temp_var(St_Table[temp_st]) ||
        !TY_is_tensor_extension(ST_type(St_Table[temp_st])) ||
        !ST_tensor_attribute_is_bound
             (temp_st,
              TY_tensor_schema_key_name(TY_TENSOR_SCHEMA_NO_ALIAS)) ||
        strcmp(ST_tensor_attribute
                   (temp_st,
                    TY_tensor_schema_key_name(TY_TENSOR_SCHEMA_NO_ALIAS)),
               "true") != 0 ||
        ST_pt_to_unique_mem(St_Table[temp_st])) {
        fprintf(stderr, "native DSL result no-alias contract changed\n");
        failed = 1;
    }

    if (DSL_WN_Create_Native
            (OPR_DSLUNKNOWN, 1, NULL, NULL, 0) != NULL ||
        DSL_WN_Create_Native(OPR_DSLADD, 0, NULL, NULL, 0) != NULL ||
        DSL_WN_Create_Native(OPR_DSLADD, 65535, NULL, kids, 2) != NULL ||
        DSL_WN_Create_Native(OPR_DSLADD, 1, NULL, kids, 1) != NULL ||
        DSL_WN_Create_Native(OPR_DSLADD, 1, NULL, NULL, 1) != NULL) {
        fprintf(stderr, "native DSL WN accepted an invalid record\n");
        failed = 1;
    }

    return failed;
}

/* Build and inspect the common-op ingestion fixture, including logical image
 * checks, then seal restored legacy types and verify admission before output.
 */
static int
Check_Llama2_Common_Substrate(void)
{
    DSL_OPERATOR_INFO current_info;
    DSL_OPERATOR_INFO exact_info;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_DOMAIN_ID common_id;
    DSL_OPCODE_ID reshape_id;
    DSL_OPCODE_ID transpose_id;
    DSL_OPCODE_ID linear_v2_id;
    DSL_OPCODE_ID linear_v3_id;
    DSL_OPCODE_ID matmul_v2_id;
    DSL_OPCODE_ID output_v3_id;
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;
    DSL_BUILDER_VALUE values[10];
    UINT32 source_lines[10];
    DSL_BUILDER_VALUE kids[2];
    DSL_BUILDER_OPERATOR_ATTRIBUTE linear_attrs[4];
    DSL_BUILDER_OPERATOR_ATTRIBUTE reshape_attr;
    DSL_BUILDER_OPERATOR_ATTRIBUTE transpose_attr;
    DSL_BUILDER_OPERATOR_ATTRIBUTE matmul_attrs[4];
    DSL_BUILDER_OPERATOR_ATTRIBUTE output_attrs[3];
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    TY_IDX activation_ty;
    TY_IDX weight_ty;
    TY_IDX attention_ty;
    TY_IDX logits_ty;
    UINT32 file_id;
    char diagnostic[2048];
    int failed = 0;

    if (!DSL_Builder_Begin_Program())
        return 1;
    DSL_Opcode_Register_Common_Substrate();
    common_id = DSL_Domain_Find("common");
    reshape_id = DSL_Opcode_Find(common_id, "common.reshape", 1);
    transpose_id = DSL_Opcode_Find(common_id, "common.transpose", 1);
    linear_v2_id = DSL_Opcode_Find(common_id, "common.linear", 2);
    linear_v3_id = DSL_Opcode_Find(common_id, "common.linear", 3);
    matmul_v2_id = DSL_Opcode_Find(common_id, "common.matmul", 2);
    output_v3_id = DSL_Opcode_Find(common_id, "common.output_logits", 3);
    if (reshape_id == DSL_OPCODE_INVALID_ID ||
        transpose_id == DSL_OPCODE_INVALID_ID ||
        linear_v2_id == DSL_OPCODE_INVALID_ID ||
        linear_v3_id == DSL_OPCODE_INVALID_ID ||
        matmul_v2_id == DSL_OPCODE_INVALID_ID ||
        output_v3_id == DSL_OPCODE_INVALID_ID ||
        (UINT32)OPR_DSLRESHAPE != 14 ||
        (UINT32)OPR_DSLTRANSPOSE != 15 ||
        !DSL_Operator_Get_Info(OPR_DSLLINEAR, &current_info) ||
        current_info.version != 3 || current_info.nkids != 2 ||
        !DSL_Operator_Get_Info_Version(OPR_DSLLINEAR, 2, &exact_info) ||
        exact_info.version != 2 || exact_info.nkids != 3 ||
        !DSL_Operator_Get_Info_Version(OPR_DSLMATMUL, 1, &exact_info) ||
        exact_info.version != 1 ||
        !DSL_Operator_Get_Info_Version(OPR_DSLMATMUL, 2, &exact_info) ||
        exact_info.version != 2 ||
        !DSL_Operator_Get_Info_Version
             (OPR_DSLOUTPUTLOGITS, 2, &exact_info) ||
        !DSL_Operator_Get_Info_Version
             (OPR_DSLOUTPUTLOGITS, 3, &current_info) ||
        DSL_Operator_Get_Info_Version(OPR_DSLLINEAR, 1, NULL)) {
        fprintf(stderr, "item-23 exact operator schema lookup changed\n");
        return 1;
    }

    memset(&type_core, 0, sizeof(type_core));
    type_core.kind = "tensor";
    type_core.dtype = "float32";
    type_core.rank = 3;
    type_core.logical_shape = "[1,8,32]";
    activation_ty = DSL_Builder_Create_Tensor_Type_Core
                        ("llama_activation", MTYPE_To_TY(MTYPE_F4),
                         &type_core);
    type_core.rank = 2;
    type_core.logical_shape = "[64,32]";
    weight_ty = DSL_Builder_Create_Tensor_Type_Core
                    ("llama_weight", MTYPE_To_TY(MTYPE_F4), &type_core);
    type_core.rank = 4;
    type_core.logical_shape = "[1,4,8,8]";
    attention_ty = DSL_Builder_Create_Tensor_Type_Core
                       ("llama_attention", MTYPE_To_TY(MTYPE_F4),
                        &type_core);
    type_core.rank = 3;
    type_core.logical_shape = "[1,8,128]";
    logits_ty = DSL_Builder_Create_Tensor_Type_Core
                    ("llama_logits", MTYPE_To_TY(MTYPE_F4), &type_core);

    pu = DSL_Builder_Create_Minimal_PU("llama2_common_substrate");
    file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    source_lines[0] = __LINE__ + 1;
    values[0] = DSL_Builder_Create_Model_Input
                    ("llama_activation_input", activation_ty, 0);
    source_lines[1] = __LINE__ + 1;
    values[1] = DSL_Builder_Create_Tensor_Constant
                    ("llama_projection_weight", weight_ty, "float32", 2,
                     "[64,32]", "splat", "1");
    source_lines[2] = __LINE__ + 1;
    values[2] = DSL_Builder_Create_Model_Input
                    ("llama_query", attention_ty, 1);
    source_lines[3] = __LINE__ + 1;
    values[3] = DSL_Builder_Create_Model_Input
                    ("llama_key", attention_ty, 2);
    source_lines[4] = __LINE__ + 1;
    values[4] = DSL_Builder_Create_Model_Input
                    ("llama_logits_input", logits_ty, 3);

    linear_attrs[0].name = "attr.has_bias";
    linear_attrs[0].value = "false";
    linear_attrs[1].name = "attr.transpose_input";
    linear_attrs[1].value = "false";
    linear_attrs[2].name = "attr.transpose_weight";
    linear_attrs[2].value = "true";
    linear_attrs[3].name = "attr.weight_layout";
    linear_attrs[3].value = "OI";
    kids[0] = values[0];
    kids[1] = values[1];
    source_lines[5] = __LINE__ + 1;
    values[5] = DSL_Builder_Create_Operator
                    (linear_v3_id, 3, kids, 2, linear_attrs, 4);

    reshape_attr.name = "attr.target_shape";
    reshape_attr.value = "1,8,4,16";
    kids[0] = values[5];
    source_lines[6] = __LINE__ + 1;
    values[6] = DSL_Builder_Create_Operator
                    (reshape_id, 1, kids, 1, &reshape_attr, 1);

    transpose_attr.name = "attr.permutation";
    transpose_attr.value = "0,2,1,3";
    kids[0] = values[6];
    source_lines[7] = __LINE__ + 1;
    values[7] = DSL_Builder_Create_Operator
                    (transpose_id, 1, kids, 1, &transpose_attr, 1);

    matmul_attrs[0].name = "attr.transpose_kid0";
    matmul_attrs[0].value = "false";
    matmul_attrs[1].name = "attr.transpose_kid1";
    matmul_attrs[1].value = "true";
    matmul_attrs[2].name = "attr.batch_rule";
    matmul_attrs[2].value = "exact";
    matmul_attrs[3].name = "attr.accum_dtype";
    matmul_attrs[3].value = "float32";
    kids[0] = values[2];
    kids[1] = values[3];
    source_lines[8] = __LINE__ + 1;
    values[8] = DSL_Builder_Create_Operator
                    (matmul_v2_id, 2, kids, 2, matmul_attrs, 4);

    output_attrs[0].name = "attr.semantic";
    output_attrs[0].value = "token_logits";
    output_attrs[1].name = "attr.sequence_axis";
    output_attrs[1].value = "-2";
    output_attrs[2].name = "attr.vocabulary_axis";
    output_attrs[2].value = "-1";
    kids[0] = values[4];
    source_lines[9] = __LINE__ + 1;
    values[9] = DSL_Builder_Create_Operator
                    (output_v3_id, 3, kids, 1, output_attrs, 3);

    for (UINT32 i = 0; i < sizeof(values) / sizeof(values[0]); ++i) {
        if (values[i] == NULL || !DSL_Builder_Append_PU_Value(pu, values[i])) {
            fprintf(stderr, "item-23 builder rejected value %u\n", i);
            return 1;
        }
        DSL_BUILDER_SOURCE_POSITION position;
        memset(&position, 0, sizeof(position));
        position.file_id = file_id;
        position.line = source_lines[i];
        position.column = 1;
        position.statement_begin = 1;
        if (!DSL_Builder_Set_Value_Source_Position(values[i], &position)) {
            fprintf(stderr, "item-23 source position failed for value %u\n",
                    i);
            failed = 1;
        }
    }

    if (strcmp(TY_tensor_attribute
                   (DSL_Builder_Get_Value_Type(values[5]),
                    TY_TENSOR_SCHEMA_SHAPE), "[1,8,64]") != 0 ||
        strcmp(TY_tensor_attribute
                   (DSL_Builder_Get_Value_Type(values[6]),
                    TY_TENSOR_SCHEMA_SHAPE), "[1,8,4,16]") != 0 ||
        strcmp(TY_tensor_attribute
                   (DSL_Builder_Get_Value_Type(values[7]),
                    TY_TENSOR_SCHEMA_SHAPE), "[1,4,8,16]") != 0 ||
        strcmp(TY_tensor_attribute
                   (DSL_Builder_Get_Value_Type(values[8]),
                    TY_TENSOR_SCHEMA_SHAPE), "[1,4,8,8]") != 0 ||
        DSL_Builder_Get_Value_Type(values[9]) != logits_ty) {
        fprintf(stderr, "item-23 result descriptor inference changed\n");
        failed = 1;
    }

    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (!DSL_Builder_Verify_Program(&verify) || verify.error_count != 0) {
        fprintf(stderr, "item-23 gatekeeper rejected valid graph: %s\n",
                diagnostic);
        failed = 1;
    }

    TY_IDX transpose_result_ty = DSL_Builder_Get_Value_Type(values[7]);
    TY_tensor_bind_attribute
        (transpose_result_ty, TY_TENSOR_SCHEMA_SHAPE, "[1,8,4,16]");
    memset(&verify, 0, sizeof(verify));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (DSL_Builder_Verify_Program(&verify) || verify.error_count == 0) {
        fprintf(stderr, "item-23 gatekeeper accepted bad transpose result\n");
        failed = 1;
    }
    TY_tensor_bind_attribute
        (transpose_result_ty, TY_TENSOR_SCHEMA_SHAPE, "[1,4,8,16]");

    DSL_BUILDER_OPERATOR_ATTRIBUTE bad_reshape = reshape_attr;
    bad_reshape.value = "1,8,4,15";
    kids[0] = values[5];
    if (DSL_Builder_Create_Operator
            (reshape_id, 1, kids, 1, &bad_reshape, 1) != NULL) {
        fprintf(stderr, "item-23 builder accepted element-changing reshape\n");
        failed = 1;
    }

    DSL_BUILDER_OPERATOR_ATTRIBUTE bad_transpose = transpose_attr;
    bad_transpose.value = "0,2,2,3";
    kids[0] = values[6];
    if (DSL_Builder_Create_Operator
            (transpose_id, 1, kids, 1, &bad_transpose, 1) != NULL ||
        DSL_Builder_Create_Operator
            (linear_v2_id, 3, kids, 1, linear_attrs, 4) != NULL ||
        DSL_Builder_Create_Operator
            (output_v3_id, 3, kids, 1, output_attrs, 2) != NULL) {
        fprintf(stderr, "item-23 builder accepted a malformed schema\n");
        failed = 1;
    }

    FILE *image_dump = tmpfile();
    if (image_dump == NULL) {
        fprintf(stderr, "item-23 failed to create logical image dump\n");
        failed = 1;
    } else {
        char text[32768];
        size_t count;

        DSL_IR_Image_Print(image_dump);
        rewind(image_dump);
        count = fread(text, 1, sizeof(text) - 1, image_dump);
        text[count] = '\0';
        fclose(image_dump);
        if (strstr(text, "operator=OPR_DSLRESHAPE version=1") == NULL ||
            strstr(text, "operator=OPR_DSLTRANSPOSE version=1") == NULL ||
            strstr(text, "operator=OPR_DSLLINEAR version=3") == NULL ||
            strstr(text, "operator=OPR_DSLMATMUL version=2") == NULL ||
            strstr(text, "operator=OPR_DSLOUTPUTLOGITS version=3") == NULL ||
            strstr(text, "stable_name=common.reshape") == NULL ||
            strstr(text, "stable_name=common.transpose") == NULL ||
            strstr(text, "OPR_DSL ") != NULL ||
            strstr(text, "MDSL ") != NULL) {
            fprintf(stderr, "item-23 logical image dump changed\n");
            failed = 1;
        }
    }

    const char *artifact = getenv("OPEN64_DSL_LLAMA2_COMMON_ARTIFACT");
    request.path = artifact == NULL || artifact[0] == '\0' ?
                   "llama2_common_substrate.B" : artifact;
    request.flags = 0;
    (void) unlink(request.path);
    if (failed || !Verify_Builder_Program_For_Test(pu, TRUE) ||
        !DSL_Builder_Finalize_Mapped_Image(&request) ||
        access(request.path, F_OK) != 0) {
        fprintf(stderr, "item-23 mapped-image finalization failed\n");
        failed = 1;
    }
    if (artifact == NULL || artifact[0] == '\0')
        (void) unlink(request.path);

    return failed;
}

/* Exercise transformer expression construction and negative contracts in the
 * selected fixture PU, then seal restored types and gate mapped output.
 */
static int
Check_Llama2_Transformer_Expressions(void)
{
    DSL_BUILDER_TENSOR_TYPE_CORE core;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_DOMAIN_ID transformer_id;
    DSL_OPCODE_ID embedding_id;
    DSL_OPCODE_ID rms_id;
    DSL_OPCODE_ID rotary_id;
    DSL_OPCODE_ID attention_id;
    DSL_OPCODE_ID swiglu_id;
    DSL_BUILDER_VALUE values[16];
    UINT32 source_lines[16];
    DSL_BUILDER_VALUE kids[3];
    DSL_BUILDER_OPERATOR_ATTRIBUTE embedding_attrs[2];
    DSL_BUILDER_OPERATOR_ATTRIBUTE rms_attrs[3];
    DSL_BUILDER_OPERATOR_ATTRIBUTE rotary_attrs[6];
    DSL_BUILDER_OPERATOR_ATTRIBUTE attention_attrs[10];
    DSL_BUILDER_OPERATOR_ATTRIBUTE swiglu_attr;
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    TY_IDX token_ty;
    TY_IDX embedding_weight_ty;
    TY_IDX scale_ty;
    TY_IDX qkv_ty;
    TY_IDX rope_ty;
    TY_IDX swiglu_ty;
    UINT32 file_id;
    char diagnostic[4096];
    int failed = 0;

    if (!DSL_Builder_Begin_Program() ||
        DSL_Opcode_Register_Transformer_Domain() != 7)
        return 1;
    transformer_id = DSL_Domain_Find("transformer");
    embedding_id = DSL_Opcode_Find
                       (transformer_id, "transformer.token_embedding", 1);
    rms_id = DSL_Opcode_Find
                 (transformer_id, "transformer.rms_norm", 1);
    rotary_id = DSL_Opcode_Find
                    (transformer_id, "transformer.rotary_embedding", 1);
    attention_id = DSL_Opcode_Find
                       (transformer_id, "transformer.attention", 1);
    swiglu_id = DSL_Opcode_Find
                    (transformer_id, "transformer.swiglu", 1);
    if (transformer_id == DSL_DOMAIN_INVALID_ID ||
        embedding_id == DSL_OPCODE_INVALID_ID ||
        rms_id == DSL_OPCODE_INVALID_ID ||
        rotary_id == DSL_OPCODE_INVALID_ID ||
        attention_id == DSL_OPCODE_INVALID_ID ||
        swiglu_id == DSL_OPCODE_INVALID_ID ||
        (UINT32)OPR_DSLTOKENEMBEDDING != 16 ||
        (UINT32)OPR_DSLRMSNORM != 17 ||
        (UINT32)OPR_DSLROTARYEMBEDDING != 18 ||
        (UINT32)OPR_DSLATTENTION != 19 ||
        (UINT32)OPR_DSLSWIGLU != 20) {
        fprintf(stderr, "item-24 transformer registry changed\n");
        return 1;
    }

    memset(&core, 0, sizeof(core));
    core.kind = "tensor";
    core.dtype = "int64";
    core.rank = 2;
    core.logical_shape = "[1,8]";
    token_ty = DSL_Builder_Create_Tensor_Type_Core
                   ("llama_token_ids", MTYPE_To_TY(MTYPE_I8), &core);
    core.dtype = "float32";
    core.rank = 2;
    core.logical_shape = "[128,32]";
    embedding_weight_ty = DSL_Builder_Create_Tensor_Type_Core
                              ("llama_embedding_weight",
                               MTYPE_To_TY(MTYPE_F4), &core);
    core.rank = 1;
    core.logical_shape = "[32]";
    scale_ty = DSL_Builder_Create_Tensor_Type_Core
                   ("llama_rms_scale", MTYPE_To_TY(MTYPE_F4), &core);
    core.rank = 4;
    core.logical_shape = "[1,4,8,8]";
    qkv_ty = DSL_Builder_Create_Tensor_Type_Core
                 ("llama_qkv", MTYPE_To_TY(MTYPE_F4), &core);
    core.logical_shape = "[1,1,8,8]";
    rope_ty = DSL_Builder_Create_Tensor_Type_Core
                  ("llama_rope_table", MTYPE_To_TY(MTYPE_F4), &core);
    core.rank = 3;
    core.logical_shape = "[1,8,88]";
    swiglu_ty = DSL_Builder_Create_Tensor_Type_Core
                    ("llama_swiglu", MTYPE_To_TY(MTYPE_F4), &core);

    pu = DSL_Builder_Create_Minimal_PU("llama2_transformer_expressions");
    file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    source_lines[0] = __LINE__ + 1;
    values[0] = DSL_Builder_Create_Model_Input("token_ids", token_ty, 0);
    source_lines[1] = __LINE__ + 1;
    values[1] = DSL_Builder_Create_Tensor_Constant
                    ("embedding_weight", embedding_weight_ty, "float32", 2,
                     "[128,32]", "splat", "1");
    embedding_attrs[0].name = "attr.padding_idx";
    embedding_attrs[0].value = "none";
    embedding_attrs[1].name = "attr.bounds_policy";
    embedding_attrs[1].value = "runtime_check";
    kids[0] = values[0];
    kids[1] = values[1];
    source_lines[2] = __LINE__ + 1;
    values[2] = DSL_Builder_Create_Operator
                    (embedding_id, 1, kids, 2, embedding_attrs, 2);

    source_lines[3] = __LINE__ + 1;
    values[3] = DSL_Builder_Create_Tensor_Constant
                    ("rms_scale", scale_ty, "float32", 1, "[32]", "splat",
                     "1");
    rms_attrs[0].name = "attr.axis";
    rms_attrs[0].value = "-1";
    rms_attrs[1].name = "attr.epsilon";
    rms_attrs[1].value = "0.00001";
    rms_attrs[2].name = "attr.accum_dtype";
    rms_attrs[2].value = "float32";
    kids[0] = values[2];
    kids[1] = values[3];
    source_lines[4] = __LINE__ + 1;
    values[4] = DSL_Builder_Create_Operator
                    (rms_id, 1, kids, 2, rms_attrs, 3);

    source_lines[5] = __LINE__ + 1;
    values[5] = DSL_Builder_Create_Model_Input("query", qkv_ty, 1);
    source_lines[6] = __LINE__ + 1;
    values[6] = DSL_Builder_Create_Model_Input("key", qkv_ty, 2);
    source_lines[7] = __LINE__ + 1;
    values[7] = DSL_Builder_Create_Model_Input("value", qkv_ty, 3);
    source_lines[8] = __LINE__ + 1;
    values[8] = DSL_Builder_Create_Tensor_Constant
                    ("rope_cos", rope_ty, "float32", 4, "[1,1,8,8]",
                     "splat", "1");
    source_lines[9] = __LINE__ + 1;
    values[9] = DSL_Builder_Create_Tensor_Constant
                    ("rope_sin", rope_ty, "float32", 4, "[1,1,8,8]",
                     "splat", "0");
    rotary_attrs[0].name = "attr.head_layout";
    rotary_attrs[0].value = "BHSD";
    rotary_attrs[1].name = "attr.sequence_axis";
    rotary_attrs[1].value = "2";
    rotary_attrs[2].name = "attr.feature_axis";
    rotary_attrs[2].value = "3";
    rotary_attrs[3].name = "attr.pairing";
    rotary_attrs[3].value = "half_split";
    rotary_attrs[4].name = "attr.position_mode";
    rotary_attrs[4].value = "zero_based_static";
    rotary_attrs[5].name = "attr.position_offset";
    rotary_attrs[5].value = "0";
    kids[0] = values[5];
    kids[1] = values[8];
    kids[2] = values[9];
    source_lines[10] = __LINE__ + 1;
    values[10] = DSL_Builder_Create_Operator
                     (rotary_id, 1, kids, 3, rotary_attrs, 6);
    kids[0] = values[6];
    source_lines[11] = __LINE__ + 1;
    values[11] = DSL_Builder_Create_Operator
                     (rotary_id, 1, kids, 3, rotary_attrs, 6);

    attention_attrs[0].name = "attr.execution_mode";
    attention_attrs[0].value = "full_sequence";
    attention_attrs[1].name = "attr.mask_mode";
    attention_attrs[1].value = "causal";
    attention_attrs[2].name = "attr.head_layout";
    attention_attrs[2].value = "BHSD";
    attention_attrs[3].name = "attr.query_heads";
    attention_attrs[3].value = "4";
    attention_attrs[4].name = "attr.kv_heads";
    attention_attrs[4].value = "4";
    attention_attrs[5].name = "attr.head_dim";
    attention_attrs[5].value = "8";
    attention_attrs[6].name = "attr.scale_mode";
    attention_attrs[6].value = "inverse_sqrt_head_dim";
    attention_attrs[7].name = "attr.softmax_axis";
    attention_attrs[7].value = "-1";
    attention_attrs[8].name = "attr.softmax_accum_dtype";
    attention_attrs[8].value = "float32";
    attention_attrs[9].name = "attr.cache_mode";
    attention_attrs[9].value = "none";
    kids[0] = values[10];
    kids[1] = values[11];
    kids[2] = values[7];
    source_lines[12] = __LINE__ + 1;
    values[12] = DSL_Builder_Create_Operator
                     (attention_id, 1, kids, 3, attention_attrs, 10);

    source_lines[13] = __LINE__ + 1;
    values[13] = DSL_Builder_Create_Model_Input("gate_projection", swiglu_ty,
                                                4);
    source_lines[14] = __LINE__ + 1;
    values[14] = DSL_Builder_Create_Model_Input("up_projection", swiglu_ty,
                                                5);
    swiglu_attr.name = "attr.activation";
    swiglu_attr.value = "silu";
    kids[0] = values[13];
    kids[1] = values[14];
    source_lines[15] = __LINE__ + 1;
    values[15] = DSL_Builder_Create_Operator
                     (swiglu_id, 1, kids, 2, &swiglu_attr, 1);

    for (UINT32 i = 0; i < sizeof(values) / sizeof(values[0]); ++i) {
        if (values[i] == NULL || !DSL_Builder_Append_PU_Value(pu, values[i])) {
            fprintf(stderr, "item-24 builder rejected value %u\n", i);
            return 1;
        }
        DSL_BUILDER_SOURCE_POSITION position;
        memset(&position, 0, sizeof(position));
        position.file_id = file_id;
        position.line = source_lines[i];
        position.column = 1;
        position.statement_begin = 1;
        if (!DSL_Builder_Set_Value_Source_Position(values[i], &position))
            failed = 1;
    }

    if (strcmp(TY_tensor_attribute
                   (DSL_Builder_Get_Value_Type(values[2]),
                    TY_TENSOR_SCHEMA_SHAPE), "[1,8,32]") != 0 ||
        DSL_Builder_Get_Value_Type(values[4]) == TY_IDX_ZERO ||
        strcmp(TY_tensor_attribute
                   (DSL_Builder_Get_Value_Type(values[12]),
                    TY_TENSOR_SCHEMA_SHAPE), "[1,4,8,8]") != 0 ||
        strcmp(TY_tensor_attribute
                   (DSL_Builder_Get_Value_Type(values[15]),
                    TY_TENSOR_SCHEMA_SHAPE), "[1,8,88]") != 0) {
        fprintf(stderr, "item-24 transformer result inference changed\n");
        failed = 1;
    }

    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (!DSL_Builder_Verify_Program(&verify) || verify.error_count != 0) {
        fprintf(stderr, "item-24 gatekeeper rejected valid graph: %s\n",
                diagnostic);
        failed = 1;
    }

    TY_IDX attention_result_ty = DSL_Builder_Get_Value_Type(values[12]);
    TY_tensor_bind_attribute
        (attention_result_ty, TY_TENSOR_SCHEMA_SHAPE, "[1,4,8,7]");
    memset(&verify, 0, sizeof(verify));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (DSL_Builder_Verify_Program(&verify) || verify.error_count == 0) {
        fprintf(stderr, "item-24 gatekeeper accepted bad attention result\n");
        failed = 1;
    }
    TY_tensor_bind_attribute
        (attention_result_ty, TY_TENSOR_SCHEMA_SHAPE, "[1,4,8,8]");

    DSL_BUILDER_OPERATOR_ATTRIBUTE bad_attention[10];
    memcpy(bad_attention, attention_attrs, sizeof(bad_attention));
    bad_attention[4].value = "2";
    kids[0] = values[10];
    kids[1] = values[11];
    kids[2] = values[7];
    if (DSL_Builder_Create_Operator
            (attention_id, 1, kids, 3, bad_attention, 10) != NULL) {
        fprintf(stderr, "item-24 builder accepted grouped-query attention\n");
        failed = 1;
    }
    bad_attention[4].value = "4";
    bad_attention[9].value = "static";
    if (DSL_Builder_Create_Operator
            (attention_id, 1, kids, 3, bad_attention, 10) != NULL) {
        fprintf(stderr, "item-24 builder accepted cache state\n");
        failed = 1;
    }
    DSL_BUILDER_OPERATOR_ATTRIBUTE bad_rms[3];
    memcpy(bad_rms, rms_attrs, sizeof(bad_rms));
    bad_rms[1].value = "0";
    kids[0] = values[2];
    kids[1] = values[3];
    if (DSL_Builder_Create_Operator
            (rms_id, 1, kids, 2, bad_rms, 3) != NULL) {
        fprintf(stderr, "item-24 builder accepted zero RMS epsilon\n");
        failed = 1;
    }
    DSL_BUILDER_OPERATOR_ATTRIBUTE bad_embedding[2];
    memcpy(bad_embedding, embedding_attrs, sizeof(bad_embedding));
    bad_embedding[1].value = "none";
    kids[0] = values[0];
    kids[1] = values[1];
    if (DSL_Builder_Create_Operator
            (embedding_id, 1, kids, 2, bad_embedding, 2) != NULL) {
        fprintf(stderr, "item-24 builder accepted missing bounds guard\n");
        failed = 1;
    }
    DSL_BUILDER_OPERATOR_ATTRIBUTE bad_rotary[6];
    memcpy(bad_rotary, rotary_attrs, sizeof(bad_rotary));
    bad_rotary[3].value = "interleaved";
    kids[0] = values[5];
    kids[1] = values[8];
    kids[2] = values[9];
    if (DSL_Builder_Create_Operator
            (rotary_id, 1, kids, 3, bad_rotary, 6) != NULL) {
        fprintf(stderr, "item-24 builder accepted unsupported RoPE pairing\n");
        failed = 1;
    }
    DSL_BUILDER_OPERATOR_ATTRIBUTE bad_swiglu = swiglu_attr;
    bad_swiglu.value = "relu";
    kids[0] = values[13];
    kids[1] = values[14];
    if (DSL_Builder_Create_Operator
            (swiglu_id, 1, kids, 2, &bad_swiglu, 1) != NULL) {
        fprintf(stderr, "item-24 builder accepted non-SiLU activation\n");
        failed = 1;
    }

    FILE *image_dump = tmpfile();
    if (image_dump == NULL) {
        failed = 1;
    } else {
        char text[65536];
        DSL_IR_Image_Print(image_dump);
        rewind(image_dump);
        size_t count = fread(text, 1, sizeof(text) - 1, image_dump);
        text[count] = '\0';
        fclose(image_dump);
        if (strstr(text, "operator=OPR_DSLTOKENEMBEDDING version=1") == NULL ||
            strstr(text, "operator=OPR_DSLRMSNORM version=1") == NULL ||
            strstr(text, "operator=OPR_DSLROTARYEMBEDDING version=1") == NULL ||
            strstr(text, "operator=OPR_DSLATTENTION version=1") == NULL ||
            strstr(text, "operator=OPR_DSLSWIGLU version=1") == NULL ||
            strstr(text, "OPR_DSL ") != NULL || strstr(text, "MDSL ") != NULL) {
            fprintf(stderr, "item-24 logical image dump changed\n");
            failed = 1;
        }
    }

    const char *artifact =
        getenv("OPEN64_DSL_LLAMA2_TRANSFORMER_ARTIFACT");
    request.path = artifact == NULL || artifact[0] == '\0' ?
                   "llama2_transformer_expressions.B" : artifact;
    request.flags = 0;
    (void) unlink(request.path);
    if (failed || !Verify_Builder_Program_For_Test(pu, TRUE) ||
        !DSL_Builder_Finalize_Mapped_Image(&request) ||
        access(request.path, F_OK) != 0) {
        fprintf(stderr, "item-24 mapped-image finalization failed\n");
        failed = 1;
    }
    if (artifact == NULL || artifact[0] == '\0')
        (void) unlink(request.path);
    return failed;
}

/* Exercise transformer REGION contracts and malformed cases, restoring then
 * sealing fixture types before admission and mapped output. Source positions
 * identify this actual C++ producer, not a nonexistent Python placeholder.
 */
static int
Check_Llama2_Transformer_Regions(void)
{
    DSL_BUILDER_TENSOR_TYPE_CORE core;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_REGION prefill;
    DSL_BUILDER_REGION decoder;
    DSL_BUILDER_VALUE external[10];
    DSL_BUILDER_EXTERNAL_TENSOR_REFERENCE references[9];
    DSL_BUILDER_VALUE decoder_values[19];
    DSL_BUILDER_VALUE prefill_values[4];
    DSL_BUILDER_VALUE kids[3];
    DSL_BUILDER_OPERATOR_ATTRIBUTE linear_attrs[4] = {
        { "attr.has_bias", "false" },
        { "attr.transpose_input", "false" },
        { "attr.transpose_weight", "true" },
        { "attr.weight_layout", "OI" }
    };
    DSL_BUILDER_OPERATOR_ATTRIBUTE rms_attrs[3] = {
        { "attr.axis", "-1" },
        { "attr.epsilon", "0.00001" },
        { "attr.accum_dtype", "float32" }
    };
    DSL_BUILDER_OPERATOR_ATTRIBUTE reshape_head =
        { "attr.target_shape", "1,8,4,8" };
    DSL_BUILDER_OPERATOR_ATTRIBUTE reshape_hidden =
        { "attr.target_shape", "1,8,32" };
    DSL_BUILDER_OPERATOR_ATTRIBUTE transpose_head =
        { "attr.permutation", "0,2,1,3" };
    DSL_BUILDER_OPERATOR_ATTRIBUTE rotary_attrs[6] = {
        { "attr.head_layout", "BHSD" },
        { "attr.sequence_axis", "2" },
        { "attr.feature_axis", "3" },
        { "attr.pairing", "half_split" },
        { "attr.position_mode", "zero_based_static" },
        { "attr.position_offset", "0" }
    };
    DSL_BUILDER_OPERATOR_ATTRIBUTE attention_attrs[10] = {
        { "attr.execution_mode", "full_sequence" },
        { "attr.mask_mode", "causal" },
        { "attr.head_layout", "BHSD" },
        { "attr.query_heads", "4" },
        { "attr.kv_heads", "4" },
        { "attr.head_dim", "8" },
        { "attr.scale_mode", "inverse_sqrt_head_dim" },
        { "attr.softmax_axis", "-1" },
        { "attr.softmax_accum_dtype", "float32" },
        { "attr.cache_mode", "none" }
    };
    DSL_BUILDER_OPERATOR_ATTRIBUTE residual_attrs[3] = {
        { "attr.broadcast_rule", "none" },
        { "attr.shape_check", "exact" },
        { "attr.residual_path", "true" }
    };
    DSL_BUILDER_OPERATOR_ATTRIBUTE swiglu_attr =
        { "attr.activation", "silu" };
    DSL_BUILDER_OPERATOR_ATTRIBUTE embedding_attrs[2] = {
        { "attr.padding_idx", "none" },
        { "attr.bounds_policy", "runtime_check" }
    };
    DSL_BUILDER_OPERATOR_ATTRIBUTE output_attrs[3] = {
        { "attr.semantic", "token_logits" },
        { "attr.sequence_axis", "-2" },
        { "attr.vocabulary_axis", "-1" }
    };
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_DOMAIN_ID common_id;
    DSL_DOMAIN_ID transformer_id;
    DSL_OPCODE_ID linear;
    DSL_OPCODE_ID reshape;
    DSL_OPCODE_ID transpose;
    DSL_OPCODE_ID residual;
    DSL_OPCODE_ID output;
    DSL_OPCODE_ID embedding;
    DSL_OPCODE_ID rms;
    DSL_OPCODE_ID rotary;
    DSL_OPCODE_ID attention;
    DSL_OPCODE_ID swiglu;
    TY_IDX token_ty;
    TY_IDX hidden_ty;
    TY_IDX embedding_weight_ty;
    TY_IDX hidden_weight_ty;
    TY_IDX scale_ty;
    TY_IDX rope_ty;
    TY_IDX gate_weight_ty;
    TY_IDX down_weight_ty;
    TY_IDX logits_weight_ty;
    UINT32 file_id;
    char diagnostic[8192];
    int failed = 0;

    if (!DSL_Builder_Begin_Program())
        return 1;
    DSL_Opcode_Register_Common_Substrate();
    DSL_Opcode_Register_Transformer_Domain();
    common_id = DSL_Domain_Find("common");
    transformer_id = DSL_Domain_Find("transformer");
    linear = DSL_Opcode_Find(common_id, "common.linear", 3);
    reshape = DSL_Opcode_Find(common_id, "common.reshape", 1);
    transpose = DSL_Opcode_Find(common_id, "common.transpose", 1);
    residual = DSL_Opcode_Find(common_id, "common.residual_add", 2);
    output = DSL_Opcode_Find(common_id, "common.output_logits", 3);
    embedding = DSL_Opcode_Find
                    (transformer_id, "transformer.token_embedding", 1);
    rms = DSL_Opcode_Find(transformer_id, "transformer.rms_norm", 1);
    rotary = DSL_Opcode_Find
                 (transformer_id, "transformer.rotary_embedding", 1);
    attention = DSL_Opcode_Find
                   (transformer_id, "transformer.attention", 1);
    swiglu = DSL_Opcode_Find(transformer_id, "transformer.swiglu", 1);
    if (linear == DSL_OPCODE_INVALID_ID ||
        reshape == DSL_OPCODE_INVALID_ID ||
        transpose == DSL_OPCODE_INVALID_ID ||
        residual == DSL_OPCODE_INVALID_ID ||
        output == DSL_OPCODE_INVALID_ID ||
        embedding == DSL_OPCODE_INVALID_ID ||
        rms == DSL_OPCODE_INVALID_ID || rotary == DSL_OPCODE_INVALID_ID ||
        attention == DSL_OPCODE_INVALID_ID ||
        swiglu == DSL_OPCODE_INVALID_ID)
        return 1;

    memset(&core, 0, sizeof(core));
    core.kind = "tensor";
    core.dtype = "int64";
    core.rank = 2;
    core.logical_shape = "[1,8]";
    token_ty = DSL_Builder_Create_Tensor_Type_Core
                   ("region_token", MTYPE_To_TY(MTYPE_I8), &core);
    core.dtype = "float32";
    core.rank = 3;
    core.logical_shape = "[1,8,32]";
    hidden_ty = DSL_Builder_Create_Tensor_Type_Core
                    ("region_hidden", MTYPE_To_TY(MTYPE_F4), &core);
    core.rank = 2;
    core.logical_shape = "[128,32]";
    embedding_weight_ty = DSL_Builder_Create_Tensor_Type_Core
                              ("region_embedding_weight",
                               MTYPE_To_TY(MTYPE_F4), &core);
    core.logical_shape = "[32,32]";
    hidden_weight_ty = DSL_Builder_Create_Tensor_Type_Core
                           ("region_hidden_weight",
                            MTYPE_To_TY(MTYPE_F4), &core);
    core.rank = 1;
    core.logical_shape = "[32]";
    scale_ty = DSL_Builder_Create_Tensor_Type_Core
                   ("region_scale", MTYPE_To_TY(MTYPE_F4), &core);
    core.rank = 4;
    core.logical_shape = "[1,1,8,8]";
    rope_ty = DSL_Builder_Create_Tensor_Type_Core
                  ("region_rope", MTYPE_To_TY(MTYPE_F4), &core);
    core.rank = 2;
    core.logical_shape = "[88,32]";
    gate_weight_ty = DSL_Builder_Create_Tensor_Type_Core
                         ("region_gate_weight", MTYPE_To_TY(MTYPE_F4),
                          &core);
    core.logical_shape = "[32,88]";
    down_weight_ty = DSL_Builder_Create_Tensor_Type_Core
                         ("region_down_weight", MTYPE_To_TY(MTYPE_F4),
                          &core);
    core.logical_shape = "[128,32]";
    logits_weight_ty = DSL_Builder_Create_Tensor_Type_Core
                           ("region_logits_weight", MTYPE_To_TY(MTYPE_F4),
                            &core);
    if (token_ty == TY_IDX_ZERO || hidden_ty == TY_IDX_ZERO ||
        embedding_weight_ty == TY_IDX_ZERO ||
        hidden_weight_ty == TY_IDX_ZERO || scale_ty == TY_IDX_ZERO ||
        rope_ty == TY_IDX_ZERO || gate_weight_ty == TY_IDX_ZERO ||
        down_weight_ty == TY_IDX_ZERO || logits_weight_ty == TY_IDX_ZERO)
        return 1;

    pu = DSL_Builder_Create_Minimal_PU("llama2_transformer_regions");
    file_id = DSL_Builder_Register_Source_File
                  (pu, __FILE__);
    external[0] = DSL_Builder_Create_Model_Input("tokens", token_ty, 0);
    const char *tensor_keys[9] = {
        "tok_embeddings.weight", "layers.0.attention_norm.weight",
        "layers.0.attention.wq.weight", "rope.cos", "rope.sin",
        "layers.0.feed_forward.w1.weight",
        "layers.0.feed_forward.w3.weight",
        "layers.0.feed_forward.w2.weight", "output.weight"
    };
    const UINT64 byte_offsets[9] = {
        0, 16384, 16512, 20608, 20864, 21120, 32384, 43648, 54912
    };
    const UINT64 byte_lengths[9] = {
        16384, 128, 4096, 256, 256, 11264, 11264, 11264, 16384
    };
    const char *external_names[9] = {
        "embedding_weight", "rms_scale", "hidden_weight", "rope_cos",
        "rope_sin", "gate_weight", "up_weight", "down_weight",
        "logits_weight"
    };
    TY_IDX external_types[9] = {
        embedding_weight_ty, scale_ty, hidden_weight_ty, rope_ty, rope_ty,
        gate_weight_ty, gate_weight_ty, down_weight_ty, logits_weight_ty
    };
    for (UINT32 i = 0; i < 9; ++i) {
        TY_tensor_bind_attribute
            (external_types[i], TY_TENSOR_SCHEMA_LAYOUT, "row_major");
        TY_tensor_bind_attribute
            (external_types[i], TY_TENSOR_SCHEMA_PLACEMENT, "side_file");
        TY_tensor_bind_attribute
            (external_types[i], TY_TENSOR_SCHEMA_MEMORY, "external_data");
        references[i].storage_format = "safetensors";
        references[i].side_file = "llama2.safetensors";
        references[i].tensor_key = tensor_keys[i];
        references[i].byte_offset = byte_offsets[i];
        references[i].byte_length = byte_lengths[i];
        references[i].checksum = "";
        external[i + 1] = DSL_Builder_Create_External_Tensor_Constant
                              (external_names[i], external_types[i],
                               &references[i]);
        DSL_IR_EXTERNAL_TENSOR_REFERENCE observed;
        if (external[i + 1] == NULL ||
            !DSL_IR_Image_Get_External_Tensor_Reference
                 (PU_Info_proc_sym(pu),
                  DSL_Builder_Get_Value_Image_Id(external[i + 1]),
                  &observed) ||
            observed.tensor_tcon != TCON_IDX_ZERO) {
            fprintf(stderr, "checksum-free external reference changed\n");
            return 1;
        }
    }
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.column = 1;
    position.statement_begin = 1;
    for (UINT32 i = 0; i < 10; ++i) {
        position.line = __LINE__ + 1;
        if (external[i] == NULL ||
            !DSL_Builder_Set_Value_Source_Position(external[i], &position) ||
            !DSL_Builder_Append_PU_Value(pu, external[i]))
            return 1;
    }

    prefill = DSL_Builder_Create_Region
                  (pu, NULL, "transformer.prefill", 1);
    decoder = DSL_Builder_Create_Region
                  (pu, prefill, "transformer.decoder_layer", 1);
    position.line = __LINE__ + 1;
    position.basic_block_begin = 1;
    if (prefill == NULL || decoder == NULL ||
        !DSL_Builder_Set_Region_Source_Position(prefill, &position) ||
        !DSL_Builder_Set_Region_Metadata
             (prefill, "module_path", "TinyLlama.forward"))
        return 1;
    position.line = __LINE__ + 1;
    if (!DSL_Builder_Set_Region_Source_Position(decoder, &position) ||
        !DSL_Builder_Set_Region_Metadata
             (decoder, "module_path", "layers.0") ||
        !DSL_Builder_Set_Region_Metadata(decoder, "layer_ordinal", "0"))
        return 1;

    kids[0] = external[0];
    kids[1] = external[1];
    prefill_values[0] = DSL_Builder_Create_Operator
                            (embedding, 1, kids, 2, embedding_attrs, 2);
    if (prefill_values[0] == NULL)
        return 1;
    TY_IDX embedding_result_ty =
        DSL_Builder_Get_Value_Type(prefill_values[0]);
    const char *embedding_placement = TY_tensor_attribute
        (embedding_result_ty, TY_TENSOR_SCHEMA_PLACEMENT);
    const char *embedding_memory = TY_tensor_attribute
        (embedding_result_ty, TY_TENSOR_SCHEMA_MEMORY);
    if ((embedding_placement != NULL &&
         strcmp(embedding_placement, "side_file") == 0) ||
        (embedding_memory != NULL &&
         strcmp(embedding_memory, "external_data") == 0)) {
        fprintf(stderr, "item-26 external storage escaped into activation\n");
        return 1;
    }
    kids[0] = prefill_values[0];
    kids[1] = external[2];
    decoder_values[0] = DSL_Builder_Create_Operator
                            (rms, 1, kids, 2, rms_attrs, 3);
    for (UINT32 i = 1; i <= 3; ++i) {
        kids[0] = decoder_values[0];
        kids[1] = external[3];
        decoder_values[i] = DSL_Builder_Create_Operator
                                (linear, 3, kids, 2, linear_attrs, 4);
    }
    kids[0] = decoder_values[1];
    decoder_values[4] = DSL_Builder_Create_Operator
                            (reshape, 1, kids, 1, &reshape_head, 1);
    kids[0] = decoder_values[4];
    decoder_values[5] = DSL_Builder_Create_Operator
                            (transpose, 1, kids, 1, &transpose_head, 1);
    kids[0] = decoder_values[5];
    kids[1] = external[4];
    kids[2] = external[5];
    decoder_values[6] = DSL_Builder_Create_Operator
                            (rotary, 1, kids, 3, rotary_attrs, 6);
    decoder_values[7] = DSL_Builder_Create_Operator
                            (rotary, 1, kids, 3, rotary_attrs, 6);
    kids[0] = decoder_values[6];
    kids[1] = decoder_values[7];
    kids[2] = decoder_values[5];
    decoder_values[8] = DSL_Builder_Create_Operator
                            (attention, 1, kids, 3, attention_attrs, 10);
    kids[0] = decoder_values[8];
    decoder_values[9] = DSL_Builder_Create_Operator
                            (transpose, 1, kids, 1, &transpose_head, 1);
    kids[0] = decoder_values[9];
    decoder_values[10] = DSL_Builder_Create_Operator
                             (reshape, 1, kids, 1, &reshape_hidden, 1);
    kids[0] = decoder_values[10];
    kids[1] = external[3];
    decoder_values[11] = DSL_Builder_Create_Operator
                             (linear, 3, kids, 2, linear_attrs, 4);
    kids[0] = prefill_values[0];
    kids[1] = decoder_values[11];
    decoder_values[12] = DSL_Builder_Create_Operator
                             (residual, 2, kids, 2, residual_attrs, 3);
    kids[0] = decoder_values[12];
    kids[1] = external[2];
    decoder_values[13] = DSL_Builder_Create_Operator
                             (rms, 1, kids, 2, rms_attrs, 3);
    kids[0] = decoder_values[13];
    kids[1] = external[6];
    decoder_values[14] = DSL_Builder_Create_Operator
                             (linear, 3, kids, 2, linear_attrs, 4);
    kids[1] = external[7];
    decoder_values[15] = DSL_Builder_Create_Operator
                             (linear, 3, kids, 2, linear_attrs, 4);
    kids[0] = decoder_values[14];
    kids[1] = decoder_values[15];
    decoder_values[16] = DSL_Builder_Create_Operator
                             (swiglu, 1, kids, 2, &swiglu_attr, 1);
    kids[0] = decoder_values[16];
    kids[1] = external[8];
    decoder_values[17] = DSL_Builder_Create_Operator
                             (linear, 3, kids, 2, linear_attrs, 4);
    kids[0] = decoder_values[12];
    kids[1] = decoder_values[17];
    decoder_values[18] = DSL_Builder_Create_Operator
                             (residual, 2, kids, 2, residual_attrs, 3);
    kids[0] = decoder_values[18];
    kids[1] = external[2];
    prefill_values[1] = DSL_Builder_Create_Operator
                            (rms, 1, kids, 2, rms_attrs, 3);
    kids[0] = prefill_values[1];
    kids[1] = external[9];
    prefill_values[2] = DSL_Builder_Create_Operator
                            (linear, 3, kids, 2, linear_attrs, 4);
    kids[0] = prefill_values[2];
    prefill_values[3] = DSL_Builder_Create_Operator
                            (output, 3, kids, 1, output_attrs, 3);

    position.basic_block_begin = 0;
    position.line = __LINE__ + 1;
    if (prefill_values[0] == NULL ||
        !DSL_Builder_Set_Value_Source_Position(prefill_values[0], &position) ||
        !DSL_Builder_Append_Region_Value(prefill, prefill_values[0]))
        return 1;
    for (UINT32 i = 0; i < 19; ++i) {
        position.line = __LINE__ + 1;
        if (decoder_values[i] == NULL ||
            !DSL_Builder_Set_Value_Source_Position
                 (decoder_values[i], &position) ||
            !DSL_Builder_Append_Region_Value(decoder, decoder_values[i]))
            return 1;
    }
    if (!DSL_Builder_Append_Child_Region(prefill, decoder))
        return 1;
    for (UINT32 i = 1; i < 4; ++i) {
        position.line = __LINE__ + 1;
        if (prefill_values[i] == NULL ||
            !DSL_Builder_Set_Value_Source_Position
                 (prefill_values[i], &position) ||
            !DSL_Builder_Append_Region_Value(prefill, prefill_values[i]))
            return 1;
    }

    DSL_BUILDER_VALUE decoder_inputs[8] = {
        prefill_values[0], external[2], external[3], external[4],
        external[5], external[6], external[7], external[8]
    };
    for (UINT32 i = 0; i < 8; ++i) {
        if (!DSL_Builder_Declare_Region_Value
                 (decoder, decoder_inputs[i], DSL_REGION_VALUE_INPUT,
                  i, 0))
            return 1;
    }
    if (!DSL_Builder_Declare_Region_Value
             (decoder, decoder_values[18],
              DSL_REGION_VALUE_OUTPUT | DSL_REGION_VALUE_RESULT, 0, 0))
        return 1;
    for (UINT32 i = 0; i < 10; ++i) {
        if (!DSL_Builder_Declare_Region_Value
                 (prefill, external[i], DSL_REGION_VALUE_INPUT, i, 0))
            return 1;
    }
    if (!DSL_Builder_Declare_Region_Value
             (prefill, prefill_values[3],
              DSL_REGION_VALUE_OUTPUT | DSL_REGION_VALUE_RESULT, 0, 0) ||
        !DSL_Builder_Append_PU_Region(pu, prefill))
        return 1;

    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (!DSL_Builder_Verify_Program(&verify) || verify.error_count != 0) {
        fprintf(stderr, "item-25 verifier rejected valid prefill: %s\n",
                diagnostic);
        failed = 1;
    }

    ST_IDX result_st =
        DSL_Builder_Get_Value_Result_Symbol(prefill_values[3]);
    ST_tensor_bind_attribute
        (result_st, TY_tensor_schema_key_name(TY_TENSOR_SCHEMA_NO_ALIAS),
         "false");
    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (DSL_Builder_Verify_Program(&verify) || verify.error_count == 0 ||
        strstr(diagnostic, "DOPC_LLAMA_TOPOLOGY") == NULL) {
        fprintf(stderr, "item-25 verifier accepted aliased region result\n");
        failed = 1;
    }
    ST_tensor_bind_attribute
        (result_st, TY_tensor_schema_key_name(TY_TENSOR_SCHEMA_NO_ALIAS),
         "true");
    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (!DSL_Builder_Verify_Program(&verify) || verify.error_count != 0) {
        fprintf(stderr, "item-25 verifier did not accept restored result: "
                "%s\n", diagnostic);
        failed = 1;
    }

    WN *decoder_body = WN_region_body(DSL_Region_WN(decoder));
    WN *first_decoder_value = WN_first(decoder_body);
    WN *second_decoder_value = WN_next(first_decoder_value);
    WN_EXTRACT_FromBlock(decoder_body, first_decoder_value);
    WN_INSERT_BlockAfter
        (decoder_body, second_decoder_value, first_decoder_value);
    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (DSL_Builder_Verify_Program(&verify) || verify.error_count == 0 ||
        strstr(diagnostic, "DOPC_LLAMA_TOPOLOGY") == NULL) {
        fprintf(stderr, "item-25 verifier accepted reordered decoder body\n");
        failed = 1;
    }
    WN_EXTRACT_FromBlock(decoder_body, first_decoder_value);
    WN_INSERT_BlockFirst(decoder_body, first_decoder_value);
    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (!DSL_Builder_Verify_Program(&verify) || verify.error_count != 0) {
        fprintf(stderr, "item-25 verifier did not accept restored topology: "
                "%s\n", diagnostic);
        failed = 1;
    }

    FILE *dump = tmpfile();
    if (dump == NULL) {
        failed = 1;
    } else {
        char text[16384];
        DSL_Region_Print_PU(dump, pu);
        rewind(dump);
        size_t count = fread(text, 1, sizeof(text) - 1, dump);
        text[count] = '\0';
        fclose(dump);
        if (strstr(text, "contract=transformer.prefill.v1") == NULL ||
            strstr(text, "contract=transformer.decoder_layer.v1") == NULL ||
            strstr(text, "METADATA module_path:TinyLlama.forward") == NULL ||
            strstr(text, "METADATA module_path:layers.0") == NULL ||
            strstr(text, "METADATA layer_ordinal:0") == NULL ||
            strstr(text, "roles=0xa") == NULL) {
            fprintf(stderr, "item-25 logical region inspection changed\n");
            failed = 1;
        }
    }

    const char *artifact = getenv("OPEN64_DSL_LLAMA2_REGION_ARTIFACT");
    request.path = artifact == NULL || artifact[0] == '\0' ?
                   "llama2_transformer_regions.B" : artifact;
    request.flags = 0;
    (void) unlink(request.path);
    if (failed || !Verify_Builder_Program_For_Test(pu, TRUE) ||
        !DSL_Builder_Finalize_Mapped_Image(&request) ||
        access(request.path, F_OK) != 0) {
        fprintf(stderr, "item-25 mapped-image finalization failed\n");
        failed = 1;
    }
    if (artifact == NULL || artifact[0] == '\0')
        (void) unlink(request.path);
    return failed;
}

static int
Check_Llama2_Decode_Contract_Registry(void)
{
    DSL_DOMAIN_ID common_id;
    DSL_DOMAIN_ID transformer_id;
    DSL_CONTRACT_ID rotary_v1;
    DSL_CONTRACT_ID rotary_v2;
    DSL_CONTRACT_ID attention_v2;
    DSL_CONTRACT_ID decoder_v2;
    DSL_CONTRACT_ID decode_v1;
    DSL_CONTRACT_ID cache_v1;
    DSL_CONTRACT_ID legacy_id;
    DSL_CONTRACT_INFO info;
    int failed = 0;

    DSL_Contract_Registry_Reset();
    common_id = DSL_Domain_Find("common");
    if (common_id == DSL_DOMAIN_INVALID_ID)
        common_id = DSL_Domain_Register
                        ("common", DSL_DOMAIN_INVALID_ID, 1, 0);
    transformer_id = DSL_Domain_Find("transformer");
    if (transformer_id == DSL_DOMAIN_INVALID_ID)
        transformer_id = DSL_Domain_Register
                             ("transformer", common_id, 1, 0);

    legacy_id = DSL_Contract_Register
                    ("legacy.name_only", transformer_id, transformer_id,
                     1, 0, NULL, 0, NULL, 0);
    if (legacy_id == DSL_CONTRACT_INVALID_ID ||
        DSL_Contract_Register
            ("legacy.name_only", transformer_id, transformer_id,
             99, 0, NULL, 0, NULL, 0) != legacy_id ||
        DSL_Contract_Count() != 1 ||
        DSL_Contract_Find
            ("legacy.name_only", transformer_id, transformer_id) !=
            legacy_id) {
        fprintf(stderr, "legacy contract registry compatibility changed\n");
        failed = 1;
    }

    DSL_Contract_Registry_Reset();

    if (common_id == DSL_DOMAIN_INVALID_ID ||
        transformer_id == DSL_DOMAIN_INVALID_ID ||
        DSL_Contract_Register_Transformer_Decode() != 8 ||
        DSL_Contract_Register_Transformer_Decode() != 8 ||
        DSL_Contract_Count() != 8) {
        fprintf(stderr, "decode contract seeding failed\n");
        return 1;
    }

    rotary_v1 = DSL_Contract_Find_Version
                    (DSL_CONTRACT_TRANSFORMER_ROTARY_EMBEDDING,
                     transformer_id, transformer_id, 1);
    rotary_v2 = DSL_Contract_Find_Version
                    (DSL_CONTRACT_TRANSFORMER_ROTARY_EMBEDDING,
                     transformer_id, transformer_id, 2);
    attention_v2 = DSL_Contract_Find_Version
                       (DSL_CONTRACT_TRANSFORMER_ATTENTION,
                        transformer_id, transformer_id, 2);
    decoder_v2 = DSL_Contract_Find_Version
                     (DSL_CONTRACT_TRANSFORMER_DECODER_LAYER,
                      transformer_id, transformer_id, 2);
    decode_v1 = DSL_Contract_Find_Version
                    (DSL_CONTRACT_TRANSFORMER_DECODE,
                     transformer_id, transformer_id, 1);
    cache_v1 = DSL_Contract_Find_Version
                   (DSL_CONTRACT_TRANSFORMER_KV_CACHE_STATE,
                    transformer_id, transformer_id, 1);

    if (rotary_v1 == DSL_CONTRACT_INVALID_ID ||
        rotary_v2 == DSL_CONTRACT_INVALID_ID ||
        rotary_v1 == rotary_v2 ||
        attention_v2 == DSL_CONTRACT_INVALID_ID ||
        decoder_v2 == DSL_CONTRACT_INVALID_ID ||
        decode_v1 == DSL_CONTRACT_INVALID_ID ||
        cache_v1 == DSL_CONTRACT_INVALID_ID ||
        DSL_Contract_Find
            (DSL_CONTRACT_TRANSFORMER_ROTARY_EMBEDDING,
             transformer_id, transformer_id) != rotary_v1 ||
        DSL_Contract_Find_Current
            (DSL_CONTRACT_TRANSFORMER_ROTARY_EMBEDDING,
             transformer_id, transformer_id) != rotary_v2) {
        fprintf(stderr, "decode contract version lookup failed\n");
        failed = 1;
    }

    if (!DSL_Contract_Get_Info(attention_v2, &info) || info.version != 2 ||
        info.flags !=
            (DSL_CONTRACT_FLAG_EXPRESSION | DSL_CONTRACT_FLAG_STATE) ||
        info.required_check_count != 5 || info.diagnostic_code_count != 4 ||
        strcmp(DSL_Contract_Required_Check_At(attention_v2, 1),
               "cached_attention_shape_valid") != 0 ||
        strcmp(DSL_Contract_Diagnostic_Code_At(attention_v2, 0),
               "DATTENTION201") != 0) {
        fprintf(stderr, "cached attention contract changed\n");
        failed = 1;
    }
    if (!DSL_Contract_Get_Info(decoder_v2, &info) || info.version != 2 ||
        info.flags != (DSL_CONTRACT_FLAG_REGION | DSL_CONTRACT_FLAG_STATE) ||
        strcmp(DSL_Contract_Required_Check_At(decoder_v2, 3),
               "layer_state_ownership_valid") != 0 ||
        !DSL_Contract_Get_Info(decode_v1, &info) || info.version != 1 ||
        strcmp(DSL_Contract_Diagnostic_Code_At(decode_v1, 2),
               "DDECODE003") != 0 ||
        !DSL_Contract_Get_Info(cache_v1, &info) ||
        info.flags != DSL_CONTRACT_FLAG_STATE ||
        strcmp(DSL_Contract_Required_Check_At(cache_v1, 4),
               "state_identity_declared") != 0) {
        fprintf(stderr, "decode region or cache-state contract changed\n");
        failed = 1;
    }

    if (DSL_Contract_Register_Versioned
            ("bad.version", transformer_id, transformer_id, 0, 0,
             NULL, 0, NULL, 0) != DSL_CONTRACT_INVALID_ID ||
        DSL_Contract_Find_Version
            (DSL_CONTRACT_TRANSFORMER_ATTENTION,
             transformer_id, transformer_id, 99) !=
            DSL_CONTRACT_INVALID_ID) {
        fprintf(stderr, "versioned contract registry accepted invalid input\n");
        failed = 1;
    }

    FILE *dump = tmpfile();
    if (dump == NULL) {
        perror("tmpfile");
        return 1;
    }
    char text[16384];
    DSL_Contract_fprint_registry(dump);
    rewind(dump);
    size_t count = fread(text, 1, sizeof(text) - 1, dump);
    text[count] = '\0';
    fclose(dump);
    if (strstr(text, "DSL Contract Registry: entries=8") == NULL ||
        strstr(text, "name=transformer.decode") == NULL ||
        strstr(text, "name=transformer.kv_cache_state") == NULL ||
        strstr(text, "name=transformer.rotary_embedding") == NULL ||
        strstr(text, "name=transformer.attention") == NULL ||
        strstr(text, "name=transformer.decoder_layer") == NULL ||
        strstr(text, "check[1]=cached_attention_shape_valid") == NULL ||
        strstr(text, "diagnostic[0]=DDECODE001") == NULL) {
        fprintf(stderr, "decode contract registry inspection changed\n");
        failed = 1;
    }

    return failed;
}

static int
Expect_Decode_Profile_Error
        (const DSL_TRANSFORMER_DECODE_PROFILE *profile,
         const char *expected_code)
{
    FILE *diagnostic = tmpfile();
    char text[512];

    if (diagnostic == NULL) {
        perror("tmpfile");
        return 1;
    }
    BOOL accepted = DSL_Gatekeeper_Verify_Transformer_Decode_Profile
                        (profile, diagnostic);
    rewind(diagnostic);
    size_t count = fread(text, 1, sizeof(text) - 1, diagnostic);
    text[count] = '\0';
    fclose(diagnostic);
    if (accepted || strstr(text, expected_code) == NULL) {
        fprintf(stderr, "decode profile expected %s, found: %s\n",
                expected_code, text);
        return 1;
    }
    return 0;
}

static int
Check_Llama2_Decode_Gatekeeper_Profile(void)
{
    DSL_TRANSFORMER_DECODE_PROFILE profile;
    DSL_TRANSFORMER_DECODE_PROFILE malformed;
    int failed = 0;

    memset(&profile, 0, sizeof(profile));
    profile.version = 1;
    profile.batch_size = 1;
    profile.decode_sequence_length = 1;
    profile.query_head_count = 4;
    profile.kv_head_count = 4;
    profile.head_dimension = 8;
    profile.input_cache_length = 3;
    profile.output_cache_length = 4;
    profile.cache_position = 3;
    profile.rope_capacity = 8;
    profile.cache_rank = 4;
    profile.cache_sequence_axis = 2;
    profile.cache_update = DSL_KV_CACHE_UPDATE_FUNCTIONAL_APPEND;

    if (!DSL_Gatekeeper_Verify_Transformer_Decode_Profile(&profile, NULL)) {
        fprintf(stderr, "valid tiny decode profile was rejected\n");
        failed = 1;
    }
    failed |= Expect_Decode_Profile_Error(NULL, "DDECODE001");

    malformed = profile;
    malformed.version = 2;
    failed |= Expect_Decode_Profile_Error(&malformed, "DDECODE001");
    malformed = profile;
    malformed.kv_head_count = 2;
    failed |= Expect_Decode_Profile_Error(&malformed, "DATTENTION201");
    malformed = profile;
    malformed.cache_sequence_axis = 1;
    failed |= Expect_Decode_Profile_Error(&malformed, "DKVCACHE002");
    malformed = profile;
    malformed.cache_position = 2;
    failed |= Expect_Decode_Profile_Error(&malformed, "DDECODE002");
    malformed = profile;
    malformed.output_cache_length = 5;
    failed |= Expect_Decode_Profile_Error(&malformed, "DATTENTION202");
    malformed = profile;
    malformed.rope_capacity = 3;
    failed |= Expect_Decode_Profile_Error(&malformed, "DROTARY202");

    return failed;
}

static int
Check_Structured_Region_Builder(void)
{
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_REGION region;
    DSL_BUILDER_VALUE input;
    DSL_BUILDER_VALUE add;
    DSL_BUILDER_VALUE relu;
    DSL_BUILDER_VALUE kids[2];
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    DSL_DOMAIN_ID common_id;
    TY_IDX tensor_ty;
    int failed = 0;

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Common_Substrate();
    common_id = DSL_Domain_Find("common");
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 2;
    descriptor.type_core.logical_shape = "[2,2]";
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("region_tensor", MTYPE_To_TY(MTYPE_F4), &descriptor);
    pu = DSL_Builder_Create_Minimal_PU("region_contract_test");
    input = DSL_Builder_Create_Model_Input("region_input", tensor_ty, 0);
    kids[0] = input;
    kids[1] = input;
    attribute.name = "attr.broadcast_rule";
    attribute.value = "none";
    add = DSL_Builder_Create_Operator_With_Result
              (DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_ADD, 1), 1,
               kids, 2, &attribute, 1, "region_result", tensor_ty);
    kids[0] = add;
    relu = DSL_Builder_Create_Operator_With_Result
               (DSL_Opcode_Find(common_id, "common.relu", 2), 2,
                kids, 1, NULL, 0, "post_region_result", tensor_ty);
    region = DSL_Builder_Create_Region(pu, NULL, "cnn.basic_block", 1);

    if (tensor_ty == TY_IDX_ZERO || pu == NULL || input == NULL ||
        add == NULL || relu == NULL || region == NULL ||
        !DSL_Builder_Append_PU_Value(pu, input) ||
        !DSL_Builder_Append_Region_Value(region, add) ||
        !DSL_Builder_Declare_Region_Value
             (region, input, DSL_REGION_VALUE_INPUT, 0, 0) ||
        !DSL_Builder_Declare_Region_Value
             (region, add,
              DSL_REGION_VALUE_OUTPUT | DSL_REGION_VALUE_RESULT, 1, 0) ||
        !DSL_Builder_Append_PU_Region(pu, region) ||
        !DSL_Builder_Append_PU_Value(pu, relu)) {
        fprintf(stderr, "structured region construction failed\n");
        return 1;
    }

    UINT32 file_id = DSL_Builder_Register_Source_File
                         (pu, "/tmp/region_contract_test.py");
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = 17;
    position.statement_begin = 1;
    position.basic_block_begin = 1;
    if (file_id == 0 ||
        !DSL_Builder_Set_Region_Source_Position(region, &position)) {
        fprintf(stderr, "structured region source position failed\n");
        failed = 1;
    }

    WN *region_wn = DSL_Region_WN(region);
    WN *body = WN_func_body(PU_Info_tree_ptr(pu));
    if (region_wn == NULL || WN_operator(region_wn) != OPR_REGION ||
        WN_region_kind(region_wn) != REGION_KIND_PRAGMA ||
        WN_first(WN_region_body(region_wn)) != add ||
        WN_first(WN_region_pragmas(region_wn)) == NULL ||
        WN_operator(WN_first(WN_region_pragmas(region_wn))) != OPR_PRAGMA ||
        WN_pragma(WN_first(WN_region_pragmas(region_wn))) !=
            WN_PRAGMA_OPAQUE ||
        WN_first(body) != input || WN_next(input) != region_wn ||
        WN_next(region_wn) != relu || WN_last(body) != relu ||
        WN_Get_Linenum(region_wn) == 0) {
        fprintf(stderr, "structured region WN layout changed\n");
        failed = 1;
    }

    char diagnostic[1024];
    memset(&verify, 0, sizeof(verify));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (!DSL_Builder_Verify_Program(&verify)) {
        fprintf(stderr, "structured region verification failed: %s\n",
                diagnostic);
        failed = 1;
    }

    FILE *dump = tmpfile();
    if (dump == NULL) {
        failed = 1;
    } else {
        char text[2048];
        DSL_Region_Print_PU(dump, pu);
        rewind(dump);
        size_t count = fread(text, 1, sizeof(text) - 1, dump);
        text[count] = '\0';
        fclose(dump);
        if (strstr(text, "contract=cnn.basic_block.v1") == NULL ||
            strstr(text, "roles=0xa") == NULL) {
            fprintf(stderr, "structured region inspection changed\n");
            failed = 1;
        }
    }
    return failed;
}

static int
Check_Abstract_State_Effects(void)
{
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    DSL_BUILDER_VALUE values[3];
    DSL_BUILDER_VALUE add_kids[2];
    DSL_BUILDER_VALUE add;
    DSL_BUILDER_VALUE scatter;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_STATE runtime_status;
    DSL_BUILDER_STATE random_state;
    DSL_BUILDER_STATE mutable_buffer;
    DSL_DOMAIN_ID common_id;
    DSL_OPCODE_ID add_id;
    DSL_OPCODE_ID scatter_id;
    TY_IDX tensor_ty;
    int failed = 0;

    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "int32";
    descriptor.type_core.rank = 1;
    descriptor.type_core.logical_shape = "[1]";
    descriptor.representation.layout = "contiguous";
    descriptor.representation.sharding = "replicated";
    descriptor.representation.placement = "host";
    descriptor.representation.memory = "contiguous";
    descriptor.representation.quantization = "none";

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Common_Substrate();
    common_id = DSL_Domain_Find("common");
    add_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_ADD, 1);
    scatter_id = DSL_Opcode_Find(common_id, "common.scatter", 1);
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("abstract_state_i32", MTYPE_To_TY(MTYPE_I4),
                     &descriptor);
    pu = DSL_Builder_Create_Minimal_PU("abstract_state_effect_contract");
    values[0] = DSL_Builder_Create_Model_Input
                    ("status_query", tensor_ty, 0);
    values[1] = DSL_Builder_Create_Model_Input
                    ("random_step", tensor_ty, 1);
    values[2] = DSL_Builder_Create_Model_Input
                    ("buffer_update", tensor_ty, 2);
    runtime_status = DSL_Builder_Declare_State_Object
                         (pu, "runtime_status", DSL_STATE_KIND_RUNTIME_STATUS);
    random_state = DSL_Builder_Declare_State_Object
                       (pu, "random_state", DSL_STATE_KIND_RANDOM);
    mutable_buffer = DSL_Builder_Declare_State_Object
                         (pu, "mutable_buffer",
                          DSL_STATE_KIND_MUTABLE_BUFFER);

    if (pu == NULL || tensor_ty == TY_IDX_ZERO ||
        add_id == DSL_OPCODE_INVALID_ID ||
        scatter_id == DSL_OPCODE_INVALID_ID ||
        values[0] == NULL || values[1] == NULL || values[2] == NULL ||
        runtime_status == NULL || random_state == NULL ||
        mutable_buffer == NULL) {
        fprintf(stderr, "abstract-state builder construction failed: "
                "pu=%d ty=%u add=%u values=%d/%d/%d states=%d/%d/%d "
                "state_rows=%u effect_rows=%u\n", pu != NULL,
                (UINT32)tensor_ty, add_id, values[0] != NULL,
                values[1] != NULL, values[2] != NULL,
                runtime_status != NULL, random_state != NULL,
                mutable_buffer != NULL,
                DSL_Effect_Image_State_Object_Count(),
                DSL_Effect_Image_State_Effect_Count());
        return 1;
    }

    for (UINT32 i = 0; i < 3; ++i) {
        if (!DSL_Builder_Append_PU_Value(pu, values[i]))
            failed = 1;
    }
    add_kids[0] = values[0];
    add_kids[1] = values[1];
    attribute.name = "attr.broadcast_rule";
    attribute.value = "none";
    add = DSL_Builder_Create_Operator_With_Result
              (add_id, 1, add_kids, 2, &attribute, 1,
               "pure_add", tensor_ty);
    if (add == NULL || !DSL_Builder_Append_PU_Value(pu, add) ||
        DSL_Builder_Add_State_Effect
            (values[0], runtime_status, DSL_STATE_EFFECT_READ) ||
        DSL_Builder_Add_State_Effect
            (values[1], random_state, DSL_STATE_EFFECT_MODIFY) ||
        DSL_Builder_Add_State_Effect
            (values[2], mutable_buffer, DSL_STATE_EFFECT_MODIFY) ||
        DSL_Builder_Add_State_Effect
            (add, runtime_status, DSL_STATE_EFFECT_READ)) {
        fprintf(stderr, "pure-operator state-effect rejection changed\n");
        failed = 1;
    }

    DSL_MEMORY_BEHAVIOR_CONTRACT memory_contract;
    attribute.name = "attr.axis";
    attribute.value = "0";
    scatter = DSL_Builder_Create_Operator_With_Result
                  (scatter_id, 1, values, 3, &attribute, 1,
                   "stateful_scatter", tensor_ty);
    if (scatter == NULL ||
        !DSL_Memory_Behavior_Get_Contract
             (OPR_DSLSCATTER, 1, &memory_contract) ||
        memory_contract.operand_count != 3 ||
        (memory_contract.operand_flags[0] &
         DSL_MEMORY_BEHAVIOR_MODIFY) == 0 ||
        (memory_contract.result_flags &
         DSL_MEMORY_BEHAVIOR_INPLACE_UPDATE) == 0 ||
        memory_contract.related_operand != 0 ||
        !DSL_Builder_Add_State_Effect
             (scatter, runtime_status, DSL_STATE_EFFECT_READ) ||
        !DSL_Builder_Add_State_Effect
             (scatter, random_state, DSL_STATE_EFFECT_MODIFY) ||
        !DSL_Builder_Add_State_Effect
             (scatter, mutable_buffer, DSL_STATE_EFFECT_MODIFY) ||
        !DSL_Builder_Append_PU_Value(pu, scatter)) {
        fprintf(stderr, "stateful scatter effect construction failed\n");
        failed = 1;
    }

    DSL_GATEKEEPER_RESULT gatekeeper;
    if (!DSL_Effect_Image_Validate(stderr) ||
        DSL_Effect_Image_State_Object_Count() != 3 ||
        DSL_Effect_Image_State_Effect_Count() != 3 ||
        !DSL_Gatekeeper_Verify_Program(pu, stderr, &gatekeeper)) {
        fprintf(stderr, "abstract-state verification failed\n");
        failed = 1;
    }

    const char *artifact = getenv("OPEN64_DSL_STATE_EFFECT_ARTIFACT");
    if (artifact != NULL && artifact[0] != '\0') {
        DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
        request.path = artifact;
        request.flags = 0;
        if (!DSL_Builder_Finalize_Mapped_Image(&request)) {
            fprintf(stderr, "abstract-state mapped image failed\n");
            failed = 1;
        }
    }
    return failed;
}

static BOOL
Build_And_Verify_Decode_State_Region
        (BOOL reverse_effect_order,
         const char *artifact,
         char *diagnostic,
         UINT32 diagnostic_capacity)
{
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    DSL_BUILDER_OPERATOR_ATTRIBUTE rotary_attributes[5];
    DSL_BUILDER_OPERATOR_ATTRIBUTE attention_attributes[11];
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_BUILDER_VALUE inputs[6];
    DSL_BUILDER_VALUE updates[2];
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_REGION decoder;
    DSL_BUILDER_STATE key_cache;
    DSL_BUILDER_STATE value_cache;
    DSL_DOMAIN_ID common_id;
    DSL_DOMAIN_ID transformer_id;
    DSL_OPCODE_ID scatter_id;
    DSL_OPCODE_ID rotary_id;
    DSL_OPCODE_ID attention_id;
    TY_IDX cache_ty;
    TY_IDX query_ty;
    TY_IDX rope_ty;
    TY_IDX position_ty;
    const char *source_path = getenv("OPEN64_DSL_DECODE_STATE_SOURCE");

    if (source_path == NULL || source_path[0] == '\0')
        source_path =
            "osprey/common/com/tests/llama2_decode_state.py";

    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 4;
    descriptor.type_core.logical_shape = "[1,4,4,8]";
    descriptor.representation.layout = "BHSD";
    descriptor.representation.sharding = "replicated";
    descriptor.representation.placement = "host";
    descriptor.representation.memory = "contiguous";
    descriptor.representation.quantization = "none";

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Transformer_Domain();
    common_id = DSL_Domain_Find("common");
    transformer_id = DSL_Domain_Find("transformer");
    scatter_id = DSL_Opcode_Find(common_id, "common.scatter", 1);
    rotary_id = DSL_Opcode_Find
                    (transformer_id, "transformer.rotary_embedding", 2);
    attention_id = DSL_Opcode_Find
                       (transformer_id, "transformer.attention", 2);
    cache_ty = DSL_Builder_Intern_Tensor_Type
                    ("decode_cache_f32", MTYPE_To_TY(MTYPE_F4),
                     &descriptor);
    descriptor.type_core.logical_shape = "[1,4,1,8]";
    query_ty = DSL_Builder_Intern_Tensor_Type
                   ("decode_query_f32", MTYPE_To_TY(MTYPE_F4), &descriptor);
    descriptor.type_core.logical_shape = "[1,1,8,8]";
    rope_ty = DSL_Builder_Intern_Tensor_Type
                  ("decode_rope_f32", MTYPE_To_TY(MTYPE_F4), &descriptor);
    descriptor.type_core.dtype = "int64";
    descriptor.type_core.rank = 1;
    descriptor.type_core.logical_shape = "[1]";
    descriptor.representation.layout = "contiguous";
    position_ty = DSL_Builder_Intern_Tensor_Type
                      ("decode_position_i64", MTYPE_To_TY(MTYPE_I8),
                       &descriptor);
    pu = DSL_Builder_Create_Minimal_PU("decode_state_region_contract");
    UINT32 file_id = DSL_Builder_Register_Source_File
                         (pu, source_path);
    decoder = DSL_Builder_Create_Region
                  (pu, NULL, "transformer.decoder_layer", 2);
    key_cache = DSL_Builder_Declare_State_Object_With_Flags
                    (pu, "layer0.key_cache", DSL_STATE_KIND_MUTABLE_BUFFER,
                     DSL_STATE_OBJECT_UNIQUE_OWNERSHIP);
    value_cache = DSL_Builder_Declare_State_Object_With_Flags
                      (pu, "layer0.value_cache",
                       DSL_STATE_KIND_MUTABLE_BUFFER,
                       DSL_STATE_OBJECT_UNIQUE_OWNERSHIP);
    if (scatter_id == DSL_OPCODE_INVALID_ID ||
        rotary_id == DSL_OPCODE_INVALID_ID ||
        attention_id == DSL_OPCODE_INVALID_ID || cache_ty == TY_IDX_ZERO ||
        query_ty == TY_IDX_ZERO || rope_ty == TY_IDX_ZERO ||
        position_ty == TY_IDX_ZERO ||
        pu == NULL || file_id == 0 || decoder == NULL || key_cache == NULL ||
        value_cache == NULL)
        return FALSE;

    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = 20;
    position.column = 1;
    position.statement_begin = 1;
    position.basic_block_begin = 1;
    if (!DSL_Builder_Set_Region_Source_Position(decoder, &position) ||
        !DSL_Builder_Set_Region_Metadata
             (decoder, "module_path", "layers.0") ||
        !DSL_Builder_Set_Region_Metadata(decoder, "layer_ordinal", "0"))
        return FALSE;

    for (UINT32 i = 0; i < 6; ++i) {
        char name[32];
        snprintf(name, sizeof(name), "decode_input_%u", i);
        TY_IDX input_ty = cache_ty;
        if (!reverse_effect_order) {
            static const UINT32 input_type_index[] = { 0, 1, 1, 2, 2, 3 };
            TY_IDX input_types[] = { query_ty, cache_ty, rope_ty, position_ty };
            input_ty = input_types[input_type_index[i]];
        }
        inputs[i] = DSL_Builder_Create_Model_Input(name, input_ty, i);
        position.line = 10 + i;
        position.basic_block_begin = 0;
        if (inputs[i] == NULL ||
            !DSL_Builder_Set_Value_Source_Position(inputs[i], &position) ||
            !DSL_Builder_Append_PU_Value(pu, inputs[i]))
            return FALSE;
    }

    if (reverse_effect_order) {
        attribute.name = "attr.axis";
        attribute.value = "2";
        updates[0] = DSL_Builder_Create_Operator_With_Result
                         (scatter_id, 1, inputs, 3, &attribute, 1,
                          "key_cache_update", cache_ty);
        updates[1] = DSL_Builder_Create_Operator_With_Result
                         (scatter_id, 1, inputs + 3, 3, &attribute, 1,
                          "value_cache_update", cache_ty);
    } else {
        rotary_attributes[0].name = "attr.head_layout";
        rotary_attributes[0].value = "BHSD";
        rotary_attributes[1].name = "attr.sequence_axis";
        rotary_attributes[1].value = "2";
        rotary_attributes[2].name = "attr.feature_axis";
        rotary_attributes[2].value = "3";
        rotary_attributes[3].name = "attr.pairing";
        rotary_attributes[3].value = "half_split";
        rotary_attributes[4].name = "attr.position_mode";
        rotary_attributes[4].value = "explicit_operand";
        DSL_BUILDER_VALUE rotary_kids[4] = {
            inputs[0], inputs[3], inputs[4], inputs[5]
        };
        updates[0] = DSL_Builder_Create_Operator_With_Result
                         (rotary_id, 2, rotary_kids, 4, rotary_attributes, 5,
                          "positioned_query", query_ty);

        const char *attention_names[11] = {
            "attr.execution_mode", "attr.mask_mode", "attr.head_layout",
            "attr.query_heads", "attr.kv_heads", "attr.head_dim",
            "attr.scale_mode", "attr.softmax_axis",
            "attr.softmax_accum_dtype", "attr.cache_mode",
            "attr.cache_sequence_axis"
        };
        const char *attention_values[11] = {
            "single_token_decode", "implicit_prefix_causal", "BHSD",
            "4", "4", "8", "inverse_sqrt_head_dim", "-1", "float32",
            "functional_append", "2"
        };
        for (UINT32 i = 0; i < 11; ++i) {
            attention_attributes[i].name = attention_names[i];
            attention_attributes[i].value = attention_values[i];
        }
        DSL_BUILDER_VALUE attention_kids[3] = {
            updates[0], inputs[1], inputs[2]
        };
        updates[1] = DSL_Builder_Create_Operator_With_Result
                         (attention_id, 2, attention_kids, 3,
                          attention_attributes, 11, "cached_attention",
                          query_ty);
    }
    for (UINT32 i = 0; i < 2; ++i) {
        position.line = 21 + i;
        if (updates[i] == NULL ||
            !DSL_Builder_Set_Value_Source_Position(updates[i], &position) ||
            !DSL_Builder_Append_Region_Value(decoder, updates[i]))
            return FALSE;
    }

    if (reverse_effect_order) {
        if (!DSL_Builder_Add_State_Effect
                 (updates[1], key_cache, DSL_STATE_EFFECT_MODIFY) ||
            !DSL_Builder_Add_State_Effect
                 (updates[0], key_cache, DSL_STATE_EFFECT_READ) ||
            !DSL_Builder_Add_State_Effect
                 (updates[1], value_cache, DSL_STATE_EFFECT_MODIFY))
            return FALSE;
    } else {
        if (!DSL_Builder_Add_State_Effect
                 (updates[1], key_cache, DSL_STATE_EFFECT_MODIFY) ||
            !DSL_Builder_Add_State_Effect
                 (updates[1], value_cache, DSL_STATE_EFFECT_MODIFY))
            return FALSE;
    }

    const UINT32 state_flags = DSL_REGION_INTERFACE_UNIQUE_OWNERSHIP |
                               DSL_REGION_INTERFACE_LAYER_OWNED;
    if (!DSL_Builder_Declare_Region_State
             (decoder, key_cache, DSL_STATE_EFFECT_MODIFY, 0, state_flags) ||
        !DSL_Builder_Declare_Region_State
             (decoder, value_cache, DSL_STATE_EFFECT_MODIFY, 1,
              state_flags) ||
        !DSL_Builder_Append_PU_Region(pu, decoder))
        return FALSE;

    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, diagnostic_capacity);
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = diagnostic_capacity;
    BOOL valid = DSL_Builder_Verify_Program(&verify);

    if (valid && !reverse_effect_order &&
        artifact != NULL && artifact[0] != '\0') {
        DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
        request.path = artifact;
        request.flags = 0;
        if (!DSL_Builder_Finalize_Mapped_Image(&request))
            return FALSE;
    }
    return valid;
}

static int
Check_Llama2_Decode_State_Region(void)
{
    char diagnostic[2048];
    const char *artifact = getenv("OPEN64_DSL_DECODE_STATE_ARTIFACT");
    if (artifact != NULL && artifact[0] != '\0') {
        if (!Build_And_Verify_Decode_State_Region
                 (FALSE, artifact, diagnostic, sizeof(diagnostic))) {
            fprintf(stderr, "valid decode state region was rejected: %s\n",
                    diagnostic);
            return 1;
        }
        return 0;
    }

    if (Build_And_Verify_Decode_State_Region
            (TRUE, NULL, diagnostic, sizeof(diagnostic)) ||
        strstr(diagnostic, "DDECODE_ORDER") == NULL) {
        fprintf(stderr, "reversed decode state order was not rejected: %s\n",
                diagnostic);
        return 1;
    }
    if (!Build_And_Verify_Decode_State_Region
             (FALSE, artifact, diagnostic, sizeof(diagnostic))) {
        fprintf(stderr, "valid decode state region was rejected: %s\n",
                diagnostic);
        return 1;
    }
    return 0;
}

static int
Check_Multiple_Program_Units(void)
{
    const char *artifact = getenv("OPEN64_DSL_MULTI_PU_ARTIFACT");
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_BUILDER_PROGRAM_UNIT first_pu;
    DSL_BUILDER_PROGRAM_UNIT second_pu;
    DSL_BUILDER_VALUE first_formal;
    DSL_BUILDER_VALUE first_result;
    DSL_BUILDER_VALUE normalized;
    DSL_BUILDER_VALUE second_formal;
    DSL_BUILDER_VALUE second_result;
    DSL_BUILDER_VALUE call_argument;
    DSL_BUILDER_VALUE call_result;
    DSL_BUILDER_CALL call;
    DSL_BUILDER_CALLSITE_INFO callsite;
    DSL_BUILDER_CALLSITE_INFO observed_callsite;
    DSL_BUILDER_PU_SOURCE_IDENTITY source_identity;
    DSL_BUILDER_PU_SOURCE_IDENTITY observed_identity;
    DSL_BUILDER_OPERATOR_ATTRIBUTE add_attr;
    DSL_BUILDER_VALUE add_kids[2];
    const char *call_result_names[1] = { "normalized_hidden" };
    TY_IDX tensor_ty;
    ST_IDX first_st;
    ST_IDX second_st;
    char diagnostic[1024];

    if (artifact == NULL || artifact[0] == '\0') {
        fprintf(stderr, "multiple-PU artifact path is required\n");
        return 1;
    }

    memset(&type_core, 0, sizeof(type_core));
    type_core.kind = "tensor";
    type_core.dtype = "float32";
    type_core.rank = 2;
    type_core.logical_shape = "[2,2]";

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Common_Substrate();
    tensor_ty = DSL_Builder_Create_Tensor_Type_Core
                    ("multi_pu_tensor", MTYPE_To_TY(MTYPE_F4), &type_core);
    first_pu = DSL_Builder_Create_Minimal_PU("TinyRMSNorm");
    UINT32 first_file = DSL_Builder_Register_Source_File
                            (first_pu, "llama2_model.py");
    memset(&source_identity, 0, sizeof(source_identity));
    source_identity.canonical_definition_name = "TinyRMSNorm.forward";
    source_identity.defining_module = "llama2_model";
    source_identity.defining_file = "llama2_model.py";
    source_identity.defining_line = 12;
    if (!DSL_Builder_Set_PU_Source_Identity(first_pu, &source_identity)) {
        fprintf(stderr, "failed to attach PU source identity\n");
        return 1;
    }
    memset(&position, 0, sizeof(position));
    position.file_id = first_file;
    position.line = 18;
    position.statement_begin = 1;
    first_formal = DSL_Builder_Declare_PU_Formal
                       (first_pu, "hidden_states", 0, tensor_ty, &position);
    ++position.line;
    first_result = DSL_Builder_Declare_PU_Result
                       (first_pu, "normalized_result", 0, tensor_ty,
                        DSL_PU_RESULT_TENSOR, &position);
    add_kids[0] = first_formal;
    add_kids[1] = first_formal;
    add_attr.name = "attr.broadcast_rule";
    add_attr.value = "none";
    normalized = DSL_Builder_Create_Operator
                     (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                      DSL_OPCODE_COMMON_ADD, 1),
                      1, add_kids, 2, &add_attr, 1);
    first_st = DSL_Builder_Get_Value_Result_Symbol(first_formal);
    BOOL first_position = normalized != NULL &&
        DSL_Builder_Set_Value_Source_Position(normalized, &position);
    BOOL first_return = normalized != NULL &&
        DSL_Builder_Return_PU_Values(first_pu, &normalized, 1);
    BOOL first_reappend = normalized != NULL &&
        DSL_Builder_Append_PU_Value(first_pu, normalized);
    if (first_pu == NULL || first_file == 0 || first_formal == NULL ||
        first_result == NULL || normalized == NULL || !first_position ||
        !first_return || !first_reappend ||
        DSL_Builder_Count_PU_Values(first_pu) != 1) {
        fprintf(stderr, "failed to construct first program unit\n");
        return 1;
    }

    second_pu = DSL_Builder_Create_Minimal_PU("TinyLlama2ForCausalLM");
    UINT32 second_file = DSL_Builder_Register_Source_File
                             (second_pu, "llama2_model.py");
    position.file_id = second_file;
    position.line = 72;
    second_formal = DSL_Builder_Declare_PU_Formal
                        (second_pu, "model_hidden", 0, tensor_ty, &position);
    ++position.line;
    second_result = DSL_Builder_Declare_PU_Result
                        (second_pu, "model_result", 0, tensor_ty,
                         DSL_PU_RESULT_TENSOR, &position);
    add_kids[0] = second_formal;
    add_kids[1] = second_formal;
    call_argument = DSL_Builder_Create_Operator
                        (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                         DSL_OPCODE_COMMON_ADD, 1),
                         1, add_kids, 2, &add_attr, 1);
    BOOL second_position = call_argument != NULL &&
        DSL_Builder_Set_Value_Source_Position(call_argument, &position);
    memset(&callsite, 0, sizeof(callsite));
    callsite.canonical_class_name = "TinyRMSNorm";
    callsite.instance_path = "model.norm";
    callsite.context_identity = "TinyLlama2ForCausalLM.norm";
    callsite.call_ordinal = 0;
    callsite.source_position = position;
    ++callsite.source_position.line;
    call = DSL_Builder_Create_PU_Call
               (second_pu, first_pu, &call_argument, 1,
                call_result_names, 1, &callsite);
    memset(&observed_identity, 0, sizeof(observed_identity));
    memset(&observed_callsite, 0, sizeof(observed_callsite));
    second_st = DSL_Builder_Get_Value_Result_Symbol(second_formal);
    if (second_pu == NULL || second_pu == first_pu || second_file == 0 ||
        second_formal == NULL || second_result == NULL || call == NULL ||
        call_argument == NULL || !second_position ||
        !DSL_Builder_Get_PU_Source_Identity(first_pu, &observed_identity) ||
        strcmp(observed_identity.canonical_definition_name,
               "TinyRMSNorm.forward") != 0 ||
        strcmp(observed_identity.defining_module, "llama2_model") != 0 ||
        strcmp(observed_identity.defining_file, "llama2_model.py") != 0 ||
        observed_identity.defining_line != 12 ||
        !DSL_Builder_Get_PU_Callsite_Info(call, &observed_callsite) ||
        strcmp(observed_callsite.canonical_class_name, "TinyRMSNorm") != 0 ||
        strcmp(observed_callsite.instance_path, "model.norm") != 0 ||
        strcmp(observed_callsite.context_identity,
               "TinyLlama2ForCausalLM.norm") != 0 ||
        observed_callsite.call_ordinal != 0 ||
        observed_callsite.source_position.line != 74 ||
        !DSL_Builder_Get_PU_Call_Result(call, 0, &call_result) ||
        !DSL_Builder_Return_PU_Values(second_pu, &call_result, 1) ||
        DSL_Builder_Count_PU_Values(second_pu) != 1 ||
        DSL_Builder_Append_PU_Value(second_pu, first_formal) ||
        PU_Info_next(first_pu) != second_pu ||
        PU_Info_maptab(first_pu) == PU_Info_maptab(second_pu)) {
        fprintf(stderr, "failed to construct independent second program unit\n");
        return 1;
    }

    ST_IDX compatibility_result_st =
        DSL_Builder_Get_Value_Result_Symbol(call_result);
    WN *compatibility_call = WN_Create(OPR_CALL, MTYPE_V, MTYPE_V, 1);
    WN_st_idx(compatibility_call) = PU_Info_proc_sym(first_pu);
    TY_IDX compatibility_pointer_ty = Make_Pointer_Type(tensor_ty);
    WN *compatibility_address = WN_CreateLda
                                    (OPR_LDA, Pointer_Mtype, MTYPE_V, 0,
                                     compatibility_pointer_ty,
                                     compatibility_result_st);
    WN_kid0(compatibility_call) = WN_CreateParm
                                      (Pointer_Mtype, compatibility_address,
                                       compatibility_pointer_ty,
                                       WN_PARM_BY_REFERENCE | WN_PARM_OUT |
                                       WN_PARM_PASSED_NOT_SAVED);
    WN_Set_Linenum(compatibility_call, WN_Get_Linenum(call));
    memset(&observed_callsite, 0, sizeof(observed_callsite));
    if (!DSL_Builder_Get_PU_Callsite_Info(compatibility_call,
                                          &observed_callsite) ||
        strcmp(observed_callsite.canonical_class_name, "TinyRMSNorm") != 0 ||
        strcmp(observed_callsite.instance_path, "model.norm") != 0 ||
        strcmp(observed_callsite.context_identity,
               "TinyLlama2ForCausalLM.norm") != 0 ||
        observed_callsite.call_ordinal != 0 ||
        observed_callsite.source_position.line != 74) {
        fprintf(stderr, "legacy callsite metadata fallback changed\n");
        return 1;
    }

    BOOL selected_first = DSL_Builder_Select_PU(first_pu);
    BOOL first_name_valid = selected_first && ST_IDX_index(first_st) != 0 &&
        strcmp(ST_name(St_Table[first_st]), "hidden_states") == 0;
    BOOL selected_second = DSL_Builder_Select_PU(second_pu);
    BOOL second_name_valid = selected_second && ST_IDX_index(second_st) != 0 &&
        strcmp(ST_name(St_Table[second_st]), "model_hidden") == 0;
    BOOL found_first =
        DSL_Builder_Create_Minimal_PU("TinyRMSNorm") == first_pu;
    if (!selected_first || !first_name_valid || !selected_second ||
        !second_name_valid || !found_first ||
        !DSL_Builder_Select_PU(second_pu)) {
        fprintf(stderr, "program-unit scope selection changed\n");
        return 1;
    }

    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (!DSL_Builder_Verify_Program(&verify) ||
        verify.native_node_count != 2 ||
        verify.result_symbol_count != 7 ||
        verify.error_count != 0 || diagnostic[0] != '\0') {
        fprintf(stderr, "multiple-PU verification failed: %s\n", diagnostic);
        return 1;
    }

    request.path = artifact;
    request.flags = 0;
    if (!DSL_Builder_Finalize_Mapped_Image(&request)) {
        fprintf(stderr, "multiple-PU mapped-image finalization failed\n");
        return 1;
    }
    return 0;
}

static TY_IDX
Create_Runtime_Interface_Handle_TY (const char *name)
{
    TY_IDX opaque_ty;
    TY &opaque = New_TY(opaque_ty);
    TY_Init(opaque, 0, KIND_STRUCT, MTYPE_M, Save_Str(name));
    Set_TY_align(opaque_ty, 1);
    return Make_Pointer_Type(opaque_ty);
}

static void
Remove_Runtime_Interface_DSL_Definitions (WN *tree)
{
    if (tree == NULL)
        return;
    if (WN_operator(tree) == OPR_BLOCK) {
        for (WN *stmt = WN_first(tree); stmt != NULL;) {
            WN *next = WN_next(stmt);
            if (WN_operator(stmt) == OPR_STID && WN_kid0(stmt) != NULL &&
                DSL_WN_Is_Native(WN_kid0(stmt)))
                WN_DELETE_FromBlock(tree, stmt);
            else
                Remove_Runtime_Interface_DSL_Definitions(stmt);
            stmt = next;
        }
        return;
    }
    for (INT32 kid = 0; kid < WN_kid_count(tree); ++kid)
        Remove_Runtime_Interface_DSL_Definitions(WN_kid(tree, kid));
}

static BOOL
Write_Runtime_Interface_Artifact
        (const char *path, PU_Info *first_pu, PU_Info *second_pu)
{
    PU_Info *program_units[2] = { first_pu, second_pu };
    Irb_File_Name = (char *)path;
    if (Open_Output_Info(Irb_File_Name) == NULL)
        return FALSE;
    for (UINT32 i = 0; i < 2; ++i) {
        if (program_units[i] == NULL)
            continue;
        if (!DSL_Builder_Select_PU(program_units[i])) {
            Close_Output_Info();
            return FALSE;
        }
        Write_PU_Info(program_units[i]);
    }
    Write_Global_Info(first_pu);
    Close_Output_Info();
    return TRUE;
}

static int
Check_Runtime_Interface_Projection(void)
{
    const char *artifact = getenv("OPEN64_DSL_RUNTIME_INTERFACE_ARTIFACT");
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_PROGRAM_UNIT callee;
    DSL_BUILDER_PROGRAM_UNIT caller;
    DSL_BUILDER_VALUE formals[2];
    DSL_BUILDER_VALUE result_formal;
    DSL_BUILDER_VALUE callee_result;
    DSL_BUILDER_VALUE constants[2];
    DSL_BUILDER_VALUE arguments[2];
    DSL_BUILDER_VALUE call_result;
    DSL_BUILDER_CALL call;
    DSL_BUILDER_CALLSITE_INFO callsite_info;
    DSL_CALLSITE_METADATA_RECORD callsite;
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    DSL_BUILDER_VALUE kids[2];
    const char *result_names[1] = { "caller_cipher_result" };
    DSL_RUNTIME_VALUE_PROJECTION_REQUEST values[7];
    DSL_RUNTIME_CALL_PROJECTION_REQUEST calls[3];
    DSL_RUNTIME_INTERFACE_PLAN plan;
    DSL_RUNTIME_INTERFACE_RESULT apply_result;
    TY_IDX tensor_ty;
    TY_IDX cipher_ty;
    TY_IDX plain_ty;
    int failed = 0;
#define RUNTIME_INTERFACE_CHECK(condition, message) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "runtime interface check failed: %s\n", \
                    message); \
            failed = 1; \
        } \
    } while (0)

    if (artifact == NULL || artifact[0] == '\0') {
        fprintf(stderr, "runtime interface artifact path is required\n");
        return 1;
    }
    RUNTIME_INTERFACE_CHECK(DSL_Builder_Begin_Program(),
                            "program initialization");
    DSL_Opcode_Register_Common_Substrate();
    memset(&type_core, 0, sizeof(type_core));
    type_core.kind = "tensor";
    type_core.dtype = "float32";
    type_core.rank = 2;
    type_core.logical_shape = "[2,2]";
    tensor_ty = DSL_Builder_Create_Tensor_Type_Core
                    ("runtime_interface_tensor", MTYPE_To_TY(MTYPE_F4),
                     &type_core);
    cipher_ty = Create_Runtime_Interface_Handle_TY
                    ("open64_fhe_ciphertext_v1");
    plain_ty = Create_Runtime_Interface_Handle_TY
                   ("open64_fhe_plain_tensor_v1");
    RUNTIME_INTERFACE_CHECK
        (tensor_ty != TY_IDX_ZERO && cipher_ty != TY_IDX_ZERO &&
         plain_ty != TY_IDX_ZERO && cipher_ty != plain_ty &&
         TY_mtype(cipher_ty) == TY_mtype(plain_ty),
         "distinct exact handle types");

    callee = DSL_Builder_Create_Minimal_PU("runtime_interface_callee");
    UINT32 callee_file = DSL_Builder_Register_Source_File(callee, __FILE__);
    memset(&position, 0, sizeof(position));
    position.file_id = callee_file;
    position.line = __LINE__ + 1;
    position.statement_begin = 1;
    formals[0] = DSL_Builder_Declare_PU_Formal
                     (callee, "cipher_input", 0, tensor_ty, &position);
    ++position.line;
    formals[1] = DSL_Builder_Declare_PU_Formal
                     (callee, "plain_weight", 1, tensor_ty, &position);
    ++position.line;
    result_formal = DSL_Builder_Declare_PU_Result
                        (callee, "cipher_output", 0, tensor_ty,
                         DSL_PU_RESULT_TENSOR, &position);
    attribute.name = "attr.broadcast_rule";
    attribute.value = "none";
    kids[0] = formals[0];
    kids[1] = formals[0];
    callee_result = DSL_Builder_Create_Operator
        (DSL_Opcode_Find(DSL_Domain_Find("common"),
                         DSL_OPCODE_COMMON_ADD, 1),
         1, kids, 2, &attribute, 1);
    RUNTIME_INTERFACE_CHECK
        (callee != NULL && callee_file != 0 && formals[0] != NULL &&
         formals[1] != NULL && result_formal != NULL &&
         callee_result != NULL &&
         DSL_Builder_Set_Value_Source_Position(callee_result, &position) &&
         DSL_Builder_Return_PU_Values(callee, &callee_result, 1),
         "callee construction");

    caller = DSL_Builder_Create_Minimal_PU("runtime_interface_caller");
    UINT32 caller_file = DSL_Builder_Register_Source_File(caller, __FILE__);
    position.file_id = caller_file;
    position.line = __LINE__ + 1;
    constants[0] = DSL_Builder_Create_Tensor_Constant
                       ("cipher_seed", tensor_ty, "float32", 2, "[2,2]",
                        "zero_init", "0");
    constants[1] = DSL_Builder_Create_Tensor_Constant
                       ("plain_seed", tensor_ty, "float32", 2, "[2,2]",
                        "one_init", "1");
    kids[0] = constants[0];
    kids[1] = constants[0];
    arguments[0] = DSL_Builder_Create_Operator
        (DSL_Opcode_Find(DSL_Domain_Find("common"),
                         DSL_OPCODE_COMMON_ADD, 1),
         1, kids, 2, &attribute, 1);
    kids[0] = constants[1];
    kids[1] = constants[1];
    arguments[1] = DSL_Builder_Create_Operator
        (DSL_Opcode_Find(DSL_Domain_Find("common"),
                         DSL_OPCODE_COMMON_ADD, 1),
         1, kids, 2, &attribute, 1);
    RUNTIME_INTERFACE_CHECK
        (DSL_Builder_Set_Value_Source_Position(constants[0], &position) &&
         DSL_Builder_Set_Value_Source_Position(constants[1], &position) &&
         DSL_Builder_Set_Value_Source_Position(arguments[0], &position) &&
         DSL_Builder_Set_Value_Source_Position(arguments[1], &position),
         "caller source positions");
    memset(&callsite_info, 0, sizeof(callsite_info));
    callsite_info.canonical_class_name = "RuntimeInterfaceCallee";
    callsite_info.instance_path = "runtime.projected";
    callsite_info.context_identity = "runtime.projected.call";
    callsite_info.call_ordinal = 0;
    callsite_info.source_position = position;
    call = DSL_Builder_Create_PU_Call
               (caller, callee, arguments, 2, result_names, 1,
                &callsite_info);
    RUNTIME_INTERFACE_CHECK
        (caller != NULL && caller_file != 0 && constants[0] != NULL &&
         constants[1] != NULL && arguments[0] != NULL &&
         arguments[1] != NULL && call != NULL &&
         DSL_Builder_Get_PU_Call_Result(call, 0, &call_result) &&
         DSL_Builder_Set_PU_Call_Argument_Role
             (call, 0, 0, "fhe.runtime.cipher_input") &&
         DSL_Builder_Set_PU_Call_Argument_Role
             (call, 1, 1, "fhe.runtime.plain_weight") &&
         DSL_Call_Image_Find_Callsite(call, &callsite),
         "caller and call construction");
    if (failed)
        return failed;

    memset(values, 0, sizeof(values));
    DSL_BUILDER_VALUE source_values[7] = {
        formals[0], formals[1], result_formal, callee_result,
        arguments[0], arguments[1], call_result
    };
    ST_IDX owners[7] = {
        PU_Info_proc_sym(callee), PU_Info_proc_sym(callee),
        PU_Info_proc_sym(callee), PU_Info_proc_sym(callee),
        PU_Info_proc_sym(caller), PU_Info_proc_sym(caller),
        PU_Info_proc_sym(caller)
    };
    TY_IDX handles[7] = {
        cipher_ty, plain_ty, cipher_ty, cipher_ty,
        cipher_ty, plain_ty, cipher_ty
    };
    UINT32 kinds[7] = {
        DSL_RUNTIME_BINDING_INPUT_FORMAL,
        DSL_RUNTIME_BINDING_INPUT_FORMAL,
        DSL_RUNTIME_BINDING_RESULT_FORMAL,
        DSL_RUNTIME_BINDING_LOCAL_VALUE,
        DSL_RUNTIME_BINDING_LOCAL_VALUE,
        DSL_RUNTIME_BINDING_LOCAL_VALUE,
        DSL_RUNTIME_BINDING_LOCAL_VALUE
    };
    UINT32 ordinals[7] = {
        0, 1, 2,
        DSL_RUNTIME_INTERFACE_INVALID_ORDINAL,
        DSL_RUNTIME_INTERFACE_INVALID_ORDINAL,
        DSL_RUNTIME_INTERFACE_INVALID_ORDINAL,
        DSL_RUNTIME_INTERFACE_INVALID_ORDINAL
    };
    for (UINT32 i = 0; i < 7; ++i) {
        values[i].owner_pu_st = owners[i];
        values[i].source_value_id =
            DSL_Builder_Get_Value_Image_Id(source_values[i]);
        values[i].expected_source_st =
            DSL_Builder_Get_Value_Result_Symbol(source_values[i]);
        values[i].expected_source_ty = tensor_ty;
        values[i].handle_ty = handles[i];
        values[i].binding_kind = kinds[i];
        values[i].formal_ordinal = ordinals[i];
    }
    memset(calls, 0, sizeof(calls));
    for (UINT32 i = 0; i < 3; ++i) {
        calls[i].owner_pu_st = PU_Info_proc_sym(caller);
        calls[i].callsite_id = callsite.id;
        calls[i].actual_ordinal = i;
        calls[i].callee_formal_ordinal = i;
        calls[i].direction = i < 2 ? DSL_RUNTIME_CALL_INPUT :
                                     DSL_RUNTIME_CALL_RESULT;
        calls[i].source_value_id = values[4 + i].source_value_id;
    }
    plan.values = values;
    plan.value_count = 7;
    plan.calls = calls;
    plan.call_count = 3;

    UINT32 caller_st_count = ST_Table_Size(CURRENT_SYMTAB);
    DSL_CALL_ABI_IMAGE_HEADER crossed_abi_header;
    DSL_Call_ABI_Image_Get_Header(&crossed_abi_header);
    UINT64 crossed_abi_size = DSL_CALL_ABI_IMAGE_HEADER_SIZE +
        (UINT64)crossed_abi_header.argument_count *
            DSL_CALL_ARGUMENT_RECORD_SIZE;
    unsigned char *crossed_abi = new unsigned char[crossed_abi_size];
    memcpy(crossed_abi, &crossed_abi_header,
           sizeof(crossed_abi_header));
    DSL_CALL_ARGUMENT_RECORD *crossed_abi_rows =
        (DSL_CALL_ARGUMENT_RECORD *)
            (crossed_abi + DSL_CALL_ABI_IMAGE_HEADER_SIZE);
    for (UINT32 i = 1; i <= crossed_abi_header.argument_count; ++i)
        DSL_Call_ABI_Image_Get_Argument(i, &crossed_abi_rows[i - 1]);
    UINT32 saved_formal0 = crossed_abi_rows[0].callee_formal_ordinal;
    UINT32 saved_formal1 = crossed_abi_rows[1].callee_formal_ordinal;
    crossed_abi_rows[0].callee_formal_ordinal = 1;
    crossed_abi_rows[1].callee_formal_ordinal = 0;
    RUNTIME_INTERFACE_CHECK
        (DSL_Call_ABI_Image_Load_Mapped
             (crossed_abi, crossed_abi_size, stderr),
         "crossed canonical call ABI fixture");
    DSL_RUNTIME_VALUE_PROJECTION_REQUEST crossed_values[7];
    memcpy(crossed_values, values, sizeof(values));
    crossed_values[1].handle_ty = cipher_ty;
    crossed_values[5].handle_ty = cipher_ty;
    DSL_RUNTIME_CALL_PROJECTION_REQUEST crossed_calls[3];
    memcpy(crossed_calls, calls, sizeof(calls));
    crossed_calls[0].callee_formal_ordinal = 1;
    crossed_calls[1].callee_formal_ordinal = 0;
    DSL_RUNTIME_INTERFACE_PLAN crossed_plan = plan;
    crossed_plan.values = crossed_values;
    crossed_plan.calls = crossed_calls;
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Apply_PU
              (caller, &crossed_plan, NULL, &apply_result) &&
         ST_Table_Size(CURRENT_SYMTAB) == caller_st_count &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "crossed standard ABI rejects before mutation");
    crossed_abi_rows[0].callee_formal_ordinal = saved_formal0;
    crossed_abi_rows[1].callee_formal_ordinal = saved_formal1;
    RUNTIME_INTERFACE_CHECK
        (DSL_Call_ABI_Image_Load_Mapped
             (crossed_abi, crossed_abi_size, stderr),
         "restore positional canonical call ABI");

    DSL_RUNTIME_CALL_PROJECTION_REQUEST bad_calls[3];
    memcpy(bad_calls, calls, sizeof(calls));
    bad_calls[1].callee_formal_ordinal = 0;
    DSL_RUNTIME_INTERFACE_PLAN bad_plan = plan;
    bad_plan.calls = bad_calls;
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Apply_PU
              (caller, &bad_plan, NULL, &apply_result) &&
         ST_Table_Size(CURRENT_SYMTAB) == caller_st_count &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "complete preflight rejects before mutation");

    DSL_RUNTIME_VALUE_PROJECTION_REQUEST cross_owner_values[8];
    memcpy(cross_owner_values, values, sizeof(values));
    cross_owner_values[7] = values[3];
    cross_owner_values[7].owner_pu_st = PU_Info_proc_sym(caller);
    DSL_RUNTIME_INTERFACE_PLAN cross_owner_plan = plan;
    cross_owner_plan.values = cross_owner_values;
    cross_owner_plan.value_count = 8;
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Plan_Validate(&cross_owner_plan, NULL),
         "cross-PU colliding local value rejects");

    DSL_RUNTIME_INTERFACE_PLAN omitted_result_plan = plan;
    omitted_result_plan.call_count = 2;
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Apply_PU
              (caller, &omitted_result_plan, NULL, &apply_result) &&
         ST_Table_Size(CURRENT_SYMTAB) == caller_st_count &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "omitted result call rejects before mutation");

    WN *physical_call = const_cast<WN *>
                            (DSL_Call_Image_Get_Call_WN(callsite.id));
    WN *physical_parm = WN_kid(physical_call, 0);
    UINT32 saved_parm_flags = WN_parm_flag(physical_parm);
    WN_parm_flag(physical_parm) &= ~WN_PARM_PASSED_NOT_SAVED;
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Apply_PU
              (caller, &plan, NULL, &apply_result) &&
         ST_Table_Size(CURRENT_SYMTAB) == caller_st_count &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "inexact source PARM flags reject before mutation");
    WN_parm_flag(physical_parm) = saved_parm_flags;
    TY_IDX saved_parm_ty = WN_ty(physical_parm);
    WN_set_ty(physical_parm,
              Make_Pointer_Type(MTYPE_To_TY(MTYPE_I4)));
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Apply_PU
              (caller, &plan, NULL, &apply_result) &&
         ST_Table_Size(CURRENT_SYMTAB) == caller_st_count &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "inexact source PARM type rejects before mutation");
    WN_set_ty(physical_parm, saved_parm_ty);

    RUNTIME_INTERFACE_CHECK(DSL_Builder_Select_PU(caller),
                            "select caller for predefined type guard");
    TY_IDX saved_void_ty = MTYPE_To_TY(MTYPE_V);
    UINT32 before_ty_count = TY_Table_Size();
    UINT32 before_tylist_count = TYLIST_Table_Size();
    WN *before_entry = PU_Info_tree_ptr(caller);
    MTYPE_To_TY(MTYPE_V) = TY_IDX_ZERO;
    BOOL uninitialized_accepted = DSL_Runtime_Interface_Apply_PU
        (caller, &plan, NULL, &apply_result);
    MTYPE_To_TY(MTYPE_V) = saved_void_ty;
    RUNTIME_INTERFACE_CHECK
        (saved_void_ty != TY_IDX_ZERO && !uninitialized_accepted &&
         TY_Table_Size() == before_ty_count &&
         TYLIST_Table_Size() == before_tylist_count &&
         PU_Info_tree_ptr(caller) == before_entry &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "uninitialized predefined void type rejects before mutation");

    RUNTIME_INTERFACE_CHECK
        (DSL_Runtime_Interface_Plan_Validate(&plan, stderr) &&
         DSL_Builder_Select_PU(caller) &&
         DSL_Runtime_Interface_Apply_PU
             (caller, &plan, stderr, &apply_result) &&
         apply_result.value_projection_count == 3 &&
         apply_result.call_projection_count == 3 &&
         apply_result.rewritten_call_count == 3,
         "caller runtime projection");
    RUNTIME_INTERFACE_CHECK
        (DSL_Builder_Select_PU(callee) &&
         DSL_Runtime_Interface_Apply_PU
             (callee, &plan, stderr, &apply_result) &&
         apply_result.value_projection_count == 4 &&
         apply_result.rebuilt_formal_count == 3 &&
         apply_result.rewritten_return_count == 1 &&
         DSL_Runtime_Interface_Image_Validate(stderr),
         "callee runtime projection");

    DSL_RUNTIME_VALUE_PROJECTION_RECORD cipher_projection;
    DSL_RUNTIME_VALUE_PROJECTION_RECORD plain_projection;
    RUNTIME_INTERFACE_CHECK
        (DSL_Runtime_Interface_Image_Find_Value
             (PU_Info_proc_sym(callee), values[0].source_value_id,
              &cipher_projection) &&
         DSL_Runtime_Interface_Image_Find_Value
             (PU_Info_proc_sym(callee), values[1].source_value_id,
              &plain_projection) &&
         cipher_projection.handle_ty == cipher_ty &&
         plain_projection.handle_ty == plain_ty &&
         cipher_projection.handle_ty != plain_projection.handle_ty &&
         ST_Srcpos(St_Table[cipher_projection.handle_st]) ==
             ST_Srcpos(St_Table[values[0].expected_source_st]),
         "exact handle identity and source position");
    RUNTIME_INTERFACE_CHECK
        (DSL_PU_Interface_Image_Validate_PU(callee, stderr) &&
         DSL_Call_ABI_Image_Validate_PU(callee, stderr) &&
         !DSL_Runtime_Interface_Validate_PU(callee, NULL),
         "projected ABI validates while live DSL remains fail-closed");
    RUNTIME_INTERFACE_CHECK(DSL_Builder_Select_PU(caller) &&
                            DSL_Call_ABI_Image_Validate_PU(caller, stderr),
                            "caller projected call ABI");

    Remove_Runtime_Interface_DSL_Definitions(PU_Info_tree_ptr(caller));
    physical_call = const_cast<WN *>
                        (DSL_Call_Image_Get_Call_WN(callsite.id));
    physical_parm = WN_kid(physical_call, 0);
    saved_parm_flags = WN_parm_flag(physical_parm);
    WN_parm_flag(physical_parm) &= ~WN_PARM_READ_ONLY;
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Validate_PU(caller, NULL),
         "projected call rejects inexact input flags");
    WN_parm_flag(physical_parm) = saved_parm_flags;
    RUNTIME_INTERFACE_CHECK
        (DSL_Runtime_Interface_Validate_PU(caller, stderr) &&
         DSL_Builder_Select_PU(callee),
         "caller runtime interface after semantic lowering");
    Remove_Runtime_Interface_DSL_Definitions(PU_Info_tree_ptr(callee));
    RUNTIME_INTERFACE_CHECK
        (DSL_Runtime_Interface_Validate_PU(callee, stderr) &&
         DSL_Runtime_Interface_Image_Validate(stderr),
         "callee runtime interface after semantic lowering");

    DSL_RUNTIME_INTERFACE_IMAGE_HEADER header;
    DSL_Runtime_Interface_Image_Get_Header(&header);
    UINT64 image_size = DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE +
        (UINT64)header.value_projection_count *
            DSL_RUNTIME_VALUE_PROJECTION_RECORD_SIZE +
        (UINT64)header.call_projection_count *
            DSL_RUNTIME_CALL_PROJECTION_RECORD_SIZE;
    unsigned char *image = new unsigned char[image_size];
    memcpy(image, &header, sizeof(header));
    DSL_RUNTIME_VALUE_PROJECTION_RECORD *value_rows =
        (DSL_RUNTIME_VALUE_PROJECTION_RECORD *)
            (image + DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE);
    for (UINT32 i = 1; i <= header.value_projection_count; ++i)
        DSL_Runtime_Interface_Image_Get_Value(i, &value_rows[i - 1]);
    DSL_RUNTIME_CALL_PROJECTION_RECORD *call_rows =
        (DSL_RUNTIME_CALL_PROJECTION_RECORD *)
            ((unsigned char *)value_rows +
             (UINT64)header.value_projection_count *
                 DSL_RUNTIME_VALUE_PROJECTION_RECORD_SIZE);
    for (UINT32 i = 1; i <= header.call_projection_count; ++i)
        DSL_Runtime_Interface_Image_Get_Call(i, &call_rows[i - 1]);
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Image_Load_Mapped
              (image, image_size - 1, NULL),
         "truncated runtime image rejects");
    DSL_RUNTIME_INTERFACE_IMAGE_HEADER saved_header =
        *(DSL_RUNTIME_INTERFACE_IMAGE_HEADER *)image;
    ((DSL_RUNTIME_INTERFACE_IMAGE_HEADER *)image)->call_projection_count = 2;
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Image_Load_Mapped
              (image,
               image_size - DSL_RUNTIME_CALL_PROJECTION_RECORD_SIZE,
               NULL),
         "mapped image missing result call rejects");
    *(DSL_RUNTIME_INTERFACE_IMAGE_HEADER *)image = saved_header;
    ST_IDX saved_owner = value_rows[6].owner_pu_st;
    ST_IDX saved_handle_st = value_rows[6].handle_st;
    value_rows[6].owner_pu_st = PU_Info_proc_sym(caller);
    value_rows[6].handle_st =
        make_ST_IDX(ST_Table_Size(CURRENT_SYMTAB) + 8, CURRENT_SYMTAB);
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Image_Load_Mapped(image, image_size, NULL),
         "mapped cross-PU colliding local value rejects");
    value_rows[6].owner_pu_st = saved_owner;
    value_rows[6].handle_st = saved_handle_st;
    ST_IDX saved_source_st = value_rows[0].source_st;
    value_rows[0].source_st =
        make_ST_IDX(ST_Table_Size(CURRENT_SYMTAB) + 8, CURRENT_SYMTAB);
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Image_Load_Mapped(image, image_size, NULL),
         "mapped out-of-range source symbol rejects");
    value_rows[0].source_st = saved_source_st;
    crossed_abi_rows[0].callee_formal_ordinal = 1;
    crossed_abi_rows[1].callee_formal_ordinal = 0;
    RUNTIME_INTERFACE_CHECK
        (DSL_Call_ABI_Image_Load_Mapped
             (crossed_abi, crossed_abi_size, stderr),
         "mapped crossed canonical call ABI fixture");
    TY_IDX saved_caller_plain_ty = value_rows[1].handle_ty;
    TY_IDX saved_callee_plain_ty = value_rows[4].handle_ty;
    UINT32 saved_call0_formal = call_rows[0].callee_formal_ordinal;
    UINT32 saved_call1_formal = call_rows[1].callee_formal_ordinal;
    value_rows[1].handle_ty = cipher_ty;
    value_rows[4].handle_ty = cipher_ty;
    call_rows[0].callee_formal_ordinal = 1;
    call_rows[1].callee_formal_ordinal = 0;
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Image_Load_Mapped(image, image_size, NULL),
         "mapped crossed standard ABI rejects");
    value_rows[1].handle_ty = saved_caller_plain_ty;
    value_rows[4].handle_ty = saved_callee_plain_ty;
    call_rows[0].callee_formal_ordinal = saved_call0_formal;
    call_rows[1].callee_formal_ordinal = saved_call1_formal;
    crossed_abi_rows[0].callee_formal_ordinal = saved_formal0;
    crossed_abi_rows[1].callee_formal_ordinal = saved_formal1;
    RUNTIME_INTERFACE_CHECK
        (DSL_Call_ABI_Image_Load_Mapped
             (crossed_abi, crossed_abi_size, stderr),
         "restore mapped positional call ABI");
    delete [] crossed_abi;
    TY_IDX saved_handle_ty = value_rows[1].handle_ty;
    value_rows[1].handle_ty = cipher_ty;
    RUNTIME_INTERFACE_CHECK
        (!DSL_Runtime_Interface_Image_Load_Mapped(image, image_size, NULL),
         "cross-role exact handle mismatch rejects");
    value_rows[1].handle_ty = saved_handle_ty;
    RUNTIME_INTERFACE_CHECK
        (DSL_Runtime_Interface_Image_Load_Mapped(image, image_size, stderr) &&
         DSL_Runtime_Interface_Image_Value_Count() == 7 &&
         DSL_Runtime_Interface_Image_Call_Count() == 3,
         "valid runtime image reloads after malformed input");
    delete [] image;

    (void) unlink(artifact);
    RUNTIME_INTERFACE_CHECK
        (Write_Runtime_Interface_Artifact(artifact, callee, caller),
         "runtime interface mapped-image finalization");
    if (!failed)
        printf("DSL runtime interface projection contract passed\n");
#undef RUNTIME_INTERFACE_CHECK
    return failed;
}

static int
Check_Program_Interface_Cycle_Rejection(void)
{
    DSL_BUILDER_PROGRAM_UNIT pu[3];
    DSL_BUILDER_PU_SOURCE_IDENTITY identity;
    DSL_BUILDER_CALLSITE_INFO callsite_info;
    DSL_CALLSITE_METADATA_RECORD callsite[3];
    DSL_RUNTIME_INPUT_REQUEST input;
    DSL_RUNTIME_INPUT_BINDING_REQUEST binding[3];
    DSL_RUNTIME_INPUT_CALL_REQUEST call[3];
    DSL_PROGRAM_INTERFACE_PLAN program_plan;
    DSL_RUNTIME_INTERFACE_PLAN runtime_plan;
    TY_IDX handle_ty;
    UINT32 file_id[3];
    const char *name[3] = {
        "program_interface_cycle_root",
        "program_interface_cycle_a",
        "program_interface_cycle_b"
    };
    int failed = 0;
#define PROGRAM_CYCLE_CHECK(condition, message) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "program cycle check failed: %s\n", message); \
            failed = 1; \
        } \
    } while (0)

    PROGRAM_CYCLE_CHECK(DSL_Builder_Begin_Program(),
                        "program initialization");
    handle_ty = Create_Runtime_Interface_Handle_TY
                    ("program_interface_cycle_resource_v1");
    for (UINT32 i = 0; i < 3; ++i) {
        pu[i] = DSL_Builder_Create_Minimal_PU(name[i]);
        file_id[i] = DSL_Builder_Register_Source_File(pu[i], __FILE__);
        memset(&identity, 0, sizeof(identity));
        identity.canonical_definition_name = name[i];
        identity.defining_module = "dsl_builder_contract_test";
        identity.defining_file = __FILE__;
        identity.defining_line = __LINE__;
        PROGRAM_CYCLE_CHECK
            (pu[i] != NULL && file_id[i] != 0 &&
             DSL_Builder_Set_PU_Source_Identity(pu[i], &identity) &&
             DSL_Builder_Return_PU_Values(pu[i], NULL, 0),
             "cycle PU construction");
    }
    const UINT32 caller_index[3] = { 0, 1, 2 };
    const UINT32 callee_index[3] = { 1, 2, 1 };
    for (UINT32 i = 0; i < 3; ++i) {
        memset(&callsite_info, 0, sizeof(callsite_info));
        callsite_info.canonical_class_name = name[callee_index[i]];
        callsite_info.instance_path = "program.interface.cycle";
        callsite_info.context_identity = name[caller_index[i]];
        callsite_info.call_ordinal = i;
        callsite_info.source_position.file_id = file_id[caller_index[i]];
        callsite_info.source_position.line = __LINE__ + i + 1;
        callsite_info.source_position.statement_begin = 1;
        DSL_BUILDER_CALL builder_call = DSL_Builder_Create_PU_Call
            (pu[caller_index[i]], pu[callee_index[i]], NULL, 0, NULL, 0,
             &callsite_info);
        PROGRAM_CYCLE_CHECK
            (builder_call != NULL &&
             DSL_Call_Image_Find_Callsite(builder_call, &callsite[i]),
             "cycle call construction");
    }
    if (failed)
        return failed;

    memset(&input, 0, sizeof(input));
    input.input_kind = DSL_RUNTIME_INPUT_OPAQUE_RESOURCE;
    input.stable_role = "fhe.cycle.resource";
    input.handle_ty = handle_ty;
    memset(binding, 0, sizeof(binding));
    for (UINT32 i = 0; i < 3; ++i) {
        USRCPOS source_position;
        USRCPOS_clear(source_position);
        USRCPOS_filenum(source_position) = file_id[i];
        USRCPOS_linenum(source_position) = __LINE__ + i + 1;
        binding[i].owner_pu_st = PU_Info_proc_sym(pu[i]);
        binding[i].runtime_input_index = i == 0 ? 0 :
            DSL_PROGRAM_INTERFACE_INVALID_REQUEST_INDEX;
        binding[i].handle_ty = handle_ty;
        binding[i].binding_kind = i == 0 ?
            DSL_RUNTIME_INPUT_BINDING_ROOT_RESOURCE :
            DSL_RUNTIME_INPUT_BINDING_THREADED_FORMAL;
        binding[i].semantic_role = "fhe.cycle.resource";
        binding[i].source_position = USRCPOS_srcpos(source_position);
    }
    const UINT32 caller_binding[3] = { 0, 1, 2 };
    const UINT32 callee_binding[3] = { 1, 2, 1 };
    for (UINT32 i = 0; i < 3; ++i) {
        call[i].callsite_id = callsite[i].id;
        call[i].caller_binding_index = caller_binding[i];
        call[i].callee_binding_index = callee_binding[i];
    }
    memset(&program_plan, 0, sizeof(program_plan));
    program_plan.runtime_inputs = &input;
    program_plan.runtime_input_count = 1;
    program_plan.runtime_input_bindings = binding;
    program_plan.runtime_input_binding_count = 3;
    program_plan.runtime_input_calls = call;
    program_plan.runtime_input_call_count = 3;
    memset(&runtime_plan, 0, sizeof(runtime_plan));
    WN *tree_snapshot[3] = {
        PU_Info_tree_ptr(pu[0]), PU_Info_tree_ptr(pu[1]),
        PU_Info_tree_ptr(pu[2])
    };
    UINT32 ty_count = TY_Table_Size();
    UINT32 value_count = DSL_IR_Image_Value_Count();
    PROGRAM_CYCLE_CHECK
        (!DSL_Program_Interface_Plan_Validate
              (&program_plan, &runtime_plan, NULL) &&
         PU_Info_tree_ptr(pu[0]) == tree_snapshot[0] &&
         PU_Info_tree_ptr(pu[1]) == tree_snapshot[1] &&
         PU_Info_tree_ptr(pu[2]) == tree_snapshot[2] &&
         TY_Table_Size() == ty_count &&
         DSL_IR_Image_Value_Count() == value_count &&
         DSL_Program_Interface_Image_Runtime_Input_Count() == 0 &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "complete cyclic resource graph rejects without mutation");
    if (!failed)
        printf("DSL program interface cycle rejection passed\n");
#undef PROGRAM_CYCLE_CHECK
    return failed;
}

/* Exercise driver-selected caller/callee interface transactions and mapped
 * validation, including rollback and malformed images. The final physical
 * fixture models opaque handle definitions only, not numerical execution.
 */
static int
Check_Program_Interface_Evolution(void)
{
    const char *artifact = getenv("OPEN64_DSL_PROGRAM_INTERFACE_ARTIFACT");
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_PROGRAM_UNIT callee;
    DSL_BUILDER_PROGRAM_UNIT caller;
    DSL_BUILDER_VALUE formals[3];
    DSL_BUILDER_VALUE result_formal;
    DSL_BUILDER_VALUE callee_result;
    DSL_BUILDER_VALUE constants[2];
    DSL_BUILDER_VALUE arguments[3];
    DSL_BUILDER_VALUE call_result[2];
    DSL_BUILDER_CALL builder_call[2];
    DSL_BUILDER_CALLSITE_INFO callsite_info;
    DSL_BUILDER_PU_SOURCE_IDENTITY source_identity;
    DSL_CALLSITE_METADATA_RECORD callsite[2];
    DSL_CALL_ARGUMENT_RECORD live_argument[2];
    DSL_CALL_ARGUMENT_RECORD retired_argument[4];
    DSL_PU_FORMAL_RECORD live_formal;
    DSL_PU_FORMAL_RECORD retired_formal[2];
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    DSL_BUILDER_VALUE kids[2];
    const char *result_names[1] = { "program_interface_result" };
    DSL_RUNTIME_VALUE_PROJECTION_REQUEST values[6];
    DSL_RUNTIME_CALL_PROJECTION_REQUEST calls[4];
    DSL_RUNTIME_INTERFACE_PLAN runtime_plan;
    DSL_RETIRED_FORMAL_REQUEST retired_formals[2];
    DSL_RETIRED_CALL_ARGUMENT_REQUEST retired_arguments[4];
    DSL_RUNTIME_INPUT_REQUEST inputs[6];
    DSL_RUNTIME_INPUT_BINDING_REQUEST bindings[12];
    DSL_RUNTIME_INPUT_CALL_REQUEST input_calls[12];
    DSL_PROGRAM_INTERFACE_PLAN program_plan;
    DSL_PROGRAM_INTERFACE_RESULT result;
    TY_IDX tensor_ty;
    TY_IDX cipher_ty;
    TY_IDX model_ty;
    TY_IDX plain_ty;
    TY_IDX wrong_tensor_ty;
    TCON_IDX coefficient_tcon[3];
    TCON_IDX external_tcon[2];
    DSL_TENSOR_TCON_CREATE_INFO tcon_info;
    DSL_BUILDER_EXTERNAL_TENSOR_REFERENCE external_reference;
    DSL_BUILDER_VALUE external_tensor[2];
    int failed = 0;
#define PROGRAM_INTERFACE_CHECK(condition, message) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "program interface check failed: %s\n", \
                    message); \
            failed = 1; \
        } \
    } while (0)

    if (artifact == NULL || artifact[0] == '\0') {
        fprintf(stderr, "program interface artifact path is required\n");
        return 1;
    }
    PROGRAM_INTERFACE_CHECK(DSL_Builder_Begin_Program(),
                            "program initialization");
    DSL_Opcode_Register_Common_Substrate();
    memset(&type_core, 0, sizeof(type_core));
    type_core.kind = "tensor";
    type_core.dtype = "float32";
    type_core.rank = 4;
    type_core.logical_shape = "[1,1,2,2]";
    tensor_ty = DSL_Builder_Create_Tensor_Type_Core
                    ("program_interface_tensor", MTYPE_To_TY(MTYPE_F4),
                     &type_core);
    TY_tensor_bind_attribute
        (tensor_ty, TY_TENSOR_SCHEMA_LAYOUT, "row_major");
    TY_tensor_bind_attribute
        (tensor_ty, TY_TENSOR_SCHEMA_PLACEMENT, "side_file");
    TY_tensor_bind_attribute
        (tensor_ty, TY_TENSOR_SCHEMA_MEMORY, "external_data");
    PROGRAM_INTERFACE_CHECK(TY_tensor_seal(tensor_ty),
                            "canonical tensor descriptor");
    DSL_BUILDER_TENSOR_TYPE_CORE wrong_core = type_core;
    wrong_core.rank = 1;
    wrong_core.logical_shape = "[4]";
    wrong_tensor_ty = DSL_Builder_Create_Tensor_Type_Core
                          ("program_interface_wrong_tensor",
                           MTYPE_To_TY(MTYPE_F4), &wrong_core);
    TY_tensor_bind_attribute
        (wrong_tensor_ty, TY_TENSOR_SCHEMA_LAYOUT, "row_major");
    TY_tensor_bind_attribute
        (wrong_tensor_ty, TY_TENSOR_SCHEMA_PLACEMENT, "side_file");
    TY_tensor_bind_attribute
        (wrong_tensor_ty, TY_TENSOR_SCHEMA_MEMORY, "external_data");
    PROGRAM_INTERFACE_CHECK(TY_tensor_seal(wrong_tensor_ty),
                            "alternate canonical tensor descriptor");
    cipher_ty = Create_Runtime_Interface_Handle_TY
                    ("program_interface_ciphertext_v1");
    model_ty = Create_Runtime_Interface_Handle_TY
                   ("program_interface_model_v1");
    plain_ty = Create_Runtime_Interface_Handle_TY
                   ("program_interface_plaintext_v1");
    memset(&tcon_info, 0, sizeof(tcon_info));
    tcon_info.descriptor_ty = tensor_ty;
    tcon_info.scalar_tcon = Enter_tcon(Host_To_Targ_Float(MTYPE_F4, 0.0));
    tcon_info.element_mtype = MTYPE_F4;
    tcon_info.element_count = 4;
    tcon_info.logical_bytes = 16;
    tcon_info.required_alignment = 16;
    tcon_info.element_size = 4;
    PROGRAM_INTERFACE_CHECK
        (DSL_Tensor_TCON_Create_Zero
             (&tcon_info, &coefficient_tcon[0], NULL),
         "stage0 coefficient TCON");
    tcon_info.scalar_tcon = Enter_tcon(Host_To_Targ_Float(MTYPE_F4, 1.0));
    tcon_info.scalar_integer_value = 1;
    PROGRAM_INTERFACE_CHECK
        (DSL_Tensor_TCON_Create_One
             (&tcon_info, &coefficient_tcon[1], NULL),
         "stage1 coefficient TCON");
    tcon_info.scalar_tcon = Enter_tcon(Host_To_Targ_Float(MTYPE_F4, 2.0));
    tcon_info.scalar_integer_value = 2;
    PROGRAM_INTERFACE_CHECK
        (DSL_Tensor_TCON_Create_Splat
             (&tcon_info, &coefficient_tcon[2], NULL),
         "stage2 coefficient TCON");
    memset(&tcon_info, 0, sizeof(tcon_info));
    tcon_info.descriptor_ty = tensor_ty;
    tcon_info.element_mtype = MTYPE_F4;
    tcon_info.element_count = 4;
    tcon_info.logical_bytes = 16;
    tcon_info.required_alignment = 16;
    tcon_info.element_size = 4;
    tcon_info.side_path = "program_interface.safetensors";
    tcon_info.side_path_length = strlen(tcon_info.side_path);
    tcon_info.byte_length = 16;
    tcon_info.checksum_hi = 0x12345678;
    tcon_info.checksum_lo = 0x9abcdef0;
    PROGRAM_INTERFACE_CHECK
        (DSL_Tensor_TCON_Create_Side_File_Dense
             (&tcon_info, &external_tcon[0], NULL),
         "promoted external weight TCON");
    tcon_info.descriptor_ty = wrong_tensor_ty;
    tcon_info.side_path = "program_interface.safetensors";
    tcon_info.side_path_length = strlen(tcon_info.side_path);
    tcon_info.checksum_hi = 0x23456789;
    tcon_info.checksum_lo = 0xabcdef01;
    PROGRAM_INTERFACE_CHECK
        (DSL_Tensor_TCON_Create_Side_File_Dense
             (&tcon_info, &external_tcon[1], NULL),
         "promoted external bias TCON");

    callee = DSL_Builder_Create_Minimal_PU("program_interface_callee");
    UINT32 callee_file = DSL_Builder_Register_Source_File(callee, __FILE__);
    memset(&source_identity, 0, sizeof(source_identity));
    source_identity.canonical_definition_name = "ProgramInterfaceCallee";
    source_identity.defining_module = "dsl_builder_contract_test";
    source_identity.defining_file = __FILE__;
    source_identity.defining_line = __LINE__;
    PROGRAM_INTERFACE_CHECK
        (DSL_Builder_Set_PU_Source_Identity(callee, &source_identity),
         "callee source identity");
    memset(&position, 0, sizeof(position));
    position.file_id = callee_file;
    position.line = __LINE__ + 1;
    position.statement_begin = 1;
    formals[0] = DSL_Builder_Declare_PU_Formal
                     (callee, "live_input", 0, tensor_ty, &position);
    ++position.line;
    formals[1] = DSL_Builder_Declare_PU_Formal
                     (callee, "dead_bn_input", 1, tensor_ty, &position);
    ++position.line;
    formals[2] = DSL_Builder_Declare_PU_Formal
                     (callee, "dead_bn_state", 2, tensor_ty, &position);
    ++position.line;
    result_formal = DSL_Builder_Declare_PU_Result
                        (callee, "cipher_output", 0, tensor_ty,
                         DSL_PU_RESULT_TENSOR, &position);
    attribute.name = "attr.broadcast_rule";
    attribute.value = "none";
    kids[0] = formals[0];
    kids[1] = formals[0];
    callee_result = DSL_Builder_Create_Operator
        (DSL_Opcode_Find(DSL_Domain_Find("common"),
                         DSL_OPCODE_COMMON_ADD, 1),
         1, kids, 2, &attribute, 1);
    PROGRAM_INTERFACE_CHECK
        (callee != NULL && formals[0] != NULL && formals[1] != NULL &&
         formals[2] != NULL &&
         result_formal != NULL && callee_result != NULL &&
         DSL_Builder_Set_Value_Source_Position(callee_result, &position) &&
         DSL_Builder_Return_PU_Values(callee, &callee_result, 1),
         "callee construction");

    caller = DSL_Builder_Create_Minimal_PU("program_interface_caller");
    UINT32 caller_file = DSL_Builder_Register_Source_File(caller, __FILE__);
    memset(&source_identity, 0, sizeof(source_identity));
    source_identity.canonical_definition_name = "ProgramInterfaceCaller";
    source_identity.defining_module = "dsl_builder_contract_test";
    source_identity.defining_file = __FILE__;
    source_identity.defining_line = __LINE__;
    PROGRAM_INTERFACE_CHECK
        (DSL_Builder_Set_PU_Source_Identity(caller, &source_identity),
         "caller source identity");
    position.file_id = caller_file;
    position.line = __LINE__ + 1;
    memset(&external_reference, 0, sizeof(external_reference));
    external_reference.storage_format = "safetensors";
    external_reference.side_file = "program_interface.safetensors";
    external_reference.tensor_key = "promoted.weight";
    external_reference.byte_length = 16;
    external_reference.checksum =
        "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef";
    external_tensor[0] = DSL_Builder_Create_External_Tensor_Constant
                             ("promoted_weight", tensor_ty,
                              &external_reference);
    char external_tcon_text[2][32];
    snprintf(external_tcon_text[0], sizeof(external_tcon_text[0]), "%u",
             (UINT32)external_tcon[0]);
    PROGRAM_INTERFACE_CHECK
        (external_tensor[0] != NULL &&
         DSL_Builder_Set_Value_Source_Position
             (external_tensor[0], &position),
         "promoted external weight source");
    if (external_tensor[0] != NULL)
        ST_tensor_bind_metadata
            (DSL_Builder_Get_Value_Result_Symbol(external_tensor[0]),
             "tensor_tcon_idx", external_tcon_text[0]);
    external_reference.tensor_key = "promoted.bias";
    external_tensor[1] = DSL_Builder_Create_External_Tensor_Constant
                             ("promoted_bias", wrong_tensor_ty,
                              &external_reference);
    snprintf(external_tcon_text[1], sizeof(external_tcon_text[1]), "%u",
             (UINT32)external_tcon[1]);
    PROGRAM_INTERFACE_CHECK
        (external_tensor[1] != NULL &&
         DSL_Builder_Set_Value_Source_Position
             (external_tensor[1], &position),
         "promoted external bias source");
    if (external_tensor[1] != NULL)
        ST_tensor_bind_metadata
            (DSL_Builder_Get_Value_Result_Symbol(external_tensor[1]),
             "tensor_tcon_idx", external_tcon_text[1]);
    constants[0] = DSL_Builder_Create_Tensor_Constant
                       ("live_seed", tensor_ty, "float32", 4, "[1,1,2,2]",
                        "zero_init", "0");
    constants[1] = DSL_Builder_Create_Tensor_Constant
                       ("dead_seed", tensor_ty, "float32", 4, "[1,1,2,2]",
                        "one_init", "1");
    kids[0] = constants[0];
    kids[1] = constants[0];
    arguments[0] = DSL_Builder_Create_Operator
        (DSL_Opcode_Find(DSL_Domain_Find("common"),
                         DSL_OPCODE_COMMON_ADD, 1),
         1, kids, 2, &attribute, 1);
    kids[0] = constants[1];
    kids[1] = constants[1];
    arguments[1] = DSL_Builder_Create_Operator
        (DSL_Opcode_Find(DSL_Domain_Find("common"),
                         DSL_OPCODE_COMMON_ADD, 1),
         1, kids, 2, &attribute, 1);
    kids[0] = constants[1];
    kids[1] = constants[0];
    arguments[2] = DSL_Builder_Create_Operator
        (DSL_Opcode_Find(DSL_Domain_Find("common"),
                         DSL_OPCODE_COMMON_ADD, 1),
         1, kids, 2, &attribute, 1);
    PROGRAM_INTERFACE_CHECK
        (DSL_Builder_Set_Value_Source_Position(arguments[0], &position) &&
         DSL_Builder_Set_Value_Source_Position(arguments[1], &position) &&
         DSL_Builder_Set_Value_Source_Position(arguments[2], &position),
         "caller source positions");
    memset(&callsite_info, 0, sizeof(callsite_info));
    callsite_info.canonical_class_name = "ProgramInterfaceCallee";
    callsite_info.instance_path = "program.interface";
    callsite_info.context_identity = "program.interface.call";
    callsite_info.call_ordinal = 0;
    callsite_info.source_position = position;
    builder_call[0] = DSL_Builder_Create_PU_Call
                          (caller, callee, arguments, 3, result_names, 1,
                           &callsite_info);
    PROGRAM_INTERFACE_CHECK
        (builder_call[0] != NULL &&
         DSL_Builder_Get_PU_Call_Result
             (builder_call[0], 0, &call_result[0]) &&
         DSL_Builder_Set_PU_Call_Argument_Role
             (builder_call[0], 0, 0, "fhe.live_input") &&
         DSL_Builder_Set_PU_Call_Argument_Role
             (builder_call[0], 1, 1, "fhe.dead_bn_input") &&
         DSL_Builder_Set_PU_Call_Argument_Role
             (builder_call[0], 2, 2, "fhe.dead_bn_state") &&
         DSL_Call_Image_Find_Callsite(builder_call[0], &callsite[0]) &&
         DSL_Call_ABI_Image_Find_Argument_By_Id
             (callsite[0].id, 0, &live_argument[0]) &&
         DSL_Call_ABI_Image_Find_Argument_By_Id
             (callsite[0].id, 1, &retired_argument[0]) &&
         DSL_Call_ABI_Image_Find_Argument_By_Id
             (callsite[0].id, 2, &retired_argument[1]) &&
         DSL_PU_Interface_Image_Find_Formal
             (PU_Info_proc_sym(callee), 0, &live_formal) &&
         DSL_PU_Interface_Image_Find_Formal
             (PU_Info_proc_sym(callee), 1, &retired_formal[0]) &&
         DSL_PU_Interface_Image_Find_Formal
             (PU_Info_proc_sym(callee), 2, &retired_formal[1]),
         "first caller and retirement identity");
    ++callsite_info.call_ordinal;
    callsite_info.context_identity = "program.interface.call.second";
    builder_call[1] = DSL_Builder_Create_PU_Call
                          (caller, callee, arguments, 3, result_names, 1,
                           &callsite_info);
    PROGRAM_INTERFACE_CHECK
        (builder_call[1] != NULL &&
         DSL_Builder_Get_PU_Call_Result
             (builder_call[1], 0, &call_result[1]) &&
         DSL_Builder_Set_PU_Call_Argument_Role
             (builder_call[1], 0, 0, "fhe.live_input") &&
         DSL_Builder_Set_PU_Call_Argument_Role
             (builder_call[1], 1, 1, "fhe.dead_bn_input") &&
         DSL_Builder_Set_PU_Call_Argument_Role
             (builder_call[1], 2, 2, "fhe.dead_bn_state") &&
         DSL_Call_Image_Find_Callsite(builder_call[1], &callsite[1]) &&
         DSL_Call_ABI_Image_Find_Argument_By_Id
             (callsite[1].id, 0, &live_argument[1]) &&
         DSL_Call_ABI_Image_Find_Argument_By_Id
             (callsite[1].id, 1, &retired_argument[2]) &&
         DSL_Call_ABI_Image_Find_Argument_By_Id
             (callsite[1].id, 2, &retired_argument[3]),
         "second caller and retirement identity");
    if (failed)
        return failed;

    memset(values, 0, sizeof(values));
    DSL_BUILDER_VALUE source_values[6] = {
        formals[0], result_formal, callee_result, arguments[0],
        call_result[0], call_result[1]
    };
    ST_IDX owners[6] = {
        PU_Info_proc_sym(callee), PU_Info_proc_sym(callee),
        PU_Info_proc_sym(callee), PU_Info_proc_sym(caller),
        PU_Info_proc_sym(caller), PU_Info_proc_sym(caller)
    };
    TY_IDX handles[6] = {
        cipher_ty, cipher_ty, cipher_ty, cipher_ty, cipher_ty, cipher_ty
    };
    UINT32 kinds[6] = {
        DSL_RUNTIME_BINDING_INPUT_FORMAL,
        DSL_RUNTIME_BINDING_RESULT_FORMAL,
        DSL_RUNTIME_BINDING_LOCAL_VALUE,
        DSL_RUNTIME_BINDING_LOCAL_VALUE,
        DSL_RUNTIME_BINDING_LOCAL_VALUE,
        DSL_RUNTIME_BINDING_LOCAL_VALUE
    };
    UINT32 ordinals[6] = {
        0, 3, DSL_RUNTIME_INTERFACE_INVALID_ORDINAL,
        DSL_RUNTIME_INTERFACE_INVALID_ORDINAL,
        DSL_RUNTIME_INTERFACE_INVALID_ORDINAL,
        DSL_RUNTIME_INTERFACE_INVALID_ORDINAL
    };
    for (UINT32 i = 0; i < 6; ++i) {
        values[i].owner_pu_st = owners[i];
        values[i].source_value_id =
            DSL_Builder_Get_Value_Image_Id(source_values[i]);
        values[i].expected_source_st =
            DSL_Builder_Get_Value_Result_Symbol(source_values[i]);
        values[i].expected_source_ty = tensor_ty;
        values[i].handle_ty = handles[i];
        values[i].binding_kind = kinds[i];
        values[i].formal_ordinal = ordinals[i];
    }
    memset(calls, 0, sizeof(calls));
    calls[0].owner_pu_st = PU_Info_proc_sym(caller);
    calls[0].callsite_id = callsite[0].id;
    calls[0].source_value_id = values[3].source_value_id;
    calls[0].actual_ordinal = 0;
    calls[0].callee_formal_ordinal = 0;
    calls[0].direction = DSL_RUNTIME_CALL_INPUT;
    calls[1].owner_pu_st = PU_Info_proc_sym(caller);
    calls[1].callsite_id = callsite[0].id;
    calls[1].source_value_id = values[4].source_value_id;
    calls[1].actual_ordinal = 3;
    calls[1].callee_formal_ordinal = 3;
    calls[1].direction = DSL_RUNTIME_CALL_RESULT;
    calls[2] = calls[0];
    calls[2].callsite_id = callsite[1].id;
    calls[3] = calls[1];
    calls[3].callsite_id = callsite[1].id;
    calls[3].source_value_id = values[5].source_value_id;
    runtime_plan.values = values;
    runtime_plan.value_count = 6;
    runtime_plan.calls = calls;
    runtime_plan.call_count = 4;

    retired_formals[0].pu_formal_id = retired_formal[0].id;
    retired_formals[0].semantic_role = "fhe.dead_bn_input";
    retired_formals[1].pu_formal_id = retired_formal[1].id;
    retired_formals[1].semantic_role = "fhe.dead_bn_state";
    retired_arguments[0].call_argument_id = retired_argument[0].id;
    retired_arguments[0].semantic_role = "fhe.dead_bn_input";
    retired_arguments[1].call_argument_id = retired_argument[1].id;
    retired_arguments[1].semantic_role = "fhe.dead_bn_state";
    retired_arguments[2].call_argument_id = retired_argument[2].id;
    retired_arguments[2].semantic_role = "fhe.dead_bn_input";
    retired_arguments[3].call_argument_id = retired_argument[3].id;
    retired_arguments[3].semantic_role = "fhe.dead_bn_state";
    memset(inputs, 0, sizeof(inputs));
    inputs[0].input_kind = DSL_RUNTIME_INPUT_OPAQUE_RESOURCE;
    inputs[0].stable_role = "fhe.model";
    inputs[0].handle_ty = model_ty;
    const char *coefficient_roles[3] = {
        "fhe.relu.coefficient.stage0", "fhe.relu.coefficient.stage1",
        "fhe.relu.coefficient.stage2"
    };
    for (UINT32 i = 0; i < 3; ++i) {
        inputs[i + 1].input_kind = DSL_RUNTIME_INPUT_TENSOR_TCON_RESOURCE;
        inputs[i + 1].source_ty = tensor_ty;
        inputs[i + 1].source_tcon = coefficient_tcon[i];
        inputs[i + 1].stable_role = coefficient_roles[i];
        inputs[i + 1].handle_ty = plain_ty;
    }
    inputs[4].input_kind = DSL_RUNTIME_INPUT_SOURCE_EXTERNAL_TENSOR;
    inputs[4].source_owner_pu_st = PU_Info_proc_sym(caller);
    inputs[4].source_value_id =
        DSL_Builder_Get_Value_Image_Id(external_tensor[0]);
    inputs[4].source_ty = tensor_ty;
    inputs[4].source_tcon = external_tcon[0];
    inputs[4].stable_role = "fhe.promoted.weight.context0";
    inputs[4].handle_ty = plain_ty;
    inputs[5].input_kind = DSL_RUNTIME_INPUT_SOURCE_EXTERNAL_TENSOR;
    inputs[5].source_owner_pu_st = PU_Info_proc_sym(caller);
    inputs[5].source_value_id =
        DSL_Builder_Get_Value_Image_Id(external_tensor[1]);
    inputs[5].source_ty = wrong_tensor_ty;
    inputs[5].source_tcon = external_tcon[1];
    inputs[5].stable_role = "fhe.promoted.bias.context0";
    inputs[5].handle_ty = plain_ty;
    memset(bindings, 0, sizeof(bindings));
    bindings[0].owner_pu_st = PU_Info_proc_sym(caller);
    bindings[0].runtime_input_index = 0;
    bindings[0].handle_ty = model_ty;
    bindings[0].binding_kind = DSL_RUNTIME_INPUT_BINDING_ROOT_RESOURCE;
    bindings[0].semantic_role = "fhe.model";
    bindings[0].source_position = ST_Srcpos
        (St_Table[DSL_Builder_Get_Value_Result_Symbol(arguments[0])]);
    bindings[1].owner_pu_st = PU_Info_proc_sym(callee);
    bindings[1].runtime_input_index =
        DSL_PROGRAM_INTERFACE_INVALID_REQUEST_INDEX;
    bindings[1].handle_ty = model_ty;
    bindings[1].binding_kind = DSL_RUNTIME_INPUT_BINDING_THREADED_FORMAL;
    bindings[1].semantic_role = "fhe.model";
    bindings[1].source_position = bindings[0].source_position;
    const UINT32 input_order[5] = { 3, 1, 2, 4, 5 };
    const char *callee_roles[5] = {
        "fhe.relu.coefficient.slot2", "fhe.relu.coefficient.slot0",
        "fhe.relu.coefficient.slot1", "fhe.promoted.weight",
        "fhe.promoted.bias"
    };
    for (UINT32 i = 0; i < 5; ++i) {
        UINT32 root_index = 2 + i * 2;
        UINT32 callee_index = root_index + 1;
        UINT32 input_index = input_order[i];
        bindings[root_index].owner_pu_st = PU_Info_proc_sym(caller);
        bindings[root_index].runtime_input_index = input_index;
        bindings[root_index].handle_ty = inputs[input_index].handle_ty;
        bindings[root_index].binding_kind = input_index >= 4 ?
            DSL_RUNTIME_INPUT_BINDING_ROOT_PROMOTED_SOURCE :
            DSL_RUNTIME_INPUT_BINDING_ROOT_RESOURCE;
        bindings[root_index].semantic_role = inputs[input_index].stable_role;
        bindings[root_index].source_position = bindings[0].source_position;
        bindings[callee_index].owner_pu_st = PU_Info_proc_sym(callee);
        bindings[callee_index].runtime_input_index =
            DSL_PROGRAM_INTERFACE_INVALID_REQUEST_INDEX;
        bindings[callee_index].handle_ty = inputs[input_index].handle_ty;
        bindings[callee_index].binding_kind =
            DSL_RUNTIME_INPUT_BINDING_THREADED_FORMAL;
        bindings[callee_index].semantic_role = callee_roles[i];
        bindings[callee_index].source_position = bindings[0].source_position;
    }
    UINT32 input_call_index = 0;
    for (UINT32 c = 0; c < 2; ++c) {
        for (UINT32 pair = 0; pair < 6; ++pair) {
            input_calls[input_call_index].callsite_id = callsite[c].id;
            input_calls[input_call_index].caller_binding_index = pair * 2;
            input_calls[input_call_index].callee_binding_index = pair * 2 + 1;
            ++input_call_index;
        }
    }
    if (getenv("OPEN64_DSL_PROGRAM_INTERFACE_PERMUTE") != NULL) {
        for (UINT32 i = 0; i < 1; ++i) {
            DSL_RETIRED_FORMAL_REQUEST temporary = retired_formals[i];
            retired_formals[i] = retired_formals[1 - i];
            retired_formals[1 - i] = temporary;
        }
        for (UINT32 i = 0; i < 2; ++i) {
            DSL_RETIRED_CALL_ARGUMENT_REQUEST temporary =
                retired_arguments[i];
            retired_arguments[i] = retired_arguments[3 - i];
            retired_arguments[3 - i] = temporary;
            DSL_RUNTIME_CALL_PROJECTION_REQUEST call_temporary = calls[i];
            calls[i] = calls[3 - i];
            calls[3 - i] = call_temporary;
        }
        for (UINT32 i = 0; i < 3; ++i) {
            DSL_RUNTIME_VALUE_PROJECTION_REQUEST temporary = values[i];
            values[i] = values[5 - i];
            values[5 - i] = temporary;
        }
        for (UINT32 i = 0; i < 3; ++i) {
            DSL_RUNTIME_INPUT_REQUEST temporary = inputs[i];
            inputs[i] = inputs[5 - i];
            inputs[5 - i] = temporary;
        }
        for (UINT32 i = 0; i < 12; ++i) {
            if (bindings[i].runtime_input_index !=
                DSL_PROGRAM_INTERFACE_INVALID_REQUEST_INDEX)
                bindings[i].runtime_input_index =
                    5 - bindings[i].runtime_input_index;
        }
        for (UINT32 i = 0; i < 6; ++i) {
            DSL_RUNTIME_INPUT_BINDING_REQUEST temporary = bindings[i];
            bindings[i] = bindings[11 - i];
            bindings[11 - i] = temporary;
        }
        for (UINT32 i = 0; i < 12; ++i) {
            input_calls[i].caller_binding_index =
                11 - input_calls[i].caller_binding_index;
            input_calls[i].callee_binding_index =
                11 - input_calls[i].callee_binding_index;
        }
        for (UINT32 i = 0; i < 6; ++i) {
            DSL_RUNTIME_INPUT_CALL_REQUEST temporary = input_calls[i];
            input_calls[i] = input_calls[11 - i];
            input_calls[11 - i] = temporary;
        }
    }
    memset(&program_plan, 0, sizeof(program_plan));
    program_plan.retired_formals = retired_formals;
    program_plan.retired_formal_count = 2;
    program_plan.retired_call_arguments = retired_arguments;
    program_plan.retired_call_argument_count = 4;
    program_plan.runtime_inputs = inputs;
    program_plan.runtime_input_count = 6;
    program_plan.runtime_input_bindings = bindings;
    program_plan.runtime_input_binding_count = 12;
    program_plan.runtime_input_calls = input_calls;
    program_plan.runtime_input_call_count = 12;

    DSL_RUNTIME_INPUT_BINDING_REQUEST bad_bindings[12];
    memcpy(bad_bindings, bindings, sizeof(bindings));
    bad_bindings[11].source_position = 0;
    DSL_PROGRAM_INTERFACE_PLAN bad_program_plan = program_plan;
    bad_program_plan.runtime_input_bindings = bad_bindings;
    PROGRAM_INTERFACE_CHECK(DSL_Builder_Select_PU(caller),
                            "select caller for invalid plan snapshot");
    WN *caller_tree_before_invalid_plan = PU_Info_tree_ptr(caller);
    UINT32 st_count_before_invalid_plan = ST_Table_Size(CURRENT_SYMTAB);
    UINT32 ty_count_before_invalid_plan = TY_Table_Size();
    UINT32 value_count_before_invalid_plan = DSL_IR_Image_Value_Count();
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Plan_Validate
              (&bad_program_plan, &runtime_plan, NULL) &&
         PU_Info_tree_ptr(caller) == caller_tree_before_invalid_plan &&
         ST_Table_Size(CURRENT_SYMTAB) == st_count_before_invalid_plan &&
         TY_Table_Size() == ty_count_before_invalid_plan &&
         DSL_IR_Image_Value_Count() == value_count_before_invalid_plan &&
         DSL_Program_Interface_Image_Runtime_Input_Count() == 0 &&
         DSL_Program_Interface_Image_Runtime_Binding_Count() == 0 &&
         DSL_Program_Interface_Image_Runtime_Call_Count() == 0 &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "invalid final binding rejects without mutation");

    DSL_RUNTIME_INPUT_REQUEST bad_inputs[6];
    UINT32 weight_input_index = DSL_PROGRAM_INTERFACE_INVALID_REQUEST_INDEX;
    UINT32 coefficient_input_index =
        DSL_PROGRAM_INTERFACE_INVALID_REQUEST_INDEX;
    for (UINT32 i = 0; i < 6; ++i) {
        if (strcmp(inputs[i].stable_role,
                   "fhe.promoted.weight.context0") == 0)
            weight_input_index = i;
        if (coefficient_input_index ==
                DSL_PROGRAM_INTERFACE_INVALID_REQUEST_INDEX &&
            inputs[i].input_kind ==
                DSL_RUNTIME_INPUT_TENSOR_TCON_RESOURCE)
            coefficient_input_index = i;
    }
    PROGRAM_INTERFACE_CHECK
        (weight_input_index != DSL_PROGRAM_INTERFACE_INVALID_REQUEST_INDEX &&
         coefficient_input_index !=
             DSL_PROGRAM_INTERFACE_INVALID_REQUEST_INDEX,
         "negative runtime input identities");
    memcpy(bad_inputs, inputs, sizeof(inputs));
    bad_inputs[weight_input_index].source_owner_pu_st =
        PU_Info_proc_sym(callee);
    bad_program_plan = program_plan;
    bad_program_plan.runtime_inputs = bad_inputs;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Plan_Validate
              (&bad_program_plan, &runtime_plan, NULL),
         "wrong external source owner rejects");
    memcpy(bad_inputs, inputs, sizeof(inputs));
    bad_inputs[weight_input_index].source_tcon = coefficient_tcon[0];
    bad_program_plan.runtime_inputs = bad_inputs;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Plan_Validate
              (&bad_program_plan, &runtime_plan, NULL),
         "wrong external source TCON rejects");
    memcpy(bad_inputs, inputs, sizeof(inputs));
    bad_inputs[coefficient_input_index].source_ty = wrong_tensor_ty;
    bad_program_plan.runtime_inputs = bad_inputs;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Plan_Validate
              (&bad_program_plan, &runtime_plan, NULL),
         "wrong coefficient descriptor TY rejects");
    memcpy(bad_bindings, bindings, sizeof(bindings));
    UINT32 root_resource_binding_index =
        DSL_PROGRAM_INTERFACE_INVALID_REQUEST_INDEX;
    for (UINT32 i = 0; i < 12; ++i) {
        if (bindings[i].binding_kind ==
            DSL_RUNTIME_INPUT_BINDING_ROOT_RESOURCE) {
            root_resource_binding_index = i;
            break;
        }
    }
    PROGRAM_INTERFACE_CHECK
        (root_resource_binding_index !=
             DSL_PROGRAM_INTERFACE_INVALID_REQUEST_INDEX,
         "negative root resource identity");
    bad_bindings[root_resource_binding_index].binding_kind =
        DSL_RUNTIME_INPUT_BINDING_ROOT_PROMOTED_SOURCE;
    bad_program_plan = program_plan;
    bad_program_plan.runtime_input_bindings = bad_bindings;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Plan_Validate
              (&bad_program_plan, &runtime_plan, NULL) &&
         DSL_Program_Interface_Image_Runtime_Input_Count() == 0 &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "crossed root binding kind rejects without mutation");
    bad_program_plan = program_plan;
    bad_program_plan.runtime_input_call_count = 11;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Plan_Validate
              (&bad_program_plan, &runtime_plan, NULL),
         "missing threaded edge rejects");
    DSL_RUNTIME_INPUT_CALL_REQUEST extra_input_calls[13];
    memcpy(extra_input_calls, input_calls, sizeof(input_calls));
    extra_input_calls[12] = input_calls[0];
    bad_program_plan = program_plan;
    bad_program_plan.runtime_input_calls = extra_input_calls;
    bad_program_plan.runtime_input_call_count = 13;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Plan_Validate
              (&bad_program_plan, &runtime_plan, NULL),
         "extra threaded edge rejects");
    DSL_RUNTIME_INPUT_CALL_REQUEST root_target_calls[12];
    memcpy(root_target_calls, input_calls, sizeof(input_calls));
    root_target_calls[0].callee_binding_index =
        root_target_calls[0].caller_binding_index;
    bad_program_plan = program_plan;
    bad_program_plan.runtime_input_calls = root_target_calls;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Plan_Validate
              (&bad_program_plan, &runtime_plan, NULL),
         "call-to-root edge rejects");

    DSL_RETIRED_FORMAL_REQUEST executable_retired_formals[3];
    DSL_RETIRED_CALL_ARGUMENT_REQUEST executable_retired_arguments[6];
    executable_retired_formals[0].pu_formal_id = live_formal.id;
    executable_retired_formals[0].semantic_role = "fhe.live_input";
    memcpy(&executable_retired_formals[1], retired_formals,
           sizeof(retired_formals));
    executable_retired_arguments[0].call_argument_id =
        live_argument[0].id;
    executable_retired_arguments[0].semantic_role = "fhe.live_input";
    executable_retired_arguments[1].call_argument_id =
        live_argument[1].id;
    executable_retired_arguments[1].semantic_role = "fhe.live_input";
    memcpy(&executable_retired_arguments[2], retired_arguments,
           sizeof(retired_arguments));
    DSL_RUNTIME_VALUE_PROJECTION_REQUEST executable_values[5];
    UINT32 executable_value_count = 0;
    for (UINT32 i = 0; i < 6; ++i) {
        if (values[i].source_value_id != live_formal.formal_value_id)
            executable_values[executable_value_count++] = values[i];
    }
    DSL_RUNTIME_CALL_PROJECTION_REQUEST executable_calls[2];
    UINT32 executable_call_count = 0;
    for (UINT32 i = 0; i < 4; ++i) {
        if (calls[i].actual_ordinal != 0)
            executable_calls[executable_call_count++] = calls[i];
    }
    DSL_PROGRAM_INTERFACE_PLAN executable_program_plan = program_plan;
    executable_program_plan.retired_formals = executable_retired_formals;
    executable_program_plan.retired_formal_count = 3;
    executable_program_plan.retired_call_arguments =
        executable_retired_arguments;
    executable_program_plan.retired_call_argument_count = 6;
    DSL_RUNTIME_INTERFACE_PLAN executable_runtime_plan = runtime_plan;
    executable_runtime_plan.values = executable_values;
    executable_runtime_plan.value_count = executable_value_count;
    executable_runtime_plan.calls = executable_calls;
    executable_runtime_plan.call_count = executable_call_count;
    PROGRAM_INTERFACE_CHECK
        (executable_value_count == 5 && executable_call_count == 2 &&
         DSL_Program_Interface_Plan_Validate
             (&executable_program_plan, &executable_runtime_plan, stderr) &&
         DSL_Builder_Select_PU(callee),
         "executable retirement plan reaches PU preflight");
    WN *callee_tree_before_live_retirement = PU_Info_tree_ptr(callee);
    UINT32 callee_st_count_before_live_retirement =
        ST_Table_Size(CURRENT_SYMTAB);
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Apply_PU
              (callee, &executable_program_plan, &executable_runtime_plan,
               NULL, &result) &&
         PU_Info_tree_ptr(callee) == callee_tree_before_live_retirement &&
         ST_Table_Size(CURRENT_SYMTAB) ==
             callee_st_count_before_live_retirement &&
         DSL_Program_Interface_Image_Retired_Formal_Count() == 0 &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "executable formal retirement rejects without mutation");

    PROGRAM_INTERFACE_CHECK(DSL_Builder_Select_PU(callee),
                            "select callee for REGION retirement test");
    DSL_REGION retirement_region = DSL_Region_Create
        (callee, NULL, "fhe.retirement.guard", 1);
    PROGRAM_INTERFACE_CHECK
        (retirement_region != NULL &&
         DSL_Region_Declare_Symbol
             (retirement_region, retired_formal[0].formal_st,
              DSL_REGION_VALUE_OUTPUT, 0,
              DSL_REGION_INTERFACE_FLAG_NONE) &&
         DSL_Region_Append_To_PU(retirement_region),
         "non-input REGION retirement rejection fixture");
    WN *retirement_region_wn = DSL_Region_WN(retirement_region);
    UINT32 st_count_before_region_retirement =
        ST_Table_Size(CURRENT_SYMTAB);
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Apply_PU
              (callee, &program_plan, &runtime_plan, NULL, &result) &&
         DSL_Region_WN(retirement_region) == retirement_region_wn &&
         ST_Table_Size(CURRENT_SYMTAB) ==
             st_count_before_region_retirement &&
         DSL_Program_Interface_Image_Retired_Formal_Count() == 0 &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "non-input REGION retirement rejects without mutation");
    PROGRAM_INTERFACE_CHECK
        (DSL_Region_Consume_WN(callee, retirement_region_wn),
         "consume retirement REGION fixture");
    WN_DELETE_FromBlock(WN_func_body(PU_Info_tree_ptr(callee)),
                        retirement_region_wn);

    TY_IDX retired_pointer_ty =
        Make_Pointer_Type(retired_formal[0].formal_ty);
    WN *retired_address = WN_CreateLda
        (OPR_LDA, Pointer_Mtype, MTYPE_V, 0, retired_pointer_ty,
         retired_formal[0].formal_st);
    WN *retired_address_eval = WN_CreateEval(retired_address);
    WN *callee_body = WN_func_body(PU_Info_tree_ptr(callee));
    WN_INSERT_BlockBefore(callee_body, WN_last(callee_body),
                          retired_address_eval);
    UINT32 st_count_before_address_retirement =
        ST_Table_Size(CURRENT_SYMTAB);
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Apply_PU
              (callee, &program_plan, &runtime_plan, NULL, &result) &&
         WN_prev(WN_last(callee_body)) == retired_address_eval &&
         ST_Table_Size(CURRENT_SYMTAB) ==
             st_count_before_address_retirement &&
         DSL_Program_Interface_Image_Retired_Formal_Count() == 0 &&
         DSL_Runtime_Interface_Image_Value_Count() == 0,
         "address-taken formal retirement rejects without mutation");
    WN_DELETE_FromBlock(callee_body, retired_address_eval);

    PROGRAM_INTERFACE_CHECK(DSL_Builder_Select_PU(callee),
                            "select callee for REGION input pruning");
    DSL_REGION pruned_region = DSL_Region_Create
        (callee, NULL, "fhe.retirement.prune", 1);
    PROGRAM_INTERFACE_CHECK
        (pruned_region != NULL &&
         DSL_Region_Declare_Symbol
             (pruned_region, retired_formal[0].formal_st,
              DSL_REGION_VALUE_INPUT, 0,
              DSL_REGION_INTERFACE_FLAG_NONE) &&
         DSL_Region_Declare_Symbol
             (pruned_region, live_formal.formal_st,
              DSL_REGION_VALUE_INPUT, 1,
              DSL_REGION_INTERFACE_FLAG_NONE) &&
         DSL_Region_Append_To_PU(pruned_region) &&
         DSL_Region_Verify_PU(callee, stderr),
         "mixed live/dead REGION input fixture");
    WN *pruned_region_wn = DSL_Region_WN(pruned_region);

    PROGRAM_INTERFACE_CHECK
        (DSL_Program_Interface_Plan_Validate
             (&program_plan, &runtime_plan, stderr) &&
         !DSL_Program_Interface_PU_Is_Committed(PU_Info_proc_sym(caller)) &&
         !DSL_Program_Interface_PU_Is_Committed(PU_Info_proc_sym(callee)) &&
         DSL_Builder_Select_PU(caller) &&
         DSL_Program_Interface_Apply_PU
             (caller, &program_plan, &runtime_plan, stderr, &result) &&
         DSL_Program_Interface_PU_Is_Committed(PU_Info_proc_sym(caller)) &&
         !DSL_Program_Interface_PU_Is_Committed(PU_Info_proc_sym(callee)) &&
         result.retired_call_argument_count == 4 &&
         result.runtime_binding_count == 6 &&
         result.runtime_call_count == 12,
         "caller-only staged program-interface transaction");

    DSL_RUNTIME_INPUT_BINDING_REQUEST mismatched_bindings[12];
    memcpy(mismatched_bindings, bindings, sizeof(bindings));
    mismatched_bindings[11].semantic_role = "fhe.mismatched_weight";
    DSL_PROGRAM_INTERFACE_PLAN mismatched_plan = program_plan;
    mismatched_plan.runtime_input_bindings = mismatched_bindings;
    PROGRAM_INTERFACE_CHECK(DSL_Builder_Select_PU(callee),
                            "select callee for mismatch test");
    WN *callee_tree_before_mismatch = PU_Info_tree_ptr(callee);
    UINT32 st_count_before_mismatch = ST_Table_Size(CURRENT_SYMTAB);
    UINT32 ty_count_before_mismatch = TY_Table_Size();
    UINT32 value_count_before_mismatch = DSL_IR_Image_Value_Count();
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Apply_PU
              (callee, &mismatched_plan, &runtime_plan, NULL, &result) &&
         PU_Info_tree_ptr(callee) == callee_tree_before_mismatch &&
         ST_Table_Size(CURRENT_SYMTAB) == st_count_before_mismatch &&
         TY_Table_Size() == ty_count_before_mismatch &&
         DSL_IR_Image_Value_Count() == value_count_before_mismatch &&
         !DSL_Program_Interface_PU_Is_Committed(PU_Info_proc_sym(callee)) &&
         DSL_Program_Interface_Image_Retired_Formal_Count() == 0 &&
         DSL_Program_Interface_Image_Retired_Call_Count() == 4 &&
         DSL_Program_Interface_Image_Runtime_Binding_Count() == 6,
         "mismatched second-PU plan rejects without mutation");

    PROGRAM_INTERFACE_CHECK
        (DSL_Program_Interface_Apply_PU
         (callee, &program_plan, &runtime_plan, stderr, &result) &&
         DSL_Program_Interface_PU_Is_Committed(PU_Info_proc_sym(caller)) &&
         DSL_Program_Interface_PU_Is_Committed(PU_Info_proc_sym(callee)) &&
         result.retired_formal_count == 2 &&
         DSL_Region_Is_Managed_WN(callee, pruned_region_wn) &&
         DSL_Region_Symbol_Use_Count
             (callee, retired_formal[0].formal_st) == 0 &&
         DSL_Region_Symbol_Use_Count(callee, live_formal.formal_st) == 1 &&
         DSL_Region_Verify_PU(callee, stderr) &&
         result.runtime_binding_count == 6 &&
         DSL_Program_Interface_Apply_PU
             (callee, &program_plan, &runtime_plan, NULL, &result) == FALSE &&
         DSL_Runtime_Interface_Image_Validate(stderr) &&
         DSL_Program_Interface_Image_Validate(stderr),
         "callee program-interface transaction");

    PROGRAM_INTERFACE_CHECK(DSL_Builder_Select_PU(caller),
                            "select caller for result initialization");
    WN *result_calls[2] = { NULL, NULL };
    WN *result_initializers[2] = { NULL, NULL };
    for (UINT32 i = 0; i < 2; ++i) {
        DSL_RUNTIME_CALL_PROJECTION_RECORD result_call;
        DSL_RUNTIME_VALUE_PROJECTION_RECORD result_value;
        WN *call = const_cast<WN *>
                       (DSL_Call_Image_Get_Call_WN(callsite[i].id));
        WN *initialize = call == NULL ? NULL : WN_prev(call);
        PROGRAM_INTERFACE_CHECK
            (DSL_Runtime_Interface_Image_Find_Call
                 (callsite[i].id, 3, &result_call) &&
             DSL_Runtime_Interface_Image_Get_Value
                 (result_call.value_projection_id, &result_value) &&
             initialize != NULL &&
             WN_operator(initialize) == OPR_STID &&
             WN_st_idx(initialize) == result_value.handle_st &&
             WN_ty(initialize) == result_value.handle_ty &&
             WN_operator(WN_kid0(initialize)) == OPR_INTCONST &&
             WN_const_val(WN_kid0(initialize)) == 0 &&
             WN_Get_Linenum(initialize) == WN_Get_Linenum(call),
             "caller-owned result handle null initialization");
        result_calls[i] = call;
        result_initializers[i] = initialize;
    }
    PROGRAM_INTERFACE_CHECK
        (result_initializers[0] != NULL &&
         DSL_Program_Interface_Validate_PU(caller, stderr),
         "result initialization validates");
    if (result_calls[0] != NULL && result_initializers[0] != NULL) {
        WN *parent = WN_func_body(PU_Info_tree_ptr(caller));
        PROGRAM_INTERFACE_CHECK(parent != NULL,
                                "result call parent block");
        if (parent != NULL) {
            WN_EXTRACT_FromBlock(parent, result_initializers[0]);
            PROGRAM_INTERFACE_CHECK
                (!DSL_Program_Interface_Validate_PU(caller, NULL),
                 "missing result initialization rejects");
            WN_INSERT_BlockBefore
                (parent, result_calls[0], result_initializers[0]);
        }
        WN_const_val(WN_kid0(result_initializers[0])) = 1;
        PROGRAM_INTERFACE_CHECK
            (!DSL_Program_Interface_Validate_PU(caller, NULL),
             "nonzero result initialization rejects");
        WN_const_val(WN_kid0(result_initializers[0])) = 0;
    }

    PROGRAM_INTERFACE_CHECK
        (DSL_Program_Interface_Validate_PU(caller, stderr) &&
         DSL_Builder_Select_PU(callee) &&
         DSL_Program_Interface_Validate_PU(callee, stderr),
         "per-PU program-interface verification");

    DSL_PROGRAM_INTERFACE_IMAGE_HEADER image_header;
    DSL_Program_Interface_Image_Get_Header(&image_header);
    UINT64 image_size = DSL_PROGRAM_INTERFACE_IMAGE_HEADER_SIZE +
        (UINT64)image_header.retired_formal_count *
            DSL_RETIRED_FORMAL_RECORD_SIZE +
        (UINT64)image_header.retired_call_argument_count *
            DSL_RETIRED_CALL_ARGUMENT_RECORD_SIZE +
        (UINT64)image_header.runtime_input_count *
            DSL_RUNTIME_INPUT_RECORD_SIZE +
        (UINT64)image_header.runtime_input_binding_count *
            DSL_RUNTIME_INPUT_BINDING_RECORD_SIZE +
        (UINT64)image_header.runtime_input_call_count *
            DSL_RUNTIME_INPUT_CALL_RECORD_SIZE;
    unsigned char *mapped_image = new unsigned char[image_size];
    memcpy(mapped_image, &image_header, sizeof(image_header));
    unsigned char *cursor =
        mapped_image + DSL_PROGRAM_INTERFACE_IMAGE_HEADER_SIZE;
    DSL_RETIRED_FORMAL_RECORD *mapped_retired_formals =
        (DSL_RETIRED_FORMAL_RECORD *)cursor;
    for (UINT32 i = 1; i <= image_header.retired_formal_count; ++i) {
        DSL_Program_Interface_Image_Get_Retired_Formal
            (i, &mapped_retired_formals[i - 1]);
    }
    cursor += (UINT64)image_header.retired_formal_count *
              DSL_RETIRED_FORMAL_RECORD_SIZE;
    DSL_RETIRED_CALL_ARGUMENT_RECORD *mapped_retired_calls =
        (DSL_RETIRED_CALL_ARGUMENT_RECORD *)cursor;
    for (UINT32 i = 1;
         i <= image_header.retired_call_argument_count; ++i) {
        DSL_Program_Interface_Image_Get_Retired_Call
            (i, &mapped_retired_calls[i - 1]);
    }
    cursor += (UINT64)image_header.retired_call_argument_count *
              DSL_RETIRED_CALL_ARGUMENT_RECORD_SIZE;
    DSL_RUNTIME_INPUT_RECORD *mapped_inputs =
        (DSL_RUNTIME_INPUT_RECORD *)cursor;
    for (UINT32 i = 1; i <= image_header.runtime_input_count; ++i) {
        DSL_Program_Interface_Image_Get_Runtime_Input
            (i, &mapped_inputs[i - 1]);
    }
    cursor += (UINT64)image_header.runtime_input_count *
              DSL_RUNTIME_INPUT_RECORD_SIZE;
    DSL_RUNTIME_INPUT_BINDING_RECORD *mapped_bindings =
        (DSL_RUNTIME_INPUT_BINDING_RECORD *)cursor;
    for (UINT32 i = 1;
         i <= image_header.runtime_input_binding_count; ++i) {
        DSL_Program_Interface_Image_Get_Runtime_Binding
            (i, &mapped_bindings[i - 1]);
    }
    cursor += (UINT64)image_header.runtime_input_binding_count *
              DSL_RUNTIME_INPUT_BINDING_RECORD_SIZE;
    DSL_RUNTIME_INPUT_CALL_RECORD *mapped_input_calls =
        (DSL_RUNTIME_INPUT_CALL_RECORD *)cursor;
    for (UINT32 i = 1; i <= image_header.runtime_input_call_count; ++i) {
        DSL_Program_Interface_Image_Get_Runtime_Call
            (i, &mapped_input_calls[i - 1]);
    }
    ST_IDX saved_owner = mapped_bindings[0].owner_pu_st;
    mapped_bindings[0].owner_pu_st = make_ST_IDX
        (ST_Table_Size(GLOBAL_SYMTAB) + 8, GLOBAL_SYMTAB);
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Image_Load_Mapped
              (mapped_image, image_size, NULL) &&
         DSL_Program_Interface_Image_Runtime_Binding_Count() == 12,
         "malformed mapped owner rejects without table mutation");
    mapped_bindings[0].owner_pu_st = saved_owner;
    DSL_PU_FORMAL_ID saved_formal_id =
        mapped_retired_formals[0].pu_formal_id;
    mapped_retired_formals[0].pu_formal_id = DSL_PU_FORMAL_INVALID_ID;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Image_Load_Mapped
              (mapped_image, image_size, NULL) &&
         DSL_Program_Interface_Image_Retired_Formal_Count() == 2,
         "malformed mapped formal identity rejects without mutation");
    mapped_retired_formals[0].pu_formal_id = saved_formal_id;
    TY_IDX saved_input_handle_ty = mapped_inputs[0].handle_ty;
    mapped_inputs[0].handle_ty = tensor_ty;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Image_Load_Mapped
              (mapped_image, image_size, NULL) &&
         DSL_Program_Interface_Image_Runtime_Input_Count() == 6,
         "malformed mapped input type rejects without mutation");
    mapped_inputs[0].handle_ty = saved_input_handle_ty;
    UINT32 saved_binding_ordinal =
        mapped_bindings[0].final_formal_ordinal;
    mapped_bindings[0].final_formal_ordinal =
        DSL_RUNTIME_INTERFACE_INVALID_ORDINAL;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Image_Load_Mapped
              (mapped_image, image_size, NULL) &&
         DSL_Program_Interface_Image_Runtime_Binding_Count() == 12,
         "malformed mapped binding ordinal rejects without mutation");
    mapped_bindings[0].final_formal_ordinal = saved_binding_ordinal;
    STR_IDX saved_binding_role = mapped_bindings[0].semantic_role;
    mapped_bindings[0].semantic_role = 0;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Image_Load_Mapped
              (mapped_image, image_size, NULL) &&
         DSL_Program_Interface_Image_Runtime_Binding_Count() == 12,
         "malformed mapped binding role rejects without mutation");
    mapped_bindings[0].semantic_role = saved_binding_role;
    DSL_CALLSITE_METADATA_ID saved_callsite_id =
        mapped_input_calls[0].callsite_id;
    mapped_input_calls[0].callsite_id = DSL_CALLSITE_METADATA_INVALID_ID;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Image_Load_Mapped
              (mapped_image, image_size, NULL) &&
         DSL_Program_Interface_Image_Runtime_Call_Count() == 12,
         "malformed mapped call identity rejects without mutation");
    mapped_input_calls[0].callsite_id = saved_callsite_id;
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Image_Load_Mapped
              (mapped_image, image_size - 1, NULL) &&
         DSL_Program_Interface_Image_Runtime_Binding_Count() == 12,
         "truncated mapped image rejects without table mutation");
    PROGRAM_INTERFACE_CHECK
        (DSL_Program_Interface_Image_Load_Mapped
             (mapped_image, image_size, stderr) &&
         DSL_Program_Interface_PU_Is_Committed(PU_Info_proc_sym(caller)) &&
         DSL_Program_Interface_PU_Is_Committed(PU_Info_proc_sym(callee)) &&
         DSL_Program_Interface_Image_Runtime_Binding_Count() == 12,
         "valid mapped program interface reloads as fully committed");

    DSL_RUNTIME_INTERFACE_IMAGE_HEADER runtime_header;
    DSL_Runtime_Interface_Image_Get_Header(&runtime_header);
    UINT64 runtime_image_size = DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE +
        (UINT64)runtime_header.value_projection_count *
            DSL_RUNTIME_VALUE_PROJECTION_RECORD_SIZE +
        (UINT64)runtime_header.call_projection_count *
            DSL_RUNTIME_CALL_PROJECTION_RECORD_SIZE;
    unsigned char *runtime_image = new unsigned char[runtime_image_size];
    memcpy(runtime_image, &runtime_header, sizeof(runtime_header));
    DSL_RUNTIME_VALUE_PROJECTION_RECORD *mapped_values =
        (DSL_RUNTIME_VALUE_PROJECTION_RECORD *)
            (runtime_image + DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE);
    for (UINT32 i = 1; i <= runtime_header.value_projection_count; ++i)
        DSL_Runtime_Interface_Image_Get_Value(i, &mapped_values[i - 1]);
    DSL_RUNTIME_CALL_PROJECTION_RECORD *mapped_calls =
        (DSL_RUNTIME_CALL_PROJECTION_RECORD *)
            (runtime_image + DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE +
             (UINT64)runtime_header.value_projection_count *
                 DSL_RUNTIME_VALUE_PROJECTION_RECORD_SIZE);
    for (UINT32 i = 1; i <= runtime_header.call_projection_count; ++i)
        DSL_Runtime_Interface_Image_Get_Call(i, &mapped_calls[i - 1]);
    UINT32 live_formal_index = DSL_RUNTIME_INTERFACE_INVALID_ORDINAL;
    for (UINT32 i = 0; i < runtime_header.value_projection_count; ++i) {
        if (mapped_values[i].owner_pu_st == PU_Info_proc_sym(callee) &&
            mapped_values[i].binding_kind ==
                DSL_RUNTIME_BINDING_INPUT_FORMAL) {
            live_formal_index = i;
            break;
        }
    }
    PROGRAM_INTERFACE_CHECK
        (live_formal_index != DSL_RUNTIME_INTERFACE_INVALID_ORDINAL,
         "mapped runtime live formal identity");
    DSL_RUNTIME_VALUE_PROJECTION_RECORD saved_projection =
        mapped_values[live_formal_index];
    mapped_values[live_formal_index].source_value_id =
        retired_formal[0].formal_value_id;
    mapped_values[live_formal_index].source_st = retired_formal[0].formal_st;
    mapped_values[live_formal_index].source_ty = retired_formal[0].formal_ty;
    mapped_values[live_formal_index].formal_ordinal =
        retired_formal[0].formal_ordinal;
    DSL_RUNTIME_VALUE_PROJECTION_RECORD installed_projection;
    DSL_Runtime_Interface_Image_Get_Value(1, &installed_projection);
    DSL_RETIRED_FORMAL_RECORD installed_retired_formal;
    DSL_Program_Interface_Image_Get_Retired_Formal
        (1, &installed_retired_formal);
    STR_IDX paired_candidate_role =
        Save_Str("fhe.dead_bn_input.paired_candidate");
    STR_IDX saved_retired_formal_role =
        mapped_retired_formals[0].semantic_role;
    mapped_retired_formals[0].semantic_role = paired_candidate_role;
    STR_IDX saved_retired_call_roles[4];
    for (UINT32 i = 0; i < image_header.retired_call_argument_count; ++i) {
        saved_retired_call_roles[i] = mapped_retired_calls[i].semantic_role;
        if (mapped_retired_calls[i].old_callee_formal_ordinal ==
            mapped_retired_formals[0].old_formal_ordinal)
            mapped_retired_calls[i].semantic_role = paired_candidate_role;
    }
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Runtime_Interface_Images_Load_Mapped
              (mapped_image, image_size, runtime_image,
               runtime_image_size, NULL) &&
         DSL_Runtime_Interface_Image_Value_Count() == 6 &&
         DSL_Program_Interface_Image_Runtime_Binding_Count() == 12,
         "paired mapped rejection preserves table counts");
    DSL_RUNTIME_VALUE_PROJECTION_RECORD observed_projection;
    DSL_RETIRED_FORMAL_RECORD observed_retired_formal;
    PROGRAM_INTERFACE_CHECK
        (DSL_Runtime_Interface_Image_Get_Value(1, &observed_projection) &&
         DSL_Program_Interface_Image_Get_Retired_Formal
             (1, &observed_retired_formal) &&
         memcmp(&installed_projection, &observed_projection,
                sizeof(installed_projection)) == 0 &&
         memcmp(&installed_retired_formal, &observed_retired_formal,
                sizeof(installed_retired_formal)) == 0,
         "paired rejection preserves runtime and program rows");
    mapped_retired_formals[0].semantic_role = saved_retired_formal_role;
    for (UINT32 i = 0; i < image_header.retired_call_argument_count; ++i)
        mapped_retired_calls[i].semantic_role = saved_retired_call_roles[i];
    mapped_values[live_formal_index] = saved_projection;
    PROGRAM_INTERFACE_CHECK
        (DSL_Program_Runtime_Interface_Images_Load_Mapped
             (mapped_image, image_size, runtime_image,
              runtime_image_size, stderr),
         "valid mapped interface pair reloads atomically");
    delete [] mapped_image;
    delete [] runtime_image;

    Remove_Runtime_Interface_DSL_Definitions(PU_Info_tree_ptr(callee));
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Validate_Lowered_PU(callee, NULL),
         "deleted computed projection definition rejects");
    DSL_RUNTIME_VALUE_PROJECTION_RECORD computed_projection;
    PROGRAM_INTERFACE_CHECK
        (DSL_Runtime_Interface_Image_Find_Value
             (PU_Info_proc_sym(callee),
              DSL_Builder_Get_Value_Image_Id(callee_result),
              &computed_projection),
         "computed projection for physical verifier fixture");
    if (failed)
        return failed;
    WN *lowered_callee_body = WN_func_body(PU_Info_tree_ptr(callee));
    WN *handle_definition = WN_CreateStid
        (OPR_STID, MTYPE_V, Pointer_Mtype, 0,
         computed_projection.handle_st, computed_projection.handle_ty,
         WN_Intconst(Pointer_Mtype, 0));
    WN_Set_Linenum
        (handle_definition,
         ST_Srcpos(St_Table[computed_projection.handle_st]));
    /* This verifier-only fixture supplies an opaque sentinel, not an add
     * implementation. Deleting the DSL definition alone left a dangling read.
     */
    WN_INSERT_BlockFirst(lowered_callee_body, handle_definition);
    PROGRAM_INTERFACE_CHECK
        (DSL_Program_Interface_Validate_Lowered_PU(callee, stderr),
         "callee lowered program interface");
    WN *saved_handle_value = WN_kid0(handle_definition);
    WN_kid0(handle_definition) = WN_CreateLdid
        (OPR_LDID, Pointer_Mtype, Pointer_Mtype, 0,
         computed_projection.handle_st, computed_projection.handle_ty);
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Validate_Lowered_PU(callee, NULL),
         "self-referential handle definition rejects");
    WN_DELETE_Tree(WN_kid0(handle_definition));
    WN_kid0(handle_definition) = saved_handle_value;
    PROGRAM_INTERFACE_CHECK(DSL_Builder_Select_PU(caller),
                            "select caller independently of validation");
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Validate_Lowered_PU(callee, NULL),
         "inactive callee still rejects");
    Remove_Runtime_Interface_DSL_Definitions(PU_Info_tree_ptr(caller));
    PROGRAM_INTERFACE_CHECK
        (!DSL_Program_Interface_Validate_Lowered_PU(caller, NULL),
         "deleted caller input definition rejects");
    DSL_RUNTIME_VALUE_PROJECTION_RECORD input_projection;
    PROGRAM_INTERFACE_CHECK
        (DSL_Runtime_Interface_Image_Find_Value
             (PU_Info_proc_sym(caller),
              DSL_Builder_Get_Value_Image_Id(arguments[0]),
              &input_projection),
         "caller input projection for physical verifier fixture");
    if (failed)
        return failed;
    WN *input_definition = WN_CreateStid
        (OPR_STID, MTYPE_V, Pointer_Mtype, 0,
         input_projection.handle_st, input_projection.handle_ty,
         WN_Intconst(Pointer_Mtype, 0));
    WN_Set_Linenum
        (input_definition, ST_Srcpos(St_Table[input_projection.handle_st]));
    WN_INSERT_BlockFirst
        (WN_func_body(PU_Info_tree_ptr(caller)), input_definition);
    PROGRAM_INTERFACE_CHECK
        (DSL_Program_Interface_Validate_Lowered_PU(caller, stderr),
         "caller lowered program interface");

    if (failed)
        return failed;
    (void) unlink(artifact);
    PROGRAM_INTERFACE_CHECK
        (Write_Runtime_Interface_Artifact(artifact, callee, caller),
         "program-interface mapped-image finalization");
    if (!failed)
        printf("DSL program interface evolution contract passed\n");
#undef PROGRAM_INTERFACE_CHECK
    return failed;
}

static int
Check_Tensor_Interner_Mapped_Image(void)
{
    const char *artifact = getenv("OPEN64_DSL_SHAPE_SP2_ARTIFACT");
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    DSL_BUILDER_SOURCE_POSITION source_position;
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_VALUE input;
    TY_TENSOR_CANONICAL_DESCRIPTOR canonical;
    TY_IDX tensor_ty;
    TY_IDX mapped_ty;
    UINT32 ty_count;
    UINT32 file_id;
    BOOL source_position_set = FALSE;
    char diagnostic[1024];
    void *input_handle;

    if (artifact == NULL || artifact[0] == '\0')
        artifact = "tensor_interner_sp2.B";
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 2;
    descriptor.type_core.logical_shape = "[2,2]";
    descriptor.traits.traits = "activation";
    descriptor.representation.layout = "row_major";
    descriptor.representation.sharding = "replicated";
    descriptor.representation.placement = "host";
    descriptor.representation.memory = "contiguous";
    descriptor.representation.quantization = "none";

    if (!DSL_Builder_Begin_Program()) {
        fprintf(stderr, "SP2 program initialization failed\n");
        return 1;
    }
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("tensor_interner_f32_2x2", MTYPE_To_TY(MTYPE_F4),
                     &descriptor);
    pu = DSL_Builder_Create_Minimal_PU("tensor_interner_sp2");
    file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    input = DSL_Builder_Create_Model_Input("input", tensor_ty, 0);
    memset(&source_position, 0, sizeof(source_position));
    source_position.file_id = file_id;
    source_position.line = __LINE__ + 1;
    source_position.statement_begin = 1;
    if (input != NULL)
        source_position_set =
            DSL_Builder_Set_Value_Source_Position(input, &source_position);
    memset(&verify, 0, sizeof(verify));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (tensor_ty == TY_IDX_ZERO || pu == NULL || file_id == 0 ||
        input == NULL ||
        !source_position_set ||
        !DSL_Builder_Append_PU_Value(pu, input) ||
        !DSL_Builder_Verify_Program(&verify)) {
        fprintf(stderr, "SP2 mapped fixture is invalid: %s\n", diagnostic);
        return 1;
    }

    request.path = artifact;
    request.flags = 0;
    (void) unlink(artifact);
    if (!DSL_Builder_Finalize_Mapped_Image(&request)) {
        fprintf(stderr, "SP2 mapped-image finalization failed\n");
        return 1;
    }

    TY_Reset_Tensor_Type_Interner();
    input_handle = Open_Input_Info((char *)artifact);
    if (input_handle == NULL || input_handle == (void *)-1 ||
        WN_get_global_symtab(input_handle) != 0) {
        fprintf(stderr, "SP2 mapped global symtab reopen failed\n");
        return 1;
    }

    canonical.kind = descriptor.type_core.kind;
    canonical.dtype = descriptor.type_core.dtype;
    canonical.rank = descriptor.type_core.rank;
    canonical.logical_shape = descriptor.type_core.logical_shape;
    canonical.traits = descriptor.traits.traits;
    canonical.layout = descriptor.representation.layout;
    canonical.sharding = descriptor.representation.sharding;
    canonical.placement = descriptor.representation.placement;
    canonical.memory = descriptor.representation.memory;
    canonical.quantization = descriptor.representation.quantization;
    ty_count = Ty_tab.Size();
    mapped_ty = TY_Intern_Tensor_Type
                    ("mapped_tensor_interner_f32_2x2",
                     MTYPE_To_TY(MTYPE_F4), &canonical);
    if (mapped_ty != tensor_ty || Ty_tab.Size() != ty_count) {
        fprintf(stderr,
                "SP2 mapped interner did not reuse TY_IDX: "
                "original=%u mapped=%u count=%u/%u\n",
                TY_IDX_index(tensor_ty), TY_IDX_index(mapped_ty),
                ty_count, Ty_tab.Size());
        return 1;
    }
    Free_Input_Info();
    printf("canonical tensor interner mapped-image contract passed\n");
    return 0;
}

static int
Check_Tensor_TCON_Mapped_Image(void)
{
    const char *artifact = getenv("OPEN64_DSL_TENSOR_TCON_ARTIFACT");
    DSL_BUILDER_TENSOR_TYPE_CORE core;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_TENSOR_TCON_CREATE_INFO info;
    TCON scalar;
    TCON_IDX scalar_idx;
    TCON_IDX zero_idx;
    TCON_IDX side_idx;
    TY_IDX tensor_ty;
    ST *zero_st;
    ST *side_st;
    USRCPOS source_position;
    UINT32 file_id;
    const char side_path[] = "weights/tensor.bin";

    if (artifact == NULL || artifact[0] == '\0')
        artifact = "tensor_tcon_mapped_image.B";

    if (!DSL_Builder_Begin_Program()) {
        fprintf(stderr, "tensor TCON program initialization failed\n");
        return 1;
    }

    memset(&core, 0, sizeof(core));
    core.kind = "tensor";
    core.dtype = "int32";
    core.rank = 2;
    core.logical_shape = "[2,2]";
    tensor_ty = DSL_Builder_Create_Tensor_Type_Core
                    ("tensor_tcon_i32_2x2", MTYPE_To_TY(MTYPE_I4), &core);
    pu = DSL_Builder_Create_Minimal_PU("tensor_tcon_mapped_image");
    file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    if (tensor_ty == TY_IDX_ZERO || !TY_tensor_seal(tensor_ty) ||
        pu == NULL || file_id == 0) {
        fprintf(stderr, "tensor TCON type, PU, or source setup failed\n");
        return 1;
    }

    scalar = Host_To_Targ(MTYPE_I4, 0);
    scalar_idx = Enter_tcon(scalar);
    memset(&info, 0, sizeof(info));
    info.descriptor_ty = tensor_ty;
    info.scalar_tcon = scalar_idx;
    info.element_mtype = MTYPE_I4;
    info.element_count = 4;
    info.logical_bytes = 16;
    info.required_alignment = 16;
    info.element_size = 4;
    if (!DSL_Tensor_TCON_Create_Zero(&info, &zero_idx, NULL)) {
        fprintf(stderr, "tensor zero TCON creation failed\n");
        return 1;
    }

    memset(&info, 0, sizeof(info));
    info.descriptor_ty = tensor_ty;
    info.element_mtype = MTYPE_I4;
    info.element_count = 4;
    info.logical_bytes = 16;
    info.required_alignment = 16;
    info.element_size = 4;
    info.side_path = side_path;
    info.side_path_length = strlen(side_path);
    info.byte_length = 16;
    info.checksum_hi = 0x1234;
    info.checksum_lo = 0x5678;
    if (!DSL_Tensor_TCON_Create_Side_File_Dense
             (&info, &side_idx, NULL)) {
        fprintf(stderr, "tensor side-file TCON creation failed\n");
        return 1;
    }

    USRCPOS_clear(source_position);
    USRCPOS_filenum(source_position) = file_id;
    USRCPOS_linenum(source_position) = __LINE__ + 1;
    zero_st = New_ST(GLOBAL_SYMTAB);
    ST_Init(zero_st, Save_Str("tensor_zero"), CLASS_CONST,
            SCLASS_FSTATIC, EXPORT_LOCAL, tensor_ty);
    Set_ST_tcon(zero_st, zero_idx);
    Set_ST_is_initialized(zero_st);
    Set_ST_Srcpos(*zero_st, USRCPOS_srcpos(source_position));

    USRCPOS_linenum(source_position) = __LINE__ + 1;
    side_st = New_ST(GLOBAL_SYMTAB);
    ST_Init(side_st, Save_Str("tensor_side_file"), CLASS_CONST,
            SCLASS_FSTATIC, EXPORT_LOCAL, tensor_ty);
    Set_ST_tcon(side_st, side_idx);
    Set_ST_is_initialized(side_st);
    Set_ST_Srcpos(*side_st, USRCPOS_srcpos(source_position));

    request.path = artifact;
    request.flags = 0;
    if (!DSL_Builder_Finalize_Mapped_Image(&request)) {
        fprintf(stderr, "tensor TCON mapped-image finalization failed\n");
        return 1;
    }
    return 0;
}

static int
Check_FHE_SYNC3_Native_Rewrite(void)
{
    const char *artifact =
        getenv("OPEN64_DSL_FHE_SYNC3_REWRITE_ARTIFACT");
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST image_request;
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_BUILDER_PROGRAM_UNIT first_pu;
    DSL_BUILDER_PROGRAM_UNIT second_pu;
    DSL_BUILDER_VALUE first_input[2];
    DSL_BUILDER_VALUE second_input[2];
    DSL_BUILDER_VALUE first_add;
    DSL_BUILDER_VALUE second_add;
    DSL_BUILDER_OPERATOR_ATTRIBUTE add_attr;
    DSL_IR_ATTRIBUTE_RECORD image_attr;
    DSL_IR_NATIVE_VALUE_REWRITE_REQUEST rewrite;
    DSL_IR_VALUE_RECORD first_value;
    DSL_IR_VALUE_RECORD second_value;
    DSL_IR_VALUE_RECORD observed_value;
    DSL_IR_NODE_RECORD node_before;
    DSL_IR_NODE_RECORD node_after;
    DSL_LOGICAL_OPCODE logical_opcode;
    const WN *operand_templates[2];
    DSL_IR_VALUE_ID operand_value_ids[2];
    WN *expression_before;
    TY_IDX tensor_ty;
    UINT32 opcode_count;
    UINT32 node_count;
    UINT32 value_count;
    UINT32 reference_count;
    UINT32 attribute_count;
    char diagnostic[4096];
    int failed = 0;
#define FHE_SYNC3_REWRITE_CHECK(condition, message) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "FHE SYNC-3 rewrite check failed: %s\n", \
                    message); \
            failed = 1; \
        } \
    } while (0)

    FHE_SYNC3_REWRITE_CHECK(DSL_Builder_Begin_Program(),
                            "program initialization");
    DSL_Opcode_Register_Common_Substrate();
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 2;
    descriptor.type_core.logical_shape = "[2,2]";
    descriptor.traits.traits = "activation";
    descriptor.representation.layout = "row_major";
    descriptor.representation.sharding = "replicated";
    descriptor.representation.placement = "host";
    descriptor.representation.memory = "contiguous";
    descriptor.representation.quantization = "none";
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("fhe_sync3_rewrite_f32_2x2",
                     MTYPE_To_TY(MTYPE_F4), &descriptor);

    first_pu = DSL_Builder_Create_Minimal_PU("fhe_rewrite_first");
    UINT32 first_file = DSL_Builder_Register_Source_File(first_pu, __FILE__);
    first_input[0] = DSL_Builder_Create_Model_Input
                         ("operand0", tensor_ty, 0);
    first_input[1] = DSL_Builder_Create_Model_Input
                         ("operand1", tensor_ty, 1);
    add_attr.name = "attr.broadcast_rule";
    add_attr.value = "none";
    first_add = DSL_Builder_Create_Operator_With_Result
                    (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                     DSL_OPCODE_COMMON_ADD, 1),
                     1, first_input, 2, &add_attr, 1,
                     "shared_result", tensor_ty);
    memset(&position, 0, sizeof(position));
    position.file_id = first_file;
    position.line = __LINE__ + 1;
    position.statement_begin = 1;
    FHE_SYNC3_REWRITE_CHECK(first_pu != NULL && first_file != 0,
                            "first PU and source file construction");
    FHE_SYNC3_REWRITE_CHECK(first_input[0] != NULL,
                            "first PU operand0 construction");
    FHE_SYNC3_REWRITE_CHECK(first_input[1] != NULL,
                            "first PU operand1 construction");
    FHE_SYNC3_REWRITE_CHECK(first_add != NULL,
                            "first PU add construction");
    if (failed)
        return failed;
    FHE_SYNC3_REWRITE_CHECK
        (DSL_Builder_Set_Value_Source_Position(first_add, &position),
         "first PU result source position");
    FHE_SYNC3_REWRITE_CHECK
        (DSL_Builder_Append_PU_Value(first_pu, first_input[0]) &&
         DSL_Builder_Append_PU_Value(first_pu, first_input[1]) &&
         DSL_Builder_Append_PU_Value(first_pu, first_add),
         "first PU value materialization");
    if (failed)
        return failed;

    second_pu = DSL_Builder_Create_Minimal_PU("fhe_rewrite_second");
    UINT32 second_file = DSL_Builder_Register_Source_File(second_pu, __FILE__);
    second_input[0] = DSL_Builder_Create_Model_Input
                          ("operand0", tensor_ty, 0);
    second_input[1] = DSL_Builder_Create_Model_Input
                          ("operand1", tensor_ty, 1);
    second_add = DSL_Builder_Create_Operator_With_Result
                     (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                      DSL_OPCODE_COMMON_ADD, 1),
                      1, second_input, 2, &add_attr, 1,
                      "shared_result", tensor_ty);
    position.file_id = second_file;
    position.line = __LINE__ + 1;
    FHE_SYNC3_REWRITE_CHECK(second_pu != NULL && second_file != 0,
                            "second PU and source file construction");
    FHE_SYNC3_REWRITE_CHECK(second_input[0] != NULL,
                            "second PU operand0 construction");
    FHE_SYNC3_REWRITE_CHECK(second_input[1] != NULL,
                            "second PU operand1 construction");
    FHE_SYNC3_REWRITE_CHECK(second_add != NULL,
                            "second PU add construction");
    if (failed)
        return failed;
    FHE_SYNC3_REWRITE_CHECK
        (DSL_Builder_Set_Value_Source_Position(second_add, &position),
         "second PU result source position");
    FHE_SYNC3_REWRITE_CHECK
        (DSL_Builder_Append_PU_Value(second_pu, second_input[0]) &&
         DSL_Builder_Append_PU_Value(second_pu, second_input[1]) &&
         DSL_Builder_Append_PU_Value(second_pu, second_add),
         "second PU value materialization");
    if (failed)
        return failed;

    FHE_SYNC3_REWRITE_CHECK
        (DSL_Builder_Get_Value_Result_Symbol(first_add) ==
             DSL_Builder_Get_Value_Result_Symbol(second_add),
         "fixture has colliding PU-local result indices");
    FHE_SYNC3_REWRITE_CHECK
        (DSL_IR_Image_Get_Value
             (DSL_Builder_Get_Value_Image_Id(first_add), &first_value) &&
         DSL_IR_Image_Get_Value
             (DSL_Builder_Get_Value_Image_Id(second_add), &second_value) &&
         first_value.id == DSL_Builder_Get_Value_Image_Id(first_add) &&
         second_value.id == DSL_Builder_Get_Value_Image_Id(second_add),
         "stable image values for colliding local symbols");
    FHE_SYNC3_REWRITE_CHECK
        (DSL_IR_Image_Find_Definition_Value
             (second_pu, second_add, &observed_value) &&
         observed_value.id == second_value.id,
         "owner-aware definition lookup selects the second PU value");
    FHE_SYNC3_REWRITE_CHECK
        (!DSL_IR_Image_Find_Definition_Value
              (first_pu, second_add, NULL),
         "owner-aware definition lookup rejects the colliding foreign PU");
    if (failed)
        return failed;

    expression_before = WN_kid0(second_add);
    operand_templates[0] = WN_kid(expression_before, 0);
    operand_templates[1] = WN_kid(expression_before, 1);
    operand_value_ids[0] = DSL_Builder_Get_Value_Image_Id(second_input[0]);
    operand_value_ids[1] = DSL_Builder_Get_Value_Image_Id(second_input[1]);
    DSL_IR_Attribute_Record_Init(&image_attr);
    image_attr.name = Save_Str("attr.broadcast_rule");
    image_attr.value = Save_Str("none");
    image_attr.value_kind = DSL_IR_ATTRIBUTE_VALUE_STRING;
    memset(&rewrite, 0, sizeof(rewrite));
    rewrite.expected_operator = OPR_DSLADD;
    rewrite.expected_version = 1;
    rewrite.replacement_operator = OPR_DSLMUL;
    rewrite.replacement_version = 1;
    rewrite.operand_templates = operand_templates;
    rewrite.operand_value_ids = operand_value_ids;
    rewrite.operand_count = 2;
    rewrite.attributes = &image_attr;
    rewrite.attribute_count = 1;
    rewrite.result_value_kind = DSL_IR_VALUE_OPERATOR_RESULT;

    opcode_count = DSL_IR_Image_Opcode_Descriptor_Count();
    node_count = DSL_IR_Image_Node_Count();
    value_count = DSL_IR_Image_Value_Count();
    reference_count = DSL_IR_Image_Value_Reference_Count();
    attribute_count = DSL_IR_Image_Attribute_Count();
    FHE_SYNC3_REWRITE_CHECK
        (DSL_IR_Image_Get_Node(second_value.producer_node_id, &node_before),
         "source logical node");
    rewrite.payload = node_before.payload;
    rewrite.expected_operator = OPR_DSLMUL;
    FHE_SYNC3_REWRITE_CHECK
        (!DSL_IR_Rewrite_Native_Value
             (second_pu, second_add, second_value.id,
              &rewrite) &&
         WN_kid0(second_add) == expression_before &&
         DSL_IR_Image_Get_Node(second_value.producer_node_id, &node_after) &&
         memcmp(&node_before, &node_after, sizeof(node_before)) == 0 &&
         DSL_IR_Image_Opcode_Descriptor_Count() == opcode_count &&
         DSL_IR_Image_Node_Count() == node_count &&
         DSL_IR_Image_Value_Count() == value_count &&
         DSL_IR_Image_Value_Reference_Count() == reference_count &&
         DSL_IR_Image_Attribute_Count() == attribute_count,
         "failed rewrite leaves tree and image unchanged");

    rewrite.expected_operator = OPR_DSLADD;
    operand_value_ids[0] = DSL_Builder_Get_Value_Image_Id(first_input[0]);
    FHE_SYNC3_REWRITE_CHECK
        (!DSL_IR_Rewrite_Native_Value
             (second_pu, second_add, second_value.id,
              &rewrite) &&
         WN_kid0(second_add) == expression_before &&
         DSL_IR_Image_Get_Node(second_value.producer_node_id, &node_after) &&
         memcmp(&node_before, &node_after, sizeof(node_before)) == 0 &&
         DSL_IR_Image_Opcode_Descriptor_Count() == opcode_count &&
         DSL_IR_Image_Node_Count() == node_count &&
         DSL_IR_Image_Value_Count() == value_count &&
         DSL_IR_Image_Value_Reference_Count() == reference_count &&
         DSL_IR_Image_Attribute_Count() == attribute_count,
         "cross-PU operand rewrite rolls back without image mutation");
    operand_value_ids[0] = DSL_Builder_Get_Value_Image_Id(second_input[0]);
    FHE_SYNC3_REWRITE_CHECK
        (DSL_IR_Rewrite_Native_Value
             (second_pu, second_add, second_value.id,
              &rewrite) &&
         WN_kid0(second_add) != expression_before &&
         DSL_WN_Get_Logical_Opcode
             (WN_kid0(second_add), &logical_opcode, NULL) &&
         logical_opcode.dsl_operator == OPR_DSLMUL &&
         logical_opcode.source_version == 1 &&
         DSL_IR_Image_Find_Definition_Value
             (second_pu, second_add, &observed_value) &&
         observed_value.id == second_value.id &&
         observed_value.st == second_value.st &&
         observed_value.ty == second_value.ty &&
         WN_Get_Linenum(second_add) != 0,
         "native tree and logical image rewrite together");

    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    FHE_SYNC3_REWRITE_CHECK
        (DSL_Builder_Verify_Program(&verify),
         diagnostic[0] == '\0' ? "rewritten program verification" :
                                  diagnostic);
    if (!failed && artifact != NULL && artifact[0] != '\0') {
        image_request.path = artifact;
        image_request.flags = 0;
        (void) unlink(artifact);
        FHE_SYNC3_REWRITE_CHECK
            (DSL_Builder_Finalize_Mapped_Image(&image_request) &&
             access(artifact, F_OK) == 0,
             "rewritten mapped-image artifact");
    }

    if (!failed)
        printf("FHE SYNC-3 native rewrite contract passed\n");
#undef FHE_SYNC3_REWRITE_CHECK
    return failed;
}

/* Exercise owner-qualified FHE entry metadata, authenticated external TCON
 * lookup and malformed mapped rows. Restore each negative mutation before
 * publishing a fully verified program through the normal builder finalizer.
 */
static int
Check_FHE_SYNC1_Mapped_Image(void)
{
    const char *artifact = getenv("OPEN64_DSL_FHE_ARTIFACT");
    BOOL retain_artifact = artifact != NULL && artifact[0] != '\0';
    DSL_BUILDER_TENSOR_DESCRIPTOR tensor_descriptor;
    DSL_BUILDER_EXTERNAL_TENSOR_REFERENCE external_reference;
    DSL_BUILDER_OPERATOR_ATTRIBUTE add_attribute;
    DSL_BUILDER_SOURCE_POSITION source_position;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_PROGRAM_UNIT foreign_pu;
    DSL_BUILDER_VALUE input;
    DSL_BUILDER_VALUE foreign_input;
    DSL_BUILDER_VALUE weight;
    DSL_BUILDER_VALUE result;
    DSL_BUILDER_VALUE kids[2];
    DSL_DOMAIN_ID common_id;
    DSL_OPCODE_ID add_id;
    TY_IDX tensor_ty;
    UINT32 file_id;
    DSL_FHE_COMPILATION_CONFIG_RECORD config;
    DSL_FHE_ENCRYPTION_DESCRIPTOR_RECORD ciphertext;
    DSL_FHE_ENCRYPTION_DESCRIPTOR_RECORD plaintext;
    DSL_FHE_ENCRYPTION_DESCRIPTOR_RECORD observed_descriptor;
    DSL_FHE_TENSOR_BINDING_RECORD observed_binding;
    DSL_FHE_ENTRY_CONTRACT_INFO entry_info;
    DSL_FHE_ENTRY_VALUE_INFO value_info;
    DSL_FHE_KEY_REQUIREMENT_RECORD key_requirement;
    DSL_FHE_IMAGE_HEADER image_header;
    DSL_IR_EXTERNAL_TENSOR_REFERENCE observed_external;
    DSL_TENSOR_TCON_RECORD external_tcon;
    TY_IDX weight_ty;
    DSL_FHE_CONFIG_ID config_id;
    DSL_FHE_ENCRYPTION_DESCRIPTOR_ID ciphertext_id;
    DSL_FHE_ENCRYPTION_DESCRIPTOR_ID plaintext_id;
    DSL_FHE_ENTRY_CONTRACT_ID entry_id;
    BOOL foreign_value_rejected;
    const char checksum[] =
        "0123456789abcdef0123456789abcdef"
        "0123456789abcdef0123456789abcdef";
    int failed = 0;
#define FHE_SYNC1_CHECK(condition, message) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "FHE SYNC-1 check failed: %s\n", message); \
            failed = 1; \
        } \
    } while (0)

    if (artifact == NULL || artifact[0] == '\0')
        artifact = "fhe_sync1_contract.B";
    if (!DSL_Builder_Begin_Program())
        return 1;
    DSL_Opcode_Register_Common_Substrate();

    memset(&tensor_descriptor, 0, sizeof(tensor_descriptor));
    tensor_descriptor.type_core.kind = "tensor";
    tensor_descriptor.type_core.dtype = "float32";
    tensor_descriptor.type_core.rank = 2;
    tensor_descriptor.type_core.logical_shape = "[2,2]";
    tensor_descriptor.traits.traits = "activation";
    tensor_descriptor.representation.layout = "row_major";
    tensor_descriptor.representation.sharding = "replicated";
    tensor_descriptor.representation.placement = "host";
    tensor_descriptor.representation.memory = "contiguous";
    tensor_descriptor.representation.quantization = "none";
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("fhe_sync1_f32_2x2", MTYPE_To_TY(MTYPE_F4),
                     &tensor_descriptor);
    tensor_descriptor.traits.traits = "parameter";
    tensor_descriptor.representation.placement = "side_file";
    tensor_descriptor.representation.memory = "external_data";
    weight_ty = DSL_Builder_Intern_Tensor_Type
                    ("fhe_sync1_weight_f32_2x2", MTYPE_To_TY(MTYPE_F4),
                     &tensor_descriptor);
    pu = DSL_Builder_Create_Minimal_PU("fhe_sync1_add");
    file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    common_id = DSL_Domain_Find("common");
    add_id = DSL_Opcode_Find(common_id, DSL_OPCODE_COMMON_ADD, 1);
    input = DSL_Builder_Create_Model_Input("encrypted_input", tensor_ty, 0);

    memset(&external_reference, 0, sizeof(external_reference));
    external_reference.storage_format = "safetensors";
    external_reference.side_file = "fhe_sync1_weights.safetensors";
    external_reference.tensor_key = "weight";
    external_reference.byte_length = 16;
    external_reference.checksum = checksum;
    weight = DSL_Builder_Create_External_Tensor_Constant
                 ("plaintext_weight", weight_ty, &external_reference);
    kids[0] = input;
    kids[1] = input;
    add_attribute.name = "attr.broadcast_rule";
    add_attribute.value = "none";
    result = DSL_Builder_Create_Operator_With_Result
                 (add_id, 1, kids, 2, &add_attribute, 1,
                  "encrypted_result", tensor_ty);

    memset(&source_position, 0, sizeof(source_position));
    source_position.file_id = file_id;
    source_position.line = __LINE__ + 1;
    source_position.column = 5;
    source_position.statement_begin = 1;
    FHE_SYNC1_CHECK
        (tensor_ty != TY_IDX_ZERO && weight_ty != TY_IDX_ZERO &&
         pu != NULL && file_id != 0 &&
         add_id != DSL_OPCODE_INVALID_ID && input != NULL && weight != NULL &&
         result != NULL &&
         DSL_Builder_Set_Value_Source_Position(input, &source_position),
         "builder values and input source position");
    ++source_position.line;
    FHE_SYNC1_CHECK
        (DSL_Builder_Set_Value_Source_Position(weight, &source_position),
         "parameter source position");
    FHE_SYNC1_CHECK
        (DSL_IR_Image_Get_External_Tensor_Reference
             (PU_Info_proc_sym(pu),
              DSL_Builder_Get_Value_Image_Id(weight), &observed_external) &&
         observed_external.value_id ==
             DSL_Builder_Get_Value_Image_Id(weight) &&
         observed_external.descriptor_ty == weight_ty &&
         observed_external.st == WN_st_idx(weight) &&
         observed_external.tensor_tcon != TCON_IDX_ZERO &&
         DSL_Tensor_TCON_Get(observed_external.tensor_tcon, &external_tcon) &&
         external_tcon.storage_kind ==
             DSL_TENSOR_TCON_STORAGE_SIDE_FILE_DENSE &&
         external_tcon.descriptor_ty == weight_ty &&
         external_tcon.element_mtype == MTYPE_F4 &&
         external_tcon.element_size == 4 &&
         external_tcon.element_count == 4 &&
         external_tcon.logical_bytes == 16 &&
         external_tcon.required_alignment >= TY_align(weight_ty) &&
         external_tcon.byte_offset == 0 &&
         external_tcon.byte_length == 16 &&
         external_tcon.checksum_hi == 0x0123456789abcdefULL &&
         external_tcon.checksum_lo == 0x0123456789abcdefULL &&
         observed_external.rank == 2 &&
         observed_external.byte_offset == 0 &&
         observed_external.byte_length == 16 &&
         strcmp(observed_external.storage_format, "safetensors") == 0 &&
         strcmp(observed_external.side_file,
                "fhe_sync1_weights.safetensors") == 0 &&
         strcmp(observed_external.tensor_key, "weight") == 0 &&
         strcmp(observed_external.checksum, checksum) == 0 &&
         strcmp(observed_external.dtype, "float32") == 0 &&
         strcmp(observed_external.logical_shape, "[2,2]") == 0 &&
         strcmp(observed_external.layout, "row_major") == 0,
         "typed external tensor lookup");
    if (failed)
        return failed;
    TCON_IDX authenticated_tcon = observed_external.tensor_tcon;
    ST_IDX weight_st = DSL_Builder_Get_Value_Result_Symbol(weight);
    const char *tcon_text = ST_tensor_metadata(weight_st, "tensor_tcon_idx");
    std::string saved_tcon_text = tcon_text == NULL ? "" : tcon_text;
    ST_tensor_bind_metadata(weight_st, "tensor_tcon_idx", "0");
    FHE_SYNC1_CHECK
        (!DSL_IR_Image_Get_External_Tensor_Reference
              (PU_Info_proc_sym(pu),
               DSL_Builder_Get_Value_Image_Id(weight), &observed_external),
         "authenticated external reference rejects a zero TCON override");
    ST_tensor_bind_metadata
        (weight_st, "tensor_tcon_idx", saved_tcon_text.c_str());
    FHE_SYNC1_CHECK
        (DSL_IR_Image_Get_External_Tensor_Reference
             (PU_Info_proc_sym(pu),
              DSL_Builder_Get_Value_Image_Id(weight), &observed_external) &&
         observed_external.tensor_tcon == authenticated_tcon,
         "authenticated external reference restores exact TCON identity");
    ++source_position.line;
    FHE_SYNC1_CHECK
        (DSL_Builder_Set_Value_Source_Position(result, &source_position),
         "result source position");
    FHE_SYNC1_CHECK
        (DSL_Builder_Append_PU_Value(pu, input) &&
         DSL_Builder_Append_PU_Value(pu, weight) &&
         DSL_Builder_Append_PU_Value(pu, result),
         "append entry values to the owning program unit");

    DSL_FHE_Compilation_Config_Record_Init(&config);
    config.provenance_mask = 1;
    config.scheme = DSL_FHE_SCHEME_CKKS;
    config.security_level = DSL_FHE_SECURITY_128_CLASSIC;
    config.ring_dimension = 65536;
    config.multiplicative_depth_policy = DSL_FHE_POLICY_AUTO;
    config.scale_bits = 56;
    config.first_modulus_bits = 60;
    config.slot_count_policy = DSL_FHE_POLICY_AUTO;
    config.key_switch_policy = 1;
    config.bootstrap_policy = DSL_FHE_BOOTSTRAP_AUTO;
    config.backend_policy = DSL_FHE_BACKEND_OPENFHE;
    config_id = DSL_FHE_Intern_Compilation_Config(&config);
    FHE_SYNC1_CHECK
        (config_id != 0 &&
         DSL_FHE_Intern_Compilation_Config(&config) == config_id,
         "configuration creation and interning");

    DSL_FHE_Encryption_Descriptor_Record_Init(&ciphertext);
    ciphertext.value_class = DSL_FHE_VALUE_CLASS_CIPHERTEXT;
    ciphertext.scheme = DSL_FHE_SCHEME_CKKS;
    ciphertext.config_id = config_id;
    ciphertext.key_set_name = Save_Str("request_key");
    ciphertext.slot_count_policy = DSL_FHE_POLICY_AUTO;
    ciphertext.encoding_policy = DSL_FHE_ENCODING_NONE;
    ciphertext.packing_policy = DSL_FHE_PACKING_AUTO;
    ciphertext_id = DSL_FHE_Intern_Encryption_Descriptor(&ciphertext);

    DSL_FHE_Encryption_Descriptor_Record_Init(&plaintext);
    plaintext.value_class = DSL_FHE_VALUE_CLASS_ENCODED_PLAINTEXT;
    plaintext.scheme = DSL_FHE_SCHEME_CKKS;
    plaintext.config_id = config_id;
    plaintext.slot_count_policy = DSL_FHE_POLICY_AUTO;
    plaintext.encoding_policy = DSL_FHE_ENCODING_CKKS_PACKED;
    plaintext.packing_policy = DSL_FHE_PACKING_METAKERNEL;
    plaintext_id = DSL_FHE_Intern_Encryption_Descriptor(&plaintext);
    FHE_SYNC1_CHECK
        (ciphertext_id != 0 && plaintext_id != 0 &&
         DSL_Builder_Bind_FHE_Tensor_Descriptor
             (tensor_ty, ciphertext_id, 0) != 0 &&
         DSL_Builder_Bind_FHE_Tensor_Descriptor
             (weight_ty, plaintext_id, 0) != 0,
         "encryption descriptors and tensor bindings");

    memset(&entry_info, 0, sizeof(entry_info));
    entry_info.config_id = config_id;
    entry_info.input_count = 1;
    entry_info.output_count = 1;
    entry_info.parameter_count = 1;
    entry_info.encrypted_io_policy = 1;
    entry_info.parameter_policy =
        DSL_FHE_PARAMETER_POLICY_ENCODED_PLAINTEXT;
    entry_id = DSL_Builder_Attach_FHE_Entry_Contract(pu, &entry_info);

    memset(&value_info, 0, sizeof(value_info));
    value_info.encryption_descriptor_id = ciphertext_id;
    value_info.value_class = DSL_FHE_VALUE_CLASS_CIPHERTEXT;
    foreign_pu = DSL_Builder_Create_Minimal_PU("fhe_sync1_foreign");
    foreign_input = DSL_Builder_Create_Model_Input
                        ("foreign_input", tensor_ty, 0);
    foreign_value_rejected =
        foreign_pu != NULL && foreign_input != NULL &&
        DSL_Builder_Append_PU_Value(foreign_pu, foreign_input) &&
        DSL_Builder_Declare_FHE_Entry_Value
            (entry_id, foreign_input, 0, DSL_FHE_ENTRY_VALUE_INPUT,
             &value_info) == DSL_FHE_ENTRY_VALUE_INVALID_ID;
    FHE_SYNC1_CHECK
        (foreign_value_rejected,
         "reject an entry value owned by another program unit");
    FHE_SYNC1_CHECK
        (!DSL_IR_Image_Get_External_Tensor_Reference
              (PU_Info_proc_sym(foreign_pu),
               DSL_Builder_Get_Value_Image_Id(weight), &observed_external),
         "typed external tensor lookup rejects a foreign PU value");
    FHE_SYNC1_CHECK
        (DSL_Builder_Select_PU(pu), "restore entry program unit");
    FHE_SYNC1_CHECK
        (entry_id != 0 &&
         DSL_Builder_Declare_FHE_Entry_Value
             (entry_id, input, 0, DSL_FHE_ENTRY_VALUE_INPUT,
              &value_info) != 0,
         "entry contract and input value");
    value_info.encryption_descriptor_id = plaintext_id;
    value_info.value_class = DSL_FHE_VALUE_CLASS_ENCODED_PLAINTEXT;
    FHE_SYNC1_CHECK
        (DSL_Builder_Declare_FHE_Entry_Value
             (entry_id, weight, 0, DSL_FHE_ENTRY_VALUE_PARAMETER,
              &value_info) != 0,
         "entry parameter value");
    value_info.encryption_descriptor_id = ciphertext_id;
    value_info.value_class = DSL_FHE_VALUE_CLASS_CIPHERTEXT;
    FHE_SYNC1_CHECK
        (DSL_Builder_Declare_FHE_Entry_Value
             (entry_id, result, 0, DSL_FHE_ENTRY_VALUE_OUTPUT,
              &value_info) != 0,
         "entry output value");
    FHE_SYNC1_CHECK
        (DSL_Builder_Get_FHE_Value_Encryption_Descriptor
             (result, &observed_descriptor) &&
         observed_descriptor.id == ciphertext_id &&
         DSL_FHE_Find_Tensor_Binding
             (weight_ty, plaintext_id, &observed_binding) &&
         observed_binding.encryption_descriptor_id == plaintext_id,
         "opaque value and tensor descriptor retrieval");

    DSL_FHE_Key_Requirement_Record_Init(&key_requirement);
    key_requirement.config_id = config_id;
    key_requirement.key_set_name = Save_Str("request_key");
    key_requirement.key_class = DSL_FHE_KEY_PUBLIC;
    FHE_SYNC1_CHECK
        (DSL_FHE_Intern_Key_Requirement(&key_requirement) != 0,
         "public-key requirement");
    FHE_SYNC1_CHECK
        (DSL_FHE_Image_Validate(stderr), "complete in-memory image");

    DSL_FHE_Image_Get_Header(&image_header);
    UINT64 image_size = DSL_FHE_IMAGE_HEADER_SIZE +
        (UINT64)image_header.config_count * DSL_FHE_CONFIG_RECORD_SIZE +
        (UINT64)image_header.entry_contract_count *
            DSL_FHE_ENTRY_CONTRACT_RECORD_SIZE +
        (UINT64)image_header.entry_value_count *
            DSL_FHE_ENTRY_VALUE_RECORD_SIZE +
        (UINT64)image_header.encryption_descriptor_count *
            DSL_FHE_ENCRYPTION_DESCRIPTOR_RECORD_SIZE +
        (UINT64)image_header.tensor_binding_count *
            DSL_FHE_TENSOR_BINDING_RECORD_SIZE +
        (UINT64)image_header.key_requirement_count *
            DSL_FHE_KEY_REQUIREMENT_RECORD_SIZE;
    unsigned char *image_bytes = new unsigned char[image_size];
    unsigned char *cursor = image_bytes;
    memcpy(cursor, &image_header, sizeof(image_header));
    cursor += sizeof(image_header);
    for (UINT32 i = 1; i <= image_header.config_count; ++i) {
        DSL_FHE_COMPILATION_CONFIG_RECORD record;
        DSL_FHE_Get_Compilation_Config(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += sizeof(record);
    }
    for (UINT32 i = 1; i <= image_header.entry_contract_count; ++i) {
        DSL_FHE_ENTRY_CONTRACT_RECORD record;
        DSL_FHE_Get_Entry_Contract(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += sizeof(record);
    }
    for (UINT32 i = 1; i <= image_header.entry_value_count; ++i) {
        DSL_FHE_ENTRY_VALUE_RECORD record;
        DSL_FHE_Get_Entry_Value(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += sizeof(record);
    }
    for (UINT32 i = 1;
         i <= image_header.encryption_descriptor_count; ++i) {
        DSL_FHE_ENCRYPTION_DESCRIPTOR_RECORD record;
        DSL_FHE_Get_Encryption_Descriptor(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += sizeof(record);
    }
    for (UINT32 i = 1; i <= image_header.tensor_binding_count; ++i) {
        DSL_FHE_TENSOR_BINDING_RECORD record;
        DSL_FHE_Get_Tensor_Binding(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += sizeof(record);
    }
    for (UINT32 i = 1; i <= image_header.key_requirement_count; ++i) {
        DSL_FHE_KEY_REQUIREMENT_RECORD record;
        DSL_FHE_Get_Key_Requirement(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += sizeof(record);
    }

    DSL_FHE_IMAGE_HEADER *mapped_header =
        (DSL_FHE_IMAGE_HEADER *)image_bytes;
    mapped_header->magic = 0;
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject bad image magic");
    mapped_header->magic = DSL_FHE_IMAGE_MAGIC;
    mapped_header->version = DSL_FHE_IMAGE_VERSION + 1;
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject unsupported image version");
    mapped_header->version = DSL_FHE_IMAGE_VERSION;
    mapped_header->capabilities ^= DSL_FHE_IMAGE_CAP_KEY_REQUIREMENT;
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject missing image capability");
    mapped_header->capabilities ^= DSL_FHE_IMAGE_CAP_KEY_REQUIREMENT;
    mapped_header->reserved0 = 1;
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject nonzero reserved header field");
    mapped_header->reserved0 = 0;
    mapped_header->config_count = ~(UINT32)0;
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject impossible record count");
    mapped_header->config_count = image_header.config_count;

    DSL_FHE_COMPILATION_CONFIG_RECORD *mapped_config =
        (DSL_FHE_COMPILATION_CONFIG_RECORD *)
            (image_bytes + DSL_FHE_IMAGE_HEADER_SIZE);
    mapped_config->id = 2;
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject nonsequential record id");
    mapped_config->id = 1;
    DSL_FHE_ENTRY_CONTRACT_RECORD *mapped_entry =
        (DSL_FHE_ENTRY_CONTRACT_RECORD *)
            (image_bytes + DSL_FHE_IMAGE_HEADER_SIZE +
             image_header.config_count * DSL_FHE_CONFIG_RECORD_SIZE);
    mapped_entry->first_entry_value_id = 2;
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject invalid entry-value range");
    mapped_entry->first_entry_value_id = 1;
    ST_IDX saved_owner_pu_st = mapped_entry->owner_pu_st;
    mapped_entry->owner_pu_st = ST_IDX_ZERO;
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject invalid owner-PU symbol reference");
    mapped_entry->owner_pu_st = saved_owner_pu_st;
    mapped_entry->owner_pu_st = PU_Info_proc_sym(foreign_pu);
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject an entry contract whose values belong to another PU");
    mapped_entry->owner_pu_st = saved_owner_pu_st;
    DSL_FHE_ENTRY_VALUE_RECORD *mapped_value =
        (DSL_FHE_ENTRY_VALUE_RECORD *)
            ((unsigned char *)mapped_entry +
             image_header.entry_contract_count *
                 DSL_FHE_ENTRY_CONTRACT_RECORD_SIZE);
    DSL_IR_VALUE_ID saved_value_id = mapped_value->value_id;
    mapped_value->value_id = DSL_IR_Image_Value_Count() + 1;
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject invalid DSL value reference");
    mapped_value->value_id = saved_value_id;
    DSL_FHE_ENCRYPTION_DESCRIPTOR_RECORD *mapped_descriptor =
        (DSL_FHE_ENCRYPTION_DESCRIPTOR_RECORD *)
            (image_bytes + DSL_FHE_IMAGE_HEADER_SIZE +
             image_header.config_count * DSL_FHE_CONFIG_RECORD_SIZE +
             image_header.entry_contract_count *
                 DSL_FHE_ENTRY_CONTRACT_RECORD_SIZE +
             image_header.entry_value_count *
                 DSL_FHE_ENTRY_VALUE_RECORD_SIZE);
    STR_IDX saved_key_set_name = mapped_descriptor->key_set_name;
    mapped_descriptor->key_set_name = STR_Table_Size();
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject invalid string-table reference");
    mapped_descriptor->key_set_name = saved_key_set_name;
    DSL_FHE_TENSOR_BINDING_RECORD *mapped_binding =
        (DSL_FHE_TENSOR_BINDING_RECORD *)
            ((unsigned char *)mapped_descriptor +
             image_header.encryption_descriptor_count *
                 DSL_FHE_ENCRYPTION_DESCRIPTOR_RECORD_SIZE);
    TY_IDX saved_tensor_ty = mapped_binding->tensor_ty;
    mapped_binding->tensor_ty = TY_IDX_ZERO;
    FHE_SYNC1_CHECK
        (!DSL_FHE_Image_Load_Mapped(image_bytes, image_size, NULL),
         "reject invalid TensorDescriptorIR reference");
    mapped_binding->tensor_ty = saved_tensor_ty;
    FHE_SYNC1_CHECK
        (DSL_FHE_Image_Load_Mapped(image_bytes, image_size, stderr) &&
         DSL_FHE_Config_Count() == 1 &&
         DSL_FHE_Entry_Value_Count() == 3,
         "reload valid image and preserve record counts");
    delete [] image_bytes;

    DSL_BUILDER_VERIFY_RESULT verify;
    char diagnostic[1024];
    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    FHE_SYNC1_CHECK
        (DSL_Builder_Verify_Program(&verify),
         diagnostic[0] == '\0' ? "program verification" : diagnostic);

    request.path = artifact;
    request.flags = 0;
    (void) unlink(request.path);
    if (failed) {
        fprintf(stderr, "FHE SYNC-1 validation checks failed\n");
        return 1;
    }
    if (!DSL_Builder_Finalize_Mapped_Image(&request) ||
        access(request.path, F_OK) != 0) {
        fprintf(stderr, "FHE SYNC-1 mapped-image contract failed\n");
        return 1;
    }
    if (!retain_artifact)
        (void) unlink(request.path);
    printf("FHE SYNC-1 mapped-image contract passed\n");
#undef FHE_SYNC1_CHECK
    return 0;
}

static DSL_BUILDER_VALUE
Create_External_Rewrite_Source
        (const char *name,
         TY_IDX ty,
         const char *tensor_key,
         UINT64 byte_offset,
         UINT64 byte_length,
         const char *context,
         const char *checksum,
         DSL_BUILDER_SOURCE_POSITION *position)
{
    DSL_BUILDER_EXTERNAL_TENSOR_REFERENCE reference;
    DSL_BUILDER_COMPILER_METADATA metadata;

    memset(&reference, 0, sizeof(reference));
    reference.storage_format = "safetensors";
    reference.side_file = "source.safetensors";
    reference.tensor_key = tensor_key;
    reference.byte_offset = byte_offset;
    reference.byte_length = byte_length;
    reference.checksum = checksum;
    DSL_BUILDER_VALUE value = DSL_Builder_Create_External_Tensor_Constant
                                  (name, ty, &reference);
    if (value == NULL ||
        !DSL_Builder_Set_Value_Source_Position(value, position))
        return NULL;
    metadata.name = "source.instance_path";
    metadata.value = context;
    if (!DSL_Builder_Attach_Value_Metadata(value, &metadata, 1))
        return NULL;
    ++position->line;
    return value;
}

static TCON_IDX
Create_External_Rewrite_TCON
        (TY_IDX ty,
         UINT64 element_count,
         UINT64 byte_offset,
         UINT64 byte_length)
{
    DSL_TENSOR_TCON_CREATE_INFO info;
    TCON_IDX tcon = TCON_IDX_ZERO;

    memset(&info, 0, sizeof(info));
    info.descriptor_ty = ty;
    info.element_mtype = MTYPE_F4;
    info.element_count = element_count;
    info.logical_bytes = byte_length;
    info.required_alignment = 16;
    info.element_size = 4;
    info.side_path = "converted.safetensors";
    info.side_path_length = strlen(info.side_path);
    info.byte_offset = byte_offset;
    info.byte_length = byte_length;
    info.checksum_hi = 0x0123456789abcdefULL + byte_offset;
    info.checksum_lo = 0xfedcba9876543210ULL - byte_offset;
    if (!DSL_Tensor_TCON_Create_Side_File_Dense(&info, &tcon, NULL))
        return TCON_IDX_ZERO;
    return tcon;
}

static unsigned char *Capture_DSL_IR_Image (UINT64 *image_size);

static int
Check_External_Tensor_Materialization(void)
{
    const char *artifact =
        getenv("OPEN64_DSL_EXTERNAL_TENSOR_REWRITE_ARTIFACT");
    DSL_BUILDER_TENSOR_DESCRIPTOR weight_descriptor;
    DSL_BUILDER_TENSOR_DESCRIPTOR bias_descriptor;
    DSL_BUILDER_TENSOR_DESCRIPTOR row_descriptor;
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_CALLSITE_INFO callsite;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST image_request;
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_BUILDER_PROGRAM_UNIT callee;
    DSL_BUILDER_PROGRAM_UNIT caller;
    DSL_BUILDER_VALUE formals[2];
    DSL_BUILDER_VALUE result;
    DSL_BUILDER_VALUE sources[6];
    DSL_BUILDER_VALUE arguments[2];
    DSL_BUILDER_CALL calls[2];
    DSL_IR_EXTERNAL_TENSOR_MATERIALIZATION_REQUEST requests[6];
    DSL_IR_EXTERNAL_TENSOR_MATERIALIZATION_REQUEST rejected[2];
    DSL_IR_EXTERNAL_TENSOR_MATERIALIZATION_RESULT materialized[6];
    DSL_IR_EXTERNAL_TENSOR_REFERENCE observed;
    DSL_IR_EXTERNAL_TENSOR_SOURCE_HANDLE source_handle = 0;
    DSL_IR_TYPED_EXTERNAL_TENSOR_VALUE_REQUEST row_requests[2];
    DSL_IR_TYPED_EXTERNAL_TENSOR_VALUE_REQUEST bad_rows[2];
    DSL_IR_TYPED_EXTERNAL_TENSOR_VALUE_RESULT row_results[2];
    DSL_IR_TYPED_EXTERNAL_TENSOR_LINEAGE row_lineage;
    DSL_IR_GENERATED_EXTERNAL_TENSOR_REQUEST mask_requests[2];
    DSL_IR_GENERATED_EXTERNAL_TENSOR_REQUEST bad_masks[2];
    DSL_IR_GENERATED_EXTERNAL_TENSOR_RESULT mask_results[2];
    DSL_IR_GENERATED_EXTERNAL_TENSOR_PROVENANCE mask_provenance;
    DSL_IR_VALUE_RECORD mask_value;
    DSL_IR_NODE_RECORD mask_node;
    DSL_IR_VALUE_RECORD row_value;
    DSL_IR_NODE_RECORD row_node;
    DSL_PU_FORMAL_RECORD formal_record;
    TCON_IDX folded_tcons[6];
    TY_IDX weight_ty;
    TY_IDX bias_ty;
    TY_IDX row_ty;
    WN *body;
    ST_IDX original_actual_st[4];
    UINT32 node_count;
    UINT32 value_count;
    UINT32 st_count;
    char diagnostic[4096];
    const char checksum[] =
        "abcdef0123456789abcdef0123456789"
        "abcdef0123456789abcdef0123456789";
    const char *source_names[6] = {
        "layer1_0_source_weight", "layer1_0_source_bias",
        "layer1_1_source_weight", "layer1_1_source_bias",
        "stem_source_weight", "stem_source_bias"
    };
    const char *source_keys[6] = {
        "layer1.0.conv1.weight", "layer1.0.conv1.bias",
        "layer1.1.conv1.weight", "layer1.1.conv1.bias",
        "stem.conv.weight", "stem.conv.bias"
    };
    const char *contexts[6] = {
        "layer1.0.conv1", "layer1.0.conv1",
        "layer1.1.conv1", "layer1.1.conv1",
        "stem.conv", "stem.conv"
    };
    const char *first_result_names[1] = { "layer1_0_result" };
    const char *second_result_names[1] = { "layer1_1_result" };
    const char *converted_names[6] = {
        "layer1_0_folded_weight", "layer1_0_folded_bias",
        "layer1_1_folded_weight", "layer1_1_folded_bias",
        "stem_folded_weight", "stem_folded_bias"
    };
    const char *converted_keys[6] = {
        "layer1.0.conv1.folded_weight", "layer1.0.conv1.folded_bias",
        "layer1.1.conv1.folded_weight", "layer1.1.conv1.folded_bias",
        "stem.conv.folded_weight", "stem.conv.folded_bias"
    };
    int failed = 0;
#define EXTERNAL_REWRITE_CHECK(condition, message) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "external tensor rewrite check failed: %s\n", \
                    message); \
            failed = 1; \
        } \
    } while (0)

    EXTERNAL_REWRITE_CHECK(DSL_Builder_Begin_Program(),
                           "program initialization");
    DSL_Opcode_Register_Common_Substrate();
    memset(&weight_descriptor, 0, sizeof(weight_descriptor));
    weight_descriptor.type_core.kind = "tensor";
    weight_descriptor.type_core.dtype = "float32";
    weight_descriptor.type_core.rank = 4;
    weight_descriptor.type_core.logical_shape = "[2,2,1,1]";
    weight_descriptor.traits.traits = "parameter.weight";
    weight_descriptor.representation.layout = "row_major";
    weight_descriptor.representation.sharding = "replicated";
    weight_descriptor.representation.placement = "side_file";
    weight_descriptor.representation.memory = "external_data";
    weight_descriptor.representation.quantization = "none";
    bias_descriptor = weight_descriptor;
    bias_descriptor.type_core.rank = 1;
    bias_descriptor.type_core.logical_shape = "[2]";
    bias_descriptor.traits.traits = "parameter.bias";
    row_descriptor = bias_descriptor;
    row_descriptor.traits.traits = "derived.feature_row";
    weight_ty = DSL_Builder_Intern_Tensor_Type
                    ("external_rewrite_weight_f32_2x2x1x1",
                     MTYPE_To_TY(MTYPE_F4), &weight_descriptor);
    bias_ty = DSL_Builder_Intern_Tensor_Type
                  ("external_rewrite_bias_f32_2",
                   MTYPE_To_TY(MTYPE_F4), &bias_descriptor);
    row_ty = DSL_Builder_Intern_Tensor_Type
                 ("external_rewrite_row_f32_2",
                  MTYPE_To_TY(MTYPE_F4), &row_descriptor);

    callee = DSL_Builder_Create_Minimal_PU("external_tensor_callee");
    UINT32 callee_file = DSL_Builder_Register_Source_File(callee, __FILE__);
    memset(&position, 0, sizeof(position));
    position.file_id = callee_file;
    position.line = __LINE__ + 1;
    position.statement_begin = 1;
    formals[0] = DSL_Builder_Declare_PU_Formal
                     (callee, "weight", 0, weight_ty, &position);
    ++position.line;
    formals[1] = DSL_Builder_Declare_PU_Formal
                     (callee, "bias", 1, bias_ty, &position);
    ++position.line;
    result = DSL_Builder_Declare_PU_Result
                 (callee, "result", 0, weight_ty, DSL_PU_RESULT_TENSOR,
                  &position);
    EXTERNAL_REWRITE_CHECK
        (weight_ty != TY_IDX_ZERO && bias_ty != TY_IDX_ZERO &&
         row_ty != TY_IDX_ZERO && row_ty != weight_ty &&
         row_ty != bias_ty && weight_ty != bias_ty &&
         callee != NULL && callee_file != 0 &&
         formals[0] != NULL && formals[1] != NULL && result != NULL &&
         DSL_Builder_Return_PU_Values(callee, &formals[0], 1) &&
         WN_num_formals(PU_Info_tree_ptr(callee)) == 3,
         "two-formal callee interface");

    caller = DSL_Builder_Create_Minimal_PU("external_tensor_caller");
    UINT32 caller_file = DSL_Builder_Register_Source_File(caller, __FILE__);
    memset(&position, 0, sizeof(position));
    position.file_id = caller_file;
    position.line = __LINE__ + 1;
    position.statement_begin = 1;
    for (UINT32 i = 0; i < 6; ++i) {
        TY_IDX ty = (i & 1) == 0 ? weight_ty : bias_ty;
        UINT64 byte_length = (i & 1) == 0 ? 16 : 8;
        if (i == 1) {
            sources[i] = DSL_Builder_Create_Tensor_Constant
                (source_names[i], ty, "float32", 1, "[2]",
                 "implicit_zero", "0");
            DSL_BUILDER_COMPILER_METADATA metadata;
            metadata.name = "source.instance_path";
            metadata.value = contexts[i];
            if (sources[i] != NULL) {
                DSL_Builder_Set_Value_Source_Position(sources[i], &position);
                DSL_Builder_Attach_Value_Metadata(sources[i], &metadata, 1);
            }
            ++position.line;
        } else {
            sources[i] = Create_External_Rewrite_Source
                             (source_names[i], ty, source_keys[i],
                              i * 32, byte_length, contexts[i], checksum,
                              &position);
        }
    }
    EXTERNAL_REWRITE_CHECK(caller != NULL && caller_file != 0,
                           "caller program unit");
    for (UINT32 i = 0; i < 6; ++i)
        EXTERNAL_REWRITE_CHECK(sources[i] != NULL,
                               "caller source tensor");
    EXTERNAL_REWRITE_CHECK
        (DSL_Builder_Append_PU_Value(caller, sources[4]) &&
         DSL_Builder_Append_PU_Value(caller, sources[5]),
         "materialize entry-owned source tensors");
    if (failed)
        return failed;

    memset(&callsite, 0, sizeof(callsite));
    callsite.canonical_class_name = "ExternalTensorCallee";
    callsite.instance_path = "layer1.0";
    callsite.context_identity = "layer1.0.conv1";
    callsite.call_ordinal = 0;
    callsite.source_position = position;
    arguments[0] = sources[0];
    arguments[1] = sources[1];
    calls[0] = DSL_Builder_Create_PU_Call
                   (caller, callee, arguments, 2, first_result_names, 1,
                    &callsite);
    ++callsite.source_position.line;
    callsite.instance_path = "layer1.1";
    callsite.context_identity = "layer1.1.conv1";
    callsite.call_ordinal = 1;
    arguments[0] = sources[2];
    arguments[1] = sources[3];
    calls[1] = DSL_Builder_Create_PU_Call
                   (caller, callee, arguments, 2, second_result_names, 1,
                    &callsite);
    EXTERNAL_REWRITE_CHECK(calls[0] != NULL && calls[1] != NULL,
                           "two shared-callee calls");
    EXTERNAL_REWRITE_CHECK
        (DSL_Builder_Set_PU_Call_Argument_Role
             (calls[0], 0, 0, "cnn.basic_block.conv1.weight") &&
         DSL_Builder_Set_PU_Call_Argument_Role
             (calls[0], 1, 1, "cnn.basic_block.conv1.bias") &&
         DSL_Builder_Set_PU_Call_Argument_Role
             (calls[1], 0, 0, "cnn.basic_block.conv1.weight") &&
         DSL_Builder_Set_PU_Call_Argument_Role
             (calls[1], 1, 1, "cnn.basic_block.conv1.bias") &&
         !DSL_Builder_Set_PU_Call_Argument_Role
             (calls[1], 0, 0, "cnn.basic_block.conv2.weight") &&
         DSL_Call_ABI_Image_Argument_Count() == 4,
         "structured call ABI argument roles");
    EXTERNAL_REWRITE_CHECK
        (DSL_PU_Interface_Image_Formal_Count() == 3 &&
         DSL_PU_Interface_Image_Find_Formal
             (PU_Info_proc_sym(callee), 0, &formal_record) &&
         formal_record.formal_value_id ==
             DSL_Builder_Get_Value_Image_Id(formals[0]) &&
         formal_record.formal_st ==
             DSL_Builder_Get_Value_Result_Symbol(formals[0]) &&
         formal_record.formal_ty == weight_ty &&
         DSL_PU_Interface_Image_Find_Formal
             (PU_Info_proc_sym(callee), 1, &formal_record) &&
         formal_record.formal_value_id ==
             DSL_Builder_Get_Value_Image_Id(formals[1]) &&
         formal_record.formal_st ==
             DSL_Builder_Get_Value_Result_Symbol(formals[1]) &&
         formal_record.formal_ty == bias_ty &&
         DSL_PU_Interface_Image_Find_Formal
             (PU_Info_proc_sym(callee), 2, &formal_record) &&
         formal_record.formal_value_id ==
             DSL_Builder_Get_Value_Image_Id(result) &&
         formal_record.formal_st ==
             DSL_Builder_Get_Value_Result_Symbol(result) &&
         formal_record.formal_ty == weight_ty,
         "global callee formal value query");
    if (failed)
        return failed;

    for (UINT32 i = 0; i < 6; ++i) {
        TY_IDX ty = (i & 1) == 0 ? weight_ty : bias_ty;
        UINT64 element_count = (i & 1) == 0 ? 4 : 2;
        UINT64 byte_length = (i & 1) == 0 ? 16 : 8;
        UINT64 byte_offset = i * 32;
        folded_tcons[i] = Create_External_Rewrite_TCON
                              (ty, element_count, byte_offset, byte_length);
        EXTERNAL_REWRITE_CHECK(folded_tcons[i] != TCON_IDX_ZERO,
                               "converted side-file TCON");
    }
    if (failed)
        return failed;

    body = WN_func_body(PU_Info_tree_ptr(caller));
    original_actual_st[0] = WN_st_idx(WN_kid0(WN_kid(calls[0], 0)));
    original_actual_st[1] = WN_st_idx(WN_kid0(WN_kid(calls[0], 1)));
    original_actual_st[2] = WN_st_idx(WN_kid0(WN_kid(calls[1], 0)));
    original_actual_st[3] = WN_st_idx(WN_kid0(WN_kid(calls[1], 1)));
    memset(requests, 0, sizeof(requests));
    for (UINT32 i = 0; i < 6; ++i) {
        requests[i].name = converted_names[i];
        requests[i].descriptor_ty = (i & 1) == 0 ? weight_ty : bias_ty;
        requests[i].tensor_tcon = folded_tcons[i];
        requests[i].source_value_id =
            DSL_Builder_Get_Value_Image_Id(sources[i]);
        requests[i].insert_before = i < 2 ? calls[0] : calls[1];
        requests[i].source_position =
            WN_Get_Linenum(i < 2 ? calls[0] : calls[1]);
        requests[i].storage_format = "safetensors";
        requests[i].side_file = "converted.safetensors";
        requests[i].tensor_key = converted_keys[i];
        requests[i].byte_offset = i * 32;
        requests[i].byte_length = (i & 1) == 0 ? 16 : 8;
        requests[i].checksum = checksum;
        if (i == 1)
            requests[i].source_policy =
                DSL_IR_MATERIALIZE_SOURCE_EXTERNAL_OR_IMPLICIT_ZERO;
        if (i < 4) {
            requests[i].call = calls[i / 2];
            requests[i].actual_ordinal = i & 1;
            requests[i].expected_actual_value_id =
                DSL_Builder_Get_Value_Image_Id(sources[i]);
        }
    }

    node_count = DSL_IR_Image_Node_Count();
    value_count = DSL_IR_Image_Value_Count();
    st_count = ST_Table_Size(CURRENT_SYMTAB);
    memcpy(rejected, requests, sizeof(rejected));
    rejected[1].byte_length = 4;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_External_Tensor_Values
              (caller, rejected, 2, materialized) &&
         DSL_IR_Image_Node_Count() == node_count &&
         DSL_IR_Image_Value_Count() == value_count &&
         ST_Table_Size(CURRENT_SYMTAB) == st_count &&
         WN_st_idx(WN_kid0(WN_kid(calls[0], 0))) ==
             original_actual_st[0] &&
         WN_st_idx(WN_kid0(WN_kid(calls[0], 1))) ==
             original_actual_st[1],
         "weight and bias batch rejects without partial mutation");
    DSL_CALL_ARGUMENT_RECORD argument_record;
    EXTERNAL_REWRITE_CHECK
        (DSL_Call_ABI_Image_Find_Argument(calls[0], 0, &argument_record) &&
         argument_record.argument_value_id ==
             DSL_Builder_Get_Value_Image_Id(sources[0]) &&
         DSL_Call_ABI_Image_Find_Argument(calls[0], 1, &argument_record) &&
         argument_record.argument_value_id ==
             DSL_Builder_Get_Value_Image_Id(sources[1]),
         "rejected batch leaves call ABI values unchanged");

    memcpy(rejected, requests, sizeof(rejected));
    rejected[1].name = rejected[0].name;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_External_Tensor_Values
              (caller, rejected, 2, materialized) &&
         DSL_IR_Image_Node_Count() == node_count &&
         DSL_IR_Image_Value_Count() == value_count &&
         ST_Table_Size(CURRENT_SYMTAB) == st_count,
         "duplicate materialized name rejects the complete batch");

    memcpy(rejected, requests, sizeof(rejected));
    rejected[1] = rejected[0];
    rejected[1].name = "duplicate_target_bias";
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_External_Tensor_Values
              (caller, rejected, 2, materialized) &&
         DSL_IR_Image_Node_Count() == node_count &&
         DSL_IR_Image_Value_Count() == value_count &&
         ST_Table_Size(CURRENT_SYMTAB) == st_count,
         "duplicate call actual target rejects the complete batch");

    memcpy(rejected, requests, sizeof(rejected));
    rejected[1].checksum = "bad-checksum";
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_External_Tensor_Values
              (caller, rejected, 2, materialized) &&
         DSL_IR_Image_Node_Count() == node_count &&
         DSL_IR_Image_Value_Count() == value_count &&
         ST_Table_Size(CURRENT_SYMTAB) == st_count,
         "bad checksum syntax rejects the complete batch");

    memcpy(rejected, requests, sizeof(rejected));
    rejected[1].tensor_tcon = TCON_IDX_ZERO;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_External_Tensor_Values
              (caller, rejected, 2, materialized) &&
         DSL_IR_Image_Node_Count() == node_count &&
         DSL_IR_Image_Value_Count() == value_count &&
         ST_Table_Size(CURRENT_SYMTAB) == st_count,
         "bad tensor TCON rejects the complete batch");

    memcpy(rejected, requests, sizeof(rejected));
    rejected[1].descriptor_ty = MTYPE_To_TY(MTYPE_F4);
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_External_Tensor_Values
              (caller, rejected, 2, materialized) &&
         DSL_IR_Image_Node_Count() == node_count &&
         DSL_IR_Image_Value_Count() == value_count &&
         ST_Table_Size(CURRENT_SYMTAB) == st_count,
         "wrong descriptor type rejects the complete batch");

    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_External_Tensor_Values
              (callee, requests, 6, materialized) &&
         DSL_IR_Image_Node_Count() == node_count &&
         DSL_IR_Image_Value_Count() == value_count &&
         ST_Table_Size(CURRENT_SYMTAB) == st_count,
         "wrong owner rejects the complete batch");

    EXTERNAL_REWRITE_CHECK
        (DSL_IR_Materialize_External_Tensor_Values
             (caller, requests, 6, materialized),
         "two contexts plus entry weight and bias materialization");
    for (UINT32 i = 0; i < 6; ++i) {
        EXTERNAL_REWRITE_CHECK
            (materialized[i].value_id != DSL_IR_VALUE_INVALID_ID &&
             ST_type(St_Table[materialized[i].st]) ==
                 ((i & 1) == 0 ? weight_ty : bias_ty) &&
             strcmp(ST_tensor_metadata
                        (materialized[i].st, "source.instance_path"),
                    contexts[i]) == 0 &&
             strtoul(ST_tensor_metadata
                         (materialized[i].st,
                          "dsl.converted_from_value_id"),
                     NULL, 10) ==
                 DSL_Builder_Get_Value_Image_Id(sources[i]),
             "same-TY replacement and source context metadata");
        EXTERNAL_REWRITE_CHECK
            (DSL_IR_Image_Get_External_Tensor_Reference
                 (PU_Info_proc_sym(caller), materialized[i].value_id,
                  &observed) &&
             observed.tensor_tcon == folded_tcons[i],
             "typed lookup returns the converted tensor TCON");
    }
    for (UINT32 i = 0; i < 4; ++i)
        EXTERNAL_REWRITE_CHECK
            (WN_st_idx(WN_kid0(WN_kid(calls[i / 2], i & 1))) ==
                 materialized[i].st,
             "caller actual uses the context-owned folded value");
    for (UINT32 i = 0; i < 4; ++i) {
        EXTERNAL_REWRITE_CHECK
            (DSL_Call_ABI_Image_Find_Argument
                 (calls[i / 2], i & 1, &argument_record) &&
             argument_record.argument_value_id == materialized[i].value_id,
             "call ABI follows the materialized actual");
    }
    EXTERNAL_REWRITE_CHECK
        (DSL_IR_Image_Get_External_Tensor_Reference
             (PU_Info_proc_sym(caller), materialized[0].value_id,
              &observed) &&
         strcmp(observed.tensor_key,
                "layer1.0.conv1.folded_weight") == 0 &&
         DSL_IR_Image_Get_External_Tensor_Reference
             (PU_Info_proc_sym(caller), materialized[2].value_id,
              &observed) &&
         strcmp(observed.tensor_key,
                "layer1.1.conv1.folded_weight") == 0 &&
         DSL_IR_Image_Get_External_Tensor_Reference
             (PU_Info_proc_sym(caller), materialized[4].value_id,
              &observed) &&
         strcmp(observed.tensor_key, "stem.conv.folded_weight") == 0,
         "typed lookup distinguishes contexts and entry values");
    EXTERNAL_REWRITE_CHECK
        (DSL_IR_Image_Get_External_Tensor_Reference
             (PU_Info_proc_sym(caller),
              DSL_Builder_Get_Value_Image_Id(sources[0]), &observed) &&
         strcmp(observed.side_file, "source.safetensors") == 0 &&
         strcmp(observed.tensor_key, "layer1.0.conv1.weight") == 0,
         "source payload remains immutable");
    EXTERNAL_REWRITE_CHECK
        (DSL_IR_Capture_External_Tensor_Source
             (caller, DSL_Builder_Get_Value_Image_Id(sources[0]),
              &source_handle) && source_handle != 0,
         "capture caller-owned typed external source");

    EXTERNAL_REWRITE_CHECK
        (!DSL_Call_ABI_Image_Validate_PU(callee, NULL) &&
         !DSL_PU_Interface_Image_Validate_PU(callee, NULL),
         "ABI tables reject a non-active callee local symbol table");
    EXTERNAL_REWRITE_CHECK
        (DSL_Builder_Select_PU(callee) &&
         DSL_PU_Interface_Image_Validate_PU(callee, stderr) &&
         DSL_Call_ABI_Image_Validate_PU(callee, stderr) &&
         WN_num_formals(PU_Info_tree_ptr(callee)) == 3 &&
         strcmp(ST_name(St_Table
                    [WN_st_idx(WN_formal(PU_Info_tree_ptr(callee), 0))]),
                "weight") == 0 &&
         strcmp(ST_name(St_Table
                    [WN_st_idx(WN_formal(PU_Info_tree_ptr(callee), 1))]),
                "bias") == 0,
         "shared callee signature remains unchanged");
    TCON_IDX row_tcons[2] = {
        Create_External_Rewrite_TCON(row_ty, 2, 256, 8),
        Create_External_Rewrite_TCON(row_ty, 2, 272, 8)
    };
    WN *callee_body = WN_func_body(PU_Info_tree_ptr(callee));
    WN *row_anchor = callee_body == NULL ? NULL : WN_first(callee_body);
    for (UINT32 i = 0; i < 2; ++i) {
        DSL_IR_Typed_External_Tensor_Value_Request_Init(&row_requests[i]);
        row_requests[i].name = i == 0 ? "conv_row_0" : "conv_row_1";
        row_requests[i].source_owner_pu_st = PU_Info_proc_sym(caller);
        row_requests[i].source_value_id =
            DSL_Builder_Get_Value_Image_Id(sources[0]);
        row_requests[i].source_handle = source_handle;
        row_requests[i].descriptor_ty = row_ty;
        row_requests[i].tensor_tcon = row_tcons[i];
        row_requests[i].insert_before = row_anchor;
        row_requests[i].source_position = WN_Get_Linenum(calls[0]);
        row_requests[i].storage_format = "safetensors";
        row_requests[i].side_file = "converted.safetensors";
        row_requests[i].tensor_key = i == 0 ? "conv.row.0" : "conv.row.1";
        row_requests[i].byte_offset = 256 + i * 16;
        row_requests[i].byte_length = 8;
        row_requests[i].checksum = checksum;
        row_requests[i].transformation_name = "fhe.conv_feature_row";
        row_requests[i].transformation_version = 1;
        row_requests[i].transformation_ordinal = i;
    }
    UINT32 typed_node_count = DSL_IR_Image_Node_Count();
    UINT32 typed_value_count = DSL_IR_Image_Value_Count();
    UINT32 typed_st_count = ST_Table_Size(CURRENT_SYMTAB);
    memcpy(bad_rows, row_requests, sizeof(bad_rows));
    bad_rows[1].tensor_tcon = TCON_IDX_ZERO;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Typed_External_Tensor_Values
              (callee, bad_rows, 2, row_results) &&
         DSL_IR_Image_Node_Count() == typed_node_count &&
         DSL_IR_Image_Value_Count() == typed_value_count &&
         ST_Table_Size(CURRENT_SYMTAB) == typed_st_count,
         "second invalid typed row leaves the complete batch unchanged");
    memcpy(bad_rows, row_requests, sizeof(bad_rows));
    bad_rows[0].source_owner_pu_st = PU_Info_proc_sym(callee);
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Typed_External_Tensor_Values
              (callee, bad_rows, 2, row_results) &&
         DSL_IR_Image_Node_Count() == typed_node_count &&
         ST_Table_Size(CURRENT_SYMTAB) == typed_st_count,
         "wrong source PU owner rejects before mutation");
    memcpy(bad_rows, row_requests, sizeof(bad_rows));
    bad_rows[0].source_handle = source_handle + 1;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Typed_External_Tensor_Values
              (callee, bad_rows, 2, row_results) &&
         DSL_IR_Image_Value_Count() == typed_value_count,
         "stale or unknown source handle rejects");
    memcpy(bad_rows, row_requests, sizeof(bad_rows));
    bad_rows[1].descriptor_ty = weight_ty;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Typed_External_Tensor_Values
              (callee, bad_rows, 2, row_results) &&
         DSL_IR_Image_Value_Count() == typed_value_count,
         "result TY and row TCON mismatch rejects");
    memcpy(bad_rows, row_requests, sizeof(bad_rows));
    bad_rows[1].name = bad_rows[0].name;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Typed_External_Tensor_Values
              (callee, bad_rows, 2, row_results) &&
         DSL_IR_Image_Value_Count() == typed_value_count,
         "duplicate result name rejects the batch");
    memcpy(bad_rows, row_requests, sizeof(bad_rows));
    bad_rows[1].transformation_ordinal = 0;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Typed_External_Tensor_Values
              (callee, bad_rows, 2, row_results) &&
         DSL_IR_Image_Value_Count() == typed_value_count,
         "duplicate source transform ordinal rejects the batch");
    EXTERNAL_REWRITE_CHECK
        (row_tcons[0] != TCON_IDX_ZERO && row_tcons[1] != TCON_IDX_ZERO,
         "typed row TCONs");
    EXTERNAL_REWRITE_CHECK(row_anchor != NULL, "typed row insertion anchor");
    EXTERNAL_REWRITE_CHECK(row_requests[0].source_position != 0,
                           "typed row source position");
    EXTERNAL_REWRITE_CHECK
        (DSL_IR_Materialize_Typed_External_Tensor_Values
             (callee, row_requests, 2, row_results),
         "materialize cross-PU typed rows");
    EXTERNAL_REWRITE_CHECK
        (DSL_IR_Image_Get_External_Tensor_Reference
             (PU_Info_proc_sym(callee), row_results[0].value_id, &observed),
         "first typed row external reference");
    EXTERNAL_REWRITE_CHECK
        (DSL_IR_Image_Get_External_Tensor_Reference
             (PU_Info_proc_sym(callee), row_results[1].value_id, &observed),
         "second typed row external reference");
    EXTERNAL_REWRITE_CHECK
        (row_results[0].value_id != DSL_IR_VALUE_INVALID_ID &&
         row_results[1].value_id != DSL_IR_VALUE_INVALID_ID &&
         ST_type(St_Table[row_results[0].st]) == row_ty &&
         DSL_IR_Image_Get_Value(row_results[0].value_id, &row_value) &&
         DSL_IR_Image_Get_Node(row_value.producer_node_id, &row_node) &&
         (row_node.flags & DSL_IR_NODE_FLAG_TYPED_EXTERNAL_ROW) != 0 &&
         DSL_IR_Image_Get_Typed_External_Tensor_Lineage
             (PU_Info_proc_sym(callee), row_results[0].value_id,
              &row_lineage) &&
         row_lineage.source_owner_pu_st == PU_Info_proc_sym(caller) &&
         row_lineage.source_value_id ==
             DSL_Builder_Get_Value_Image_Id(sources[0]) &&
         DSL_IR_Typed_External_Tensor_Validate_PU(callee, stderr),
         "cross-PU typed rows retain source and result ownership");
    UINT64 typed_image_size = 0;
    unsigned char *typed_image =
        Capture_DSL_IR_Image(&typed_image_size);
    DSL_IR_IMAGE_HEADER *typed_header =
        (DSL_IR_IMAGE_HEADER *)typed_image;
    DSL_IR_NODE_RECORD *typed_nodes = (DSL_IR_NODE_RECORD *)
        (typed_image + DSL_IR_IMAGE_HEADER_SIZE +
         (UINT64)typed_header->opcode_descriptor_count *
             DSL_IR_OPCODE_DESCRIPTOR_RECORD_SIZE);
    DSL_IR_ATTRIBUTE_RECORD *typed_attributes =
        (DSL_IR_ATTRIBUTE_RECORD *)
            ((unsigned char *)typed_nodes +
             (UINT64)typed_header->node_count * DSL_IR_NODE_RECORD_SIZE);
    DSL_IR_NODE_RECORD &mapped_row =
        typed_nodes[row_node.id - 1];
    mapped_row.flags &= ~DSL_IR_NODE_FLAG_TYPED_EXTERNAL_ROW;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Image_Load_Mapped(typed_image, typed_image_size, NULL) &&
         DSL_IR_Image_Get_Typed_External_Tensor_Lineage
             (PU_Info_proc_sym(callee), row_results[0].value_id,
              &row_lineage),
         "mapped row without capability flag rejects without mutation");
    mapped_row.flags |= DSL_IR_NODE_FLAG_TYPED_EXTERNAL_ROW;
    DSL_IR_ATTRIBUTE_RECORD &mapped_marker = typed_attributes
        [mapped_row.first_attribute_id - 1 + 2];
    STR_IDX saved_marker = mapped_marker.value;
    mapped_marker.value = STR_IDX_ZERO;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Image_Load_Mapped(typed_image, typed_image_size, NULL) &&
         DSL_IR_Image_Get_Typed_External_Tensor_Lineage
             (PU_Info_proc_sym(callee), row_results[0].value_id,
              &row_lineage),
         "mapped row without marker rejects without mutation");
    mapped_marker.value = saved_marker;
    delete [] typed_image;
    TCON_IDX mask_tcons[2] = {
        Create_External_Rewrite_TCON(row_ty, 2, 512, 8),
        Create_External_Rewrite_TCON(row_ty, 2, 528, 8)
    };
    for (UINT32 i = 0; i < 2; ++i) {
        DSL_IR_Generated_External_Tensor_Request_Init(&mask_requests[i]);
        mask_requests[i].insert_before = row_anchor;
        mask_requests[i].name = i == 0 ? "pack_mask_0" : "pack_mask_1";
        mask_requests[i].descriptor_ty = row_ty;
        mask_requests[i].tensor_tcon = mask_tcons[i];
        mask_requests[i].storage_format = "safetensors";
        mask_requests[i].side_file = "converted.safetensors";
        mask_requests[i].tensor_key =
            i == 0 ? "pack.mask.0" : "pack.mask.1";
        mask_requests[i].byte_offset = 512 + i * 16;
        mask_requests[i].byte_length = 8;
        mask_requests[i].checksum_sha256 = checksum;
        mask_requests[i].source_position = WN_Get_Linenum(calls[0]);
        mask_requests[i].generation_name =
            "fhe.ckks.stride_compaction.mask";
        mask_requests[i].generation_version = 1;
        mask_requests[i].geometry_manifest_sha256 = checksum;
        mask_requests[i].stage_ordinal = 0;
        mask_requests[i].diagonal_ordinal = i;
        mask_requests[i].variant_signature_sha256 = checksum;
    }
    UINT32 mask_node_count = DSL_IR_Image_Node_Count();
    UINT32 mask_value_count = DSL_IR_Image_Value_Count();
    UINT32 mask_st_count = ST_Table_Size(CURRENT_SYMTAB);
    UINT32 mask_wn_count = 0;
    for (WN *stmt = WN_first(callee_body); stmt != NULL;
         stmt = WN_next(stmt))
        ++mask_wn_count;
    memcpy(bad_masks, mask_requests, sizeof(bad_masks));
    bad_masks[1].tensor_tcon = TCON_IDX_ZERO;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Generated_External_Tensor_Values
              (callee, bad_masks, 2, mask_results) &&
         DSL_IR_Image_Node_Count() == mask_node_count &&
         DSL_IR_Image_Value_Count() == mask_value_count &&
         ST_Table_Size(CURRENT_SYMTAB) == mask_st_count,
         "second invalid generated mask leaves batch unchanged");
    UINT32 rejected_mask_wn_count = 0;
    for (WN *stmt = WN_first(callee_body); stmt != NULL;
         stmt = WN_next(stmt))
        ++rejected_mask_wn_count;
    EXTERNAL_REWRITE_CHECK
        (rejected_mask_wn_count == mask_wn_count &&
         DSL_Region_Verify_PU(callee, stderr),
         "generated batch rejection preserves WN and REGION state");
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Generated_External_Tensor_Values
              (caller, mask_requests, 2, mask_results) &&
         DSL_IR_Image_Value_Count() == mask_value_count,
         "non-active generated result PU rejects batch");
    memcpy(bad_masks, mask_requests, sizeof(bad_masks));
    bad_masks[1].name = bad_masks[0].name;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Generated_External_Tensor_Values
              (callee, bad_masks, 2, mask_results) &&
         DSL_IR_Image_Value_Count() == mask_value_count,
         "duplicate generated name rejects batch");
    memcpy(bad_masks, mask_requests, sizeof(bad_masks));
    bad_masks[1].byte_length = 12;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Generated_External_Tensor_Values
              (callee, bad_masks, 2, mask_results) &&
         DSL_IR_Image_Value_Count() == mask_value_count,
         "generated range and tensor size mismatch rejects batch");
    memcpy(bad_masks, mask_requests, sizeof(bad_masks));
    bad_masks[1].diagonal_ordinal = 0;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Generated_External_Tensor_Values
              (callee, bad_masks, 2, mask_results) &&
         DSL_IR_Image_Value_Count() == mask_value_count,
         "duplicate generated provenance rejects batch");
    memcpy(bad_masks, mask_requests, sizeof(bad_masks));
    bad_masks[1].geometry_manifest_sha256 = "bad";
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Materialize_Generated_External_Tensor_Values
              (callee, bad_masks, 2, mask_results) &&
         DSL_IR_Image_Value_Count() == mask_value_count,
         "malformed geometry digest rejects batch");
    EXTERNAL_REWRITE_CHECK
        (mask_tcons[0] != TCON_IDX_ZERO && mask_tcons[1] != TCON_IDX_ZERO &&
         DSL_IR_Materialize_Generated_External_Tensor_Values
             (callee, mask_requests, 2, mask_results) &&
         DSL_IR_Generated_External_Tensor_Validate_PU(callee, stderr),
         "materialize source-free generated masks");
    EXTERNAL_REWRITE_CHECK
        (DSL_IR_Image_Get_Generated_External_Tensor_Provenance
             (PU_Info_proc_sym(callee), mask_results[0].value_id,
              &mask_provenance) &&
         mask_provenance.stage_ordinal == 0 &&
         mask_provenance.diagonal_ordinal == 0 &&
         strcmp(mask_provenance.generation_name,
                "fhe.ckks.stride_compaction.mask") == 0 &&
         DSL_IR_Image_Get_External_Tensor_Reference
             (PU_Info_proc_sym(callee), mask_results[0].value_id,
              &observed) &&
         observed.tensor_tcon == mask_tcons[0] &&
         strcmp(observed.checksum, checksum) == 0,
         "generated mask query returns provenance and TCON");
    EXTERNAL_REWRITE_CHECK
        (DSL_IR_Image_Get_Value(mask_results[0].value_id, &mask_value) &&
         DSL_IR_Image_Get_Node(mask_value.producer_node_id, &mask_node) &&
         (mask_node.flags & DSL_IR_NODE_FLAG_GENERATED_EXTERNAL) != 0 &&
         (mask_node.flags & DSL_IR_NODE_FLAG_TYPED_EXTERNAL_ROW) == 0,
         "generated mask uses its own capability flag");
    const char uppercase_mask_checksum[] =
        "ABCDEF0123456789ABCDEF0123456789"
        "ABCDEF0123456789ABCDEF0123456789";
    STR_IDX uppercase_mask_checksum_id =
        Save_Str(uppercase_mask_checksum);
    UINT64 mask_image_size = 0;
    unsigned char *mask_image = Capture_DSL_IR_Image(&mask_image_size);
    DSL_IR_IMAGE_HEADER *mask_header =
        (DSL_IR_IMAGE_HEADER *)mask_image;
    DSL_IR_NODE_RECORD *mask_nodes = (DSL_IR_NODE_RECORD *)
        (mask_image + DSL_IR_IMAGE_HEADER_SIZE +
         (UINT64)mask_header->opcode_descriptor_count *
             DSL_IR_OPCODE_DESCRIPTOR_RECORD_SIZE);
    DSL_IR_ATTRIBUTE_RECORD *mask_attributes =
        (DSL_IR_ATTRIBUTE_RECORD *)
            ((unsigned char *)mask_nodes +
             (UINT64)mask_header->node_count * DSL_IR_NODE_RECORD_SIZE);
    DSL_IR_NODE_RECORD &mapped_mask = mask_nodes[mask_node.id - 1];
    mapped_mask.flags &= ~DSL_IR_NODE_FLAG_GENERATED_EXTERNAL;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Image_Load_Mapped(mask_image, mask_image_size, NULL) &&
         DSL_IR_Image_Get_Generated_External_Tensor_Provenance
             (PU_Info_proc_sym(callee), mask_results[0].value_id,
              &mask_provenance),
         "mapped generated mask without flag rejects without mutation");
    mapped_mask.flags |= DSL_IR_NODE_FLAG_GENERATED_EXTERNAL;
    DSL_IR_ATTRIBUTE_RECORD &mapped_mask_marker = mask_attributes
        [mapped_mask.first_attribute_id - 1 + 2];
    STR_IDX saved_mask_marker = mapped_mask_marker.value;
    mapped_mask_marker.value = STR_IDX_ZERO;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Image_Load_Mapped(mask_image, mask_image_size, NULL) &&
         DSL_IR_Image_Get_Generated_External_Tensor_Provenance
             (PU_Info_proc_sym(callee), mask_results[0].value_id,
              &mask_provenance),
         "mapped generated mask without marker rejects without mutation");
    mapped_mask_marker.value = saved_mask_marker;
    STR_IDX saved_mask_marker_name = mapped_mask_marker.name;
    mapped_mask_marker.name = mask_attributes
        [mapped_mask.first_attribute_id - 1].name;
    mapped_mask.flags &= ~DSL_IR_NODE_FLAG_GENERATED_EXTERNAL;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Image_Load_Mapped(mask_image, mask_image_size, NULL) &&
         DSL_IR_Image_Get_Generated_External_Tensor_Provenance
             (PU_Info_proc_sym(callee), mask_results[0].value_id,
              &mask_provenance),
         "orphan generated field rejects without mutation");
    mapped_mask.flags |= DSL_IR_NODE_FLAG_GENERATED_EXTERNAL;
    mapped_mask_marker.name = saved_mask_marker_name;
    DSL_IR_ATTRIBUTE_RECORD &mapped_generation_name = mask_attributes
        [mapped_mask.first_attribute_id - 1 + 11];
    STR_IDX saved_generation_name = mapped_generation_name.name;
    mapped_generation_name.name = mask_attributes
        [mapped_mask.first_attribute_id - 1 + 10].name;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Image_Load_Mapped(mask_image, mask_image_size, NULL) &&
         DSL_IR_Image_Get_Generated_External_Tensor_Provenance
             (PU_Info_proc_sym(callee), mask_results[0].value_id,
              &mask_provenance),
         "misordered generated profile rejects without mutation");
    mapped_generation_name.name = saved_generation_name;
    DSL_IR_ATTRIBUTE_RECORD &mapped_mask_checksum = mask_attributes
        [mapped_mask.first_attribute_id - 1 + 8];
    STR_IDX saved_mask_checksum = mapped_mask_checksum.value;
    mapped_mask_checksum.value = uppercase_mask_checksum_id;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Image_Load_Mapped(mask_image, mask_image_size, NULL) &&
         DSL_IR_Image_Get_Generated_External_Tensor_Provenance
             (PU_Info_proc_sym(callee), mask_results[0].value_id,
              &mask_provenance),
         "uppercase generated checksum rejects without mutation");
    mapped_mask_checksum.value = STR_IDX_ZERO;
    EXTERNAL_REWRITE_CHECK
        (!DSL_IR_Image_Load_Mapped(mask_image, mask_image_size, NULL) &&
         DSL_IR_Image_Get_Generated_External_Tensor_Provenance
             (PU_Info_proc_sym(callee), mask_results[0].value_id,
              &mask_provenance),
         "empty generated checksum rejects without mutation");
    mapped_mask_checksum.value = saved_mask_checksum;
    delete [] mask_image;
    EXTERNAL_REWRITE_CHECK(DSL_Builder_Select_PU(caller),
                           "restore caller program unit");
    EXTERNAL_REWRITE_CHECK
        (DSL_IR_Image_Get_External_Tensor_Reference
             (PU_Info_proc_sym(caller),
              DSL_Builder_Get_Value_Image_Id(sources[0]), &observed),
         "caller source survives callee row materialization");
    for (UINT32 i = 0; i < 6; ++i) {
        if (i == 1)
            continue;
        EXTERNAL_REWRITE_CHECK
            (DSL_IR_Image_Get_External_Tensor_Reference
                 (PU_Info_proc_sym(caller),
                  DSL_Builder_Get_Value_Image_Id(sources[i]), &observed),
             "all caller sources survive callee row materialization");
    }

    DSL_CALL_ABI_IMAGE_HEADER abi_header;
    DSL_Call_ABI_Image_Get_Header(&abi_header);
    UINT64 abi_size = DSL_CALL_ABI_IMAGE_HEADER_SIZE +
        (UINT64)abi_header.argument_count * DSL_CALL_ARGUMENT_RECORD_SIZE;
    unsigned char *abi_bytes = new unsigned char[abi_size];
    memcpy(abi_bytes, &abi_header, sizeof(abi_header));
    DSL_CALL_ARGUMENT_RECORD *abi_rows =
        (DSL_CALL_ARGUMENT_RECORD *)
            (abi_bytes + DSL_CALL_ABI_IMAGE_HEADER_SIZE);
    for (UINT32 i = 1; i <= abi_header.argument_count; ++i)
        DSL_Call_ABI_Image_Get_Argument(i, &abi_rows[i - 1]);
    EXTERNAL_REWRITE_CHECK
        (!DSL_Call_ABI_Image_Load_Mapped(abi_bytes, abi_size - 1, NULL) &&
         !DSL_Call_ABI_Image_Load_Mapped(abi_bytes, abi_size + 1, NULL),
         "truncated and trailing call ABI images reject");
    abi_rows[0].flags = 1;
    EXTERNAL_REWRITE_CHECK
        (!DSL_Call_ABI_Image_Load_Mapped(abi_bytes, abi_size, NULL),
         "nonzero call ABI flags reject");
    abi_rows[0].flags = 0;
    abi_rows[1].callsite_id = abi_rows[0].callsite_id;
    abi_rows[1].actual_ordinal = abi_rows[0].actual_ordinal;
    EXTERNAL_REWRITE_CHECK
        (!DSL_Call_ABI_Image_Load_Mapped(abi_bytes, abi_size, NULL),
         "duplicate call ABI identity rejects");
    abi_rows[1].callsite_id = 1;
    abi_rows[1].actual_ordinal = 1;
    EXTERNAL_REWRITE_CHECK
        (DSL_Call_ABI_Image_Load_Mapped(abi_bytes, abi_size, stderr) &&
         DSL_Call_ABI_Image_Argument_Count() == 4,
         "valid call ABI image reloads after malformed inputs");
    delete [] abi_bytes;

    DSL_PU_INTERFACE_IMAGE_HEADER interface_header;
    DSL_PU_Interface_Image_Get_Header(&interface_header);
    UINT64 interface_size = DSL_PU_INTERFACE_IMAGE_HEADER_SIZE +
        (UINT64)interface_header.formal_count * DSL_PU_FORMAL_RECORD_SIZE;
    unsigned char *interface_bytes = new unsigned char[interface_size];
    memcpy(interface_bytes, &interface_header, sizeof(interface_header));
    DSL_PU_FORMAL_RECORD *interface_rows =
        (DSL_PU_FORMAL_RECORD *)
            (interface_bytes + DSL_PU_INTERFACE_IMAGE_HEADER_SIZE);
    for (UINT32 i = 1; i <= interface_header.formal_count; ++i)
        DSL_PU_Interface_Image_Get_Formal(i, &interface_rows[i - 1]);
    EXTERNAL_REWRITE_CHECK
        (!DSL_PU_Interface_Image_Load_Mapped
              (interface_bytes, interface_size - 1, NULL) &&
         !DSL_PU_Interface_Image_Load_Mapped
              (interface_bytes, interface_size + 1, NULL),
         "truncated and trailing PU interface images reject");
    interface_rows[1].formal_ordinal = interface_rows[0].formal_ordinal;
    EXTERNAL_REWRITE_CHECK
        (!DSL_PU_Interface_Image_Load_Mapped
              (interface_bytes, interface_size, NULL),
         "duplicate PU formal ordinal rejects");
    interface_rows[1].formal_ordinal = 1;
    interface_rows[1].formal_value_id =
        interface_rows[0].formal_value_id;
    EXTERNAL_REWRITE_CHECK
        (!DSL_PU_Interface_Image_Load_Mapped
              (interface_bytes, interface_size, NULL),
         "duplicate PU formal value rejects");
    interface_rows[1].formal_value_id =
        DSL_Builder_Get_Value_Image_Id(formals[1]);
    interface_rows[1].formal_ty = weight_ty;
    EXTERNAL_REWRITE_CHECK
        (!DSL_PU_Interface_Image_Load_Mapped
              (interface_bytes, interface_size, NULL),
         "PU formal value and type mismatch rejects");
    interface_rows[1].formal_ty = bias_ty;
    ST_IDX valid_owner = interface_rows[0].owner_pu_st;
    interface_rows[0].owner_pu_st =
        make_ST_IDX(ST_Table_Size(GLOBAL_SYMTAB) + 1, GLOBAL_SYMTAB);
    EXTERNAL_REWRITE_CHECK
        (!DSL_PU_Interface_Image_Load_Mapped
              (interface_bytes, interface_size, NULL),
         "orphan PU formal owner rejects");
    interface_rows[0].owner_pu_st = valid_owner;
    EXTERNAL_REWRITE_CHECK
        (DSL_PU_Interface_Image_Load_Mapped
             (interface_bytes, interface_size, stderr) &&
         DSL_PU_Interface_Image_Find_Formal
             (PU_Info_proc_sym(callee), 1, &formal_record) &&
         formal_record.formal_value_id ==
             DSL_Builder_Get_Value_Image_Id(formals[1]) &&
         formal_record.formal_ty == bias_ty,
         "global formal query survives mapped reload");
    DSL_PU_INTERFACE_IMAGE_HEADER shortened_header = interface_header;
    shortened_header.formal_count = interface_header.formal_count - 1;
    memcpy(interface_bytes, &shortened_header, sizeof(shortened_header));
    EXTERNAL_REWRITE_CHECK
        (DSL_PU_Interface_Image_Load_Mapped
             (interface_bytes,
              DSL_PU_INTERFACE_IMAGE_HEADER_SIZE +
                  (UINT64)shortened_header.formal_count *
                      DSL_PU_FORMAL_RECORD_SIZE,
              stderr) &&
         DSL_Builder_Select_PU(callee) &&
         !DSL_PU_Interface_Image_Validate_PU(callee, NULL),
         "per-PU validation rejects a shortened formal interface");
    memcpy(interface_bytes, &interface_header, sizeof(interface_header));
    EXTERNAL_REWRITE_CHECK
        (DSL_PU_Interface_Image_Load_Mapped
             (interface_bytes, interface_size, stderr) &&
         DSL_Builder_Select_PU(caller),
         "restore complete PU interface image");
    ST_IDX callee_owner = interface_rows[0].owner_pu_st;
    interface_rows[0].owner_pu_st = PU_Info_proc_sym(caller);
    EXTERNAL_REWRITE_CHECK
        (DSL_PU_Interface_Image_Load_Mapped
             (interface_bytes, interface_size, stderr) &&
         DSL_Builder_Select_PU(callee) &&
         !DSL_PU_Interface_Image_Validate_PU(callee, NULL),
         "per-PU validation rejects a mismatched formal owner");
    interface_rows[0].owner_pu_st = callee_owner;
    EXTERNAL_REWRITE_CHECK
        (DSL_PU_Interface_Image_Load_Mapped
             (interface_bytes, interface_size, stderr) &&
         DSL_Builder_Select_PU(caller),
         "restore valid PU interface image and caller");
    delete [] interface_bytes;

    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    EXTERNAL_REWRITE_CHECK
        (DSL_Builder_Verify_Program(&verify),
         diagnostic[0] == '\0' ? "program verification" : diagnostic);

    if (!failed && artifact != NULL && artifact[0] != '\0') {
        image_request.path = artifact;
        image_request.flags = 0;
        (void) unlink(artifact);
        EXTERNAL_REWRITE_CHECK
            (DSL_Builder_Finalize_Mapped_Image(&image_request),
             "mapped-image finalization");
    }
    if (!failed)
        printf("external tensor materialization contract passed\n");
#undef EXTERNAL_REWRITE_CHECK
    return failed;
}

static int
Initialize_FHE_Materialization_State
        (DSL_FHE_CONTEXT_CKKS_STATE_RECORD *state,
         const DSL_FHE_CONTEXT_CKKS_STATE_RECORD *refresh,
         UINT32 role, UINT32 version, INT32 level)
{
    if (state == NULL || refresh == NULL)
        return 0;
    *state = *refresh;
    state->id = 0;
    state->state_role = role;
    state->state_version = version;
    state->level = level;
    state->pending_actions = DSL_FHE_CKKS_PENDING_NONE;
    state->pending_bootstrap_reason = DSL_FHE_BOOTSTRAP_REASON_NONE;
    return 1;
}

static int
Check_FHE_SYNC3_Plan_Image(void)
{
    const char *artifact = getenv("OPEN64_DSL_FHE_SYNC3_ARTIFACT");
    BOOL retain_artifact = artifact != NULL && artifact[0] != '\0';
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_TENSOR_TYPE_CORE coefficient_core;
    DSL_BUILDER_PU_SOURCE_IDENTITY source_identity;
    DSL_BUILDER_SOURCE_POSITION source_position;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    DSL_BUILDER_VERIFY_RESULT verify;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_PROGRAM_UNIT caller_pu;
    DSL_BUILDER_VALUE input;
    DSL_BUILDER_VALUE conv_weight;
    DSL_BUILDER_VALUE channel_parameter;
    DSL_BUILDER_VALUE conv;
    DSL_BUILDER_VALUE batch_norm;
    DSL_BUILDER_VALUE relu;
    DSL_BUILDER_VALUE composite_relu;
    DSL_BUILDER_VALUE pu_result;
    DSL_BUILDER_CALL caller_call;
    DSL_BUILDER_VALUE conv_kids[3];
    DSL_BUILDER_VALUE bn_kids[5];
    DSL_BUILDER_VALUE unary_kid[1];
    DSL_BUILDER_OPERATOR_ATTRIBUTE conv_attributes[8] = {
        { "attr.kernel_shape", "1,1" },
        { "attr.stride", "1,1" },
        { "attr.padding", "0,0" },
        { "attr.dilation", "1,1" },
        { "attr.groups", "1" },
        { "attr.input_layout", "NCHW" },
        { "attr.weight_layout", "OIHW" },
        { "attr.output_layout", "NCHW" }
    };
    DSL_BUILDER_OPERATOR_ATTRIBUTE batch_norm_attributes[4] = {
        { "attr.epsilon", "0.00001" },
        { "attr.training", "false" },
        { "attr.input_layout", "NCHW" },
        { "attr.channel_axis", "1" }
    };
    DSL_IR_VALUE_RECORD conv_value;
    DSL_IR_VALUE_RECORD relu_value;
    DSL_IR_VALUE_RECORD composite_relu_value;
    DSL_PU_SOURCE_IDENTITY_RECORD pu_identity;
    DSL_PU_SOURCE_IDENTITY_RECORD caller_identity;
    DSL_CALLSITE_METADATA_RECORD called_context;
    DSL_BUILDER_CALLSITE_INFO callsite_info;
    DSL_FHE_COMPILATION_CONFIG_RECORD config;
    DSL_FHE_ENCRYPTION_DESCRIPTOR_RECORD encrypted;
    DSL_FHE_APPROXIMATION_CONTRACT_RECORD approximation;
    DSL_FHE_CKKS_VALUE_STATE_RECORD ckks_state;
    DSL_FHE_CKKS_VALUE_STATE_INFO ckks_info;
    DSL_FHE_BN_FOLD_PROVENANCE_RECORD bn_fold;
    DSL_FHE_BN_FOLD_INFO bn_fold_info;
    DSL_FHE_CONVERSION_DISPOSITION_RECORD disposition;
    DSL_FHE_CONVERSION_DISPOSITION_INFO disposition_info;
    DSL_FHE_PLAN_IMAGE_HEADER header;
    DSL_FHE_APPROX_PROFILE_IMAGE_HEADER profile_header;
    DSL_FHE_COMPOSITE_PROFILE_RECORD composite_profile;
    DSL_FHE_APPROX_STAGE_RECORD composite_stages[3];
    DSL_FHE_APPROX_ASSOCIATION_RECORD composite_association;
    DSL_FHE_CONTEXT_RANGE_RECORD context_range;
    DSL_FHE_CONTEXT_STATE_IMAGE_HEADER context_state_header;
    DSL_FHE_CONTEXT_CKKS_STATE_RECORD context_state;
    DSL_FHE_MATERIALIZATION_IMAGE_HEADER materialization_header;
    DSL_FHE_MATERIALIZATION_OPERATION_RECORD materialization_operation;
    DSL_FHE_CONTEXT_CKKS_STATE_RECORD materialization_states[5];
    DSL_TENSOR_TCON_CREATE_INFO tcon_info;
    DSL_FHE_APPROXIMATION_CONTRACT_ID approximation_id;
    DSL_FHE_CKKS_VALUE_STATE_ID conv_state_id;
    DSL_FHE_CKKS_VALUE_STATE_ID relu_state_id;
    DSL_FHE_CKKS_VALUE_STATE_ID composite_relu_state_id;
    DSL_FHE_COMPOSITE_PROFILE_ID composite_profile_id;
    DSL_FHE_CONVERSION_DISPOSITION_ID composite_disposition_id;
    DSL_FHE_CONTEXT_RANGE_ID context_range_id;
    DSL_FHE_CONTEXT_RANGE_ID called_context_range_id;
    DSL_FHE_CONTEXT_CKKS_STATE_ID context_state_id;
    DSL_FHE_CONTEXT_CKKS_STATE_ID called_context_state_id;
    DSL_FHE_CONTEXT_CKKS_STATE_ID pre_operation_state_id;
    DSL_FHE_BN_FOLD_PROVENANCE_ID bn_fold_id;
    DSL_FHE_BN_FOLD_PROVENANCE_ID called_bn_fold_id;
    DSL_FHE_BN_FOLD_PROVENANCE_ID legacy_bn_fold_id;
    DSL_FHE_CONFIG_ID config_id;
    DSL_FHE_CONFIG_ID alternate_config_id;
    DSL_FHE_ENCRYPTION_DESCRIPTOR_ID encrypted_id;
    DSL_FHE_ENCRYPTION_DESCRIPTOR_ID alternate_encrypted_id;
    TCON_IDX coefficients_tcon;
    TCON_IDX composite_coefficients_tcon[3];
    TCON_IDX folded_weight_tcon;
    TCON_IDX folded_bias_tcon;
    TCON_IDX range_min_tcon;
    TCON_IDX range_max_tcon;
    TCON_IDX max_error_tcon;
    TY_IDX tensor_ty;
    TY_IDX conv_weight_ty;
    TY_IDX channel_parameter_ty;
    TY_IDX coefficient_ty;
    TY_IDX composite_coefficient_ty[3];
    DSL_DOMAIN_ID cnn_id;
    DSL_DOMAIN_ID common_id;
    DSL_DOMAIN_ID fhe_cnn_id;
    DSL_OPCODE_ID common_linear_v2;
    DSL_OPCODE_ID common_linear_v3;
    DSL_OPCODE_ID fhe_linear_v1;
    DSL_OPCODE_ID fhe_linear_v2;
    DSL_OPCODE_INFO wrapper_info;
    UINT32 file_id;
    BOOL positions_set;
    int failed = 0;
#define FHE_SYNC3_CHECK(condition, message) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "FHE SYNC-3 check failed: %s\n", message); \
            failed = 1; \
        } \
    } while (0)

    if (!retain_artifact)
        artifact = "fhe_sync3_plan_contract.B";
    FHE_SYNC3_CHECK
        (sizeof(DSL_FHE_PLAN_IMAGE_HEADER) == 64 &&
         sizeof(DSL_FHE_CONVERSION_DISPOSITION_RECORD) == 56 &&
         sizeof(DSL_FHE_APPROXIMATION_CONTRACT_RECORD) == 64 &&
         sizeof(DSL_FHE_CKKS_VALUE_STATE_RECORD) == 64 &&
         sizeof(DSL_FHE_BN_FOLD_PROVENANCE_RECORD) == 64 &&
         sizeof(DSL_FHE_APPROX_PROFILE_IMAGE_HEADER) == 64 &&
         sizeof(DSL_FHE_COMPOSITE_PROFILE_RECORD) == 80 &&
         sizeof(DSL_FHE_APPROX_STAGE_RECORD) == 80 &&
         sizeof(DSL_FHE_APPROX_ASSOCIATION_RECORD) == 32 &&
         sizeof(DSL_FHE_CONTEXT_RANGE_RECORD) == 64 &&
         sizeof(DSL_FHE_CONTEXT_STATE_IMAGE_HEADER) == 64 &&
         sizeof(DSL_FHE_CONTEXT_CKKS_STATE_RECORD) == 88 &&
         sizeof(DSL_FHE_MATERIALIZATION_IMAGE_HEADER) == 64 &&
         sizeof(DSL_FHE_MATERIALIZATION_OPERATION_RECORD) == 64,
         "fixed record sizes");
    if (!DSL_Builder_Begin_Program())
        return 1;
    DSL_Opcode_Register_Domain_Wrapper_Examples();
    cnn_id = DSL_Domain_Find("cnn");
    common_id = DSL_Domain_Find("common");
    FHE_SYNC3_CHECK
        (DSL_FHE_Plan_Register_Domain_Wrappers() == 5,
         "FHE domain-wrapper registration");
    fhe_cnn_id = DSL_Domain_Find("fhe.cnn");
    common_linear_v2 = DSL_Opcode_Find
                           (common_id, "common.linear", 2);
    common_linear_v3 = DSL_Opcode_Find
                           (common_id, "common.linear", 3);
    fhe_linear_v1 = DSL_Opcode_Find
                        (fhe_cnn_id, DSL_FHE_WRAPPER_CNN_LINEAR,
                         DSL_FHE_WRAPPER_CNN_LINEAR_COMMON_V3_VERSION);
    fhe_linear_v2 = DSL_Opcode_Find
                        (fhe_cnn_id, DSL_FHE_WRAPPER_CNN_LINEAR,
                         DSL_FHE_WRAPPER_CNN_LINEAR_COMMON_V2_VERSION);
    FHE_SYNC3_CHECK
        (common_linear_v2 != DSL_OPCODE_INVALID_ID &&
         common_linear_v3 != DSL_OPCODE_INVALID_ID &&
         fhe_linear_v1 != DSL_OPCODE_INVALID_ID &&
         fhe_linear_v2 != DSL_OPCODE_INVALID_ID &&
         DSL_Opcode_Get_Info(fhe_linear_v1, &wrapper_info) &&
         wrapper_info.wrapper_target_id == common_linear_v3,
         "fhe.cnn.linear.v1 preserves common.linear.v3 target");
    FHE_SYNC3_CHECK
        (DSL_Opcode_Get_Info(fhe_linear_v2, &wrapper_info) &&
         wrapper_info.wrapper_target_id == common_linear_v2,
         "fhe.cnn.linear.v2 targets common.linear.v2");

    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 4;
    descriptor.type_core.logical_shape = "[1,4,4,4]";
    descriptor.traits.traits = "activation";
    descriptor.representation.layout = "nchw";
    descriptor.representation.sharding = "replicated";
    descriptor.representation.placement = "host";
    descriptor.representation.memory = "contiguous";
    descriptor.representation.quantization = "none";
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("fhe_sync3_f32_1x4x4x4", MTYPE_To_TY(MTYPE_F4),
                     &descriptor);
    descriptor.type_core.logical_shape = "[4,4,1,1]";
    descriptor.traits.traits = "parameter";
    conv_weight_ty = DSL_Builder_Intern_Tensor_Type
                         ("fhe_sync3_conv_weight_f32_4x4x1x1",
                          MTYPE_To_TY(MTYPE_F4), &descriptor);
    descriptor.type_core.rank = 1;
    descriptor.type_core.logical_shape = "[4]";
    channel_parameter_ty = DSL_Builder_Intern_Tensor_Type
                               ("fhe_sync3_channel_parameter_f32_4",
                                MTYPE_To_TY(MTYPE_F4), &descriptor);
    memset(&coefficient_core, 0, sizeof(coefficient_core));
    coefficient_core.kind = "tensor";
    coefficient_core.dtype = "float32";
    coefficient_core.rank = 1;
    coefficient_core.logical_shape = "[4]";
    coefficient_ty = DSL_Builder_Create_Tensor_Type_Core
                         ("fhe_sync3_coeff_f32_4", MTYPE_To_TY(MTYPE_F4),
                          &coefficient_core);
    const char *composite_coefficient_shape[3] = { "[8]", "[16]", "[14]" };
    const char *composite_coefficient_name[3] = {
        "fhe_sync_c_coeff_f32_8",
        "fhe_sync_c_coeff_f32_16",
        "fhe_sync_c_coeff_f32_14"
    };
    for (UINT32 i = 0; i < 3; ++i) {
        coefficient_core.logical_shape = composite_coefficient_shape[i];
        composite_coefficient_ty[i] = DSL_Builder_Create_Tensor_Type_Core
                                          (composite_coefficient_name[i],
                                           MTYPE_To_TY(MTYPE_F4),
                                           &coefficient_core);
    }
    pu = DSL_Builder_Create_Minimal_PU("fhe_sync3_plan");
    file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    memset(&source_identity, 0, sizeof(source_identity));
    source_identity.canonical_definition_name = "FHEResNet.forward";
    source_identity.defining_module = "fhe_resnet";
    source_identity.defining_file = __FILE__;
    source_identity.defining_line = 1;
    FHE_SYNC3_CHECK
        (tensor_ty != TY_IDX_ZERO && conv_weight_ty != TY_IDX_ZERO &&
         channel_parameter_ty != TY_IDX_ZERO &&
         coefficient_ty != TY_IDX_ZERO &&
         TY_tensor_seal(coefficient_ty) &&
         composite_coefficient_ty[0] != TY_IDX_ZERO &&
         composite_coefficient_ty[1] != TY_IDX_ZERO &&
         composite_coefficient_ty[2] != TY_IDX_ZERO &&
         TY_tensor_seal(composite_coefficient_ty[0]) &&
         TY_tensor_seal(composite_coefficient_ty[1]) &&
         TY_tensor_seal(composite_coefficient_ty[2]) &&
         pu != NULL && file_id != 0 && cnn_id != DSL_DOMAIN_INVALID_ID &&
         DSL_Builder_Set_PU_Source_Identity(pu, &source_identity),
         "program, tensor types, and source identity");

    input = DSL_Builder_Create_Model_Input("encrypted_input", tensor_ty, 0);
    conv_weight = DSL_Builder_Create_Model_Input
                      ("conv_weight", conv_weight_ty, 1);
    channel_parameter = DSL_Builder_Create_Model_Input
                            ("channel_parameter", channel_parameter_ty, 2);
    conv_kids[0] = input;
    conv_kids[1] = conv_weight;
    conv_kids[2] = channel_parameter;
    conv = DSL_Builder_Create_Operator_With_Result
               (DSL_Opcode_Find(cnn_id, "cnn.conv2d", 2), 2,
                conv_kids, 3, conv_attributes, 8,
                "conv_result", tensor_ty);
    bn_kids[0] = conv;
    for (UINT32 i = 1; i < 5; ++i)
        bn_kids[i] = channel_parameter;
    batch_norm = DSL_Builder_Create_Operator_With_Result
                     (DSL_Opcode_Find(cnn_id, "cnn.batch_norm_infer", 2), 2,
                      bn_kids, 5, batch_norm_attributes, 4,
                      "batch_norm_result", tensor_ty);
    unary_kid[0] = batch_norm;
    relu = DSL_Builder_Create_Operator_With_Result
               (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                "common.relu", 2),
                2, unary_kid, 1, NULL, 0, "relu_result", tensor_ty);
    composite_relu = DSL_Builder_Create_Operator_With_Result
               (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                "common.relu", 2),
                2, unary_kid, 1, NULL, 0, "composite_relu_result",
                tensor_ty);
    memset(&source_position, 0, sizeof(source_position));
    source_position.file_id = file_id;
    source_position.line = __LINE__ + 1;
    source_position.column = 5;
    source_position.statement_begin = 1;
    positions_set = input != NULL && conv_weight != NULL &&
                    channel_parameter != NULL && conv != NULL &&
                    batch_norm != NULL && relu != NULL &&
                    composite_relu != NULL;
    if (positions_set) {
        positions_set = DSL_Builder_Set_Value_Source_Position
                            (input, &source_position);
        ++source_position.line;
        positions_set = positions_set &&
                        DSL_Builder_Set_Value_Source_Position
                            (conv_weight, &source_position);
        ++source_position.line;
        positions_set = positions_set &&
                        DSL_Builder_Set_Value_Source_Position
                            (channel_parameter, &source_position);
        ++source_position.line;
        positions_set = positions_set &&
                        DSL_Builder_Set_Value_Source_Position
                            (conv, &source_position);
        ++source_position.line;
        positions_set = positions_set &&
                        DSL_Builder_Set_Value_Source_Position
                            (batch_norm, &source_position);
        ++source_position.line;
        positions_set = positions_set &&
                        DSL_Builder_Set_Value_Source_Position
                            (relu, &source_position);
        ++source_position.line;
        positions_set = positions_set &&
                        DSL_Builder_Set_Value_Source_Position
                            (composite_relu, &source_position);
    }
    FHE_SYNC3_CHECK
        (input != NULL && conv_weight != NULL && channel_parameter != NULL &&
         conv != NULL && batch_norm != NULL && relu != NULL &&
         composite_relu != NULL &&
         positions_set &&
         DSL_Builder_Append_PU_Value(pu, input) &&
         DSL_Builder_Append_PU_Value(pu, conv_weight) &&
         DSL_Builder_Append_PU_Value(pu, channel_parameter) &&
         DSL_Builder_Append_PU_Value(pu, conv) &&
         DSL_Builder_Append_PU_Value(pu, batch_norm) &&
         DSL_Builder_Append_PU_Value(pu, relu) &&
         DSL_Builder_Append_PU_Value(pu, composite_relu),
         "source-semantic CNN values");

    FHE_SYNC3_CHECK
        (DSL_IR_Image_Get_Value(DSL_Builder_Get_Value_Image_Id(conv),
                                &conv_value) &&
         DSL_IR_Image_Get_Value(DSL_Builder_Get_Value_Image_Id(relu),
                                &relu_value) &&
         DSL_IR_Image_Get_Value
             (DSL_Builder_Get_Value_Image_Id(composite_relu),
              &composite_relu_value) &&
         DSL_Call_Image_Find_PU_Identity(PU_Info_proc_sym(pu), &pu_identity),
         "stable source image identities");

    DSL_FHE_Compilation_Config_Record_Init(&config);
    config.provenance_mask = 1;
    config.scheme = DSL_FHE_SCHEME_CKKS;
    config.security_level = DSL_FHE_SECURITY_128_CLASSIC;
    config.ring_dimension = 65536;
    config.multiplicative_depth_policy = DSL_FHE_POLICY_AUTO;
    config.scale_bits = 56;
    config.first_modulus_bits = 60;
    config.slot_count_policy = DSL_FHE_POLICY_AUTO;
    config.key_switch_policy = 1;
    config.bootstrap_policy = DSL_FHE_BOOTSTRAP_AUTO;
    config.backend_policy = DSL_FHE_BACKEND_OPENFHE;
    config_id = DSL_FHE_Intern_Compilation_Config(&config);
    config.ring_dimension = 32768;
    alternate_config_id = DSL_FHE_Intern_Compilation_Config(&config);
    config.ring_dimension = 65536;
    DSL_FHE_Encryption_Descriptor_Record_Init(&encrypted);
    encrypted.value_class = DSL_FHE_VALUE_CLASS_CIPHERTEXT;
    encrypted.scheme = DSL_FHE_SCHEME_CKKS;
    encrypted.config_id = config_id;
    encrypted.key_set_name = Save_Str("fhe_sync3_key");
    encrypted.slot_count_policy = DSL_FHE_POLICY_AUTO;
    encrypted.encoding_policy = DSL_FHE_ENCODING_NONE;
    encrypted.packing_policy = DSL_FHE_PACKING_AUTO;
    encrypted_id = DSL_FHE_Intern_Encryption_Descriptor(&encrypted);
    encrypted.config_id = alternate_config_id;
    alternate_encrypted_id =
        DSL_FHE_Intern_Encryption_Descriptor(&encrypted);
    encrypted.config_id = config_id;
    FHE_SYNC3_CHECK
        (config_id != 0 && alternate_config_id != 0 &&
         alternate_config_id != config_id && encrypted_id != 0 &&
         alternate_encrypted_id != 0 &&
         alternate_encrypted_id != encrypted_id,
         "FHE configuration and encryption descriptor");

    memset(&tcon_info, 0, sizeof(tcon_info));
    tcon_info.descriptor_ty = coefficient_ty;
    tcon_info.scalar_tcon = Enter_tcon(Host_To_Targ_Float(MTYPE_F4, 0.0));
    tcon_info.element_mtype = MTYPE_F4;
    tcon_info.element_count = 4;
    tcon_info.logical_bytes = 16;
    tcon_info.required_alignment = 16;
    tcon_info.element_size = 4;
    FHE_SYNC3_CHECK
        (DSL_Tensor_TCON_Create_Zero
             (&tcon_info, &coefficients_tcon, NULL),
         "coefficient and folded tensor constants");
    folded_weight_tcon = coefficients_tcon;
    folded_bias_tcon = coefficients_tcon;
    const UINT64 composite_coefficient_count[3] = { 8, 16, 14 };
    for (UINT32 i = 0; i < 3; ++i) {
        tcon_info.descriptor_ty = composite_coefficient_ty[i];
        tcon_info.element_count = composite_coefficient_count[i];
        tcon_info.logical_bytes = composite_coefficient_count[i] * 4;
        FHE_SYNC3_CHECK
            (DSL_Tensor_TCON_Create_Zero
                 (&tcon_info, &composite_coefficients_tcon[i], NULL),
             "composite coefficient tensor constant");
    }
    range_min_tcon = Enter_tcon(Host_To_Targ_Float(MTYPE_F4, -3.0));
    range_max_tcon = Enter_tcon(Host_To_Targ_Float(MTYPE_F4, 3.0));
    max_error_tcon = Enter_tcon(Host_To_Targ_Float(MTYPE_F4, 0.01));

    DSL_FHE_Composite_Profile_Record_Init(&composite_profile);
    composite_profile.config_id = config_id;
    composite_profile.profile_name =
        Save_Str("ace.chebyshev.sign.7x15x13.depth11");
    composite_profile.profile_version = 1;
    composite_profile.reconstruction =
        DSL_FHE_RECONSTRUCTION_RELU_FROM_NORMALIZED_SIGN;
    composite_profile.total_multiplicative_depth = 11;
    composite_profile.normalization_policy =
        DSL_FHE_NORMALIZATION_POSITIVE_CONTEXT_BOUND;
    composite_profile.pre_refresh_policy = DSL_FHE_PRE_REFRESH_REQUIRED;
    composite_profile.source_revision = Save_Str("ace-test-revision");
    composite_profile.manifest_sha256 = Save_Str
        ("0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef");
    composite_profile.stage_count = 3;
    const UINT32 composite_degrees[3] = { 7, 15, 13 };
    for (UINT32 i = 0; i < 3; ++i) {
        DSL_FHE_Approx_Stage_Record_Init(&composite_stages[i]);
        composite_stages[i].approximation_family =
            DSL_FHE_APPROXIMATION_CHEBYSHEV;
        composite_stages[i].basis = DSL_FHE_APPROX_BASIS_CHEBYSHEV;
        composite_stages[i].degree = composite_degrees[i];
        composite_stages[i].evaluation_scheme =
            DSL_FHE_APPROX_EVAL_CLENSHAW;
        composite_stages[i].required_input_value_class =
            DSL_FHE_VALUE_CLASS_CIPHERTEXT;
        composite_stages[i].input_scale_policy =
            DSL_FHE_APPROX_INPUT_SCALE_PROFILE_NORMALIZED;
        composite_stages[i].input_level_policy =
            DSL_FHE_APPROX_LEVEL_ANY_SUFFICIENT;
        composite_stages[i].level_consumption = i == 0 ? 3 : 4;
        composite_stages[i].output_scale_policy =
            DSL_FHE_APPROX_OUTPUT_SCALE_PRESERVE_INPUT;
        composite_stages[i].output_component_policy =
            DSL_FHE_APPROX_COMPONENT_RELINEARIZED_TWO;
        composite_stages[i].minimum_precision_bits = 30;
        composite_stages[i].coefficient_tensor_tcon =
            composite_coefficients_tcon[i];
        composite_stages[i].coefficient_sha256 = Save_Str
            (i == 0 ?
             "1111111111111111111111111111111111111111111111111111111111111111" :
             i == 1 ?
             "2222222222222222222222222222222222222222222222222222222222222222" :
             "3333333333333333333333333333333333333333333333333333333333333333");
    }
    ++composite_profile.total_multiplicative_depth;
    FHE_SYNC3_CHECK
        (DSL_FHE_Approx_Profile_Intern_Complete
             (&composite_profile, composite_stages, 3) == 0 &&
         DSL_FHE_Approx_Profile_Count() == 0 &&
         DSL_FHE_Approx_Stage_Count() == 0,
         "invalid profile depth rejects before atomic insertion");
    --composite_profile.total_multiplicative_depth;
    composite_profile_id = DSL_FHE_Approx_Profile_Intern_Complete
                               (&composite_profile, composite_stages, 3);
    FHE_SYNC3_CHECK
        (composite_profile_id != 0 &&
         DSL_FHE_Approx_Profile_Intern_Complete
             (&composite_profile, composite_stages, 3) ==
                 composite_profile_id,
         "atomic composite profile and ordered-stage interning");
    composite_profile.config_id = alternate_config_id;
    DSL_FHE_COMPOSITE_PROFILE_ID alternate_profile_id =
        DSL_FHE_Approx_Profile_Intern_Complete
            (&composite_profile, composite_stages, 3);
    DSL_FHE_COMPOSITE_PROFILE_RECORD found_profile;
    FHE_SYNC3_CHECK
        (alternate_profile_id != 0 &&
         alternate_profile_id != composite_profile_id &&
         DSL_FHE_Approx_Profile_Find
             (config_id, "ace.chebyshev.sign.7x15x13.depth11", 1,
              &found_profile) &&
         found_profile.id == composite_profile_id &&
         DSL_FHE_Approx_Profile_Find
             (alternate_config_id,
              "ace.chebyshev.sign.7x15x13.depth11", 1,
              &found_profile) &&
         found_profile.id == alternate_profile_id,
         "same profile name and version coexist across configurations");
    composite_profile.config_id = config_id;

    DSL_FHE_Approximation_Contract_Record_Init(&approximation);
    approximation.config_id = config_id;
    approximation.polynomial_name = Save_Str("relu_minimax_degree3");
    approximation.approximation_family = DSL_FHE_APPROXIMATION_MINIMAX;
    approximation.polynomial_version = 1;
    approximation.degree = 3;
    approximation.coefficient_tensor_tcon = coefficients_tcon;
    approximation.valid_range_min_tcon = range_min_tcon;
    approximation.valid_range_max_tcon = range_max_tcon;
    approximation.max_abs_error_tcon = max_error_tcon;
    approximation.scale_policy = DSL_FHE_APPROX_SCALE_INHERIT;
    approximation.required_multiplicative_depth = 2;
    approximation.bootstrap_policy = DSL_FHE_BOOTSTRAP_AUTO;
    approximation.requires_pre_refresh = 1;
    approximation_id =
        DSL_FHE_Plan_Intern_Approximation_Contract(&approximation);
    FHE_SYNC3_CHECK
        (approximation_id != 0 &&
         DSL_FHE_Plan_Intern_Approximation_Contract(&approximation) ==
             approximation_id,
         "semantic approximation interning");

    memset(&ckks_info, 0, sizeof(ckks_info));
    ckks_info.encryption_descriptor_id = encrypted_id;
    ckks_info.state_version = 1;
    ckks_info.scheme = DSL_FHE_SCHEME_CKKS;
    ckks_info.value_class = DSL_FHE_VALUE_CLASS_CIPHERTEXT;
    ckks_info.level = -1;
    ckks_info.scale_bits = -1;
    ckks_info.component_count = -1;
    ckks_info.precision_bits = -1;
    ckks_info.encrypted_layout_name = "nchw_slots";
    conv_state_id =
        DSL_Builder_Bind_FHE_Value_CKKS_State(conv, &ckks_info);
    DSL_FHE_Plan_Get_CKKS_Value_State(conv_state_id, &ckks_state);
    FHE_SYNC3_CHECK
        (conv_state_id != 0 &&
         DSL_FHE_Plan_Add_CKKS_Value_State(&ckks_state) == 0,
         "CKKS state identity rejects duplicates");
    ckks_info.pending_actions = DSL_FHE_CKKS_PENDING_BOOTSTRAP;
    ckks_info.pending_bootstrap_reason =
        DSL_FHE_BOOTSTRAP_REASON_PRE_RELU_REFRESH;
    relu_state_id =
        DSL_Builder_Bind_FHE_Value_CKKS_State(relu, &ckks_info);
    FHE_SYNC3_CHECK(relu_state_id != 0, "ReLU CKKS pending state");
    composite_relu_state_id =
        DSL_Builder_Bind_FHE_Value_CKKS_State(composite_relu, &ckks_info);
    FHE_SYNC3_CHECK
        (composite_relu_state_id != 0,
         "composite ReLU CKKS pending state");

    memset(&bn_fold_info, 0, sizeof(bn_fold_info));
    bn_fold_info.context_pu_identity_id = pu_identity.id;
    bn_fold_info.source_conv_weight = conv_weight;
    bn_fold_info.source_bn_scale = channel_parameter;
    bn_fold_info.source_bn_bias = channel_parameter;
    bn_fold_info.source_bn_mean = channel_parameter;
    bn_fold_info.source_bn_variance = channel_parameter;
    bn_fold_info.folded_weight_tcon = folded_weight_tcon;
    bn_fold_info.folded_bias_tcon = folded_bias_tcon;
    bn_fold_info.flags = DSL_FHE_BN_FOLD_IMPLICIT_ZERO_BIAS |
                         DSL_FHE_BN_FOLD_CONTEXT_IDENTITY_IS_CALLEE;
    bn_fold_id = DSL_Builder_Record_FHE_BN_Fold
                     (conv, batch_norm, &bn_fold_info);
    FHE_SYNC3_CHECK(bn_fold_id != 0, "BatchNorm fold provenance");

    memset(&source_position, 0, sizeof(source_position));
    source_position.file_id = file_id;
    source_position.line = __LINE__ + 1;
    source_position.column = 5;
    source_position.statement_begin = 1;
    pu_result = DSL_Builder_Declare_PU_Result
                    (pu, "fhe_sync3_result", 0, tensor_ty,
                     DSL_PU_RESULT_TENSOR, &source_position);
    DSL_BUILDER_VALUE return_value = composite_relu;
    FHE_SYNC3_CHECK
        (pu_result != NULL &&
         DSL_Builder_Return_PU_Values(pu, &return_value, 1),
         "callee result contract for called-context test");

    caller_pu = DSL_Builder_Create_Minimal_PU("fhe_sync3_caller");
    UINT32 caller_file_id =
        DSL_Builder_Register_Source_File(caller_pu, __FILE__);
    memset(&source_identity, 0, sizeof(source_identity));
    source_identity.canonical_definition_name = "FHEResNet.caller";
    source_identity.defining_module = "fhe_resnet";
    source_identity.defining_file = __FILE__;
    source_identity.defining_line = 2;
    FHE_SYNC3_CHECK
        (caller_pu != NULL && caller_file_id != 0 &&
         DSL_Builder_Set_PU_Source_Identity(caller_pu, &source_identity),
         "caller PU identity");
    memset(&callsite_info, 0, sizeof(callsite_info));
    callsite_info.canonical_class_name = "FHEResNet";
    callsite_info.instance_path = "layer1.0";
    callsite_info.context_identity = "layer1.0.relu";
    callsite_info.call_ordinal = 0;
    callsite_info.source_position.file_id = caller_file_id;
    callsite_info.source_position.line = __LINE__ + 1;
    callsite_info.source_position.column = 5;
    callsite_info.source_position.statement_begin = 1;
    const char *called_result_names[1] = { "called_result" };
    caller_call = DSL_Builder_Create_PU_Call
                      (caller_pu, pu, NULL, 0, called_result_names, 1,
                       &callsite_info);
    FHE_SYNC3_CHECK
        (caller_call != NULL && DSL_Call_Image_Callsite_Count() == 1 &&
         DSL_Call_Image_Get_Callsite(1, &called_context) &&
         DSL_Call_Image_Find_PU_Identity
             (PU_Info_proc_sym(caller_pu), &caller_identity),
         "two-PU called-context identity");

    bn_fold_info.context_callsite_id = called_context.id;
    bn_fold_info.flags = DSL_FHE_BN_FOLD_IMPLICIT_ZERO_BIAS |
                         DSL_FHE_BN_FOLD_SHARED_PU_DEFINITION |
                         DSL_FHE_BN_FOLD_CONTEXT_IDENTITY_IS_CALLEE;
    called_bn_fold_id = DSL_Builder_Record_FHE_BN_Fold
                            (conv, batch_norm, &bn_fold_info);
    FHE_SYNC3_CHECK
        (called_bn_fold_id == bn_fold_id + 1,
         "contiguous called-context BatchNorm provenance");

    memset(&disposition_info, 0, sizeof(disposition_info));
    disposition_info.disposition = DSL_FHE_DISPOSITION_DOMAIN_WRAPPER;
    disposition_info.wrapper_version = 1;
    disposition_info.wrapper_name = DSL_FHE_WRAPPER_CNN_CONV2D;
    disposition_info.result_ckks_value_state_id = conv_state_id;
    disposition_info.first_bn_fold_id = bn_fold_id;
    disposition_info.bn_fold_count = 2;
    disposition_info.flags = DSL_FHE_DISPOSITION_DEFINITION_REWRITE |
                             DSL_FHE_DISPOSITION_OUTPUT_ENCRYPTED;
    FHE_SYNC3_CHECK
        (DSL_Builder_Record_FHE_Conversion_Disposition
             (conv, &disposition_info) != 0,
         "domain-wrapper disposition");
    memset(&disposition_info, 0, sizeof(disposition_info));
    disposition_info.disposition = DSL_FHE_DISPOSITION_REQUIRE_APPROXIMATION;
    disposition_info.approximation_contract_id = approximation_id;
    disposition_info.result_ckks_value_state_id = relu_state_id;
    disposition_info.flags = DSL_FHE_DISPOSITION_OUTPUT_ENCRYPTED;
    FHE_SYNC3_CHECK
        (DSL_Builder_Record_FHE_Conversion_Disposition
             (relu, &disposition_info) != 0,
         "ReLU approximation disposition");

    DSL_FHE_Conversion_Disposition_Record_Init(&disposition);
    disposition.source_node_id = composite_relu_value.producer_node_id;
    disposition.result_value_id = composite_relu_value.id;
    disposition.disposition =
        DSL_FHE_DISPOSITION_REQUIRE_COMPOSITE_APPROXIMATION;
    disposition.owner_pu_st = PU_Info_proc_sym(pu);
    disposition.approximation_contract_id = composite_profile_id;
    disposition.result_ckks_value_state_id = composite_relu_state_id;
    disposition.flags = DSL_FHE_DISPOSITION_OUTPUT_ENCRYPTED;
    FHE_SYNC3_CHECK
        (DSL_FHE_Plan_Add_Conversion_Disposition(&disposition) == 0,
         "ordinary disposition API rejects unassociated composite row");
    composite_disposition_id =
        DSL_FHE_Plan_Add_Composite_Disposition
            (&disposition, composite_profile_id);
    FHE_SYNC3_CHECK
        (composite_disposition_id != 0 &&
         DSL_FHE_Approx_Association_Find
             (composite_disposition_id, &composite_association) &&
         composite_association.source_relu_value_id ==
             composite_relu_value.id,
         "atomic composite disposition association");

    DSL_FHE_Context_Range_Record_Init(&context_range);
    context_range.profile_id = composite_profile_id;
    context_range.source_relu_value_id = composite_relu_value.id;
    context_range.context_pu_identity_id = pu_identity.id;
    context_range.owner_pu_st = PU_Info_proc_sym(pu);
    context_range.positive_bound_tcon = range_max_tcon;
    context_range.observed_min_tcon = range_min_tcon;
    context_range.observed_max_tcon = range_max_tcon;
    context_range.out_of_range_policy = DSL_FHE_CONTEXT_RANGE_REJECT;
    context_range.provenance = Save_Str("fhe.sync-c.root-range.v1");
    context_range.flags = DSL_FHE_CONTEXT_RANGE_IDENTITY_IS_CALLEE;
    context_range_id =
        DSL_FHE_Approx_Profile_Bind_Context_Range(&context_range);
    FHE_SYNC3_CHECK
        (context_range_id != 0 &&
         DSL_FHE_Context_Range_Find
             (composite_profile_id, composite_relu_value.id,
              pu_identity.id, 0, &context_range) &&
         DSL_FHE_Approx_Profile_Image_Validate(stderr),
         "root composite ReLU context range");

    DSL_FHE_Context_CKKS_State_Record_Init(&context_state);
    context_state.owner_pu_st = PU_Info_proc_sym(pu);
    context_state.source_value_id = composite_relu_value.id;
    context_state.context_pu_identity_id = pu_identity.id;
    context_state.state_role = DSL_FHE_CONTEXT_STATE_ROLE_POST_REFRESH;
    context_state.state_version = 1;
    context_state.encryption_descriptor_id = encrypted_id;
    context_state.scheme = DSL_FHE_SCHEME_CKKS;
    context_state.value_class = DSL_FHE_VALUE_CLASS_CIPHERTEXT;
    context_state.level = 15;
    context_state.scale_bits = 56;
    context_state.component_count = 2;
    context_state.precision_bits = 30;
    context_state.slot_count = 32768;
    context_state.alignment_group = 1;
    context_state.encrypted_layout_name = Save_Str("nchw_slots");
    context_state.pending_actions = DSL_FHE_CKKS_PENDING_BOOTSTRAP;
    context_state.pending_bootstrap_reason =
        DSL_FHE_BOOTSTRAP_REASON_PRE_RELU_REFRESH;
    context_state_id = DSL_FHE_Context_State_Intern(&context_state);
    DSL_FHE_CONTEXT_CKKS_STATE_RECORD found_context_state;
    FHE_SYNC3_CHECK
        (context_state_id != 0 &&
         DSL_FHE_Context_State_Intern(&context_state) == context_state_id &&
         DSL_FHE_Context_State_Find
             (PU_Info_proc_sym(pu), composite_relu_value.id, pu_identity.id,
              0, DSL_FHE_CONTEXT_STATE_ROLE_POST_REFRESH, 1,
              &found_context_state) &&
         found_context_state.level == 15 &&
         DSL_FHE_Context_State_Find_Latest
             (PU_Info_proc_sym(pu), composite_relu_value.id, pu_identity.id,
              0, DSL_FHE_CONTEXT_STATE_ROLE_POST_REFRESH,
              &found_context_state),
         "context-specific post-refresh CKKS state");
    context_state.level = 17;
    FHE_SYNC3_CHECK
        (DSL_FHE_Context_State_Intern(&context_state) == 0,
         "same context state key rejects conflicting payload");
    context_state.level = 15;
    context_state.state_role = DSL_FHE_CONTEXT_STATE_ROLE_PRE_OPERATION;
    pre_operation_state_id = DSL_FHE_Context_State_Intern(&context_state);
    FHE_SYNC3_CHECK
        (pre_operation_state_id != 0 &&
         pre_operation_state_id != context_state_id,
         "additional generic context state role remains valid");
    context_state.state_role = DSL_FHE_CONTEXT_STATE_ROLE_POST_REFRESH;

    DSL_FHE_Context_Range_Record_Init(&context_range);
    context_range.profile_id = composite_profile_id;
    context_range.source_relu_value_id = composite_relu_value.id;
    context_range.context_pu_identity_id = pu_identity.id;
    context_range.context_callsite_id = called_context.id;
    context_range.owner_pu_st = PU_Info_proc_sym(pu);
    context_range.positive_bound_tcon = range_max_tcon;
    context_range.observed_min_tcon = range_min_tcon;
    context_range.observed_max_tcon = range_max_tcon;
    context_range.out_of_range_policy = DSL_FHE_CONTEXT_RANGE_REJECT;
    context_range.provenance = Save_Str("fhe.sync-c.called-range.v1");
    context_range.flags = DSL_FHE_CONTEXT_RANGE_IDENTITY_IS_CALLEE;
    called_context_range_id =
        DSL_FHE_Approx_Profile_Bind_Context_Range(&context_range);

    DSL_FHE_Context_CKKS_State_Record_Init(&context_state);
    context_state.owner_pu_st = PU_Info_proc_sym(pu);
    context_state.source_value_id = composite_relu_value.id;
    context_state.context_pu_identity_id = pu_identity.id;
    context_state.context_callsite_id = called_context.id;
    context_state.state_role = DSL_FHE_CONTEXT_STATE_ROLE_POST_REFRESH;
    context_state.state_version = 1;
    context_state.encryption_descriptor_id = encrypted_id;
    context_state.scheme = DSL_FHE_SCHEME_CKKS;
    context_state.value_class = DSL_FHE_VALUE_CLASS_CIPHERTEXT;
    context_state.level = 18;
    context_state.scale_bits = 56;
    context_state.component_count = 2;
    context_state.precision_bits = 30;
    context_state.slot_count = 32768;
    context_state.alignment_group = 2;
    context_state.encrypted_layout_name = Save_Str("nchw_slots");
    context_state.pending_actions = DSL_FHE_CKKS_PENDING_BOOTSTRAP;
    context_state.pending_bootstrap_reason =
        DSL_FHE_BOOTSTRAP_REASON_PRE_RELU_REFRESH;
    called_context_state_id = DSL_FHE_Context_State_Intern(&context_state);
    FHE_SYNC3_CHECK
        (called_context_range_id != 0 && called_context_state_id != 0 &&
         DSL_FHE_Context_State_Find
             (PU_Info_proc_sym(pu), composite_relu_value.id, pu_identity.id,
              called_context.id, DSL_FHE_CONTEXT_STATE_ROLE_POST_REFRESH, 1,
              &found_context_state) && found_context_state.level == 18,
         "callee-identity called-context state join");

    DSL_FHE_Plan_Image_Get_Header(&header);
    FHE_SYNC3_CHECK
        (header.disposition_count == 3 && header.approximation_count == 1 &&
         header.ckks_value_state_count == 3 && header.bn_fold_count == 2 &&
         DSL_FHE_Plan_Image_Has_Records() &&
         DSL_FHE_Plan_Image_Validate(stderr),
         "complete planning image validates");
    DSL_FHE_Approx_Profile_Image_Get_Header(&profile_header);
    DSL_FHE_Context_State_Image_Get_Header(&context_state_header);
    FHE_SYNC3_CHECK
        (profile_header.profile_count == 2 &&
         profile_header.stage_count == 6 &&
         profile_header.association_count == 1 &&
         profile_header.context_range_count == 2 &&
         context_state_header.context_ckks_state_count == 3 &&
         DSL_FHE_Context_State_Image_Validate(stderr),
         "composite approximation image counts");
    FHE_SYNC3_CHECK
        (DSL_FHE_Plan_Find_Conversion_Disposition
             (conv_value.producer_node_id, &disposition) &&
         disposition.first_bn_fold_id == bn_fold_id &&
         DSL_FHE_Plan_Find_Latest_CKKS_Value_State
             (relu_value.id, &ckks_state) &&
         ckks_state.pending_bootstrap_reason ==
             DSL_FHE_BOOTSTRAP_REASON_PRE_RELU_REFRESH &&
         DSL_FHE_Plan_Find_BN_Fold_Provenance
             (conv_value.producer_node_id, pu_identity.id, 0, &bn_fold),
         "planning image semantic lookups");

    ckks_state.pending_actions = 0x80000000U;
    ckks_state.state_version = 2;
    FHE_SYNC3_CHECK
        (DSL_FHE_Plan_Add_CKKS_Value_State(&ckks_state) == 0,
         "unknown CKKS pending action rejected");

    UINT64 profile_image_size = DSL_FHE_APPROX_PROFILE_IMAGE_HEADER_SIZE +
        (UINT64)profile_header.profile_count *
            DSL_FHE_COMPOSITE_PROFILE_RECORD_SIZE +
        (UINT64)profile_header.stage_count *
            DSL_FHE_APPROX_STAGE_RECORD_SIZE +
        (UINT64)profile_header.association_count *
            DSL_FHE_APPROX_ASSOCIATION_RECORD_SIZE +
        (UINT64)profile_header.context_range_count *
            DSL_FHE_CONTEXT_RANGE_RECORD_SIZE;
    unsigned char *profile_image_bytes =
        new unsigned char[profile_image_size];
    unsigned char *profile_cursor = profile_image_bytes;
    memcpy(profile_cursor, &profile_header, sizeof(profile_header));
    profile_cursor += sizeof(profile_header);
    for (UINT32 i = 1; i <= profile_header.profile_count; ++i) {
        DSL_FHE_Approx_Profile_Get(i, &composite_profile);
        memcpy(profile_cursor, &composite_profile,
               sizeof(composite_profile));
        profile_cursor += sizeof(composite_profile);
    }
    for (UINT32 i = 1; i <= profile_header.stage_count; ++i) {
        DSL_FHE_Approx_Stage_Get(i, &composite_stages[0]);
        memcpy(profile_cursor, &composite_stages[0],
               sizeof(composite_stages[0]));
        profile_cursor += sizeof(composite_stages[0]);
    }
    for (UINT32 i = 1; i <= profile_header.association_count; ++i) {
        DSL_FHE_Approx_Association_Get(i, &composite_association);
        memcpy(profile_cursor, &composite_association,
               sizeof(composite_association));
        profile_cursor += sizeof(composite_association);
    }
    for (UINT32 i = 1; i <= profile_header.context_range_count; ++i) {
        DSL_FHE_Context_Range_Get(i, &context_range);
        memcpy(profile_cursor, &context_range, sizeof(context_range));
        profile_cursor += sizeof(context_range);
    }
    FHE_SYNC3_CHECK
        (!DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size - 1, NULL) &&
         !DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size + 1, NULL),
         "composite profile truncated and trailing images rejected");
    DSL_FHE_COMPOSITE_PROFILE_RECORD *mapped_profile =
        (DSL_FHE_COMPOSITE_PROFILE_RECORD *)
            (profile_image_bytes + DSL_FHE_APPROX_PROFILE_IMAGE_HEADER_SIZE);
    UINT32 saved_total_depth = mapped_profile->total_multiplicative_depth;
    mapped_profile->total_multiplicative_depth = saved_total_depth + 1;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size, NULL),
         "composite profile and stage depth mismatch rejected");
    mapped_profile->total_multiplicative_depth = saved_total_depth;
    DSL_FHE_APPROX_STAGE_RECORD *mapped_stage =
        (DSL_FHE_APPROX_STAGE_RECORD *)
            (profile_image_bytes + DSL_FHE_APPROX_PROFILE_IMAGE_HEADER_SIZE +
             profile_header.profile_count *
                 DSL_FHE_COMPOSITE_PROFILE_RECORD_SIZE);
    UINT32 saved_degree = mapped_stage->degree;
    mapped_stage->degree = saved_degree - 1;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size, NULL),
         "stage coefficient count and degree mismatch rejected");
    mapped_stage->degree = saved_degree;
    UINT32 saved_stage_ordinal = mapped_stage->stage_ordinal;
    mapped_stage->stage_ordinal = 1;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size, NULL),
         "non-dense stage ordinal rejected");
    mapped_stage->stage_ordinal = saved_stage_ordinal;
    UINT32 saved_evaluation_scheme = mapped_stage->evaluation_scheme;
    mapped_stage->evaluation_scheme = DSL_FHE_APPROX_EVAL_UNKNOWN;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size, NULL),
         "unresolved stage evaluator rejected");
    mapped_stage->evaluation_scheme = saved_evaluation_scheme;
    UINT32 saved_input_scale_policy = mapped_stage->input_scale_policy;
    mapped_stage->input_scale_policy = DSL_FHE_APPROX_SCALE_EXPLICIT;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size, NULL),
         "unresolved explicit stage scale rejected");
    mapped_stage->input_scale_policy = saved_input_scale_policy;
    DSL_FHE_CONTEXT_RANGE_RECORD *mapped_context =
        (DSL_FHE_CONTEXT_RANGE_RECORD *)
            (profile_image_bytes + DSL_FHE_APPROX_PROFILE_IMAGE_HEADER_SIZE +
             profile_header.profile_count *
                 DSL_FHE_COMPOSITE_PROFILE_RECORD_SIZE +
             profile_header.stage_count * DSL_FHE_APPROX_STAGE_RECORD_SIZE +
             profile_header.association_count *
                 DSL_FHE_APPROX_ASSOCIATION_RECORD_SIZE);
    DSL_CALLSITE_METADATA_ID saved_context_callsite =
        mapped_context->context_callsite_id;
    mapped_context->context_callsite_id = DSL_Call_Image_Callsite_Count() + 1;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size, NULL),
         "invalid non-root context callsite rejected");
    mapped_context->context_callsite_id = saved_context_callsite;
    DSL_FHE_CONTEXT_RANGE_RECORD *mapped_called_context = mapped_context + 1;
    DSL_PU_SOURCE_IDENTITY_ID saved_called_identity =
        mapped_called_context->context_pu_identity_id;
    UINT32 saved_called_flags = mapped_called_context->flags;
    mapped_called_context->flags = DSL_FHE_CONTEXT_RANGE_FLAG_NONE;
    mapped_called_context->context_pu_identity_id = caller_identity.id;
    FHE_SYNC3_CHECK
        (DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size, NULL),
         "legacy caller-identity context range remains loadable");
    mapped_called_context->flags = saved_called_flags;
    mapped_called_context->context_pu_identity_id = caller_identity.id;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size, NULL),
         "callee-tagged caller identity rejected");
    mapped_called_context->context_pu_identity_id = saved_called_identity;
    FHE_SYNC3_CHECK
        (DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size, NULL),
         "callee-tagged context range restored after compatibility tests");
    FHE_SYNC3_CHECK
        (DSL_FHE_Approx_Profile_Count() == 2 &&
         DSL_FHE_Approx_Stage_Count() == 6 &&
         DSL_FHE_Approx_Association_Count() == 1 &&
         DSL_FHE_Context_Range_Count() == 2 &&
         DSL_FHE_Approx_Profile_Image_Validate(NULL),
         "rejected mapped profiles leave managed tables unchanged");

    UINT64 context_state_image_size =
        DSL_FHE_CONTEXT_STATE_IMAGE_HEADER_SIZE +
        (UINT64)context_state_header.context_ckks_state_count *
            DSL_FHE_CONTEXT_CKKS_STATE_RECORD_SIZE;
    unsigned char *context_state_image_bytes =
        new unsigned char[context_state_image_size];
    memcpy(context_state_image_bytes, &context_state_header,
           sizeof(context_state_header));
    unsigned char *context_state_cursor = context_state_image_bytes +
        DSL_FHE_CONTEXT_STATE_IMAGE_HEADER_SIZE;
    for (UINT32 i = 1;
         i <= context_state_header.context_ckks_state_count; ++i) {
        DSL_FHE_Context_State_Get(i, &context_state);
        memcpy(context_state_cursor, &context_state, sizeof(context_state));
        context_state_cursor += sizeof(context_state);
    }
    FHE_SYNC3_CHECK
        (!DSL_FHE_Context_State_Image_Load_Mapped
             (context_state_image_bytes, context_state_image_size - 1,
              NULL) &&
         !DSL_FHE_Context_State_Image_Load_Mapped
             (context_state_image_bytes, context_state_image_size + 1,
              NULL),
         "context state truncated and trailing images rejected");
    DSL_FHE_CONTEXT_STATE_IMAGE_HEADER *mapped_context_state_header =
        (DSL_FHE_CONTEXT_STATE_IMAGE_HEADER *)context_state_image_bytes;
    mapped_context_state_header->reserved0 = 1;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Context_State_Image_Load_Mapped
             (context_state_image_bytes, context_state_image_size, NULL),
         "context state header reserved field rejected");
    mapped_context_state_header->reserved0 = 0;
    DSL_FHE_CONTEXT_CKKS_STATE_RECORD *mapped_context_state =
        (DSL_FHE_CONTEXT_CKKS_STATE_RECORD *)
            (context_state_image_bytes +
             DSL_FHE_CONTEXT_STATE_IMAGE_HEADER_SIZE);
    UINT32 saved_context_state_role = mapped_context_state->state_role;
    mapped_context_state->state_role = DSL_FHE_CONTEXT_STATE_ROLE_UNKNOWN;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Context_State_Image_Load_Mapped
             (context_state_image_bytes, context_state_image_size, NULL),
         "unknown context state role rejected");
    mapped_context_state->state_role = saved_context_state_role;
    DSL_FHE_ENCRYPTION_DESCRIPTOR_ID saved_context_encryption =
        mapped_context_state->encryption_descriptor_id;
    mapped_context_state->encryption_descriptor_id =
        DSL_FHE_ENCRYPTION_DESCRIPTOR_INVALID_ID;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Context_State_Image_Load_Mapped
             (context_state_image_bytes, context_state_image_size, NULL),
         "invalid context state encryption descriptor rejected");
    mapped_context_state->encryption_descriptor_id =
        saved_context_encryption;
    mapped_context_state->encryption_descriptor_id = alternate_encrypted_id;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Context_State_Image_Load_Mapped
             (context_state_image_bytes, context_state_image_size, NULL),
         "context state and composite profile config mismatch rejected");
    mapped_context_state->encryption_descriptor_id =
        saved_context_encryption;
    DSL_FHE_CONTEXT_CKKS_STATE_RECORD *mapped_called_state =
        mapped_context_state + 2;
    DSL_PU_SOURCE_IDENTITY_ID saved_called_state_identity =
        mapped_called_state->context_pu_identity_id;
    mapped_called_state->context_pu_identity_id = caller_identity.id;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Context_State_Image_Load_Mapped
             (context_state_image_bytes, context_state_image_size, NULL),
         "called context state requires callee definition identity");
    mapped_called_state->context_pu_identity_id = saved_called_state_identity;
    UINT32 saved_context_state_count =
        mapped_context_state_header->context_ckks_state_count;
    mapped_context_state_header->context_ckks_state_count = 2;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Context_State_Image_Load_Mapped
             (context_state_image_bytes,
              context_state_image_size -
                  DSL_FHE_CONTEXT_CKKS_STATE_RECORD_SIZE,
              NULL),
         "missing called-context refresh state rejected");
    mapped_context_state_header->context_ckks_state_count =
        saved_context_state_count;
    DSL_IR_VALUE_ID saved_extra_source =
        mapped_context_state[1].source_value_id;
    UINT32 saved_extra_role = mapped_context_state[1].state_role;
    mapped_context_state[1].source_value_id = relu_value.id;
    mapped_context_state[1].state_role =
        DSL_FHE_CONTEXT_STATE_ROLE_POST_REFRESH;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Context_State_Image_Load_Mapped
             (context_state_image_bytes, context_state_image_size, NULL),
         "unmatched extra post-refresh context state rejected");
    mapped_context_state[1].source_value_id = saved_extra_source;
    mapped_context_state[1].state_role = saved_extra_role;
    DSL_FHE_CONTEXT_STATE_IMAGE_HEADER empty_context_state_header =
        context_state_header;
    empty_context_state_header.context_ckks_state_count = 0;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Context_State_Image_Load_Mapped
             (&empty_context_state_header, sizeof(empty_context_state_header),
              NULL) &&
         DSL_FHE_Context_State_Count() == 3,
         "present context state image requires complete range coverage");
    UINT64 image_size = DSL_FHE_PLAN_IMAGE_HEADER_SIZE +
        (UINT64)header.disposition_count *
            DSL_FHE_PLAN_DISPOSITION_RECORD_SIZE +
        (UINT64)header.approximation_count *
            DSL_FHE_PLAN_APPROXIMATION_RECORD_SIZE +
        (UINT64)header.ckks_value_state_count *
            DSL_FHE_PLAN_CKKS_STATE_RECORD_SIZE +
        (UINT64)header.bn_fold_count * DSL_FHE_PLAN_BN_FOLD_RECORD_SIZE;
    unsigned char *image_bytes = new unsigned char[image_size];
    unsigned char *cursor = image_bytes;
    memcpy(cursor, &header, sizeof(header));
    cursor += sizeof(header);
    for (UINT32 i = 1; i <= header.disposition_count; ++i) {
        DSL_FHE_Plan_Get_Conversion_Disposition(i, &disposition);
        memcpy(cursor, &disposition, sizeof(disposition));
        cursor += sizeof(disposition);
    }
    for (UINT32 i = 1; i <= header.approximation_count; ++i) {
        DSL_FHE_Plan_Get_Approximation_Contract(i, &approximation);
        memcpy(cursor, &approximation, sizeof(approximation));
        cursor += sizeof(approximation);
    }
    for (UINT32 i = 1; i <= header.ckks_value_state_count; ++i) {
        DSL_FHE_Plan_Get_CKKS_Value_State(i, &ckks_state);
        memcpy(cursor, &ckks_state, sizeof(ckks_state));
        cursor += sizeof(ckks_state);
    }
    for (UINT32 i = 1; i <= header.bn_fold_count; ++i) {
        DSL_FHE_Plan_Get_BN_Fold_Provenance(i, &bn_fold);
        memcpy(cursor, &bn_fold, sizeof(bn_fold));
        cursor += sizeof(bn_fold);
    }
    FHE_SYNC3_CHECK
        (!DSL_FHE_Plan_Image_Load_Mapped
             (image_bytes, image_size - 1, NULL) &&
         !DSL_FHE_Plan_Image_Load_Mapped
             (image_bytes, image_size + 1, NULL),
         "truncated and trailing mapped images rejected");
    DSL_FHE_PLAN_IMAGE_HEADER *mapped_header =
        (DSL_FHE_PLAN_IMAGE_HEADER *)image_bytes;
    mapped_header->reserved0 = 1;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Plan_Image_Load_Mapped(image_bytes, image_size, NULL),
         "nonzero mapped header reserved field rejected");
    mapped_header->reserved0 = 0;
    DSL_FHE_CONVERSION_DISPOSITION_RECORD *mapped_disposition =
        (DSL_FHE_CONVERSION_DISPOSITION_RECORD *)
            (image_bytes + DSL_FHE_PLAN_IMAGE_HEADER_SIZE);
    DSL_IR_VALUE_ID saved_result_value_id =
        mapped_disposition->result_value_id;
    mapped_disposition->result_value_id = DSL_IR_Image_Value_Count() + 1;
    FHE_SYNC3_CHECK
        (!DSL_FHE_Plan_Image_Load_Mapped(image_bytes, image_size, NULL),
         "invalid mapped DSL value reference rejected");
    mapped_disposition->result_value_id = saved_result_value_id;
    FHE_SYNC3_CHECK
        (DSL_FHE_Plan_Image_Load_Mapped(image_bytes, image_size, stderr) &&
         DSL_FHE_Plan_Conversion_Disposition_Count() == 3 &&
         DSL_FHE_Plan_Approximation_Contract_Count() == 1 &&
         DSL_FHE_Plan_CKKS_Value_State_Count() == 3 &&
         DSL_FHE_Plan_BN_Fold_Provenance_Count() == 2,
         "mapped planning image copied into managed tables");
    delete [] image_bytes;
    FHE_SYNC3_CHECK
        (DSL_FHE_Approx_Profile_Image_Load_Mapped
             (profile_image_bytes, profile_image_size, stderr) &&
         DSL_FHE_Approx_Profile_Count() == 2 &&
         DSL_FHE_Approx_Stage_Count() == 6 &&
         DSL_FHE_Approx_Association_Count() == 1 &&
         DSL_FHE_Context_Range_Count() == 2 &&
         DSL_FHE_Approx_Profile_Image_Validate(stderr),
         "mapped composite profile copied and cross-validated");
    delete [] profile_image_bytes;
    FHE_SYNC3_CHECK
        (DSL_FHE_Context_State_Image_Load_Mapped
             (context_state_image_bytes, context_state_image_size, stderr) &&
         DSL_FHE_Context_State_Count() == 3 &&
         DSL_FHE_Plan_Image_Validate(stderr),
         "mapped context state copied and cross-validated");
    delete [] context_state_image_bytes;

    if (getenv("OPEN64_DSL_FHE_SYNC4_MATERIALIZATION") != NULL) {
        DSL_FHE_CONTEXT_CKKS_STATE_RECORD refresh_state;
        const UINT32 state_roles[5] = {
            DSL_FHE_CONTEXT_STATE_ROLE_POST_OPERATION,
            DSL_FHE_CONTEXT_STATE_ROLE_POST_OPERATION,
            DSL_FHE_CONTEXT_STATE_ROLE_POST_OPERATION,
            DSL_FHE_CONTEXT_STATE_ROLE_POST_OPERATION,
            DSL_FHE_CONTEXT_STATE_ROLE_RESULT
        };
        const UINT32 state_versions[5] = { 1, 2, 3, 4, 1 };
        const INT32 root_levels[5] = { 15, 12, 8, 4, 4 };
        const INT32 called_levels[5] = { 18, 15, 11, 7, 7 };

        FHE_SYNC3_CHECK
            (DSL_FHE_Context_State_Get(context_state_id, &refresh_state),
             "root refresh state for materialization");
        for (UINT32 i = 0; i < 5; ++i)
            Initialize_FHE_Materialization_State
                (&materialization_states[i], &refresh_state,
                 state_roles[i], state_versions[i], root_levels[i]);

        UINT32 saved_state_count = DSL_FHE_Context_State_Count();
        UINT32 saved_operation_count =
            DSL_FHE_Materialization_Operation_Count();
        ++materialization_states[2].level;
        FHE_SYNC3_CHECK
            (DSL_FHE_Materialization_Intern_Complete_Context
                 (context_range_id, materialization_states, 5) == 0 &&
             DSL_FHE_Context_State_Count() == saved_state_count &&
             DSL_FHE_Materialization_Operation_Count() ==
                 saved_operation_count,
             "bad state chain rejects without table mutation");
        --materialization_states[2].level;

        DSL_FHE_MATERIALIZATION_OPERATION_ID root_first =
            DSL_FHE_Materialization_Intern_Complete_Context
                (context_range_id, materialization_states, 5);
        FHE_SYNC3_CHECK
            (root_first == 1 &&
             DSL_FHE_Materialization_Intern_Complete_Context
                 (context_range_id, materialization_states, 5) == 0,
             "root materialization is atomic and unique");
        FHE_SYNC3_CHECK
            (DSL_FHE_Materialization_Image_Validate_Partial(stderr) &&
             DSL_FHE_Plan_Image_Validate_Partial(stderr) &&
             !DSL_FHE_Materialization_Image_Validate(NULL) &&
             !DSL_FHE_Plan_Image_Validate(NULL),
             "partial per-PU schedule defers exact context coverage");

        FHE_SYNC3_CHECK
            (DSL_FHE_Context_State_Get
                 (called_context_state_id, &refresh_state),
             "called refresh state for materialization");
        for (UINT32 i = 0; i < 5; ++i)
            Initialize_FHE_Materialization_State
                (&materialization_states[i], &refresh_state,
                 state_roles[i], state_versions[i], called_levels[i]);
        DSL_FHE_MATERIALIZATION_OPERATION_ID called_first =
            DSL_FHE_Materialization_Intern_Complete_Context
                (called_context_range_id, materialization_states, 5);
        DSL_FHE_Materialization_Image_Get_Header
            (&materialization_header);
        FHE_SYNC3_CHECK
            (called_first == 7 &&
             materialization_header.context_count == 2 &&
             materialization_header.operation_count == 12 &&
             DSL_FHE_Context_State_Count() == 13 &&
             DSL_FHE_Materialization_Find
                 (PU_Info_proc_sym(pu), composite_relu_value.id,
                  pu_identity.id, called_context.id, 4,
                  &materialization_operation) &&
             materialization_operation.operation_kind ==
                 DSL_FHE_MATERIALIZATION_OPERATION_APPROX_STAGE &&
             DSL_FHE_Materialization_Image_Validate(stderr) &&
             DSL_FHE_Plan_Image_Validate(stderr),
             "complete root and called materialization schedules");

        UINT64 materialization_image_size =
            DSL_FHE_MATERIALIZATION_IMAGE_HEADER_SIZE +
            (UINT64)materialization_header.operation_count *
                DSL_FHE_MATERIALIZATION_OPERATION_SIZE;
        unsigned char *materialization_image_bytes =
            new unsigned char[materialization_image_size];
        memcpy(materialization_image_bytes, &materialization_header,
               sizeof(materialization_header));
        unsigned char *materialization_cursor =
            materialization_image_bytes +
            DSL_FHE_MATERIALIZATION_IMAGE_HEADER_SIZE;
        for (UINT32 i = 1;
             i <= materialization_header.operation_count; ++i) {
            DSL_FHE_Materialization_Get(i, &materialization_operation);
            memcpy(materialization_cursor, &materialization_operation,
                   sizeof(materialization_operation));
            materialization_cursor += sizeof(materialization_operation);
        }
        FHE_SYNC3_CHECK
            (!DSL_FHE_Materialization_Image_Load_Mapped
                 (materialization_image_bytes,
                  materialization_image_size - 1, NULL) &&
             !DSL_FHE_Materialization_Image_Load_Mapped
                 (materialization_image_bytes,
                  materialization_image_size + 1, NULL),
             "materialization truncated and trailing images rejected");
        DSL_FHE_MATERIALIZATION_IMAGE_HEADER *mapped_materialization_header =
            (DSL_FHE_MATERIALIZATION_IMAGE_HEADER *)
                materialization_image_bytes;
        mapped_materialization_header->reserved0 = 1;
        FHE_SYNC3_CHECK
            (!DSL_FHE_Materialization_Image_Load_Mapped
                 (materialization_image_bytes,
                  materialization_image_size, NULL),
             "materialization reserved header field rejected");
        mapped_materialization_header->reserved0 = 0;
        UINT32 saved_materialization_context_count =
            mapped_materialization_header->context_count;
        mapped_materialization_header->context_count = 1;
        FHE_SYNC3_CHECK
            (!DSL_FHE_Materialization_Image_Load_Mapped
                 (materialization_image_bytes,
                  materialization_image_size, NULL),
             "materialization context count mismatch rejected");
        mapped_materialization_header->context_count =
            saved_materialization_context_count;
        DSL_FHE_MATERIALIZATION_OPERATION_RECORD *mapped_operations =
            (DSL_FHE_MATERIALIZATION_OPERATION_RECORD *)
                (materialization_image_bytes +
                 DSL_FHE_MATERIALIZATION_IMAGE_HEADER_SIZE);
        UINT32 saved_materialization_kind =
            mapped_operations[0].operation_kind;
        mapped_operations[0].operation_kind =
            DSL_FHE_MATERIALIZATION_OPERATION_UNKNOWN;
        FHE_SYNC3_CHECK
            (!DSL_FHE_Materialization_Image_Load_Mapped
                 (materialization_image_bytes,
                  materialization_image_size, NULL) &&
             DSL_FHE_Materialization_Operation_Count() == 12,
             "malformed materialization leaves managed table unchanged");
        mapped_operations[0].operation_kind = saved_materialization_kind;
        DSL_FHE_CONTEXT_CKKS_STATE_ID saved_input_state =
            mapped_operations[2].input_state_id;
        mapped_operations[2].input_state_id =
            mapped_operations[2].output_state_id;
        FHE_SYNC3_CHECK
            (!DSL_FHE_Materialization_Image_Load_Mapped
                 (materialization_image_bytes,
                  materialization_image_size, NULL),
             "broken materialization state chain rejected");
        mapped_operations[2].input_state_id = saved_input_state;

        DSL_FHE_Context_State_Image_Get_Header(&context_state_header);
        UINT64 materialized_state_image_size =
            DSL_FHE_CONTEXT_STATE_IMAGE_HEADER_SIZE +
            (UINT64)context_state_header.context_ckks_state_count *
                DSL_FHE_CONTEXT_CKKS_STATE_RECORD_SIZE;
        unsigned char *materialized_state_image_bytes =
            new unsigned char[materialized_state_image_size];
        memcpy(materialized_state_image_bytes, &context_state_header,
               sizeof(context_state_header));
        unsigned char *materialized_state_cursor =
            materialized_state_image_bytes +
            DSL_FHE_CONTEXT_STATE_IMAGE_HEADER_SIZE;
        for (UINT32 i = 1;
             i <= context_state_header.context_ckks_state_count; ++i) {
            DSL_FHE_Context_State_Get(i, &context_state);
            memcpy(materialized_state_cursor, &context_state,
                   sizeof(context_state));
            materialized_state_cursor += sizeof(context_state);
        }
        DSL_FHE_CONTEXT_CKKS_STATE_RECORD *mapped_materialized_states =
            (DSL_FHE_CONTEXT_CKKS_STATE_RECORD *)
                (materialized_state_image_bytes +
                 DSL_FHE_CONTEXT_STATE_IMAGE_HEADER_SIZE);
        INT32 saved_stage_level = mapped_materialized_states[4].level;
        ++mapped_materialized_states[4].level;
        FHE_SYNC3_CHECK
            (DSL_FHE_Context_State_Image_Load_Mapped
                 (materialized_state_image_bytes,
                  materialized_state_image_size, NULL) &&
             !DSL_FHE_Materialization_Image_Validate(NULL) &&
             !DSL_FHE_Materialization_Image_Load_Mapped
                 (materialization_image_bytes,
                  materialization_image_size, NULL),
             "mapped stage level must match profile consumption");
        mapped_materialized_states[4].level = saved_stage_level;
        UINT32 saved_refresh_pending =
            mapped_materialized_states[0].pending_actions;
        UINT32 saved_refresh_reason =
            mapped_materialized_states[0].pending_bootstrap_reason;
        mapped_materialized_states[0].pending_actions = 0;
        mapped_materialized_states[0].pending_bootstrap_reason =
            DSL_FHE_BOOTSTRAP_REASON_NONE;
        FHE_SYNC3_CHECK
            (DSL_FHE_Context_State_Image_Load_Mapped
                 (materialized_state_image_bytes,
                  materialized_state_image_size, NULL) &&
             !DSL_FHE_Materialization_Image_Validate(NULL),
             "mapped refresh requires pending pre-ReLU bootstrap");
        mapped_materialized_states[0].pending_actions =
            saved_refresh_pending;
        mapped_materialized_states[0].pending_bootstrap_reason =
            saved_refresh_reason;
        FHE_SYNC3_CHECK
            (DSL_FHE_Context_State_Image_Load_Mapped
                 (materialized_state_image_bytes,
                  materialized_state_image_size, stderr) &&
             DSL_FHE_Materialization_Image_Validate(stderr),
             "mapped materialization state transitions restored");
        delete [] materialized_state_image_bytes;

        DSL_FHE_Materialization_Image_Reset();
        FHE_SYNC3_CHECK
            (!DSL_FHE_Materialization_Image_Has_Records() &&
             DSL_FHE_Materialization_Image_Load_Mapped
                 (materialization_image_bytes,
                  materialization_image_size, stderr) &&
             DSL_FHE_Materialization_Operation_Count() == 12 &&
             DSL_FHE_Materialization_Image_Validate(stderr),
             "mapped materialization image copied and cross-validated");
        delete [] materialization_image_bytes;
    }

    char diagnostic[4096];
    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    FHE_SYNC3_CHECK
        (DSL_Builder_Verify_Program(&verify),
         diagnostic[0] == '\0' ? "program verification" : diagnostic);

    request.path = artifact;
    request.flags = 0;
    (void) unlink(request.path);
    FHE_SYNC3_CHECK
        (DSL_Builder_Finalize_Mapped_Image(&request) &&
         access(request.path, F_OK) == 0,
         "mapped-image artifact finalization");
    bn_fold_info.context_pu_identity_id = pu_identity.id;
    bn_fold_info.context_callsite_id = called_context.id;
    bn_fold_info.context_pu_identity_id = caller_identity.id;
    bn_fold_info.flags = DSL_FHE_BN_FOLD_IMPLICIT_ZERO_BIAS |
                         DSL_FHE_BN_FOLD_SHARED_PU_DEFINITION;
    legacy_bn_fold_id = DSL_Builder_Record_FHE_BN_Fold
                            (conv, batch_norm, &bn_fold_info);
    bn_fold_info.flags |= DSL_FHE_BN_FOLD_CONTEXT_IDENTITY_IS_CALLEE;
    FHE_SYNC3_CHECK
        (called_bn_fold_id != 0 && legacy_bn_fold_id != 0 &&
         called_bn_fold_id != legacy_bn_fold_id &&
         DSL_Builder_Record_FHE_BN_Fold
             (conv, batch_norm, &bn_fold_info) == 0,
         "called-context BatchNorm identity migration validation");
    DSL_FHE_Plan_Image_Reset();
    FHE_SYNC3_CHECK
        (!DSL_FHE_Plan_Image_Has_Records() &&
         !DSL_FHE_Approx_Profile_Image_Has_Records() &&
         !DSL_FHE_Context_State_Image_Has_Records() &&
         !DSL_FHE_Materialization_Image_Has_Records() &&
         DSL_FHE_Plan_Conversion_Disposition_Count() == 0 &&
         DSL_FHE_Plan_Image_Validate(NULL),
         "planning image reset");
    if (!retain_artifact)
        (void) unlink(request.path);
    if (!failed)
        printf("FHE SYNC-3 planning-image contract passed\n");

#undef FHE_SYNC3_CHECK
    return failed;
}

static WN *
Find_STID_In_Block (WN *block, ST_IDX st)
{
    if (block == NULL || WN_operator(block) != OPR_BLOCK)
        return NULL;
    for (WN *statement = WN_first(block); statement != NULL;
         statement = WN_next(statement)) {
        if (WN_operator(statement) == OPR_STID && WN_st_idx(statement) == st)
            return statement;
    }
    return NULL;
}

static WN *
Find_STID_And_Block (WN *tree, ST_IDX st, WN **containing_block)
{
    if (tree == NULL)
        return NULL;
    if (WN_operator(tree) == OPR_BLOCK) {
        for (WN *statement = WN_first(tree); statement != NULL;
             statement = WN_next(statement)) {
            if (WN_operator(statement) == OPR_STID &&
                WN_st_idx(statement) == st) {
                if (containing_block != NULL)
                    *containing_block = tree;
                return statement;
            }
            WN *found = Find_STID_And_Block
                            (statement, st, containing_block);
            if (found != NULL)
                return found;
        }
        return NULL;
    }
    for (INT32 i = 0; i < WN_kid_count(tree); ++i) {
        WN *found = Find_STID_And_Block
                        (WN_kid(tree, i), st, containing_block);
        if (found != NULL)
            return found;
    }
    return NULL;
}

/* The production path marks this pair only after the complete PU transaction. */
extern BOOL DSL_IR_Image_Mark_Value_Lowered (DSL_IR_VALUE_ID value_id);

static int
Check_CKKS_Event_Image (void)
{
#define CKKS_EVENT_CHECK(condition, stage) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "CKKS event fixture failed: %s\n", stage); \
            return 1; \
        } \
    } while (0)
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_PU_SOURCE_IDENTITY source_identity;
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_OPERATOR_ATTRIBUTE refresh_attrs[3] = {
        { "attr.target_level", "18" },
        { "attr.reason", "PRE_RELU_REFRESH" },
        { "attr.key_id", "bootstrap_key" }
    };
    DSL_BUILDER_VALUE one;
    DSL_BUILDER_VALUE source;
    DSL_BUILDER_VALUE encoded;
    DSL_BUILDER_VALUE refreshed;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_PU_SOURCE_IDENTITY_RECORD identity;
    DSL_IR_VALUE_RECORD source_record;
    DSL_IR_VALUE_RECORD encoded_record;
    DSL_IR_VALUE_RECORD refreshed_record;
    DSL_CKKS_EVENT_RECORD rows[2];
    DSL_CKKS_EVENT_RECORD saved;
    DSL_CKKS_EVENT_IMAGE_HEADER header;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    DSL_DOMAIN_ID common_id;
    DSL_DOMAIN_ID ckks_id;
    TY_IDX tensor_ty;
    WN *body;
    WN *source_block = NULL;
    WN *source_definition;
    UINT32 file_id;
    const char *artifact = getenv("OPEN64_DSL_CKKS_EVENT_ARTIFACT");
    const char *provenance_mode =
        getenv("OPEN64_DSL_CKKS_GROUP_PROVENANCE");
    CKKS_EVENT_CHECK
        (provenance_mode == NULL ||
         strcmp(provenance_mode, "retired_lowered") == 0 ||
         strcmp(provenance_mode, "live") == 0 ||
         strcmp(provenance_mode, "malformed") == 0 ||
         strcmp(provenance_mode, "private") == 0,
         "recognized provenance mode");

    CKKS_EVENT_CHECK(DSL_Builder_Begin_Program() &&
                     DSL_Opcode_Register_CKKS_Domain() == 9,
                     "program and CKKS domain");
    common_id = DSL_Domain_Find("common");
    ckks_id = DSL_Domain_Find("ckks");
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 1;
    descriptor.type_core.logical_shape = "[2]";
    tensor_ty = DSL_Builder_Intern_Tensor_Type
                    ("ckks_event_tensor", MTYPE_To_TY(MTYPE_F4),
                     &descriptor);
    pu = DSL_Builder_Create_Minimal_PU("ckks_event_roundtrip");
    CKKS_EVENT_CHECK(tensor_ty != TY_IDX_ZERO && pu != NULL &&
                     common_id != DSL_DOMAIN_INVALID_ID &&
                     ckks_id != DSL_DOMAIN_INVALID_ID,
                     "tensor, PU, or domain");
    file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    memset(&source_identity, 0, sizeof(source_identity));
    source_identity.canonical_definition_name = "CKKSEvent.roundtrip";
    source_identity.defining_module = "dsl_builder_contract_test";
    source_identity.defining_file = __FILE__;
    source_identity.defining_line = __LINE__;
    CKKS_EVENT_CHECK(file_id != 0 &&
                     DSL_Builder_Set_PU_Source_Identity
                         (pu, &source_identity) &&
                     DSL_Call_Image_Find_PU_Identity
                         (PU_Info_proc_sym(pu), &identity),
                     "source identity");
    one = DSL_Builder_Create_Tensor_Constant
              ("event_one", tensor_ty, "float32", 1, "[2]", "splat", "1");
    if (provenance_mode == NULL)
        source = DSL_Builder_Create_Operator_With_Result
                     (DSL_Opcode_Find(common_id, "common.relu", 2), 2,
                      &one, 1, NULL, 0, "event_source_relu", tensor_ty);
    encoded = DSL_Builder_Create_Operator_With_Result
                  (DSL_Opcode_Find(ckks_id, "ckks.encode", 1), 1,
                   &one, 1, NULL, 0, "event_encoded", tensor_ty);
    refreshed = DSL_Builder_Create_Operator_With_Result
                    (DSL_Opcode_Find(ckks_id, "ckks.bootstrap", 1), 1,
                     &encoded, 1, refresh_attrs, 3,
                     "event_refreshed", tensor_ty);
    if (provenance_mode != NULL)
        source = DSL_Builder_Create_Operator_With_Result
                     (DSL_Opcode_Find(common_id, "common.relu", 2), 2,
                      &refreshed, 1, NULL, 0,
                      "event_source_relu", tensor_ty);
    CKKS_EVENT_CHECK(one != NULL && source != NULL && encoded != NULL &&
                     refreshed != NULL, "native values");
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = __LINE__;
    position.column = 1;
    position.statement_begin = 1;
    DSL_BUILDER_VALUE values[4] = { one, source, encoded, refreshed };
    for (UINT32 i = 0; i < 4; ++i) {
        position.line++;
        CKKS_EVENT_CHECK
            (DSL_Builder_Append_PU_Value(pu, values[i]) &&
             DSL_Builder_Set_Value_Source_Position(values[i], &position),
             "append/source position");
    }
    body = WN_func_body(PU_Info_tree_ptr(pu));
    source_definition = Find_STID_And_Block
        (body, DSL_Builder_Get_Value_Result_Symbol(source), &source_block);
    CKKS_EVENT_CHECK(source_definition != NULL && source_block != NULL,
                     "source definition");
    DSL_CKKS_EXPANSION_OPERAND expansion_operand;
    memset(&expansion_operand, 0, sizeof(expansion_operand));
    expansion_operand.kind = DSL_CKKS_EXPANSION_EXISTING_VALUE;
    expansion_operand.value_id = DSL_Builder_Get_Value_Image_Id(one);
    DSL_CKKS_EXPANSION_STEP expansion_step;
    memset(&expansion_step, 0, sizeof(expansion_step));
    expansion_step.dsl_operator = OPR_DSLCKKSENCODE;
    expansion_step.version = 1;
    expansion_step.operands = &expansion_operand;
    expansion_step.operand_count = 1;
    expansion_step.result_name = "event_preflight_encoded";
    expansion_step.result_ty = tensor_ty;
    expansion_step.source_position = WN_Get_Linenum(source_definition);
    DSL_CKKS_EXPANSION_GROUP expansion_group;
    memset(&expansion_group, 0, sizeof(expansion_group));
    expansion_group.source_static_ordinal = 1;
    expansion_group.origin_static_ordinal = 1;
    expansion_group.step_count = 1;
    DSL_CKKS_EXPANSION_CONTEXT expansion_context;
    memset(&expansion_context, 0, sizeof(expansion_context));
    expansion_context.context_pu_identity_id = identity.id;
    expansion_context.origin_owner_pu_st = PU_Info_proc_sym(pu);
    expansion_context.origin_source_value_id =
        DSL_Builder_Get_Value_Image_Id(source);
    DSL_CKKS_EXPANSION_REQUEST expansion_request;
    memset(&expansion_request, 0, sizeof(expansion_request));
    expansion_request.source_definition = source_definition;
    expansion_request.source_value_id = expansion_context.origin_source_value_id;
    expansion_request.expected_source_operator = OPR_DSLRELU;
    expansion_request.expected_source_version = 2;
    expansion_request.groups = &expansion_group;
    expansion_request.group_count = 1;
    expansion_request.steps = &expansion_step;
    expansion_request.step_count = 1;
    expansion_request.contexts = &expansion_context;
    expansion_request.context_count = 1;
    CKKS_EVENT_CHECK
        (DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
             (pu, &expansion_request, stderr),
         "read-only expansion preflight");
    UINT32 original_nodes = DSL_IR_Image_Node_Count();
    UINT32 original_values = DSL_IR_Image_Value_Count();
    UINT32 original_symbols = ST_Table_Size(CURRENT_SYMTAB);
    WN *early_read = WN_CreateEval
        (WN_CreateLdid(OPR_LDID, MTYPE_M, MTYPE_M, 0,
                       DSL_Builder_Get_Value_Result_Symbol(source),
                       tensor_ty));
    WN_INSERT_BlockBefore(source_block, source_definition, early_read);
    BOOL rejected_early_read =
        !DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
             (pu, &expansion_request, NULL);
    CKKS_EVENT_CHECK
        (rejected_early_read &&
         DSL_IR_Image_Node_Count() == original_nodes &&
         DSL_IR_Image_Value_Count() == original_values &&
         ST_Table_Size(CURRENT_SYMTAB) == original_symbols,
         "read-before-definition rejects without mutation");
    WN_EXTRACT_FromBlock(source_block, early_read);
    WN_DELETE_Tree(early_read);
    WN_EXTRACT_FromBlock(source_block, source_definition);
    if (!DSL_IR_Image_Mark_Value_Lowered
             (DSL_Builder_Get_Value_Image_Id(source)) ||
        !DSL_IR_Image_Get_Value
             (DSL_Builder_Get_Value_Image_Id(source), &source_record) ||
        !DSL_IR_Image_Get_Value
             (DSL_Builder_Get_Value_Image_Id(encoded), &encoded_record) ||
        !DSL_IR_Image_Get_Value
             (DSL_Builder_Get_Value_Image_Id(refreshed), &refreshed_record)) {
        fprintf(stderr, "CKKS event fixture failed: lower/image values\n");
        return 1;
    }

    memset(rows, 0, sizeof(rows));
    for (UINT32 i = 0; i < 2; ++i) {
        rows[i].owner_pu_st = PU_Info_proc_sym(pu);
        rows[i].source_value_id = source_record.id;
        rows[i].source_node_id = source_record.producer_node_id;
        rows[i].context_pu_identity_id = identity.id;
        rows[i].source_static_ordinal = 1;
        rows[i].step_ordinal = i;
        rows[i].origin_owner_pu_st = PU_Info_proc_sym(pu);
        rows[i].origin_source_value_id = source_record.id;
        rows[i].origin_static_ordinal = 1;
        rows[i].result_value_id = i == 0 ? encoded_record.id :
                                  refreshed_record.id;
        rows[i].result_node_id = i == 0 ? encoded_record.producer_node_id :
                                 refreshed_record.producer_node_id;
    }
    rows[1].flags = DSL_CKKS_EVENT_FINAL_RESULT;
    CKKS_EVENT_CHECK(DSL_CKKS_Event_Image_Add(&rows[0]) == 1 &&
                     DSL_CKKS_Event_Image_Add(&rows[1]) == 2 &&
                     DSL_CKKS_Event_Image_Validate(stderr),
                     "event rows");
    DSL_CKKS_Event_Image_Get_Header(&header);
    CKKS_EVENT_CHECK(header.record_count == 2 &&
                     DSL_CKKS_Event_Image_Get(2, &saved),
                     "event header");
    DSL_CKKS_EVENT_RECORD malformed[2];
    DSL_CKKS_EVENT_RECORD retained;
    memcpy(malformed, rows, sizeof(malformed));
    malformed[0].id = 1;
    malformed[1].id = 2;
    malformed[1].flags = 0;
    struct {
        DSL_CKKS_EVENT_IMAGE_HEADER header;
        DSL_CKKS_EVENT_RECORD records[2];
    } mapped;
    mapped.header = header;
    memcpy(mapped.records, malformed, sizeof(malformed));
    if (DSL_CKKS_Event_Image_Load_Mapped
            (&mapped, sizeof(mapped), NULL) ||
        DSL_CKKS_Event_Image_Count() != 2 ||
        !DSL_CKKS_Event_Image_Get(2, &retained) ||
        retained.flags != saved.flags) {
        fprintf(stderr, "CKKS event fixture failed: rejected-load atomicity\n");
        return 1;
    }
    memcpy(mapped.records, rows, sizeof(rows));
    mapped.records[0].id = 1;
    mapped.records[1].id = 2;
    mapped.records[1].flags = DSL_CKKS_EVENT_FINAL_RESULT | 0x2;
    CKKS_EVENT_CHECK
        (!DSL_CKKS_Event_Image_Load_Mapped
             (&mapped, sizeof(mapped), NULL) &&
         DSL_CKKS_Event_Image_Count() == 2,
         "unknown event flag rejection");
    mapped.records[1].flags = DSL_CKKS_EVENT_FINAL_RESULT;
    mapped.records[1].step_ordinal = 0;
    CKKS_EVENT_CHECK
        (!DSL_CKKS_Event_Image_Load_Mapped
             (&mapped, sizeof(mapped), NULL) &&
         DSL_CKKS_Event_Image_Count() == 2,
         "duplicate step rejection");
    mapped.records[1].step_ordinal = 2;
    CKKS_EVENT_CHECK
        (!DSL_CKKS_Event_Image_Load_Mapped
             (&mapped, sizeof(mapped), NULL) &&
         DSL_CKKS_Event_Image_Count() == 2,
         "missing step ordinal rejection");
    mapped.records[1].step_ordinal = 1;
    mapped.records[0].flags = DSL_CKKS_EVENT_FINAL_RESULT;
    CKKS_EVENT_CHECK
        (!DSL_CKKS_Event_Image_Load_Mapped
             (&mapped, sizeof(mapped), NULL) &&
         DSL_CKKS_Event_Image_Count() == 2,
         "multiple final results rejection");
    mapped.records[0].flags = 0;
    mapped.records[1].result_value_id = encoded_record.id;
    mapped.records[1].result_node_id = encoded_record.producer_node_id;
    CKKS_EVENT_CHECK
        (!DSL_CKKS_Event_Image_Load_Mapped
             (&mapped, sizeof(mapped), NULL) &&
         DSL_CKKS_Event_Image_Count() == 2,
         "reused context result rejection");
    mapped.records[1].result_value_id = refreshed_record.id;
    mapped.records[1].result_node_id =
        refreshed_record.producer_node_id;
    mapped.records[1].origin_static_ordinal = 2;
    CKKS_EVENT_CHECK
        (!DSL_CKKS_Event_Image_Load_Mapped
             (&mapped, sizeof(mapped), NULL) &&
         DSL_CKKS_Event_Image_Count() == 2,
         "inconsistent origin rejection");
    mapped.records[1].origin_static_ordinal = 1;
    mapped.records[1].result_node_id = source_record.producer_node_id;
    CKKS_EVENT_CHECK
        (!DSL_CKKS_Event_Image_Load_Mapped
             (&mapped, sizeof(mapped), NULL) &&
         DSL_CKKS_Event_Image_Count() == 2,
         "non-CKKS result rejection");
    mapped.records[1].result_node_id =
        refreshed_record.producer_node_id;
    if (!DSL_CKKS_Event_Image_Load_Mapped
             (&mapped, sizeof(mapped), stderr) ||
        !DSL_CKKS_Event_Image_Validate(stderr)) {
        fprintf(stderr, "CKKS event fixture failed: mapped reload\n");
        return 1;
    }

    /* Two static CKKS subgroups form one projected source-context request. */
    const char *group_mode =
        getenv("OPEN64_DSL_CKKS_COMPLETE_GROUP_ONLY");
    if (group_mode != NULL) {
        BOOL private_projection =
            strcmp(group_mode, "private_projection") == 0;
        BOOL terminal = strcmp(group_mode, "terminal") == 0;
        BOOL call_projection = strcmp(group_mode, "call") == 0 ||
            strcmp(group_mode, "call_bad_actual") == 0 ||
            strcmp(group_mode, "call_bad_projection") == 0;
        CKKS_EVENT_CHECK(private_projection || terminal || call_projection ||
                         strcmp(group_mode, "complete") == 0,
                         "recognized complete-group mode");
        mapped.records[1].source_static_ordinal = 2;
        mapped.records[1].origin_static_ordinal = 2;
        mapped.records[1].step_ordinal = 0;
        CKKS_EVENT_CHECK
            (DSL_CKKS_Event_Image_Load_Mapped
                 (&mapped, sizeof(mapped), stderr),
             "two linked CKKS static subgroups");

        if (provenance_mode != NULL) {
            DSL_BUILDER_VALUE operand =
                strcmp(provenance_mode, "private") == 0 ?
                    encoded : refreshed;
            DSL_BUILDER_VALUE provenance =
                DSL_Builder_Create_Operator_With_Result
                    (DSL_Opcode_Find(common_id, "common.relu", 2), 2,
                     &operand, 1, NULL, 0,
                     "event_provenance", tensor_ty);
            ++position.line;
            CKKS_EVENT_CHECK
                (provenance != NULL &&
                 DSL_Builder_Set_Value_Source_Position
                     (provenance, &position) &&
                 DSL_Builder_Append_PU_Value(pu, provenance),
                 "provenance node materialization");
            WN *replacement_definition = Find_STID_In_Block
                (body, DSL_Builder_Get_Value_Result_Symbol(operand));
            WN *provenance_definition = Find_STID_In_Block
                (body, DSL_Builder_Get_Value_Result_Symbol(provenance));
            CKKS_EVENT_CHECK
                (replacement_definition != NULL &&
                 provenance_definition != NULL,
                 "provenance definitions");
            if (strcmp(provenance_mode, "malformed") == 0) {
                CKKS_EVENT_CHECK
                    (WN_EXTRACT_FromBlock(body, provenance_definition) ==
                         provenance_definition &&
                     DSL_IR_Image_Mark_Value_Lowered
                         (DSL_Builder_Get_Value_Image_Id(provenance)),
                     "unrelated lowered relation fixture");
            } else if (strcmp(provenance_mode, "live") != 0) {
                DSL_IR_NATIVE_VALUE_RETIRE_REQUEST retire;
                memset(&retire, 0, sizeof(retire));
                retire.replacement_definition = replacement_definition;
                retire.replacement_value_id =
                    DSL_Builder_Get_Value_Image_Id(operand);
                retire.retiring_definition = provenance_definition;
                retire.retiring_value_id =
                    DSL_Builder_Get_Value_Image_Id(provenance);
                retire.expected_retiring_operator = OPR_DSLRELU;
                retire.expected_retiring_version = 2;
                retire.replacement_operand_ordinal = 0;
                CKKS_EVENT_CHECK
                    (DSL_IR_Redirect_And_Retire_Native_Value(pu, &retire),
                     "retired provenance redirect");
            }
        }

        TY_IDX handle_ty = Create_Runtime_Interface_Handle_TY
            ("ckks_complete_group_handle_v1");
        DSL_BUILDER_PROGRAM_UNIT callee = NULL;
        DSL_BUILDER_VALUE formal = NULL;
        DSL_BUILDER_VALUE dead_formal = NULL;
        DSL_CALLSITE_METADATA_RECORD callsite_record;
        memset(&callsite_record, 0, sizeof(callsite_record));
        if (call_projection) {
            callee = DSL_Builder_Create_Minimal_PU
                ("ckks_complete_group_callee");
            UINT32 callee_file =
                DSL_Builder_Register_Source_File(callee, __FILE__);
            DSL_BUILDER_SOURCE_POSITION formal_position;
            memset(&formal_position, 0, sizeof(formal_position));
            formal_position.file_id = callee_file;
            formal_position.line = __LINE__ + 1;
            formal_position.column = 1;
            formal_position.statement_begin = 1;
            formal = DSL_Builder_Declare_PU_Formal
                (callee, "group_input", 0, tensor_ty, &formal_position);
            dead_formal = DSL_Builder_Declare_PU_Formal
                (callee, "retired_group_input", 1,
                 tensor_ty, &formal_position);
            CKKS_EVENT_CHECK
                (callee != NULL && callee_file != 0 && formal != NULL &&
                 dead_formal != NULL &&
                 DSL_Builder_Return_PU_Values(callee, NULL, 0),
                 "complete group callee signature");
            DSL_BUILDER_CALLSITE_INFO callsite;
            memset(&callsite, 0, sizeof(callsite));
            callsite.canonical_class_name = "CKKSCompleteGroup";
            callsite.instance_path = "model.complete_group";
            callsite.context_identity = "CKKSCompleteGroup.call";
            callsite.source_position = formal_position;
            callsite.source_position.file_id = file_id;
            DSL_BUILDER_VALUE call_arguments[2] = {
                refreshed, refreshed
            };
            DSL_BUILDER_CALL call = DSL_Builder_Create_PU_Call
                (pu, callee, call_arguments, 2, NULL, 0, &callsite);
            CKKS_EVENT_CHECK
                (call != NULL &&
                 DSL_Builder_Set_PU_Call_Argument_Role
                     (call, 0, 0, "ckks.final_result") &&
                 DSL_Builder_Set_PU_Call_Argument_Role
                     (call, 1, 1, "ckks.retired_original") &&
                 DSL_Call_Image_Find_Callsite(call, &callsite_record),
                 "final result feeds a managed call");
        }
        DSL_RUNTIME_VALUE_PROJECTION_REQUEST projected[2];
        memset(projected, 0, sizeof(projected));
        projected[0].owner_pu_st = PU_Info_proc_sym(pu);
        projected[0].source_value_id = refreshed_record.id;
        projected[0].expected_source_st = refreshed_record.st;
        projected[0].expected_source_ty = refreshed_record.ty;
        projected[0].handle_ty = handle_ty;
        projected[0].binding_kind = DSL_RUNTIME_BINDING_LOCAL_VALUE;
        projected[0].formal_ordinal =
            DSL_RUNTIME_INTERFACE_INVALID_ORDINAL;
        if (private_projection) {
            projected[1] = projected[0];
            projected[1].source_value_id = encoded_record.id;
            projected[1].expected_source_st = encoded_record.st;
            projected[1].expected_source_ty = encoded_record.ty;
        } else if (call_projection) {
            projected[1] = projected[0];
            projected[1].owner_pu_st = PU_Info_proc_sym(callee);
            projected[1].source_value_id =
                DSL_Builder_Get_Value_Image_Id(formal);
            projected[1].expected_source_st =
                DSL_Builder_Get_Value_Result_Symbol(formal);
            projected[1].binding_kind = DSL_RUNTIME_BINDING_INPUT_FORMAL;
            projected[1].formal_ordinal = 0;
        }
        DSL_RUNTIME_INTERFACE_PLAN projection_plan;
        memset(&projection_plan, 0, sizeof(projection_plan));
        projection_plan.values = projected;
        projection_plan.value_count =
            private_projection || call_projection ? 2 : 1;
        DSL_RUNTIME_CALL_PROJECTION_REQUEST call_request;
        memset(&call_request, 0, sizeof(call_request));
        if (call_projection) {
            call_request.owner_pu_st = PU_Info_proc_sym(pu);
            call_request.callsite_id = callsite_record.id;
            call_request.source_value_id = refreshed_record.id;
            call_request.actual_ordinal = 0;
            call_request.callee_formal_ordinal = 0;
            call_request.direction = DSL_RUNTIME_CALL_INPUT;
            projection_plan.calls = &call_request;
            projection_plan.call_count = 1;
        }
        DSL_RUNTIME_INTERFACE_RESULT applied;
        DSL_RUNTIME_VALUE_PROJECTION_RECORD final_projection;
        BOOL interface_applied = FALSE;
        if (call_projection) {
            DSL_PROGRAM_INTERFACE_PLAN program_plan;
            DSL_PROGRAM_INTERFACE_RESULT program_result;
            DSL_PU_FORMAL_RECORD dead_formal_row;
            DSL_CALL_ARGUMENT_RECORD dead_argument_row;
            DSL_RETIRED_FORMAL_REQUEST retired_formal;
            DSL_RETIRED_CALL_ARGUMENT_REQUEST retired_argument;
            memset(&program_plan, 0, sizeof(program_plan));
            CKKS_EVENT_CHECK
                (DSL_PU_Interface_Image_Find_Formal
                     (PU_Info_proc_sym(callee), 1, &dead_formal_row) &&
                 DSL_Call_ABI_Image_Find_Argument_By_Id
                     (callsite_record.id, 1, &dead_argument_row) &&
                 dead_argument_row.argument_value_id ==
                     refreshed_record.id,
                 "retired original call argument");
            retired_formal.pu_formal_id = dead_formal_row.id;
            retired_formal.semantic_role = "ckks.retired_original";
            retired_argument.call_argument_id = dead_argument_row.id;
            retired_argument.semantic_role = "ckks.retired_original";
            program_plan.retired_formals = &retired_formal;
            program_plan.retired_formal_count = 1;
            program_plan.retired_call_arguments = &retired_argument;
            program_plan.retired_call_argument_count = 1;
            interface_applied =
                DSL_Program_Interface_Plan_Validate
                    (&program_plan, &projection_plan, stderr) &&
                DSL_Builder_Select_PU(pu) &&
                DSL_Program_Interface_Apply_PU
                    (pu, &program_plan, &projection_plan,
                     stderr, &program_result) &&
                DSL_Builder_Select_PU(callee) &&
                DSL_Program_Interface_Apply_PU
                    (callee, &program_plan, &projection_plan,
                     stderr, &program_result) &&
                DSL_Builder_Select_PU(pu) &&
                DSL_Program_Interface_Validate_PU(pu, stderr);
        } else {
            interface_applied = DSL_Runtime_Interface_Apply_PU
                (pu, &projection_plan, stderr, &applied);
        }
        CKKS_EVENT_CHECK
            (handle_ty != TY_IDX_ZERO &&
             interface_applied &&
             DSL_Runtime_Interface_Image_Find_Value
                 (PU_Info_proc_sym(pu), refreshed_record.id,
                  &final_projection),
             "FINAL_RESULT-only runtime projection");

        WN *encoded_definition =
            Find_STID_In_Block(body, encoded_record.st);
        WN *refreshed_definition =
            Find_STID_In_Block(body, refreshed_record.st);
        CKKS_EVENT_CHECK(encoded_definition != NULL &&
                         refreshed_definition != NULL,
                         "complete private member chain");
        WN *standard = WN_CreateBlock();
        WN *handle_definition = WN_CreateStid
            (OPR_STID, MTYPE_V, Pointer_Mtype, 0,
             final_projection.handle_st, final_projection.handle_ty,
             WN_Intconst(Pointer_Mtype, 0));
        WN_Set_Linenum(handle_definition,
                       WN_Get_Linenum(refreshed_definition));
        WN_INSERT_BlockLast(standard, handle_definition);
        DSL_IR_NATIVE_GROUP_MEMBER_REQUEST members[2];
        memset(members, 0, sizeof(members));
        members[0].native_definition = encoded_definition;
        members[0].node_id = encoded_record.producer_node_id;
        members[0].value_id = encoded_record.id;
        members[0].expected_operator = OPR_DSLCKKSENCODE;
        members[0].expected_version = 1;
        members[1].native_definition = refreshed_definition;
        members[1].node_id = refreshed_record.producer_node_id;
        members[1].value_id = refreshed_record.id;
        members[1].expected_operator = OPR_DSLCKKSBOOTSTRAP;
        members[1].expected_version = 1;
        DSL_IR_NATIVE_GROUP_LOWER_REQUEST lower_request;
        memset(&lower_request, 0, sizeof(lower_request));
        lower_request.owner_pu_st = PU_Info_proc_sym(pu);
        lower_request.semantic_source_value_id = source_record.id;
        lower_request.members = members;
        lower_request.member_count = 2;
        lower_request.group_output_value_id = refreshed_record.id;
        lower_request.standard_block = standard;
        lower_request.relation.relation_kind =
            DSL_IR_LOWER_RELATION_RUNTIME_VALUE_PROJECTION;
        lower_request.relation.value_projection_id = final_projection.id;
        if (strcmp(group_mode, "call_bad_projection") == 0) {
            DSL_RUNTIME_VALUE_PROJECTION_RECORD formal_projection;
            CKKS_EVENT_CHECK
                (DSL_Runtime_Interface_Image_Find_Value
                     (PU_Info_proc_sym(callee),
                      DSL_Builder_Get_Value_Image_Id(formal),
                      &formal_projection),
                 "callee formal projection");
            lower_request.relation.value_projection_id =
                formal_projection.id;
        }
        DSL_IR_NATIVE_GROUP_LOWER_RESULT lowered;
        memset(&lowered, 0x5a, sizeof(lowered));
        DSL_IR_NATIVE_GROUP_LOWER_RESULT sentinel = lowered;
        if (provenance_mode != NULL &&
            strcmp(provenance_mode, "retired_lowered") != 0) {
            CKKS_EVENT_CHECK
                (!DSL_IR_Lower_Native_Value_Groups_To_Standard_Blocks
                     (pu, &lower_request, 1, NULL, &lowered) &&
                 memcmp(&lowered, &sentinel, sizeof(lowered)) == 0 &&
                 WN_first(standard) != NULL &&
                 Find_STID_In_Block(body, encoded_record.st) ==
                     encoded_definition &&
                 Find_STID_In_Block(body, refreshed_record.st) ==
                     refreshed_definition,
                 "live, malformed, or private provenance rejection");
            return 0;
        }
        if (strcmp(group_mode, "call_bad_actual") == 0) {
            WN *physical_call = const_cast<WN *>
                (DSL_Call_Image_Get_Call_WN(callsite_record.id));
            WN *actual = physical_call == NULL ? NULL :
                WN_kid0(WN_kid(physical_call, 0));
            CKKS_EVENT_CHECK(actual != NULL &&
                             WN_operator(actual) == OPR_LDID,
                             "projected call actual");
            WN_st_idx(actual) = refreshed_record.st;
        }
        if (strcmp(group_mode, "call_bad_actual") == 0 ||
            strcmp(group_mode, "call_bad_projection") == 0) {
            CKKS_EVENT_CHECK
                (!DSL_IR_Lower_Native_Value_Groups_To_Standard_Blocks
                     (pu, &lower_request, 1, NULL, &lowered) &&
                 memcmp(&lowered, &sentinel, sizeof(lowered)) == 0 &&
                 WN_first(standard) != NULL &&
                 Find_STID_In_Block(body, encoded_record.st) ==
                     encoded_definition &&
                 Find_STID_In_Block(body, refreshed_record.st) ==
                     refreshed_definition,
                 "malformed final call/projection rejects without mutation");
            return 0;
        }
        if (private_projection) {
            CKKS_EVENT_CHECK
                (!DSL_IR_Lower_Native_Value_Groups_To_Standard_Blocks
                     (pu, &lower_request, 1, NULL, &lowered) &&
                 memcmp(&lowered, &sentinel, sizeof(lowered)) == 0 &&
                 WN_first(standard) != NULL,
                 "intermediate private projection rejection");
            return 0;
        }
        CKKS_EVENT_CHECK
            (DSL_IR_Lower_Native_Value_Groups_To_Standard_Blocks
                 (pu, &lower_request, 1, stderr, &lowered) &&
             DSL_IR_Image_Validate_Lowered_Relations(stderr) &&
             !DSL_Runtime_Interface_Image_Find_Value
                 (PU_Info_proc_sym(pu), source_record.id, NULL) &&
             !DSL_Runtime_Interface_Image_Find_Value
                 (PU_Info_proc_sym(pu), encoded_record.id, NULL) &&
             lowered.semantic_source_value_id == source_record.id &&
             lowered.retired_group_output_value_id ==
                 refreshed_record.id &&
             lowered.retired_member_count == 2 &&
             DSL_Runtime_Interface_Image_Value_Count() ==
                 (call_projection ? 2 : 1),
             "complete source-context member union");
        if (call_projection) {
            const char *call_artifact = artifact == NULL ||
                artifact[0] == '\0' ?
                "ckks_complete_group_call.B" : artifact;
            CKKS_EVENT_CHECK
                (DSL_Program_Interface_Validate_PU(pu, stderr) &&
                 DSL_CKKS_Event_Image_Validate(stderr) &&
                 Write_Runtime_Interface_Artifact
                     (call_artifact, pu, callee),
                 "two-PU complete-group mapped image");
            return 0;
        }
        if (provenance_mode != NULL) {
            const char *provenance_artifact = artifact == NULL ||
                artifact[0] == '\0' ?
                "ckks_complete_group_provenance.B" : artifact;
            CKKS_EVENT_CHECK
                (DSL_IR_Image_Validate_Lowered_Relations(stderr) &&
                 Write_Runtime_Interface_Artifact
                     (provenance_artifact, pu, NULL),
                 "non-executable provenance mapped image");
            return 0;
        }
        if (terminal) {
            const char *terminal_artifact =
                getenv("OPEN64_DSL_CKKS_COMPLETE_GROUP_TERMINAL_ARTIFACT");
            WN *seed_definition = Find_STID_In_Block(body,
                DSL_Builder_Get_Value_Result_Symbol(one));
            DSL_IR_NATIVE_VALUE_LOWER_REQUEST seed_request;
            DSL_IR_NATIVE_VALUE_LOWER_RESULT seed_result;
            memset(&seed_request, 0, sizeof(seed_request));
            memset(&seed_result, 0, sizeof(seed_result));
            seed_request.native_definition = seed_definition;
            seed_request.source_value_id =
                DSL_Builder_Get_Value_Image_Id(one);
            seed_request.expected_operator = OPR_DSLTENSORCONST;
            seed_request.expected_version = 1;
            seed_request.mode =
                DSL_IR_NATIVE_LOWER_VERIFIED_DEAD_SOURCE_ELISION;
            seed_request.relation.relation_kind =
                DSL_IR_LOWER_RELATION_VERIFIED_DEAD_SOURCE;
            CKKS_EVENT_CHECK
                (terminal_artifact != NULL && terminal_artifact[0] != '\0' &&
                 seed_definition != NULL &&
                 DSL_IR_Lower_Native_Values_To_Standard_Blocks
                     (pu, &seed_request, 1, stderr, &seed_result) &&
                 seed_result.source_value_id == seed_request.source_value_id &&
                 DSL_Gatekeeper_Verify_No_Native_PU(pu, stderr),
                 "complete CKKS group terminal preflight");
            Irb_File_Name = (char *)terminal_artifact;
            CKKS_EVENT_CHECK
                (Open_Standard_Only_Output_Info(Irb_File_Name, pu) != NULL,
                 "complete CKKS group terminal output");
            Write_PU_Info(pu);
            Write_Global_Info(pu);
            Close_Output_Info();
            CKKS_EVENT_CHECK(access(terminal_artifact, F_OK) == 0,
                             "complete CKKS group terminal artifact");
            return 0;
        }
    }

    request.path = artifact == NULL || artifact[0] == '\0' ?
                   "ckks_event_roundtrip.B" : artifact;
    request.flags = 0;
    DSL_BUILDER_VERIFY_RESULT verify;
    char diagnostic[4096];
    memset(&verify, 0, sizeof(verify));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (!DSL_Builder_Verify_Program(&verify)) {
        fprintf(stderr, "CKKS event fixture gatekeeper: %s\n", diagnostic);
        return 1;
    }
    (void) unlink(request.path);
    CKKS_EVENT_CHECK(DSL_Builder_Finalize_Mapped_Image(&request),
                     "binary finalization");
    if (artifact == NULL || artifact[0] == '\0')
        (void) unlink(request.path);
    return 0;
#undef CKKS_EVENT_CHECK
}

static unsigned char *Capture_DSL_IR_Image (UINT64 *image_size);

static int
Check_CKKS_Expansion_Transaction (void)
{
#define CKKS_EXPAND_CHECK(condition, stage) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "CKKS expansion failed: %s\n", stage); \
            return 1; \
        } \
    } while (0)
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 1;
    descriptor.type_core.logical_shape = "[2]";
    CKKS_EXPAND_CHECK(DSL_Builder_Begin_Program() &&
                      DSL_Opcode_Register_CKKS_Domain() == 9,
                      "program and CKKS registry");
    TY_IDX ty = DSL_Builder_Intern_Tensor_Type
                    ("ckks_expand_tensor", MTYPE_To_TY(MTYPE_F4),
                     &descriptor);
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("ckks_expand_transaction");
    UINT32 file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    DSL_BUILDER_PU_SOURCE_IDENTITY source_identity;
    memset(&source_identity, 0, sizeof(source_identity));
    source_identity.canonical_definition_name = "CKKSExpand.transaction";
    source_identity.defining_module = "dsl_builder_contract_test";
    source_identity.defining_file = __FILE__;
    source_identity.defining_line = __LINE__;
    DSL_PU_SOURCE_IDENTITY_RECORD identity;
    CKKS_EXPAND_CHECK(ty != TY_IDX_ZERO && pu != NULL && file_id != 0 &&
                      DSL_Builder_Set_PU_Source_Identity
                          (pu, &source_identity) &&
                      DSL_Call_Image_Find_PU_Identity
                          (PU_Info_proc_sym(pu), &identity),
                      "PU source identity");
    DSL_DOMAIN_ID common_id = DSL_Domain_Find("common");
    DSL_BUILDER_VALUE one = DSL_Builder_Create_Tensor_Constant
        ("expand_one", ty, "float32", 1, "[2]", "splat", "1");
    DSL_BUILDER_VALUE source = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(common_id, "common.relu", 2), 2,
         &one, 1, NULL, 0, "expand_source", ty);
    DSL_BUILDER_VALUE consumer = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(common_id, "common.relu", 2), 2,
         &source, 1, NULL, 0, "expand_consumer", ty);
    DSL_BUILDER_SOURCE_POSITION position;
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = __LINE__;
    position.column = 1;
    position.statement_begin = 1;
    DSL_BUILDER_VALUE values[3] = { one, source, consumer };
    for (UINT32 i = 0; i < 3; ++i) {
        ++position.line;
        CKKS_EXPAND_CHECK
            (values[i] != NULL &&
             DSL_Builder_Set_Value_Source_Position(values[i], &position),
             "source positions");
    }
    CKKS_EXPAND_CHECK(DSL_Builder_Append_PU_Value(pu, consumer),
                      "materialize source and consumer");
    WN *body = WN_func_body(PU_Info_tree_ptr(pu));
    ST_IDX source_st = DSL_Builder_Get_Value_Result_Symbol(source);
    WN *source_block = NULL;
    WN *source_definition =
        Find_STID_And_Block(body, source_st, &source_block);
    WN *consumer_definition = Find_STID_In_Block
        (body, DSL_Builder_Get_Value_Result_Symbol(consumer));
    CKKS_EXPAND_CHECK(source_definition != NULL && source_block != NULL &&
                      consumer_definition != NULL, "physical definitions");

    TY_IDX bound_ty = MTYPE_To_TY(MTYPE_F8);
    ST *bound_st = New_ST(CURRENT_SYMTAB);
    ST_Init(bound_st, Save_Str("expand_bound"), CLASS_VAR, SCLASS_AUTO,
            EXPORT_LOCAL, bound_ty);
    Set_ST_Srcpos(*bound_st, WN_Get_Linenum(source_definition));
    ST_IDX bound_idx = ST_st_idx(*bound_st);
    TCON_IDX bound_tcon = Enter_tcon(Host_To_Targ_Float(MTYPE_F8, 2.0));
    ST_IDX bound_constant = ST_st_idx(*New_Const_Sym(bound_tcon, bound_ty));
    WN *bound_definition = WN_CreateStid
        (OPR_STID, MTYPE_V, MTYPE_F8, 0, bound_idx, bound_ty,
         WN_CreateConst(OPR_CONST, MTYPE_F8, MTYPE_V, bound_constant));
    WN_Set_Linenum(bound_definition, WN_Get_Linenum(source_definition));
    WN_INSERT_BlockBefore(source_block, source_definition, bound_definition);
    DSL_IR_VALUE_RECORD bound_value;
    DSL_IR_Value_Record_Init(&bound_value);
    bound_value.value_kind = DSL_IR_VALUE_SYMBOL;
    bound_value.ty = bound_ty;
    bound_value.st = bound_idx;
    bound_value.name = Save_Str("expand_bound");
    bound_value.metadata = Save_Str("owner_pu=ckks_expand_transaction");
    DSL_IR_VALUE_ID bound_value_id = DSL_IR_Image_Add_Value(&bound_value);
    CKKS_EXPAND_CHECK(bound_value_id != DSL_IR_VALUE_INVALID_ID,
                      "scalar bound value");

    DSL_CKKS_EXPANSION_OPERAND operands[10];
    memset(operands, 0, sizeof(operands));
    operands[0].kind = DSL_CKKS_EXPANSION_EXISTING_VALUE;
    operands[0].value_id = DSL_Builder_Get_Value_Image_Id(one);
    operands[1].kind = DSL_CKKS_EXPANSION_PRIOR_STEP;
    operands[1].step_index = 0;
    const UINT32 prior_steps[8] = { 1, 0, 2, 1, 3, 2, 4, 1 };
    for (UINT32 i = 2; i < 10; ++i) {
        operands[i].kind = DSL_CKKS_EXPANSION_PRIOR_STEP;
        operands[i].step_index = prior_steps[i - 2];
    }
    operands[3].kind = DSL_CKKS_EXPANSION_EXISTING_VALUE;
    operands[3].step_index = 0;
    operands[3].value_id = bound_value_id;
    DSL_CKKS_EXPANSION_ATTRIBUTE refresh_attrs[3] = {
        { "attr.target_level", "18" },
        { "attr.reason", "PRE_RELU_REFRESH" },
        { "attr.key_id", "bootstrap_key" }
    };
    DSL_CKKS_EXPANSION_STEP steps[6];
    memset(steps, 0, sizeof(steps));
    steps[0].dsl_operator = OPR_DSLCKKSENCODE;
    steps[0].version = 1;
    steps[0].operands = &operands[0];
    steps[0].operand_count = 1;
    steps[0].result_name = "expand_encoded";
    steps[0].result_ty = ty;
    steps[1].dsl_operator = OPR_DSLCKKSBOOTSTRAP;
    steps[1].version = 1;
    steps[1].operands = &operands[1];
    steps[1].operand_count = 1;
    steps[1].attributes = refresh_attrs;
    steps[1].attribute_count = 3;
    steps[1].result_name = "expand_refreshed";
    steps[1].result_ty = ty;
    const DSL_OPERATOR stage_ops[4] = {
        OPR_DSLCKKSMUL, OPR_DSLCKKSADD,
        OPR_DSLCKKSMUL, OPR_DSLCKKSADD
    };
    const char *stage_names[4] = {
        "expand_normalized", "expand_stage1",
        "expand_stage2", "expand_reconstructed"
    };
    for (UINT32 i = 2; i < 6; ++i) {
        steps[i].dsl_operator = stage_ops[i - 2];
        steps[i].version = 1;
        steps[i].operands = &operands[2 + 2 * (i - 2)];
        steps[i].operand_count = 2;
        steps[i].result_name = stage_names[i - 2];
        steps[i].result_ty = ty;
    }
    for (UINT32 i = 0; i < 6; ++i)
        steps[i].source_position = WN_Get_Linenum(source_definition);
    DSL_CKKS_EXPANSION_GROUP groups[6];
    memset(groups, 0, sizeof(groups));
    for (UINT32 i = 0; i < 6; ++i) {
        groups[i].source_static_ordinal = i + 1;
        groups[i].origin_static_ordinal = i + 1;
        groups[i].first_step = i;
        groups[i].step_count = 1;
    }
    DSL_CKKS_EXPANSION_CONTEXT context;
    memset(&context, 0, sizeof(context));
    context.context_pu_identity_id = identity.id;
    context.origin_owner_pu_st = PU_Info_proc_sym(pu);
    context.origin_source_value_id = DSL_Builder_Get_Value_Image_Id(source);
    DSL_CKKS_EXPANSION_REQUEST request;
    memset(&request, 0, sizeof(request));
    request.source_definition = source_definition;
    request.source_value_id = context.origin_source_value_id;
    request.expected_source_operator = OPR_DSLRELU;
    request.expected_source_version = 2;
    request.groups = groups;
    request.group_count = 6;
    request.steps = steps;
    request.step_count = 6;
    request.contexts = &context;
    request.context_count = 1;
    request.final_step_index = 5;
    DSL_IR_VALUE_ID tensor_operand_id = operands[0].value_id;
    operands[0].value_id = bound_value_id;
    BOOL scalar_first_rejected = !DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
        (pu, &request, NULL);
    operands[0].value_id = tensor_operand_id;
    CKKS_EXPAND_CHECK(scalar_first_rejected,
                      "scalar CKKS operand outside arithmetic kid1");
    CKKS_EXPAND_CHECK
        (DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
             (pu, &request, stderr), "initial preflight");
    UINT32 symbol_count = ST_Table_Size(CURRENT_SYMTAB);
    UINT32 node_count = DSL_IR_Image_Node_Count();
    UINT32 value_count = DSL_IR_Image_Value_Count();
    UINT32 metadata_count = St_tensor_metadata.Size();
    UINT32 kv_count = Tensor_dsl_kv_table.Size();
    DSL_IR_IMAGE_HEADER original_image;
    DSL_IR_Image_Get_Header(&original_image);
    DSL_CKKS_STRTAB_SAVEPOINT original_strings;
    CKKS_EXPAND_CHECK(DSL_CKKS_Strtab_Save(&original_strings),
                      "string savepoint");
    DSL_CKKS_EXPANSION_STEP_RESULT results[6];
    for (UINT32 stage = 1; stage <= 4; ++stage) {
        memset(results, 0, sizeof(results));
        DSL_CKKS_Expand_Set_Test_Fault(stage);
        BOOL rejected = !DSL_IR_Expand_Native_Value_To_CKKS_Events
            (pu, &request, NULL, results);
        DSL_CKKS_Expand_Set_Test_Fault(0);
        DSL_IR_IMAGE_HEADER current_image;
        DSL_IR_Image_Get_Header(&current_image);
        DSL_CKKS_STRTAB_SAVEPOINT current_strings;
        CKKS_EXPAND_CHECK
            (rejected && ST_Table_Size(CURRENT_SYMTAB) == symbol_count &&
             DSL_IR_Image_Node_Count() == node_count &&
             DSL_IR_Image_Value_Count() == value_count &&
             current_image.opcode_descriptor_count ==
                 original_image.opcode_descriptor_count &&
             current_image.attribute_count == original_image.attribute_count &&
             current_image.value_reference_count ==
                 original_image.value_reference_count &&
             St_tensor_metadata.Size() == metadata_count &&
             Tensor_dsl_kv_table.Size() == kv_count &&
             DSL_CKKS_Strtab_Save(&current_strings) &&
             current_strings.table == original_strings.table &&
             current_strings.next_index == original_strings.next_index &&
             DSL_CKKS_Event_Image_Count() == 0 &&
             Find_STID_In_Block(source_block, source_st) ==
                 source_definition &&
             WN_st_idx(WN_kid0(WN_kid0(consumer_definition))) ==
                 source_st &&
             DSL_IR_Image_Validate(stderr) &&
             DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
                 (pu, &request, stderr),
             "late-failure rollback");
    }
    CKKS_EXPAND_CHECK
        (DSL_IR_Expand_Native_Value_To_CKKS_Events
             (pu, &request, stderr, results),
         "atomic grouped expansion");
    DSL_IR_VALUE_RECORD lowered;
    CKKS_EXPAND_CHECK
        (results[0].value_id != 0 && results[5].value_id != 0 &&
         results[0].result_st != results[5].result_st &&
         Find_STID_In_Block(source_block, source_st) == NULL &&
         Find_STID_In_Block
             (source_block, results[0].result_st) != NULL &&
         Find_STID_In_Block
             (source_block, results[5].result_st) != NULL &&
         WN_st_idx(WN_kid0(WN_kid0(consumer_definition))) ==
             results[5].result_st &&
         DSL_IR_Image_Get_Value(request.source_value_id, &lowered) &&
         lowered.flags == DSL_IR_VALUE_FLAG_LOWERED &&
         DSL_CKKS_Event_Image_Count() == 6 &&
         DSL_CKKS_Event_Image_Validate(stderr) &&
         DSL_IR_Image_Validate(stderr),
         "native result and event evidence");
    WN *normalized_definition = Find_STID_In_Block
        (source_block, results[2].result_st);
    WN *normalized_expression = normalized_definition == NULL ? NULL :
        WN_kid0(normalized_definition);
    DSL_LOGICAL_OPCODE normalized_opcode;
    WN *scalar_kid = normalized_expression == NULL ||
        WN_kid_count(normalized_expression) != 2 ? NULL :
        WN_kid(normalized_expression, 1);
    CKKS_EXPAND_CHECK
        (normalized_expression != NULL &&
         DSL_WN_Get_Logical_Opcode
             (normalized_expression, &normalized_opcode, NULL) &&
         normalized_opcode.dsl_operator == OPR_DSLCKKSMUL &&
         scalar_kid != NULL && WN_operator(scalar_kid) == OPR_LDID &&
         WN_rtype(scalar_kid) == MTYPE_F8 &&
         WN_desc(scalar_kid) == MTYPE_F8 &&
         WN_ty(scalar_kid) == bound_ty,
         "typed scalar CKKS operand");
    DSL_GATEKEEPER_RESULT verification;
    memset(&verification, 0, sizeof(verification));
    BOOL admitted = DSL_Gatekeeper_Verify_Program_Mode
        (pu, DSL_GATEKEEPER_ADMISSION, stderr, &verification);
    CKKS_EXPAND_CHECK(admitted, "post-expansion admission");
    memset(&verification, 0, sizeof(verification));
    CKKS_EXPAND_CHECK
        (DSL_Gatekeeper_Verify_PU_Mode
             (pu, DSL_GATEKEEPER_ADMISSION, stderr, &verification),
         "post-expansion PU admission");
    const char *artifact = getenv("OPEN64_DSL_CKKS_EXPAND_ARTIFACT");
    if (artifact != NULL && artifact[0] != '\0') {
        DSL_BUILDER_MAPPED_IMAGE_REQUEST image_request;
        image_request.path = artifact;
        image_request.flags = 0;
        CKKS_EXPAND_CHECK
            (DSL_Builder_Finalize_Mapped_Image(&image_request),
             "mapped binary image");
    }
    return 0;
#undef CKKS_EXPAND_CHECK
}

static unsigned char *Capture_Runtime_Interface_Image (UINT64 *image_size);

static int
Check_CKKS_Expansion_Call_Region (BOOL projected_call)
{
#define CKKS_REGION_CHECK(condition, stage) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "CKKS call/REGION expansion failed: %s\n", stage); \
            return 1; \
        } \
    } while (0)
    CKKS_REGION_CHECK(DSL_Builder_Begin_Program() &&
                      DSL_Opcode_Register_CKKS_Domain() == 9,
                      "program and registry");
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 1;
    descriptor.type_core.logical_shape = "[2]";
    TY_IDX ty = DSL_Builder_Intern_Tensor_Type
                    ("ckks_region_tensor", MTYPE_To_TY(MTYPE_F4),
                     &descriptor);
    DSL_BUILDER_PROGRAM_UNIT callee =
        DSL_Builder_Create_Minimal_PU("ckks_region_callee");
    UINT32 callee_file = DSL_Builder_Register_Source_File(callee, __FILE__);
    DSL_BUILDER_SOURCE_POSITION position;
    memset(&position, 0, sizeof(position));
    position.file_id = callee_file;
    position.line = __LINE__;
    position.column = 1;
    position.statement_begin = 1;
    DSL_BUILDER_VALUE formal = DSL_Builder_Declare_PU_Formal
        (callee, "callee_input", 0, ty, &position);
    DSL_BUILDER_VALUE dead_formal = projected_call ?
        DSL_Builder_Declare_PU_Formal
            (callee, "callee_dead_input", 1, ty, &position) : NULL;
    DSL_BUILDER_VALUE callee_result = DSL_Builder_Declare_PU_Result
        (callee, "callee_result", 0, ty, DSL_PU_RESULT_TENSOR,
         &position);
    CKKS_REGION_CHECK(ty != TY_IDX_ZERO && callee != NULL &&
                      formal != NULL && callee_result != NULL &&
                      (!projected_call || dead_formal != NULL) &&
                      DSL_Builder_Return_PU_Values(callee, &formal, 1),
                      "callee signature and return");

    DSL_BUILDER_PROGRAM_UNIT caller =
        DSL_Builder_Create_Minimal_PU("ckks_region_caller");
    UINT32 caller_file = DSL_Builder_Register_Source_File(caller, __FILE__);
    DSL_BUILDER_PU_SOURCE_IDENTITY source_identity;
    memset(&source_identity, 0, sizeof(source_identity));
    source_identity.canonical_definition_name = "CKKSRegion.caller";
    source_identity.defining_module = "dsl_builder_contract_test";
    source_identity.defining_file = __FILE__;
    source_identity.defining_line = __LINE__;
    DSL_PU_SOURCE_IDENTITY_RECORD identity;
    CKKS_REGION_CHECK
        (caller != NULL && caller_file != 0 &&
         DSL_Builder_Set_PU_Source_Identity(caller, &source_identity) &&
         DSL_Call_Image_Find_PU_Identity
             (PU_Info_proc_sym(caller), &identity),
         "caller source identity");
    position.file_id = caller_file;
    position.line = __LINE__;
    DSL_BUILDER_VALUE one = DSL_Builder_Create_Tensor_Constant
        ("region_one", ty, "float32", 1, "[2]", "splat", "1");
    DSL_BUILDER_VALUE source = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(DSL_Domain_Find("common"), "common.relu", 2),
         2, &one, 1, NULL, 0, "region_source", ty);
    DSL_BUILDER_VALUE values[2] = { one, source };
    for (UINT32 i = 0; i < 2; ++i) {
        ++position.line;
        CKKS_REGION_CHECK
            (values[i] != NULL &&
             DSL_Builder_Set_Value_Source_Position(values[i], &position),
             "caller value position");
    }
    DSL_BUILDER_CALLSITE_INFO callsite;
    memset(&callsite, 0, sizeof(callsite));
    callsite.canonical_class_name = "CKKSRegionCallee";
    callsite.instance_path = "model.region_callee";
    callsite.context_identity = "CKKSRegion.caller.region_callee";
    callsite.source_position = position;
    ++callsite.source_position.line;
    const char *result_names[1] = { "region_call_result" };
    DSL_BUILDER_VALUE call_arguments[2] = { source, one };
    DSL_BUILDER_CALL call = DSL_Builder_Create_PU_Call
        (caller, callee, call_arguments,
         projected_call ? 2 : 1, result_names, 1, &callsite);
    CKKS_REGION_CHECK
        (call != NULL && DSL_Builder_Set_PU_Call_Argument_Role
             (call, 0, 0, "input.tensor") &&
         (!projected_call || DSL_Builder_Set_PU_Call_Argument_Role
             (call, 1, 1, "dead.input")),
         "managed call ABI actual");
    DSL_BUILDER_VALUE consumer = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(DSL_Domain_Find("common"), "common.relu", 2),
         2, &source, 1, NULL, 0, "region_consumer", ty);
    ++position.line;
    CKKS_REGION_CHECK
        (consumer != NULL &&
         DSL_Builder_Set_Value_Source_Position(consumer, &position) &&
         DSL_Builder_Append_PU_Value(caller, consumer),
         "consumer materialization");
    WN *body = WN_func_body(PU_Info_tree_ptr(caller));
    WN *one_definition = Find_STID_In_Block
        (body, DSL_Builder_Get_Value_Result_Symbol(one));
    ST_IDX source_st = DSL_Builder_Get_Value_Result_Symbol(source);
    WN *source_definition = Find_STID_In_Block(body, source_st);
    WN *consumer_definition = Find_STID_In_Block
        (body, DSL_Builder_Get_Value_Result_Symbol(consumer));
    CKKS_REGION_CHECK(one_definition != NULL && source_definition != NULL &&
                      consumer_definition != NULL, "caller definitions");

    if (projected_call) {
        DSL_BUILDER_VALUE call_result;
        DSL_CALLSITE_METADATA_RECORD callsite_record;
        TY_IDX handle_ty = Create_Runtime_Interface_Handle_TY
                               ("ckks_expansion_runtime_handle_v1");
        CKKS_REGION_CHECK
            (handle_ty != TY_IDX_ZERO &&
             DSL_Builder_Get_PU_Call_Result(call, 0, &call_result) &&
             DSL_Call_Image_Find_Callsite(call, &callsite_record),
             "runtime call result");
        DSL_BUILDER_VALUE result_source =
            DSL_Builder_Create_Operator_With_Result
                (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                 "common.relu", 2),
                 2, &call_result, 1, NULL, 0,
                 "runtime_result_source", ty);
        ++position.line;
        CKKS_REGION_CHECK
            (result_source != NULL &&
             DSL_Builder_Set_Value_Source_Position
                 (result_source, &position) &&
             DSL_Builder_Append_PU_Value(caller, result_source),
             "runtime result consumer");
        WN *result_source_definition = Find_STID_In_Block
            (body, DSL_Builder_Get_Value_Result_Symbol(result_source));
        CKKS_REGION_CHECK(result_source_definition != NULL,
                          "runtime result source definition");
        DSL_BUILDER_VALUE projected_values[4] = {
            formal, callee_result, source, call_result
        };
        ST_IDX owners[4] = {
            PU_Info_proc_sym(callee), PU_Info_proc_sym(callee),
            PU_Info_proc_sym(caller), PU_Info_proc_sym(caller)
        };
        const UINT32 kinds[4] = {
            DSL_RUNTIME_BINDING_INPUT_FORMAL,
            DSL_RUNTIME_BINDING_RESULT_FORMAL,
            DSL_RUNTIME_BINDING_LOCAL_VALUE,
            DSL_RUNTIME_BINDING_LOCAL_VALUE
        };
        DSL_RUNTIME_VALUE_PROJECTION_REQUEST value_requests[4];
        memset(value_requests, 0, sizeof(value_requests));
        for (UINT32 i = 0; i < 4; ++i) {
            value_requests[i].owner_pu_st = owners[i];
            value_requests[i].source_value_id =
                DSL_Builder_Get_Value_Image_Id(projected_values[i]);
            value_requests[i].expected_source_st =
                DSL_Builder_Get_Value_Result_Symbol(projected_values[i]);
            value_requests[i].expected_source_ty = ty;
            value_requests[i].handle_ty = handle_ty;
            value_requests[i].binding_kind = kinds[i];
            value_requests[i].formal_ordinal = i == 1 ? 2 : i == 0 ? 0 :
                DSL_RUNTIME_INTERFACE_INVALID_ORDINAL;
        }
        DSL_RUNTIME_CALL_PROJECTION_REQUEST call_requests[2];
        memset(call_requests, 0, sizeof(call_requests));
        for (UINT32 i = 0; i < 2; ++i) {
            call_requests[i].owner_pu_st = PU_Info_proc_sym(caller);
            call_requests[i].callsite_id = callsite_record.id;
            call_requests[i].source_value_id =
                value_requests[i + 2].source_value_id;
            call_requests[i].actual_ordinal = i == 0 ? 0 : 2;
            call_requests[i].callee_formal_ordinal = i == 0 ? 0 : 2;
            call_requests[i].direction = i == 0 ?
                DSL_RUNTIME_CALL_INPUT : DSL_RUNTIME_CALL_RESULT;
        }
        DSL_RUNTIME_INTERFACE_PLAN plan;
        memset(&plan, 0, sizeof(plan));
        plan.values = value_requests;
        plan.value_count = 4;
        plan.calls = call_requests;
        plan.call_count = 2;
        DSL_PU_FORMAL_RECORD dead_formal_row;
        DSL_CALL_ARGUMENT_RECORD dead_argument_row;
        DSL_RETIRED_FORMAL_REQUEST retired_formal;
        DSL_RETIRED_CALL_ARGUMENT_REQUEST retired_argument;
        DSL_PROGRAM_INTERFACE_PLAN program_plan;
        memset(&program_plan, 0, sizeof(program_plan));
        CKKS_REGION_CHECK
            (DSL_PU_Interface_Image_Find_Formal
                (PU_Info_proc_sym(callee), 1, &dead_formal_row) &&
             DSL_Call_ABI_Image_Find_Argument
                (call, 1, &dead_argument_row),
             "retired input relationship");
        retired_formal.pu_formal_id = dead_formal_row.id;
        retired_formal.semantic_role = "dead.input";
        retired_argument.call_argument_id = dead_argument_row.id;
        retired_argument.semantic_role = "dead.input";
        program_plan.retired_formals = &retired_formal;
        program_plan.retired_formal_count = 1;
        program_plan.retired_call_arguments = &retired_argument;
        program_plan.retired_call_argument_count = 1;
        DSL_PROGRAM_INTERFACE_RESULT apply_result;
        CKKS_REGION_CHECK
            (DSL_Program_Interface_Plan_Validate
                (&program_plan, &plan, stderr) &&
             DSL_Builder_Select_PU(caller) &&
             DSL_Program_Interface_Apply_PU
                 (caller, &program_plan, &plan, stderr, &apply_result) &&
             DSL_Builder_Select_PU(callee) &&
             DSL_Program_Interface_Apply_PU
                 (callee, &program_plan, &plan, stderr, &apply_result) &&
             DSL_Builder_Select_PU(caller) &&
             DSL_Runtime_Interface_Image_Validate(stderr) &&
             DSL_Call_ABI_Image_Validate_PU(caller, stderr),
             "projected two-PU runtime call");

        DSL_RUNTIME_VALUE_PROJECTION_RECORD projection;
        DSL_RUNTIME_CALL_PROJECTION_RECORD runtime_call;
        DSL_CALL_ARGUMENT_RECORD argument;
        DSL_IR_VALUE_ID source_value_id =
            DSL_Builder_Get_Value_Image_Id(source);
        WN *physical_call = const_cast<WN *>
            (DSL_Call_Image_Get_Call_WN(callsite_record.id));
        WN *actual = physical_call == NULL ? NULL :
            WN_kid0(WN_kid(physical_call, 0));
        CKKS_REGION_CHECK
            (DSL_Runtime_Interface_Image_Find_Value
                (PU_Info_proc_sym(caller), source_value_id, &projection) &&
             DSL_Runtime_Interface_Image_Find_Call
                (callsite_record.id, 0, &runtime_call) &&
             DSL_Call_ABI_Image_Find_Argument_By_Id
                 (callsite_record.id, 0, &argument) &&
             !DSL_Program_Interface_Image_Find_Retired_Call
                 (argument.id, NULL) &&
             argument.argument_value_id == source_value_id &&
             runtime_call.value_projection_id == projection.id &&
             actual != NULL && WN_operator(actual) == OPR_LDID &&
             source_st != projection.handle_st &&
             WN_st_idx(actual) == projection.handle_st,
             "projected source call binding");

        DSL_CKKS_EXPANSION_OPERAND operand;
        memset(&operand, 0, sizeof(operand));
        operand.kind = DSL_CKKS_EXPANSION_EXISTING_VALUE;
        operand.value_id = DSL_Builder_Get_Value_Image_Id(one);
        DSL_CKKS_EXPANSION_STEP step;
        memset(&step, 0, sizeof(step));
        step.dsl_operator = OPR_DSLCKKSENCODE;
        step.version = 1;
        step.operands = &operand;
        step.operand_count = 1;
        step.result_name = "runtime_call_encoded";
        step.result_ty = ty;
        step.source_position = WN_Get_Linenum(source_definition);
        DSL_CKKS_EXPANSION_GROUP group;
        memset(&group, 0, sizeof(group));
        group.source_static_ordinal = 1;
        group.origin_static_ordinal = 1;
        group.step_count = 1;
        DSL_CKKS_EXPANSION_CONTEXT context;
        memset(&context, 0, sizeof(context));
        context.context_pu_identity_id = identity.id;
        context.origin_owner_pu_st = PU_Info_proc_sym(caller);
        context.origin_source_value_id = source_value_id;
        DSL_CKKS_EXPANSION_REQUEST request;
        memset(&request, 0, sizeof(request));
        request.source_definition = source_definition;
        request.source_value_id = source_value_id;
        request.expected_source_operator = OPR_DSLRELU;
        request.expected_source_version = 2;
        request.groups = &group;
        request.group_count = 1;
        request.steps = &step;
        request.step_count = 1;
        request.contexts = &context;
        request.context_count = 1;
        CKKS_REGION_CHECK
            (DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
                (caller, &request, stderr),
             "runtime-projected call preflight");

        ST_IDX handle_st = projection.handle_st;
        WN_st_idx(actual) = source_st;
        WN *active_call = const_cast<WN *>
            (DSL_Call_Image_Get_Call_WN(callsite_record.id));
        WN *active_actual = active_call == NULL ? NULL :
            WN_kid0(WN_kid(active_call, 0));
        CKKS_REGION_CHECK
            (active_actual == actual &&
             WN_st_idx(active_actual) == source_st &&
             !DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
                 (caller, &request, NULL) &&
             DSL_Call_ABI_Image_Find_Argument_By_Id
                 (callsite_record.id, 0, &argument) &&
             argument.argument_value_id == source_value_id,
             "malformed runtime actual rejects without mutation");
        WN_st_idx(actual) = handle_st;

        UINT32 symbol_count = ST_Table_Size(CURRENT_SYMTAB);
        UINT32 node_count = DSL_IR_Image_Node_Count();
        DSL_CKKS_EXPANSION_STEP_RESULT result;
        memset(&result, 0, sizeof(result));
        DSL_CKKS_Expand_Set_Test_Fault(2);
        BOOL rejected = !DSL_IR_Expand_Native_Value_To_CKKS_Events
            (caller, &request, NULL, &result);
        DSL_CKKS_Expand_Set_Test_Fault(0);
        CKKS_REGION_CHECK
            (rejected && ST_Table_Size(CURRENT_SYMTAB) == symbol_count &&
             DSL_IR_Image_Node_Count() == node_count &&
             DSL_CKKS_Event_Image_Count() == 0 &&
             Find_STID_In_Block(body, source_st) == source_definition &&
             WN_st_idx(actual) == handle_st &&
             DSL_Call_ABI_Image_Find_Argument_By_Id
                 (callsite_record.id, 0, &argument) &&
             argument.argument_value_id == source_value_id &&
             DSL_Runtime_Interface_Image_Find_Value
                (PU_Info_proc_sym(caller), source_value_id, &projection) &&
             DSL_Runtime_Interface_Image_Find_Call
                (callsite_record.id, 0, &runtime_call) &&
             runtime_call.source_value_id == source_value_id &&
             DSL_Runtime_Interface_Image_Validate(stderr),
             "projected call late-failure rollback");
        CKKS_REGION_CHECK
            (DSL_IR_Expand_Native_Value_To_CKKS_Events
                (caller, &request, stderr, &result),
             "projected call commit");
        CKKS_REGION_CHECK
            (Find_STID_In_Block(body, source_st) == NULL &&
             WN_st_idx(actual) == handle_st &&
             DSL_Call_ABI_Image_Find_Argument_By_Id
                 (callsite_record.id, 0, &argument) &&
             argument.argument_value_id == result.value_id &&
             DSL_Runtime_Interface_Image_Find_Value
                (PU_Info_proc_sym(caller), result.value_id, &projection) &&
             projection.handle_st == handle_st &&
             DSL_Runtime_Interface_Image_Find_Call
                (callsite_record.id, 0, &runtime_call) &&
             runtime_call.source_value_id == result.value_id &&
             DSL_Runtime_Interface_Image_Validate(stderr) &&
             DSL_Call_ABI_Image_Validate_PU(caller, stderr),
             "projected call ABI and runtime redirect");

        DSL_RUNTIME_VALUE_PROJECTION_RECORD result_projection;
        DSL_IR_VALUE_ID call_result_id =
            DSL_Builder_Get_Value_Image_Id(call_result);
        CKKS_REGION_CHECK
            (DSL_Runtime_Interface_Image_Find_Value
                (PU_Info_proc_sym(caller), call_result_id,
                 &result_projection),
             "projected result identity");
        WN *result_expression = WN_kid0(result_source_definition);
        WN *semantic_load = WN_kid0(result_expression);
        WN *handle_load = WN_CreateLdid
            (OPR_LDID, TY_mtype(handle_ty), TY_mtype(handle_ty), 0,
             result_projection.handle_st, handle_ty);
        CKKS_REGION_CHECK
            (semantic_load != NULL && handle_load != NULL &&
             WN_operator(semantic_load) == OPR_LDID,
             "projected result physical load");
        WN_kid0(result_expression) = handle_load;
        WN_DELETE_Tree(semantic_load);

        operand.value_id = call_result_id;
        step.result_name = "runtime_result_encoded";
        request.source_definition = result_source_definition;
        request.source_value_id =
            DSL_Builder_Get_Value_Image_Id(result_source);
        context.origin_source_value_id = request.source_value_id;
        CKKS_REGION_CHECK
            (DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
                (caller, &request, stderr),
             "projected result operand preflight");
        DSL_RUNTIME_CALL_PROJECTION_RECORD result_runtime_call;
        CKKS_REGION_CHECK
            (DSL_Runtime_Interface_Image_Find_Call
                (callsite_record.id, 2, &result_runtime_call) &&
             result_runtime_call.direction == DSL_RUNTIME_CALL_RESULT &&
             DSL_Program_Interface_Image_Retired_Call_Count() == 1 &&
             WN_kid_count(physical_call) == 2,
             "projected result call direction");
        UINT64 runtime_image_size = 0;
        unsigned char *runtime_image =
            Capture_Runtime_Interface_Image(&runtime_image_size);
        DSL_RUNTIME_VALUE_PROJECTION_RECORD *value_rows =
            (DSL_RUNTIME_VALUE_PROJECTION_RECORD *)
                (runtime_image + DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE);
        DSL_RUNTIME_INTERFACE_IMAGE_HEADER *runtime_header =
            (DSL_RUNTIME_INTERFACE_IMAGE_HEADER *)runtime_image;
        DSL_RUNTIME_CALL_PROJECTION_RECORD *call_rows =
            (DSL_RUNTIME_CALL_PROJECTION_RECORD *)
                ((unsigned char *)value_rows +
                 (UINT64)runtime_header->value_projection_count *
                     DSL_RUNTIME_VALUE_PROJECTION_RECORD_SIZE);
        ST_IDX saved_owner =
            value_rows[result_projection.id - 1].owner_pu_st;
        value_rows[result_projection.id - 1].owner_pu_st =
            PU_Info_proc_sym(callee);
        CKKS_REGION_CHECK
            (!DSL_Runtime_Interface_Image_Load_Mapped
                (runtime_image, runtime_image_size, NULL) &&
             DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
                (caller, &request, stderr),
             "wrong projected result owner rejects without mutation");
        value_rows[result_projection.id - 1].owner_pu_st = saved_owner;
        UINT32 saved_direction =
            call_rows[result_runtime_call.id - 1].direction;
        call_rows[result_runtime_call.id - 1].direction =
            DSL_RUNTIME_CALL_INPUT;
        CKKS_REGION_CHECK
            (!DSL_Runtime_Interface_Image_Load_Mapped
                (runtime_image, runtime_image_size, NULL) &&
             DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
                (caller, &request, stderr),
             "wrong projected result direction rejects without mutation");
        call_rows[result_runtime_call.id - 1].direction = saved_direction;
        delete [] runtime_image;
        WN *result_actual = WN_kid0
            (WN_kid(physical_call, 1));
        ST_IDX saved_handle_st = WN_st_idx(result_actual);
        WN_st_idx(result_actual) = source_st;
        CKKS_REGION_CHECK
            (!DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
                (caller, &request, NULL),
             "wrong projected result handle rejects");
        WN_st_idx(result_actual) = saved_handle_st;
        TY_IDX saved_handle_ty = WN_ty(result_actual);
        WN_set_ty(result_actual, ty);
        CKKS_REGION_CHECK
            (!DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
                (caller, &request, NULL),
             "wrong projected result TY rejects");
        WN_set_ty(result_actual, saved_handle_ty);
        WN *projected_call = WN_EXTRACT_FromBlock(body, physical_call);
        WN_INSERT_BlockAfter(body, result_source_definition, projected_call);
        CKKS_REGION_CHECK
            (!DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
                (caller, &request, NULL),
             "non-dominating projected result rejects");
        WN_EXTRACT_FromBlock(body, projected_call);
        WN_INSERT_BlockBefore(body, result_source_definition,
                              projected_call);
        CKKS_REGION_CHECK
            (DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
                (caller, &request, stderr),
             "restored projected result preflight");
        symbol_count = ST_Table_Size(CURRENT_SYMTAB);
        node_count = DSL_IR_Image_Node_Count();
        UINT32 prior_events = DSL_CKKS_Event_Image_Count();
        DSL_CKKS_Expand_Set_Test_Fault(2);
        rejected = !DSL_IR_Expand_Native_Value_To_CKKS_Events
            (caller, &request, NULL, &result);
        DSL_CKKS_Expand_Set_Test_Fault(0);
        CKKS_REGION_CHECK
            (rejected && ST_Table_Size(CURRENT_SYMTAB) == symbol_count &&
             DSL_IR_Image_Node_Count() == node_count &&
             DSL_CKKS_Event_Image_Count() == prior_events &&
             Find_STID_In_Block
                 (body, DSL_Builder_Get_Value_Result_Symbol(result_source)) ==
                 result_source_definition &&
             DSL_Runtime_Interface_Image_Validate(stderr),
             "projected result late-failure rollback");
        CKKS_REGION_CHECK
            (DSL_IR_Expand_Native_Value_To_CKKS_Events
                (caller, &request, stderr, &result),
             "projected result operand commit");
        WN *result_definition = Find_STID_In_Block
            (body, result.result_st);
        WN *result_load = result_definition == NULL ? NULL :
            WN_kid0(WN_kid0(result_definition));
        DSL_IR_NODE_RECORD result_node;
        DSL_IR_VALUE_REFERENCE_RECORD result_reference;
        CKKS_REGION_CHECK
            (result_load != NULL &&
             WN_operator(result_load) == OPR_LDID &&
             WN_st_idx(result_load) == result_projection.handle_st &&
             WN_ty(result_load) == result_projection.handle_ty &&
             DSL_IR_Image_Get_Node(result.node_id, &result_node) &&
             DSL_IR_Image_Get_Value_Reference
                 (result_node.first_operand_reference_id,
                  &result_reference) &&
             result_reference.value_id == call_result_id &&
             DSL_IR_Image_Validate(stderr) &&
             DSL_Runtime_Interface_Image_Validate(stderr),
             "projected result handle load and logical image");
        const char *artifact = getenv("OPEN64_DSL_CKKS_RUNTIME_CALL_ARTIFACT");
        if (artifact != NULL && artifact[0] != '\0') {
            CKKS_REGION_CHECK
                (DSL_Builder_Select_PU(callee) &&
                 DSL_PU_Interface_Image_Validate_PU(callee, stderr) &&
                 DSL_Builder_Select_PU(caller) &&
                 DSL_Runtime_Interface_Image_Validate(stderr) &&
                 Write_Runtime_Interface_Artifact(artifact, callee, caller),
                 "projected call mapped image");
        }
        return 0;
    }

    DSL_REGION region = DSL_Region_Create
        (caller, NULL, "cnn.basic_block", 1);
    CKKS_REGION_CHECK
        (region != NULL &&
         DSL_Region_Declare_Symbol
             (region, source_st,
              DSL_REGION_VALUE_OUTPUT | DSL_REGION_VALUE_RESULT,
              0, DSL_REGION_INTERFACE_FLAG_NONE) &&
         DSL_Region_Set_Source_Position
             (region, WN_Get_Linenum(source_definition)),
         "REGION interface");
    WN_EXTRACT_FromBlock(body, one_definition);
    WN_EXTRACT_FromBlock(body, source_definition);
    WN_EXTRACT_FromBlock(body, call);
    WN_EXTRACT_FromBlock(body, consumer_definition);
    CKKS_REGION_CHECK
        (DSL_Region_Append_Statement(region, one_definition) &&
         DSL_Region_Append_Statement(region, source_definition) &&
         DSL_Region_Append_Statement(region, call) &&
         DSL_Region_Append_Statement(region, consumer_definition) &&
         DSL_Region_Append_To_PU(region) &&
         DSL_Region_Verify_PU(caller, stderr),
         "REGION ownership");
    WN *region_body = WN_region_body(DSL_Region_WN(region));
    DSL_CALL_ARGUMENT_RECORD argument;
    DSL_IR_VALUE_ID source_value_id =
        DSL_Builder_Get_Value_Image_Id(source);
    CKKS_REGION_CHECK
        (DSL_Call_ABI_Image_Find_Argument(call, 0, &argument) &&
         argument.argument_value_id == source_value_id &&
         DSL_Region_Symbol_Use_Count(caller, source_st) == 1,
         "pre-expansion call and REGION binding");

    DSL_CKKS_EXPANSION_OPERAND operand;
    memset(&operand, 0, sizeof(operand));
    operand.kind = DSL_CKKS_EXPANSION_EXISTING_VALUE;
    operand.value_id = DSL_Builder_Get_Value_Image_Id(one);
    DSL_CKKS_EXPANSION_STEP step;
    memset(&step, 0, sizeof(step));
    step.dsl_operator = OPR_DSLCKKSENCODE;
    step.version = 1;
    step.operands = &operand;
    step.operand_count = 1;
    step.result_name = "region_encoded";
    step.result_ty = ty;
    step.source_position = WN_Get_Linenum(source_definition);
    DSL_CKKS_EXPANSION_GROUP group;
    memset(&group, 0, sizeof(group));
    group.source_static_ordinal = 1;
    group.origin_static_ordinal = 1;
    group.step_count = 1;
    DSL_CKKS_EXPANSION_CONTEXT context;
    memset(&context, 0, sizeof(context));
    context.context_pu_identity_id = identity.id;
    context.origin_owner_pu_st = PU_Info_proc_sym(caller);
    context.origin_source_value_id = source_value_id;
    DSL_CKKS_EXPANSION_REQUEST request;
    memset(&request, 0, sizeof(request));
    request.source_definition = source_definition;
    request.source_value_id = source_value_id;
    request.expected_source_operator = OPR_DSLRELU;
    request.expected_source_version = 2;
    request.groups = &group;
    request.group_count = 1;
    request.steps = &step;
    request.step_count = 1;
    request.contexts = &context;
    request.context_count = 1;
    CKKS_REGION_CHECK
        (DSL_IR_Can_Expand_Native_Value_To_CKKS_Events
             (caller, &request, stderr), "call/REGION preflight");
    UINT32 symbol_count = ST_Table_Size(CURRENT_SYMTAB);
    UINT32 node_count = DSL_IR_Image_Node_Count();
    UINT32 event_count = DSL_CKKS_Event_Image_Count();
    DSL_CKKS_STRTAB_SAVEPOINT strings;
    CKKS_REGION_CHECK(DSL_CKKS_Strtab_Save(&strings),
                      "string savepoint");
    DSL_CKKS_EXPANSION_STEP_RESULT result;
    for (UINT32 stage = 2; stage <= 3; ++stage) {
        memset(&result, 0, sizeof(result));
        DSL_CKKS_Expand_Set_Test_Fault(stage);
        BOOL rejected = !DSL_IR_Expand_Native_Value_To_CKKS_Events
            (caller, &request, NULL, &result);
        DSL_CKKS_Expand_Set_Test_Fault(0);
        DSL_CKKS_STRTAB_SAVEPOINT current_strings;
        CKKS_REGION_CHECK
            (rejected &&
             Find_STID_In_Block(region_body, source_st) ==
                 source_definition &&
             WN_st_idx(WN_kid0(WN_kid(call, 0))) == source_st &&
             WN_st_idx(WN_kid0(WN_kid0(consumer_definition))) ==
                 source_st &&
             DSL_Call_ABI_Image_Find_Argument(call, 0, &argument) &&
             argument.argument_value_id == source_value_id &&
             DSL_Region_Symbol_Use_Count(caller, source_st) == 1 &&
             ST_Table_Size(CURRENT_SYMTAB) == symbol_count &&
             DSL_IR_Image_Node_Count() == node_count &&
             DSL_CKKS_Event_Image_Count() == event_count &&
             DSL_CKKS_Strtab_Save(&current_strings) &&
             current_strings.next_index == strings.next_index &&
             DSL_Region_Verify_PU(caller, stderr) &&
             DSL_Call_ABI_Image_Validate_PU(caller, stderr),
             "call/REGION late-failure rollback");
    }
    CKKS_REGION_CHECK
        (DSL_IR_Expand_Native_Value_To_CKKS_Events
             (caller, &request, stderr, &result),
         "call/REGION commit");
    CKKS_REGION_CHECK
        (Find_STID_In_Block(region_body, source_st) == NULL &&
         Find_STID_In_Block(region_body, result.result_st) != NULL &&
         WN_st_idx(WN_kid0(WN_kid(call, 0))) == result.result_st &&
         DSL_Call_ABI_Image_Find_Argument(call, 0, &argument) &&
         argument.argument_value_id == result.value_id &&
         DSL_Region_Symbol_Use_Count(caller, source_st) == 0 &&
         DSL_Region_Symbol_Use_Count(caller, result.result_st) == 1 &&
         DSL_IR_Image_Validate(stderr) &&
         DSL_CKKS_Event_Image_Validate(stderr),
         "committed call and REGION binding");
    const char *artifact = getenv("OPEN64_DSL_CKKS_REGION_ARTIFACT");
    if (artifact != NULL && artifact[0] != '\0') {
        DSL_BUILDER_MAPPED_IMAGE_REQUEST image_request;
        image_request.path = artifact;
        image_request.flags = 0;
        CKKS_REGION_CHECK
            (DSL_Builder_Finalize_Mapped_Image(&image_request),
             "REGION/call mapped image");
    }
    return 0;
#undef CKKS_REGION_CHECK
}

static unsigned char *
Capture_Runtime_Interface_Image (UINT64 *image_size)
{
    DSL_RUNTIME_INTERFACE_IMAGE_HEADER header;
    DSL_Runtime_Interface_Image_Get_Header(&header);
    UINT64 size = DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE +
        (UINT64)header.value_projection_count *
            DSL_RUNTIME_VALUE_PROJECTION_RECORD_SIZE +
        (UINT64)header.call_projection_count *
            DSL_RUNTIME_CALL_PROJECTION_RECORD_SIZE;
    unsigned char *bytes = new unsigned char[size];
    memcpy(bytes, &header, sizeof(header));
    unsigned char *cursor =
        bytes + DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE;
    for (UINT32 i = 1; i <= header.value_projection_count; ++i) {
        DSL_RUNTIME_VALUE_PROJECTION_RECORD record;
        DSL_Runtime_Interface_Image_Get_Value(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_RUNTIME_VALUE_PROJECTION_RECORD_SIZE;
    }
    for (UINT32 i = 1; i <= header.call_projection_count; ++i) {
        DSL_RUNTIME_CALL_PROJECTION_RECORD record;
        DSL_Runtime_Interface_Image_Get_Call(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_RUNTIME_CALL_PROJECTION_RECORD_SIZE;
    }
    *image_size = size;
    return bytes;
}

static unsigned char *
Capture_Program_Interface_Image (UINT64 *image_size)
{
    DSL_PROGRAM_INTERFACE_IMAGE_HEADER header;
    DSL_Program_Interface_Image_Get_Header(&header);
    UINT64 size = DSL_PROGRAM_INTERFACE_IMAGE_HEADER_SIZE +
        (UINT64)header.retired_formal_count *
            DSL_RETIRED_FORMAL_RECORD_SIZE +
        (UINT64)header.retired_call_argument_count *
            DSL_RETIRED_CALL_ARGUMENT_RECORD_SIZE +
        (UINT64)header.runtime_input_count *
            DSL_RUNTIME_INPUT_RECORD_SIZE +
        (UINT64)header.runtime_input_binding_count *
            DSL_RUNTIME_INPUT_BINDING_RECORD_SIZE +
        (UINT64)header.runtime_input_call_count *
            DSL_RUNTIME_INPUT_CALL_RECORD_SIZE;
    unsigned char *bytes = new unsigned char[size];
    memcpy(bytes, &header, sizeof(header));
    unsigned char *cursor =
        bytes + DSL_PROGRAM_INTERFACE_IMAGE_HEADER_SIZE;
    for (UINT32 i = 1; i <= header.retired_formal_count; ++i) {
        DSL_RETIRED_FORMAL_RECORD record;
        DSL_Program_Interface_Image_Get_Retired_Formal(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_RETIRED_FORMAL_RECORD_SIZE;
    }
    for (UINT32 i = 1; i <= header.retired_call_argument_count; ++i) {
        DSL_RETIRED_CALL_ARGUMENT_RECORD record;
        DSL_Program_Interface_Image_Get_Retired_Call(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_RETIRED_CALL_ARGUMENT_RECORD_SIZE;
    }
    for (UINT32 i = 1; i <= header.runtime_input_count; ++i) {
        DSL_RUNTIME_INPUT_RECORD record;
        DSL_Program_Interface_Image_Get_Runtime_Input(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_RUNTIME_INPUT_RECORD_SIZE;
    }
    for (UINT32 i = 1; i <= header.runtime_input_binding_count; ++i) {
        DSL_RUNTIME_INPUT_BINDING_RECORD record;
        DSL_Program_Interface_Image_Get_Runtime_Binding(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_RUNTIME_INPUT_BINDING_RECORD_SIZE;
    }
    for (UINT32 i = 1; i <= header.runtime_input_call_count; ++i) {
        DSL_RUNTIME_INPUT_CALL_RECORD record;
        DSL_Program_Interface_Image_Get_Runtime_Call(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_RUNTIME_INPUT_CALL_RECORD_SIZE;
    }
    *image_size = size;
    return bytes;
}

static int
Check_Native_To_Standard_Lowering(void)
{
    const char *artifact = getenv("OPEN64_DSL_STANDARD_LOWER_ARTIFACT");
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_PU_SOURCE_IDENTITY identity;
    DSL_BUILDER_EXTERNAL_TENSOR_REFERENCE external_reference;
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_VALUE external[2];
    DSL_BUILDER_VALUE seed;
    DSL_BUILDER_VALUE computed[2];
    DSL_BUILDER_VALUE kids[2];
    DSL_RUNTIME_VALUE_PROJECTION_REQUEST projection_requests[4];
    DSL_RUNTIME_VALUE_PROJECTION_REQUEST ordered_projection_requests[4];
    DSL_RUNTIME_INTERFACE_PLAN runtime_plan;
    DSL_RUNTIME_INPUT_REQUEST inputs[2];
    DSL_RUNTIME_INPUT_BINDING_REQUEST bindings[2];
    DSL_PROGRAM_INTERFACE_PLAN program_plan;
    DSL_PROGRAM_INTERFACE_RESULT interface_result;
    DSL_RUNTIME_VALUE_PROJECTION_RECORD projections[4];
    DSL_RUNTIME_INPUT_RECORD input_records[2];
    DSL_RUNTIME_INPUT_BINDING_RECORD binding_records[2];
    DSL_IR_EXTERNAL_TENSOR_REFERENCE observed_external;
    DSL_IR_NATIVE_VALUE_LOWER_REQUEST requests[5];
    DSL_IR_NATIVE_VALUE_LOWER_RESULT results[5];
    TCON_IDX external_tcon[2];
    TY_IDX tensor_ty[2];
    TY_IDX handle_ty;
    WN *body;
    WN *definitions[5];
    WN *containing_blocks[5];
    WN *standard_block[2];
    WN *handle_definition[2];
    int failed = 0;
#define STANDARD_LOWER_CHECK(condition, message) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "standard lowering check failed: %s\n", \
                    message); \
            failed = 1; \
        } \
    } while (0)

    if (artifact == NULL || artifact[0] == '\0') {
        fprintf(stderr, "standard lowering artifact path is required\n");
        return 1;
    }
    STANDARD_LOWER_CHECK(DSL_Builder_Begin_Program(),
                         "program initialization");
    DSL_Opcode_Register_Common_Substrate();
    memset(&type_core, 0, sizeof(type_core));
    type_core.kind = "tensor";
    type_core.dtype = "float32";
    type_core.rank = 4;
    type_core.logical_shape = "[1,1,2,2]";
    tensor_ty[0] = DSL_Builder_Create_Tensor_Type_Core
                       ("standard_lower_weight", MTYPE_To_TY(MTYPE_F4),
                        &type_core);
    TY_tensor_bind_attribute
        (tensor_ty[0], TY_TENSOR_SCHEMA_LAYOUT, "row_major");
    TY_tensor_bind_attribute
        (tensor_ty[0], TY_TENSOR_SCHEMA_PLACEMENT, "side_file");
    TY_tensor_bind_attribute
        (tensor_ty[0], TY_TENSOR_SCHEMA_MEMORY, "external_data");
    STANDARD_LOWER_CHECK(TY_tensor_seal(tensor_ty[0]),
                         "rank-4 tensor descriptor");
    type_core.rank = 1;
    type_core.logical_shape = "[4]";
    tensor_ty[1] = DSL_Builder_Create_Tensor_Type_Core
                       ("standard_lower_bias", MTYPE_To_TY(MTYPE_F4),
                        &type_core);
    TY_tensor_bind_attribute
        (tensor_ty[1], TY_TENSOR_SCHEMA_LAYOUT, "row_major");
    TY_tensor_bind_attribute
        (tensor_ty[1], TY_TENSOR_SCHEMA_PLACEMENT, "side_file");
    TY_tensor_bind_attribute
        (tensor_ty[1], TY_TENSOR_SCHEMA_MEMORY, "external_data");
    STANDARD_LOWER_CHECK(TY_tensor_seal(tensor_ty[1]),
                         "rank-1 tensor descriptor");
    handle_ty = Create_Runtime_Interface_Handle_TY
                    ("standard_lower_ciphertext_v1");

    pu = DSL_Builder_Create_Minimal_PU("standard_lower_root");
    UINT32 file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    memset(&identity, 0, sizeof(identity));
    identity.canonical_definition_name = "StandardLowerRoot.forward";
    identity.defining_module = "dsl_builder_contract_test";
    identity.defining_file = __FILE__;
    identity.defining_line = __LINE__;
    STANDARD_LOWER_CHECK
        (pu != NULL && file_id != 0 &&
         DSL_Builder_Set_PU_Source_Identity(pu, &identity),
         "root PU identity");
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = __LINE__ + 1;
    position.statement_begin = 1;
    memset(&external_reference, 0, sizeof(external_reference));
    external_reference.storage_format = "safetensors";
    external_reference.side_file = "standard_lower.safetensors";
    external_reference.byte_length = 16;
    external_reference.checksum =
        "123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0";
    external_reference.tensor_key = "weight";
    external[0] = DSL_Builder_Create_External_Tensor_Constant
                      ("standard_weight", tensor_ty[0], &external_reference);
    external_reference.tensor_key = "bias";
    external[1] = DSL_Builder_Create_External_Tensor_Constant
                      ("standard_bias", tensor_ty[1], &external_reference);
    char tcon_text[2][32];
    for (UINT32 i = 0; i < 2; ++i) {
        STANDARD_LOWER_CHECK
            (external[i] != NULL &&
             DSL_Builder_Set_Value_Source_Position(external[i], &position),
             "external source position");
        STANDARD_LOWER_CHECK
            (DSL_IR_Image_Get_External_Tensor_Reference
                 (PU_Info_proc_sym(pu),
                  DSL_Builder_Get_Value_Image_Id(external[i]),
                  &observed_external) &&
             observed_external.tensor_tcon != TCON_IDX_ZERO,
             "builder creates a typed external tensor TCON");
        external_tcon[i] = observed_external.tensor_tcon;
        snprintf(tcon_text[i], sizeof(tcon_text[i]), "%u",
                 (UINT32)external_tcon[i]);
    }
    UINT32 original_node_count = DSL_IR_Image_Node_Count();
    UINT32 original_value_count = DSL_IR_Image_Value_Count();
    UINT32 original_st_count = ST_Table_Size(CURRENT_SYMTAB);
    ST_tensor_bind_metadata
        (DSL_Builder_Get_Value_Result_Symbol(external[0]),
         "tensor_tcon_idx", "not-a-tcon");
    STANDARD_LOWER_CHECK
        (!DSL_IR_Image_Get_External_Tensor_Reference
              (PU_Info_proc_sym(pu),
               DSL_Builder_Get_Value_Image_Id(external[0]),
               &observed_external) &&
         DSL_IR_Image_Node_Count() == original_node_count &&
         DSL_IR_Image_Value_Count() == original_value_count &&
         ST_Table_Size(CURRENT_SYMTAB) == original_st_count,
         "malformed tensor TCON metadata rejects without IR mutation");
    ST_tensor_bind_metadata
        (DSL_Builder_Get_Value_Result_Symbol(external[0]),
         "tensor_tcon_idx", tcon_text[1]);
    STANDARD_LOWER_CHECK
        (!DSL_IR_Image_Get_External_Tensor_Reference
              (PU_Info_proc_sym(pu),
               DSL_Builder_Get_Value_Image_Id(external[0]),
               &observed_external),
         "descriptor-mismatched tensor TCON rejects typed lookup");
    ST_tensor_bind_metadata
        (DSL_Builder_Get_Value_Result_Symbol(external[0]),
         "tensor_tcon_idx", tcon_text[0]);
    STANDARD_LOWER_CHECK
        (DSL_IR_Image_Get_External_Tensor_Reference
             (PU_Info_proc_sym(pu),
              DSL_Builder_Get_Value_Image_Id(external[0]),
              &observed_external) &&
         observed_external.tensor_tcon == external_tcon[0],
         "valid tensor TCON metadata restores typed lookup");
    seed = DSL_Builder_Create_Tensor_Constant
               ("standard_seed", tensor_ty[0], "float32", 4,
                "[1,1,2,2]", "zero_init", "0");
    attribute.name = "attr.broadcast_rule";
    attribute.value = "none";
    kids[0] = seed;
    kids[1] = seed;
    computed[0] = DSL_Builder_Create_Operator
        (DSL_Opcode_Find(DSL_Domain_Find("common"),
                         DSL_OPCODE_COMMON_ADD, 1),
         1, kids, 2, &attribute, 1);
    kids[0] = computed[0];
    kids[1] = seed;
    computed[1] = DSL_Builder_Create_Operator
        (DSL_Opcode_Find(DSL_Domain_Find("common"),
                         DSL_OPCODE_COMMON_ADD, 1),
         1, kids, 2, &attribute, 1);
    STANDARD_LOWER_CHECK
        (seed != NULL && computed[0] != NULL && computed[1] != NULL &&
         DSL_Builder_Set_Value_Source_Position(seed, &position) &&
         DSL_Builder_Set_Value_Source_Position(computed[0], &position) &&
         DSL_Builder_Set_Value_Source_Position(computed[1], &position) &&
         DSL_Builder_Append_PU_Value(pu, external[0]) &&
         DSL_Builder_Append_PU_Value(pu, external[1]) &&
         DSL_Builder_Append_PU_Value(pu, seed) &&
         DSL_Builder_Append_PU_Value(pu, computed[0]) &&
         DSL_Builder_Append_PU_Value(pu, computed[1]) &&
         DSL_Builder_Return_PU_Values(pu, NULL, 0),
         "computed chain construction");
    if (failed)
        return failed;

    memset(projection_requests, 0, sizeof(projection_requests));
    for (UINT32 i = 0; i < 2; ++i) {
        projection_requests[i].owner_pu_st = PU_Info_proc_sym(pu);
        projection_requests[i].source_value_id =
            DSL_Builder_Get_Value_Image_Id(computed[i]);
        projection_requests[i].expected_source_st =
            DSL_Builder_Get_Value_Result_Symbol(computed[i]);
        projection_requests[i].expected_source_ty = tensor_ty[0];
        projection_requests[i].handle_ty = handle_ty;
        projection_requests[i].binding_kind =
            DSL_RUNTIME_BINDING_LOCAL_VALUE;
        projection_requests[i].formal_ordinal =
            DSL_RUNTIME_INTERFACE_INVALID_ORDINAL;
    }
    projection_requests[2].owner_pu_st = PU_Info_proc_sym(pu);
    projection_requests[2].source_value_id =
        DSL_Builder_Get_Value_Image_Id(external[0]);
    projection_requests[2].expected_source_st =
        DSL_Builder_Get_Value_Result_Symbol(external[0]);
    projection_requests[2].expected_source_ty = tensor_ty[0];
    projection_requests[2].handle_ty = handle_ty;
    projection_requests[2].binding_kind = DSL_RUNTIME_BINDING_LOCAL_VALUE;
    projection_requests[2].formal_ordinal =
        DSL_RUNTIME_INTERFACE_INVALID_ORDINAL;
    projection_requests[3].owner_pu_st = PU_Info_proc_sym(pu);
    projection_requests[3].source_value_id =
        DSL_Builder_Get_Value_Image_Id(seed);
    projection_requests[3].expected_source_st =
        DSL_Builder_Get_Value_Result_Symbol(seed);
    projection_requests[3].expected_source_ty = tensor_ty[0];
    projection_requests[3].handle_ty = handle_ty;
    projection_requests[3].binding_kind = DSL_RUNTIME_BINDING_LOCAL_VALUE;
    projection_requests[3].formal_ordinal =
        DSL_RUNTIME_INTERFACE_INVALID_ORDINAL;
    ordered_projection_requests[0] = projection_requests[3];
    ordered_projection_requests[1] = projection_requests[2];
    ordered_projection_requests[2] = projection_requests[0];
    ordered_projection_requests[3] = projection_requests[1];
    memset(&runtime_plan, 0, sizeof(runtime_plan));
    runtime_plan.values = ordered_projection_requests;
    runtime_plan.value_count = 4;
    memset(inputs, 0, sizeof(inputs));
    memset(bindings, 0, sizeof(bindings));
    for (UINT32 i = 0; i < 2; ++i) {
        inputs[i].input_kind =
            DSL_RUNTIME_INPUT_SOURCE_EXTERNAL_TENSOR;
        inputs[i].source_owner_pu_st = PU_Info_proc_sym(pu);
        inputs[i].source_value_id =
            DSL_Builder_Get_Value_Image_Id(external[i]);
        inputs[i].source_ty = tensor_ty[i];
        inputs[i].source_tcon = external_tcon[i];
        inputs[i].stable_role = i == 0 ?
            "fhe.standard.weight" : "fhe.standard.bias";
        inputs[i].handle_ty = handle_ty;
        bindings[i].owner_pu_st = PU_Info_proc_sym(pu);
        bindings[i].runtime_input_index = i;
        bindings[i].handle_ty = handle_ty;
        bindings[i].binding_kind =
            DSL_RUNTIME_INPUT_BINDING_ROOT_PROMOTED_SOURCE;
        bindings[i].semantic_role = inputs[i].stable_role;
        bindings[i].source_position =
            ST_Srcpos(St_Table[DSL_Builder_Get_Value_Result_Symbol
                (external[i])]);
    }
    memset(&program_plan, 0, sizeof(program_plan));
    program_plan.runtime_inputs = inputs;
    program_plan.runtime_input_count = 2;
    program_plan.runtime_input_bindings = bindings;
    program_plan.runtime_input_binding_count = 2;
    DSL_Program_Interface_Result_Init(&interface_result);
    STANDARD_LOWER_CHECK(DSL_Builder_Select_PU(pu),
                         "select projected program unit");
    TY_IDX saved_void_ty = MTYPE_To_TY(MTYPE_V);
    UINT32 before_ty_count = TY_Table_Size();
    UINT32 before_tylist_count = TYLIST_Table_Size();
    WN *before_entry = PU_Info_tree_ptr(pu);
    MTYPE_To_TY(MTYPE_V) = TY_IDX_ZERO;
    BOOL uninitialized_accepted = DSL_Program_Interface_Apply_PU
        (pu, &program_plan, &runtime_plan, NULL, &interface_result);
    MTYPE_To_TY(MTYPE_V) = saved_void_ty;
    STANDARD_LOWER_CHECK
        (saved_void_ty != TY_IDX_ZERO && !uninitialized_accepted &&
         TY_Table_Size() == before_ty_count &&
         TYLIST_Table_Size() == before_tylist_count &&
         PU_Info_tree_ptr(pu) == before_entry &&
         DSL_Program_Interface_Image_Runtime_Input_Count() == 0,
         "uninitialized predefined void type rejects before mutation");
    STANDARD_LOWER_CHECK
        (DSL_Program_Interface_Plan_Validate
             (&program_plan, &runtime_plan, stderr) &&
         DSL_Builder_Select_PU(pu) &&
         DSL_Program_Interface_Apply_PU
             (pu, &program_plan, &runtime_plan, stderr,
              &interface_result),
         "program/runtime interface projection");
    if (failed)
        return failed;

    for (UINT32 i = 0; i < 2; ++i) {
        STANDARD_LOWER_CHECK
            (DSL_Runtime_Interface_Image_Find_Value
                 (PU_Info_proc_sym(pu),
                  projection_requests[i].source_value_id,
                  &projections[i]),
             "computed runtime projection");
        UINT32 input_count = 0;
        UINT32 binding_count = 0;
        for (UINT32 input_id = 1;
             input_id <=
                DSL_Program_Interface_Image_Runtime_Input_Count();
             ++input_id) {
            DSL_RUNTIME_INPUT_RECORD current;
            if (DSL_Program_Interface_Image_Get_Runtime_Input
                    (input_id, &current) &&
                current.source_value_id == inputs[i].source_value_id) {
                input_records[i] = current;
                ++input_count;
            }
        }
        for (UINT32 binding_id = 1;
             binding_id <=
                DSL_Program_Interface_Image_Runtime_Binding_Count();
             ++binding_id) {
            DSL_RUNTIME_INPUT_BINDING_RECORD current;
            if (DSL_Program_Interface_Image_Get_Runtime_Binding
                    (binding_id, &current) && input_count == 1 &&
                current.runtime_input_id == input_records[i].id &&
                current.binding_kind ==
                    DSL_RUNTIME_INPUT_BINDING_ROOT_PROMOTED_SOURCE) {
                binding_records[i] = current;
                ++binding_count;
            }
        }
        STANDARD_LOWER_CHECK(input_count == 1 && binding_count == 1,
                             "promoted source relation");
    }
    STANDARD_LOWER_CHECK
        (DSL_Runtime_Interface_Image_Find_Value
             (PU_Info_proc_sym(pu), projection_requests[2].source_value_id,
              &projections[2]) &&
         projections[2].handle_st != binding_records[0].handle_st,
         "promoted source retains a separate call projection");
    STANDARD_LOWER_CHECK
        (DSL_Runtime_Interface_Image_Find_Value
             (PU_Info_proc_sym(pu), projection_requests[3].source_value_id,
              &projections[3]) &&
         projections[3].binding_kind == DSL_RUNTIME_BINDING_LOCAL_VALUE,
         "unused seed retains a local projection row");
    if (failed)
        return failed;

    body = WN_func_body(PU_Info_tree_ptr(pu));
    memset(containing_blocks, 0, sizeof(containing_blocks));
    definitions[0] = Find_STID_And_Block
                         (body, projection_requests[0].expected_source_st,
                          &containing_blocks[0]);
    definitions[1] = Find_STID_And_Block
                         (body, projection_requests[1].expected_source_st,
                          &containing_blocks[1]);
    definitions[2] = Find_STID_And_Block
                         (body,
                          DSL_Builder_Get_Value_Result_Symbol(external[0]),
                          &containing_blocks[2]);
    definitions[3] = Find_STID_And_Block
                         (body,
                          DSL_Builder_Get_Value_Result_Symbol(external[1]),
                          &containing_blocks[3]);
    definitions[4] = Find_STID_And_Block
                         (body, DSL_Builder_Get_Value_Result_Symbol(seed),
                          &containing_blocks[4]);
    STANDARD_LOWER_CHECK
        (definitions[0] != NULL && definitions[1] != NULL &&
         definitions[2] != NULL && definitions[3] != NULL &&
         definitions[4] != NULL,
         "native definitions");
    if (failed) {
        fprintf(stderr, "definition presence: computed0=%d computed1=%d "
                "weight=%d bias=%d\n", definitions[0] != NULL,
                definitions[1] != NULL, definitions[2] != NULL,
                definitions[3] != NULL);
        return failed;
    }
    DSL_REGION result_region =
        DSL_Region_Create(pu, NULL, "cnn.basic_block", 1);
    STANDARD_LOWER_CHECK
        (result_region != NULL &&
         DSL_Region_Declare_Symbol
             (result_region,
              projection_requests[1].expected_source_st,
              DSL_REGION_VALUE_OUTPUT | DSL_REGION_VALUE_RESULT,
              0, DSL_REGION_INTERFACE_FLAG_NONE) &&
         DSL_Region_Set_Source_Position
             (result_region, WN_Get_Linenum(definitions[1])),
         "computed result REGION interface");
    if (failed)
        return failed;
    WN_EXTRACT_FromBlock(containing_blocks[1], definitions[1]);
    STANDARD_LOWER_CHECK
        (DSL_Region_Append_Statement(result_region, definitions[1]) &&
         DSL_Region_Append_To_PU(result_region) &&
         DSL_Region_Verify_PU(pu, stderr),
         "computed result is owned by a REGION");
    containing_blocks[1] = WN_region_body(DSL_Region_WN(result_region));
    if (failed)
        return failed;

    WN *native_expressions[2] = {
        WN_kid0(definitions[0]), WN_kid0(definitions[1])
    };
    WN *saved_operands[4];
    WN *projected_operands[4];
    const UINT32 projected_indices[4] = { 3, 3, 0, 3 };
    for (UINT32 i = 0; i < 4; ++i) {
        WN *expression = native_expressions[i / 2];
        UINT32 ordinal = i % 2;
        DSL_RUNTIME_VALUE_PROJECTION_RECORD &projection =
            projections[projected_indices[i]];
        saved_operands[i] = WN_kid(expression, ordinal);
        projected_operands[i] = WN_CreateLdid
            (OPR_LDID, Pointer_Mtype, Pointer_Mtype, 0,
             projection.handle_st, projection.handle_ty);
        WN_kid(expression, ordinal) = projected_operands[i];
    }
    STANDARD_LOWER_CHECK
        (DSL_Gatekeeper_Verify_PU_Mode
             (pu, DSL_GATEKEEPER_PROJECTED, stderr, NULL),
         "committed projected-stage gate accepts exact operand handles");
    ST_IDX saved_projected_st = WN_st_idx(projected_operands[0]);
    WN_st_idx(projected_operands[0]) = projections[0].handle_st;
    STANDARD_LOWER_CHECK
        (!DSL_Gatekeeper_Verify_PU_Mode
              (pu, DSL_GATEKEEPER_PROJECTED, NULL, NULL),
         "projected-stage gate rejects a mismatched operand handle");
    WN_st_idx(projected_operands[0]) = saved_projected_st;
    for (UINT32 i = 0; i < 4; ++i) {
        WN_kid(native_expressions[i / 2], i % 2) = saved_operands[i];
        WN_DELETE_Tree(projected_operands[i]);
    }
    STANDARD_LOWER_CHECK
        (DSL_Gatekeeper_Verify_PU_Mode
             (pu, DSL_GATEKEEPER_PROJECTED, stderr, NULL),
         "committed projected-stage gate accepts canonical native kids");
    ST_IDX saved_canonical_st = WN_st_idx(saved_operands[0]);
    WN_st_idx(saved_operands[0]) = WN_st_idx(saved_operands[2]);
    STANDARD_LOWER_CHECK
        (!DSL_Gatekeeper_Verify_PU_Mode
              (pu, DSL_GATEKEEPER_PROJECTED, NULL, NULL),
         "projected-stage gate rejects a mismatched canonical kid");
    WN_st_idx(saved_operands[0]) = saved_canonical_st;
    if (failed)
        return failed;
    for (UINT32 i = 0; i < 2; ++i) {
        standard_block[i] = WN_CreateBlock();
        WN *value = i == 0 ?
            WN_Intconst(Pointer_Mtype, 0) :
            WN_CreateLdid
                (OPR_LDID, Pointer_Mtype, Pointer_Mtype, 0,
                 projections[0].handle_st, projections[0].handle_ty);
        handle_definition[i] = WN_CreateStid
            (OPR_STID, MTYPE_V, Pointer_Mtype, 0,
             projections[i].handle_st, projections[i].handle_ty, value);
        WN_Set_Linenum
            (handle_definition[i], WN_Get_Linenum(definitions[i]));
        WN_INSERT_BlockLast(standard_block[i], handle_definition[i]);
    }

    memset(requests, 0, sizeof(requests));
    const UINT32 request_order[5] = { 1, 3, 0, 4, 2 };
    for (UINT32 request_index = 0; request_index < 5; ++request_index) {
        UINT32 source_index = request_order[request_index];
        DSL_IR_NATIVE_VALUE_LOWER_REQUEST &request =
            requests[request_index];
        request.native_definition = definitions[source_index];
        if (source_index < 2) {
            request.source_value_id =
                projection_requests[source_index].source_value_id;
            request.expected_operator = OPR_DSLADD;
            request.expected_version = 1;
            request.mode =
                DSL_IR_NATIVE_LOWER_COMPUTED_STANDARD_BLOCK;
            request.relation.relation_kind =
                DSL_IR_LOWER_RELATION_RUNTIME_VALUE_PROJECTION;
            request.relation.value_projection_id =
                projections[source_index].id;
            request.standard_block = standard_block[source_index];
        } else if (source_index < 4) {
            UINT32 external_index = source_index - 2;
            request.source_value_id =
                DSL_Builder_Get_Value_Image_Id(external[external_index]);
            request.expected_operator = OPR_DSLTENSORCONST;
            request.expected_version = 1;
            request.mode =
                DSL_IR_NATIVE_LOWER_PROMOTED_SOURCE_ELISION;
            request.relation.relation_kind =
                DSL_IR_LOWER_RELATION_ROOT_PROMOTED_INPUT;
            request.relation.runtime_input_id =
                input_records[external_index].id;
            request.relation.runtime_binding_id =
                binding_records[external_index].id;
        } else {
            request.source_value_id =
                DSL_Builder_Get_Value_Image_Id(seed);
            request.expected_operator = OPR_DSLTENSORCONST;
            request.expected_version = 1;
            request.mode =
                DSL_IR_NATIVE_LOWER_VERIFIED_DEAD_SOURCE_ELISION;
            request.relation.relation_kind =
                DSL_IR_LOWER_RELATION_VERIFIED_DEAD_SOURCE;
        }
    }

#define STANDARD_LOWER_EXPECT_REJECT(request_array, count, message) \
    STANDARD_LOWER_CHECK \
        (!DSL_IR_Lower_Native_Values_To_Standard_Blocks \
              (pu, request_array, count, NULL, results) && \
         Find_STID_And_Block \
             (body, projection_requests[0].expected_source_st, NULL) == \
                definitions[0] && \
         Find_STID_And_Block \
             (body, projection_requests[1].expected_source_st, NULL) == \
                definitions[1], \
         message)

    DSL_IR_NATIVE_VALUE_LOWER_REQUEST malformed[5];
    memcpy(malformed, requests, sizeof(malformed));
    malformed[0].expected_version = 2;
    STANDARD_LOWER_EXPECT_REJECT
        (malformed, 5, "wrong logical version rejects without mutation");

    memcpy(malformed, requests, sizeof(malformed));
    malformed[0].relation.value_projection_id = projections[0].id;
    STANDARD_LOWER_EXPECT_REJECT
        (malformed, 5, "wrong runtime projection rejects without mutation");

    memcpy(malformed, requests, sizeof(malformed));
    malformed[1] = malformed[0];
    STANDARD_LOWER_EXPECT_REJECT
        (malformed, 5, "duplicate member rejects without mutation");

    memcpy(malformed, requests, sizeof(malformed));
    malformed[2].standard_block = malformed[0].standard_block;
    STANDARD_LOWER_EXPECT_REJECT
        (malformed, 5, "duplicate standard block rejects without mutation");

    STANDARD_LOWER_CHECK
        (!DSL_IR_Lower_Native_Values_To_Standard_Blocks
              (NULL, requests, 5, NULL, results) &&
         Find_STID_And_Block
             (body, projection_requests[0].expected_source_st, NULL) ==
                definitions[0],
         "wrong owner rejects without mutation");

    ST_IDX saved_handle_st = WN_st_idx(handle_definition[0]);
    WN_st_idx(handle_definition[0]) = projections[1].handle_st;
    STANDARD_LOWER_EXPECT_REJECT
        (requests, 5, "wrong result handle rejects without mutation");
    WN_st_idx(handle_definition[0]) = saved_handle_st;

    SRCPOS saved_handle_position = WN_Get_Linenum(handle_definition[0]);
    WN_Set_Linenum(handle_definition[0], 0);
    STANDARD_LOWER_EXPECT_REJECT
        (requests, 5, "missing result source position rejects");
    WN_Set_Linenum(handle_definition[0], saved_handle_position);

    WN *trailing_statement = WN_CreateEval(WN_Intconst(MTYPE_I4, 0));
    WN_Set_Linenum(trailing_statement, saved_handle_position);
    WN_INSERT_BlockLast(standard_block[0], trailing_statement);
    STANDARD_LOWER_EXPECT_REJECT
        (requests, 5, "nonfinal result handle rejects without mutation");
    WN_EXTRACT_FromBlock(standard_block[0], trailing_statement);
    WN_DELETE_Tree(trailing_statement);

    TY_IDX source_pointer_ty = Make_Pointer_Type(tensor_ty[0]);
    WN *address_use = WN_CreateEval
        (WN_CreateLda
             (OPR_LDA, Pointer_Mtype, MTYPE_V, 0, source_pointer_ty,
              projection_requests[0].expected_source_st));
    WN_INSERT_BlockAfter(containing_blocks[0], definitions[0], address_use);
    STANDARD_LOWER_EXPECT_REJECT
        (requests, 5, "address-taken source rejects without mutation");
    WN_EXTRACT_FromBlock(containing_blocks[0], address_use);
    WN_DELETE_Tree(address_use);

    WN *dead_address_use = WN_CreateEval
        (WN_CreateLda
             (OPR_LDA, Pointer_Mtype, MTYPE_V, 0, source_pointer_ty,
              DSL_Builder_Get_Value_Result_Symbol(seed)));
    WN_INSERT_BlockAfter
        (containing_blocks[4], definitions[4], dead_address_use);
    STANDARD_LOWER_EXPECT_REJECT
        (requests, 5, "dead source address escape rejects without mutation");
    WN_EXTRACT_FromBlock(containing_blocks[4], dead_address_use);
    WN_DELETE_Tree(dead_address_use);

    WN *dead_projection_use = WN_CreateEval
        (WN_CreateLdid
             (OPR_LDID, Pointer_Mtype, Pointer_Mtype, 0,
              projections[3].handle_st, projections[3].handle_ty));
    WN_INSERT_BlockAfter
        (containing_blocks[4], definitions[4], dead_projection_use);
    STANDARD_LOWER_EXPECT_REJECT
        (requests, 5, "dead projection use rejects without mutation");
    WN_EXTRACT_FromBlock(containing_blocks[4], dead_projection_use);
    WN_DELETE_Tree(dead_projection_use);

    memcpy(malformed, requests, sizeof(malformed));
    malformed[3].relation.relation_kind =
        DSL_IR_LOWER_RELATION_ROOT_PROMOTED_INPUT;
    STANDARD_LOWER_EXPECT_REJECT
        (malformed, 5, "dead source cannot claim a runtime relation");

    DSL_IR_NATIVE_VALUE_LOWER_REQUEST partial = requests[2];
    STANDARD_LOWER_CHECK
        (!DSL_IR_Lower_Native_Values_To_Standard_Blocks
              (pu, &partial, 1, NULL, results) &&
         Find_STID_And_Block
             (body, projection_requests[0].expected_source_st, NULL) ==
                definitions[0] &&
         Find_STID_And_Block
             (body, projection_requests[1].expected_source_st, NULL) ==
                definitions[1],
         "partial chain rejects without mutation");
    const char *large_batch_env =
        getenv("OPEN64_DSL_STANDARD_LOWER_LARGE_BATCH");
    UINT32 extra_count = large_batch_env == NULL ? 0 :
        (UINT32)atoi(large_batch_env);
    STANDARD_LOWER_CHECK(extra_count <= 1024,
                         "large batch size is bounded");
    if (failed)
        return failed;
    std::vector<DSL_IR_NATIVE_VALUE_LOWER_REQUEST> batch_requests
        (5 + extra_count);
    std::vector<DSL_IR_NATIVE_VALUE_LOWER_RESULT> batch_results
        (5 + extra_count);
    memcpy(&batch_requests[0], requests, sizeof(requests));
    if (extra_count != 0) {
        WN *return_statement = NULL;
        for (WN *stmt = WN_first(body); stmt != NULL;
             stmt = WN_next(stmt)) {
            if (WN_operator(stmt) == OPR_RETURN) {
                return_statement = stmt;
                break;
            }
        }
        STANDARD_LOWER_CHECK
            (return_statement != NULL &&
             DSL_Builder_Select_PU(pu),
             "large batch return boundary");
        if (failed)
            return failed;
        for (UINT32 i = 0; i < extra_count; ++i) {
            char name[64];
            snprintf(name, sizeof(name), "standard_dead_%u", i);
            DSL_BUILDER_VALUE dead = DSL_Builder_Create_Tensor_Constant
                (name, tensor_ty[0], "float32", 4, "[1,1,2,2]",
                 "zero_init", "0");
            STANDARD_LOWER_CHECK
                (dead != NULL &&
                 DSL_Builder_Set_Value_Source_Position(dead, &position) &&
                 DSL_Builder_Append_PU_Value(pu, dead),
                 "large batch dead constant construction");
            if (failed)
                break;
            DSL_IR_NATIVE_VALUE_LOWER_REQUEST &request =
                batch_requests[5 + i];
            memset(&request, 0, sizeof(request));
            request.native_definition = Find_STID_And_Block
                (body, DSL_Builder_Get_Value_Result_Symbol(dead), NULL);
            request.source_value_id =
                DSL_Builder_Get_Value_Image_Id(dead);
            request.expected_operator = OPR_DSLTENSORCONST;
            request.expected_version = 1;
            request.mode =
                DSL_IR_NATIVE_LOWER_VERIFIED_DEAD_SOURCE_ELISION;
            request.relation.relation_kind =
                DSL_IR_LOWER_RELATION_VERIFIED_DEAD_SOURCE;
            STANDARD_LOWER_CHECK(request.native_definition != NULL,
                                 "large batch native definition");
            if (request.native_definition != NULL) {
                WN_EXTRACT_FromBlock(body, request.native_definition);
                WN_INSERT_BlockBefore
                    (body, return_statement, request.native_definition);
            }
        }
        if (failed)
            return failed;

        UINT32 node_count = DSL_IR_Image_Node_Count();
        UINT32 value_count = DSL_IR_Image_Value_Count();
        batch_requests.back().expected_version = 2;
        STANDARD_LOWER_CHECK
            (!DSL_IR_Lower_Native_Values_To_Standard_Blocks
                 (pu, &batch_requests[0], batch_requests.size(), NULL,
                  &batch_results[0]) &&
             DSL_IR_Image_Node_Count() == node_count &&
             DSL_IR_Image_Value_Count() == value_count &&
             Find_STID_And_Block
                 (body, projection_requests[0].expected_source_st,
                  NULL) == definitions[0] &&
             Find_STID_And_Block
                 (body, WN_st_idx(batch_requests.back().native_definition),
                  NULL) == batch_requests.back().native_definition,
             "large mixed batch rejects atomically at final request");
        std::set<const WN *> attached_definitions;
        for (WN *stmt = WN_first(body); stmt != NULL;
             stmt = WN_next(stmt))
            attached_definitions.insert(stmt);
        for (UINT32 i = 5; i < batch_requests.size(); ++i) {
            DSL_IR_VALUE_RECORD value;
            DSL_IR_NODE_RECORD node;
            STANDARD_LOWER_CHECK
                (attached_definitions.find
                     (batch_requests[i].native_definition) !=
                         attached_definitions.end() &&
                 DSL_IR_Image_Get_Value
                     (batch_requests[i].source_value_id, &value) &&
                 DSL_IR_Image_Get_Node(value.producer_node_id, &node) &&
                 value.flags == DSL_IR_VALUE_FLAG_NONE &&
                 node.flags == DSL_IR_NODE_FLAG_NONE,
                 "large batch rollback preserves every member");
        }
        batch_requests.back().expected_version = 1;
    }
    STANDARD_LOWER_CHECK
         (DSL_IR_Lower_Native_Values_To_Standard_Blocks
             (pu, &batch_requests[0], batch_requests.size(), stderr,
              &batch_results[0]) &&
         DSL_IR_Image_Validate(stderr) &&
         DSL_IR_Image_Validate_Lowered_Relations(stderr) &&
         DSL_Program_Interface_Validate_Lowered_PU(pu, stderr) &&
         DSL_Region_Verify_PU(pu, stderr) &&
         DSL_Call_ABI_Image_Validate_PU(pu, stderr) &&
         DSL_PU_Interface_Image_Validate_PU(pu, stderr) &&
         DSL_Gatekeeper_Verify_Program
             (pu, stderr, NULL),
         "atomic standard lowering transaction");
    memcpy(results, &batch_results[0], sizeof(results));
    for (UINT32 i = 5; i < batch_requests.size(); ++i) {
        DSL_IR_NODE_RECORD node;
        DSL_IR_VALUE_RECORD value;
        STANDARD_LOWER_CHECK
            (DSL_IR_Image_Get_Value
                 (batch_requests[i].source_value_id, &value) &&
             DSL_IR_Image_Get_Node(value.producer_node_id, &node) &&
             (value.flags & DSL_IR_VALUE_FLAG_DEAD_ELIDED) != 0 &&
             (node.flags & DSL_IR_NODE_FLAG_DEAD_ELIDED) != 0 &&
             batch_results[i].mode ==
                 DSL_IR_NATIVE_LOWER_VERIFIED_DEAD_SOURCE_ELISION,
             "large batch dead constant evidence");
    }
    for (UINT32 i = 0; i < 5; ++i) {
        UINT32 source_index = request_order[i];
        ST_IDX source_st = source_index < 2 ?
            projection_requests[source_index].expected_source_st :
            source_index < 4 ?
                DSL_Builder_Get_Value_Result_Symbol
                    (external[source_index - 2]) :
                DSL_Builder_Get_Value_Result_Symbol(seed);
        STANDARD_LOWER_CHECK
            (results[i].source_value_id == requests[i].source_value_id &&
             results[i].relation_kind ==
                requests[i].relation.relation_kind &&
             Find_STID_And_Block(body, source_st, NULL) == NULL,
             "lowering result evidence");
    }
    WN *promoted_copy = Find_STID_And_Block
        (body, projections[2].handle_st, NULL);
    STANDARD_LOWER_CHECK
        (promoted_copy != NULL &&
         WN_operator(WN_kid0(promoted_copy)) == OPR_LDID &&
         WN_st_idx(WN_kid0(promoted_copy)) ==
             binding_records[0].handle_st &&
         results[4].value_projection_id == projections[2].id &&
         results[3].mode ==
             DSL_IR_NATIVE_LOWER_VERIFIED_DEAD_SOURCE_ELISION &&
         DSL_Region_Symbol_Use_Count
             (pu, projection_requests[1].expected_source_st) == 0 &&
         DSL_Region_Symbol_Use_Count
             (pu, projections[1].handle_st) == 1,
         "promoted, dead, and REGION result evidence");
    WN *copy_next = WN_next(promoted_copy);
    WN_EXTRACT_FromBlock(body, promoted_copy);
    STANDARD_LOWER_CHECK
        (!DSL_Program_Interface_Validate_Lowered_PU(pu, NULL),
         "missing promoted call projection copy rejects");
    if (copy_next != NULL)
        WN_INSERT_BlockBefore(body, copy_next, promoted_copy);
    else
        WN_INSERT_BlockLast(body, promoted_copy);
    STANDARD_LOWER_CHECK
        (DSL_Program_Interface_Validate_Lowered_PU(pu, stderr),
         "restored promoted call projection copy validates");

    UINT64 runtime_image_size = 0;
    UINT64 program_image_size = 0;
    unsigned char *runtime_image =
        Capture_Runtime_Interface_Image(&runtime_image_size);
    unsigned char *program_image =
        Capture_Program_Interface_Image(&program_image_size);
    DSL_RUNTIME_INTERFACE_IMAGE_HEADER *runtime_header =
        (DSL_RUNTIME_INTERFACE_IMAGE_HEADER *)runtime_image;
    DSL_PROGRAM_INTERFACE_IMAGE_HEADER *program_header =
        (DSL_PROGRAM_INTERFACE_IMAGE_HEADER *)program_image;
    UINT32 saved_projection_count = runtime_header->value_projection_count;
    UINT32 saved_binding_count =
        program_header->runtime_input_binding_count;
    STANDARD_LOWER_CHECK(saved_projection_count == 4 &&
                         saved_binding_count == 2,
                         "mapped relation fixture census");

    UINT64 dsl_image_size = 0;
    unsigned char *dsl_image = Capture_DSL_IR_Image(&dsl_image_size);
    DSL_IR_IMAGE_HEADER *dsl_header =
        (DSL_IR_IMAGE_HEADER *)dsl_image;
    DSL_IR_OPCODE_DESCRIPTOR_RECORD *dsl_descriptors =
        (DSL_IR_OPCODE_DESCRIPTOR_RECORD *)
            (dsl_image + DSL_IR_IMAGE_HEADER_SIZE);
    DSL_IR_NODE_RECORD *dsl_nodes = (DSL_IR_NODE_RECORD *)
        ((unsigned char *)dsl_descriptors +
         (UINT64)dsl_header->opcode_descriptor_count *
             DSL_IR_OPCODE_DESCRIPTOR_RECORD_SIZE);
    DSL_IR_ATTRIBUTE_RECORD *dsl_attributes =
        (DSL_IR_ATTRIBUTE_RECORD *)
            ((unsigned char *)dsl_nodes +
             (UINT64)dsl_header->node_count * DSL_IR_NODE_RECORD_SIZE);
    DSL_IR_VALUE_RECORD *dsl_values = (DSL_IR_VALUE_RECORD *)
        ((unsigned char *)dsl_attributes +
         (UINT64)dsl_header->attribute_count *
             DSL_IR_ATTRIBUTE_RECORD_SIZE);
    DSL_IR_VALUE_RECORD &mapped_value =
        dsl_values[requests[0].source_value_id - 1];
    DSL_IR_NODE_RECORD &mapped_node =
        dsl_nodes[mapped_value.producer_node_id - 1];
    DSL_IR_OPCODE_DESCRIPTOR_RECORD &mapped_descriptor =
        dsl_descriptors[mapped_node.opcode_descriptor_id - 1];
    UINT32 saved_value_flags = mapped_value.flags;
    UINT32 saved_node_flags = mapped_node.flags;
    UINT32 saved_effect_model = mapped_descriptor.effect_model;
    DSL_IR_VALUE_RECORD installed_value;

    mapped_value.flags = DSL_IR_VALUE_FLAG_NONE;
    STANDARD_LOWER_CHECK
        (!DSL_IR_Image_Load_Mapped(dsl_image, dsl_image_size, NULL) &&
         DSL_IR_Image_Get_Value
             (requests[0].source_value_id, &installed_value) &&
         installed_value.flags == DSL_IR_VALUE_FLAG_LOWERED,
         "mapped lowered node/value mismatch rejects without mutation");
    mapped_value.flags = saved_value_flags;
    mapped_node.flags = DSL_IR_NODE_FLAG_LOWERED |
                        DSL_IR_NODE_FLAG_RETIRED;
    STANDARD_LOWER_CHECK
        (!DSL_IR_Image_Load_Mapped(dsl_image, dsl_image_size, NULL),
         "mapped lowered/retired collision rejects");
    mapped_node.flags = saved_node_flags;
    mapped_descriptor.effect_model = DSL_EFFECT_MODEL_RUNTIME_EFFECT;
    STANDARD_LOWER_CHECK
        (!DSL_IR_Image_Load_Mapped(dsl_image, dsl_image_size, NULL),
         "mapped effectful lowered node rejects");
    mapped_descriptor.effect_model = saved_effect_model;
    DSL_IR_VALUE_RECORD &mapped_dead_value =
        dsl_values[requests[3].source_value_id - 1];
    DSL_IR_NODE_RECORD &mapped_dead_node =
        dsl_nodes[mapped_dead_value.producer_node_id - 1];
    mapped_dead_value.flags = DSL_IR_VALUE_FLAG_NONE;
    STANDARD_LOWER_CHECK
        (!DSL_IR_Image_Load_Mapped(dsl_image, dsl_image_size, NULL),
         "mapped dead-elided node/value mismatch rejects");
    mapped_dead_value.flags = DSL_IR_VALUE_FLAG_DEAD_ELIDED;
    mapped_dead_node.flags = DSL_IR_NODE_FLAG_LOWERED;
    STANDARD_LOWER_CHECK
        (!DSL_IR_Image_Load_Mapped(dsl_image, dsl_image_size, NULL),
         "mapped dead source cannot claim runtime lowering");
    mapped_dead_node.flags = DSL_IR_NODE_FLAG_DEAD_ELIDED;
    delete [] dsl_image;

    DSL_RUNTIME_VALUE_PROJECTION_RECORD *mapped_projections =
        (DSL_RUNTIME_VALUE_PROJECTION_RECORD *)
            (runtime_image + DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE);
    UINT32 saved_dead_binding_kind = mapped_projections[0].binding_kind;
    mapped_projections[0].binding_kind =
        DSL_RUNTIME_BINDING_INPUT_FORMAL;
    STANDARD_LOWER_CHECK
        (!DSL_Program_Runtime_Interface_Images_Load_Mapped
              (program_image, program_image_size,
               runtime_image, runtime_image_size, NULL) &&
         DSL_Runtime_Interface_Image_Value_Count() == 4,
         "dead projection cannot become a mapped formal");
    mapped_projections[0].binding_kind = saved_dead_binding_kind;

    runtime_header->value_projection_count = 1;
    UINT64 short_runtime_size = DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE +
        DSL_RUNTIME_VALUE_PROJECTION_RECORD_SIZE;
    STANDARD_LOWER_CHECK
        (!DSL_Program_Runtime_Interface_Images_Load_Mapped
              (program_image, program_image_size,
               runtime_image, short_runtime_size, NULL) &&
         DSL_Runtime_Interface_Image_Value_Count() == 4 &&
         DSL_Program_Interface_Image_Runtime_Binding_Count() == 2,
         "missing lowered projection rejects paired load atomically");
    runtime_header->value_projection_count = saved_projection_count;
    program_header->runtime_input_binding_count = 1;
    UINT64 short_program_size = program_image_size -
        DSL_RUNTIME_INPUT_BINDING_RECORD_SIZE;
    STANDARD_LOWER_CHECK
        (!DSL_Program_Runtime_Interface_Images_Load_Mapped
              (program_image, short_program_size,
               runtime_image, runtime_image_size, NULL) &&
         DSL_Runtime_Interface_Image_Value_Count() == 4 &&
         DSL_Program_Interface_Image_Runtime_Binding_Count() == 2,
         "missing promoted binding rejects paired load atomically");
    program_header->runtime_input_binding_count = saved_binding_count;
    STANDARD_LOWER_CHECK
        (DSL_Program_Runtime_Interface_Images_Load_Mapped
             (program_image, program_image_size,
              runtime_image, runtime_image_size, stderr) &&
         DSL_IR_Image_Validate_Lowered_Relations(stderr),
         "valid lowered relation pair reloads");
    delete [] program_image;
    delete [] runtime_image;

    (void) unlink(artifact);
    STANDARD_LOWER_CHECK
        (Write_Runtime_Interface_Artifact(artifact, pu, NULL) &&
         access(artifact, F_OK) == 0,
         "mapped-image finalization");
    if (!failed)
        printf("DSL native-to-standard lowering contract passed\n");
#undef STANDARD_LOWER_EXPECT_REJECT
#undef STANDARD_LOWER_CHECK
    return failed;
}

/*
 * Exercise the generic grouped service with two pure three-value chains.
 * The first request is intentionally out of member order: only the physical
 * graph and exact owner/value records determine the transaction order.
 */
static int
Check_Grouped_Native_Lowering(void)
{
#define GROUP_LOWER_CHECK(condition, stage) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "grouped lowering failed: %s\n", stage); \
            return 1; \
        } \
    } while (0)
    const char *artifact = getenv("OPEN64_DSL_GROUP_LOWER_ARTIFACT");
    const char *terminal_artifact =
        getenv("OPEN64_DSL_GROUP_LOWER_TERMINAL_ARTIFACT");
    const char *negative_case =
        getenv("OPEN64_DSL_GROUP_LOWER_NEGATIVE_CASE");
    BOOL root_view = getenv("OPEN64_DSL_GROUP_LOWER_ROOT_VIEW") != NULL;
    BOOL root_alias = root_view ||
        getenv("OPEN64_DSL_GROUP_LOWER_ROOT_ALIAS") != NULL;
    const char *alias_negative =
        getenv("OPEN64_DSL_GROUP_LOWER_ROOT_ALIAS_NEGATIVE");
    GROUP_LOWER_CHECK(artifact != NULL && artifact[0] != '\0' &&
                      DSL_Builder_Begin_Program(),
                      "artifact and program initialization");
    DSL_Opcode_Register_Common_Substrate();
    DSL_BUILDER_TENSOR_TYPE_CORE core;
    memset(&core, 0, sizeof(core));
    core.kind = "tensor";
    core.dtype = "float32";
    core.rank = 2;
    core.logical_shape = "[2,2]";
    TY_IDX tensor_ty = TY_IDX_ZERO;
    TY_IDX view_ty = TY_IDX_ZERO;
    if (root_view) {
        DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
        memset(&descriptor, 0, sizeof(descriptor));
        descriptor.type_core = core;
        descriptor.traits.traits = "activation";
        descriptor.representation.layout = "contiguous";
        descriptor.representation.sharding = "replicated";
        descriptor.representation.placement = "host";
        descriptor.representation.memory = "contiguous";
        descriptor.representation.quantization = "none";
        tensor_ty = DSL_Builder_Intern_Tensor_Type
            ("group_view_f32_2x2", MTYPE_To_TY(MTYPE_F4), &descriptor);
        descriptor.type_core.rank = 1;
        descriptor.type_core.logical_shape = "[4]";
        view_ty = DSL_Builder_Intern_Tensor_Type
            ("group_view_f32_4", MTYPE_To_TY(MTYPE_F4), &descriptor);
    } else {
        tensor_ty = DSL_Builder_Create_Tensor_Type_Core
            ("group_lower_f32_2x2", MTYPE_To_TY(MTYPE_F4), &core);
    }
    TY_IDX handle_ty = Create_Runtime_Interface_Handle_TY
        ("group_lower_handle_v1");
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("group_lower_root");
    UINT32 file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    GROUP_LOWER_CHECK(tensor_ty != TY_IDX_ZERO &&
                      TY_tensor_seal(tensor_ty) &&
                      (!root_view ||
                       (view_ty != TY_IDX_ZERO &&
                        DSL_Shape_Representation_Preserving_View
                            (tensor_ty, view_ty))) &&
                      handle_ty != TY_IDX_ZERO && pu != NULL &&
                      file_id != 0, "tensor, handle, and PU");
    DSL_BUILDER_SOURCE_POSITION position;
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = __LINE__ + 1;
    position.statement_begin = 1;
    DSL_BUILDER_VALUE seed = DSL_Builder_Create_Tensor_Constant
        ("group_seed", tensor_ty, "float32", 2, "[2,2]",
         "zero_init", "0");
    GROUP_LOWER_CHECK(seed != NULL &&
                      DSL_Builder_Set_Value_Source_Position
                          (seed, &position), "seed");
    DSL_BUILDER_VALUE values[6];
    DSL_BUILDER_OPERATOR_ATTRIBUTE attr = {
        "attr.broadcast_rule", "none"
    };
    BOOL saved_wn_simp = Enable_WN_Simp;
    Enable_WN_Simp = FALSE;
    UINT32 step_count = 0;
    for (; step_count < 6; ++step_count) {
        DSL_BUILDER_VALUE kids[2] = {
            step_count == 0 ? seed :
                (step_count == 3 && negative_case != NULL &&
                 strcmp(negative_case, "private_cross_group") == 0 ?
                     values[1] : values[step_count - 1]), seed
        };
        char name[32];
        snprintf(name, sizeof(name), "group_step_%u", step_count);
        values[step_count] = DSL_Builder_Create_Operator_With_Result
            (DSL_Opcode_Find(DSL_Domain_Find("common"),
                             DSL_OPCODE_COMMON_ADD, 1),
             1, kids, 2, &attr, 1, name, tensor_ty);
        ++position.line;
        if (values[step_count] == NULL) {
            fprintf(stderr, "grouped lowering: step %u creation failed\n",
                    step_count);
            break;
        }
        if (!DSL_Builder_Set_Value_Source_Position
                (values[step_count], &position)) {
            fprintf(stderr, "grouped lowering: step %u source position failed\n",
                    step_count);
            break;
        }
    }
    Enable_WN_Simp = saved_wn_simp;
    GROUP_LOWER_CHECK(step_count == 6, "native group step");
    GROUP_LOWER_CHECK(DSL_Builder_Append_PU_Value(pu, values[2]) &&
                      DSL_Builder_Append_PU_Value(pu, values[5]) &&
                      DSL_Builder_Select_PU(pu),
                      "materialized chain");
    DSL_BUILDER_VALUE retired_output = NULL;
    if (root_alias) {
        DSL_BUILDER_OPERATOR_ATTRIBUTE semantic = {
            "attr.semantic", "logits"
        };
        DSL_BUILDER_OPERATOR_ATTRIBUTE dimensions[2] = {
            { "attr.start_dim", "0" }, { "attr.end_dim", "-1" }
        };
        retired_output = root_view ?
            DSL_Builder_Create_Operator_With_Result
                (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                 "common.flatten", 2),
                 2, &values[5], 1, dimensions, 2,
                 "group_flatten_view", view_ty) :
            DSL_Builder_Create_Operator_With_Result
                (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                 "common.output_logits", 2),
                 2, &values[5], 1, &semantic, 1,
                 "group_output_logits", tensor_ty);
        ++position.line;
        GROUP_LOWER_CHECK
            (retired_output != NULL &&
             DSL_Builder_Set_Value_Source_Position
                 (retired_output, &position) &&
             DSL_Builder_Append_PU_Value(pu, retired_output),
             "root retired output boundary");
    }

    DSL_RUNTIME_VALUE_PROJECTION_REQUEST projected[3];
    memset(projected, 0, sizeof(projected));
    for (UINT32 i = 0; i < 2; ++i) {
        DSL_BUILDER_VALUE value = values[i * 3 + 2];
        projected[i].owner_pu_st = PU_Info_proc_sym(pu);
        projected[i].source_value_id =
            DSL_Builder_Get_Value_Image_Id(value);
        projected[i].expected_source_st =
            DSL_Builder_Get_Value_Result_Symbol(value);
        projected[i].expected_source_ty = tensor_ty;
        projected[i].handle_ty = handle_ty;
        projected[i].binding_kind = DSL_RUNTIME_BINDING_LOCAL_VALUE;
        projected[i].formal_ordinal =
            DSL_RUNTIME_INTERFACE_INVALID_ORDINAL;
    }
    if (negative_case != NULL &&
        strcmp(negative_case, "interface_escape") == 0) {
        projected[2] = projected[0];
        projected[2].source_value_id =
            DSL_Builder_Get_Value_Image_Id(values[1]);
        projected[2].expected_source_st =
            DSL_Builder_Get_Value_Result_Symbol(values[1]);
    } else if (root_alias) {
        projected[2] = projected[1];
        projected[2].source_value_id =
            DSL_Builder_Get_Value_Image_Id(retired_output);
        projected[2].expected_source_st =
            DSL_Builder_Get_Value_Result_Symbol(retired_output);
        projected[2].expected_source_ty =
            root_view ? view_ty : tensor_ty;
    }
    DSL_RUNTIME_INTERFACE_PLAN plan;
    memset(&plan, 0, sizeof(plan));
    plan.values = projected;
    plan.value_count = root_alias ||
        (negative_case != NULL &&
         strcmp(negative_case, "interface_escape") == 0) ? 3 : 2;
    DSL_RUNTIME_INTERFACE_RESULT applied;
    GROUP_LOWER_CHECK(DSL_Runtime_Interface_Apply_PU
                          (pu, &plan, stderr, &applied),
                      "two output projections");
    if (root_alias) {
        WN *body = WN_func_body(PU_Info_tree_ptr(pu));
        WN *linear_definition = Find_STID_And_Block
            (body, DSL_Builder_Get_Value_Result_Symbol(values[5]), NULL);
        WN *retired_definition = Find_STID_And_Block
            (body, DSL_Builder_Get_Value_Result_Symbol(retired_output),
             NULL);
        DSL_IR_NATIVE_VALUE_RETIRE_REQUEST retire;
        memset(&retire, 0, sizeof(retire));
        retire.replacement_definition = linear_definition;
        retire.replacement_value_id =
            DSL_Builder_Get_Value_Image_Id(values[5]);
        retire.retiring_definition = retired_definition;
        retire.retiring_value_id =
            DSL_Builder_Get_Value_Image_Id(retired_output);
        retire.expected_retiring_operator =
            root_view ? OPR_DSLFLATTEN : OPR_DSLOUTPUTLOGITS;
        retire.expected_retiring_version = 2;
        retire.replacement_operand_ordinal = 0;
        GROUP_LOWER_CHECK
            (linear_definition != NULL && retired_definition != NULL &&
             (root_view ?
              DSL_IR_Redirect_And_Retire_Native_View(pu, &retire) :
              DSL_IR_Redirect_And_Retire_Native_Value(pu, &retire)),
             "root output retirement");
    }
    GROUP_LOWER_CHECK(DSL_Runtime_Interface_Image_Validate(stderr),
                      "retired output projection image");
    DSL_RUNTIME_VALUE_PROJECTION_RECORD projections[2];
    for (UINT32 i = 0; i < 2; ++i)
        GROUP_LOWER_CHECK
            (DSL_Runtime_Interface_Image_Find_Value
                 (PU_Info_proc_sym(pu), projected[i].source_value_id,
                  &projections[i]),
             "output projection lookup");
    DSL_RUNTIME_VALUE_PROJECTION_RECORD alias_projection;
    WN *result_store = NULL;
    WN *result_load = NULL;
    if (root_alias) {
        BOOL found_alias = FALSE;
        for (UINT32 id = 1;
             id <= DSL_Runtime_Interface_Image_Value_Count(); ++id) {
            DSL_RUNTIME_VALUE_PROJECTION_RECORD candidate;
            if (DSL_Runtime_Interface_Image_Get_Value(id, &candidate) &&
                candidate.owner_pu_st == PU_Info_proc_sym(pu) &&
                candidate.source_value_id ==
                    DSL_Builder_Get_Value_Image_Id(retired_output)) {
                alias_projection = candidate;
                found_alias = TRUE;
                break;
            }
        }
        GROUP_LOWER_CHECK
            (found_alias,
             "retired output runtime projection");
        GROUP_LOWER_CHECK
            (((alias_projection.flags &
               DSL_RUNTIME_VALUE_PROJECTION_FLAG_RETIRED_VIEW) != 0) ==
                 root_view,
             "retired output projection relation");
        ST *result_st = New_ST(CURRENT_SYMTAB);
        ST_Init(result_st, Save_Str("group_model_result"), CLASS_VAR,
                SCLASS_AUTO, EXPORT_LOCAL, handle_ty);
        WN *output_definition = Find_STID_And_Block
            (WN_func_body(PU_Info_tree_ptr(pu)),
             DSL_Builder_Get_Value_Result_Symbol(values[5]), NULL);
        GROUP_LOWER_CHECK(output_definition != NULL,
                          "root output source position");
        Set_ST_Srcpos(*result_st,
                      WN_Get_Linenum(output_definition));
        result_load = WN_CreateLdid
            (OPR_LDID, Pointer_Mtype, Pointer_Mtype, 0,
             alias_projection.handle_st, alias_projection.handle_ty);
        result_store = WN_CreateStid
            (OPR_STID, MTYPE_V, Pointer_Mtype, 0,
             ST_st_idx(*result_st), handle_ty, result_load);
        WN_Set_Linenum(result_store,
                       WN_Get_Linenum(output_definition));
        WN_INSERT_BlockLast(WN_func_body(PU_Info_tree_ptr(pu)),
                            result_store);
    }

    WN *body = WN_func_body(PU_Info_tree_ptr(pu));
    WN *definitions[6];
    WN *blocks[6];
    for (UINT32 i = 0; i < 6; ++i) {
        definitions[i] = Find_STID_And_Block
            (body, DSL_Builder_Get_Value_Result_Symbol(values[i]),
             &blocks[i]);
        GROUP_LOWER_CHECK(definitions[i] != NULL && blocks[i] == body,
                          "native definition");
    }
    if (negative_case == NULL) {
        DSL_IR_VALUE_RECORD group2_first;
        DSL_IR_NODE_RECORD group2_node;
        DSL_IR_VALUE_REFERENCE_RECORD cross_reference;
        GROUP_LOWER_CHECK
            (WN_operator(WN_kid0(WN_kid0(definitions[3]))) == OPR_LDID &&
             WN_st_idx(WN_kid0(WN_kid0(definitions[3]))) ==
                 DSL_Builder_Get_Value_Result_Symbol(values[2]) &&
             DSL_IR_Image_Get_Value
                 (DSL_Builder_Get_Value_Image_Id(values[3]),
                  &group2_first) &&
             DSL_IR_Image_Get_Node
                 (group2_first.producer_node_id, &group2_node) &&
             DSL_IR_Image_Get_Value_Reference
                 (group2_node.first_operand_reference_id,
                  &cross_reference) &&
             cross_reference.value_id ==
                 DSL_Builder_Get_Value_Image_Id(values[2]),
             "physical and logical cross-group output flow");
    }
    WN *standard[2];
    for (UINT32 i = 0; i < 2; ++i) {
        standard[i] = WN_CreateBlock();
        WN *operand = i == 0 ?
            WN_Intconst(Pointer_Mtype, 0) :
            WN_CreateLdid
                (OPR_LDID, Pointer_Mtype, Pointer_Mtype, 0,
                 projections[0].handle_st, projections[0].handle_ty);
        WN *result = WN_CreateStid
            (OPR_STID, MTYPE_V, Pointer_Mtype, 0,
             projections[i].handle_st, projections[i].handle_ty,
             operand);
        WN_Set_Linenum(result, WN_Get_Linenum(definitions[i * 3 + 2]));
        WN_INSERT_BlockLast(standard[i], result);
    }
    DSL_IR_NATIVE_GROUP_MEMBER_REQUEST members[2][3];
    memset(members, 0, sizeof(members));
    const UINT32 order[2][3] = { { 1, 0, 2 }, { 3, 4, 5 } };
    for (UINT32 i = 0; i < 2; ++i) {
        for (UINT32 j = 0; j < 3; ++j) {
            UINT32 step = order[i][j];
            DSL_IR_VALUE_RECORD value;
            GROUP_LOWER_CHECK
                (DSL_IR_Image_Get_Value
                     (DSL_Builder_Get_Value_Image_Id(values[step]),
                      &value), "member value");
            members[i][j].native_definition = definitions[step];
            members[i][j].node_id = value.producer_node_id;
            members[i][j].value_id = value.id;
            members[i][j].expected_operator = OPR_DSLADD;
            members[i][j].expected_version = 1;
        }
    }
    DSL_IR_NATIVE_GROUP_LOWER_REQUEST requests[2];
    memset(requests, 0, sizeof(requests));
    for (UINT32 i = 0; i < 2; ++i) {
        requests[i].owner_pu_st = PU_Info_proc_sym(pu);
        requests[i].members = members[i];
        requests[i].member_count = 3;
        requests[i].group_output_value_id =
            DSL_Builder_Get_Value_Image_Id(values[i * 3 + 2]);
        requests[i].semantic_source_value_id =
            DSL_Builder_Get_Value_Image_Id(seed);
        requests[i].standard_block = standard[i];
        requests[i].relation.relation_kind =
            DSL_IR_LOWER_RELATION_RUNTIME_VALUE_PROJECTION;
        requests[i].relation.value_projection_id = projections[i].id;
    }
    if (alias_negative != NULL) {
        GROUP_LOWER_CHECK(root_alias, "alias negative requires root alias");
        if (strcmp(alias_negative, "missing_view_flag") == 0 ||
            strcmp(alias_negative, "wrong_relation") == 0) {
            GROUP_LOWER_CHECK(root_view,
                              "malformed view requires root view");
            UINT64 mapped_size = 0;
            unsigned char *mapped =
                strcmp(alias_negative, "missing_view_flag") == 0 ?
                    Capture_Runtime_Interface_Image(&mapped_size) :
                    Capture_DSL_IR_Image(&mapped_size);
            GROUP_LOWER_CHECK(mapped != NULL,
                              "capture malformed view candidate");
            if (strcmp(alias_negative, "missing_view_flag") == 0) {
                DSL_RUNTIME_VALUE_PROJECTION_RECORD *records =
                    (DSL_RUNTIME_VALUE_PROJECTION_RECORD *)
                        (mapped + DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE);
                records[alias_projection.id - 1].flags = 0;
                GROUP_LOWER_CHECK
                    (!DSL_Runtime_Interface_Image_Load_Mapped
                         (mapped, mapped_size, NULL) &&
                     DSL_Runtime_Interface_Image_Validate(stderr),
                     "missing retired-view flag rejects atomically");
            } else {
                DSL_IR_IMAGE_HEADER *header = (DSL_IR_IMAGE_HEADER *)mapped;
                DSL_IR_NODE_RECORD *nodes = (DSL_IR_NODE_RECORD *)
                    (mapped + DSL_IR_IMAGE_HEADER_SIZE +
                     (UINT64)header->opcode_descriptor_count *
                         DSL_IR_OPCODE_DESCRIPTOR_RECORD_SIZE);
                DSL_IR_VALUE_RECORD value;
                GROUP_LOWER_CHECK
                    (DSL_IR_Image_Get_Value
                         (DSL_Builder_Get_Value_Image_Id(retired_output),
                          &value),
                     "retired view value lookup");
                nodes[value.producer_node_id - 1].flags &=
                    ~DSL_IR_NODE_FLAG_RETIRED_VIEW;
                GROUP_LOWER_CHECK
                    (!DSL_IR_Image_Load_Mapped(mapped, mapped_size, NULL) &&
                     DSL_IR_Image_Validate(stderr),
                     "wrong view relation rejects atomically");
            }
            delete [] mapped;
            GROUP_LOWER_CHECK
                (Find_STID_And_Block
                     (body, DSL_Builder_Get_Value_Result_Symbol(values[5]),
                      NULL) == definitions[5] &&
                 WN_st_idx(result_load) == alias_projection.handle_st,
                 "malformed mapped view leaves physical tree unchanged");
            printf("grouped lowering retired alias %s rejected atomically\n",
                   alias_negative);
            return 0;
        }
        if (strcmp(alias_negative, "address") == 0) {
            WN_kid0(result_store) = WN_CreateLda
                (OPR_LDA, Pointer_Mtype, MTYPE_V, 0,
                 Make_Pointer_Type(handle_ty),
                 alias_projection.handle_st);
        } else if (strcmp(alias_negative, "predom") == 0) {
            WN_EXTRACT_FromBlock(body, result_store);
            WN_INSERT_BlockBefore(body, definitions[5], result_store);
        } else if (strcmp(alias_negative, "standard") == 0) {
            WN *read = WN_CreateEval
                (WN_CreateLdid
                    (OPR_LDID, Pointer_Mtype, Pointer_Mtype, 0,
                     alias_projection.handle_st,
                     alias_projection.handle_ty));
            WN_Set_Linenum(read, WN_Get_Linenum(definitions[5]));
            WN_INSERT_BlockFirst(standard[1], read);
        } else if (strcmp(alias_negative, "wrong_type") == 0) {
            WN_set_ty(result_load, tensor_ty);
        } else {
            GROUP_LOWER_CHECK(FALSE, "recognized alias negative");
        }
        DSL_IR_NATIVE_GROUP_LOWER_RESULT unchanged[2];
        memset(unchanged, 0x5a, sizeof(unchanged));
        DSL_IR_NATIVE_GROUP_LOWER_RESULT sentinel[2];
        memcpy(sentinel, unchanged, sizeof(sentinel));
        GROUP_LOWER_CHECK
            (!DSL_IR_Lower_Native_Value_Groups_To_Standard_Blocks
                 (pu, requests, 2, NULL, unchanged) &&
             memcmp(unchanged, sentinel, sizeof(unchanged)) == 0 &&
             WN_first(standard[0]) != NULL &&
             WN_first(standard[1]) != NULL &&
             Find_STID_And_Block
                 (body, DSL_Builder_Get_Value_Result_Symbol(values[5]),
                  NULL) == definitions[5],
             "retired alias malformed use rejects without mutation");
        printf("grouped lowering retired alias %s rejected atomically\n",
               alias_negative);
        return 0;
    }
    GROUP_LOWER_CHECK
        (!DSL_Gatekeeper_Verify_No_Native_PU(pu, NULL) &&
         !DSL_Gatekeeper_Verify_No_Native_PU(NULL, NULL),
         "native group is not terminal standard WHIRL");
    if (negative_case != NULL) {
        WN *escape = NULL;
        ST_IDX private_st =
            DSL_Builder_Get_Value_Result_Symbol(values[1]);
        if (strcmp(negative_case, "return_escape") == 0) {
            escape = WN_CreateReturn_Val
                (OPR_RETURN_VAL, Pointer_Mtype, MTYPE_V,
                 WN_CreateLda(OPR_LDA, Pointer_Mtype, MTYPE_V,
                              0, Make_Pointer_Type(tensor_ty), private_st));
        } else if (strcmp(negative_case, "call_escape") == 0) {
            escape = WN_Create(OPR_CALL, MTYPE_V, MTYPE_V, 1);
            WN_st_idx(escape) = PU_Info_proc_sym(pu);
            WN_Set_Call_Default_Flags(escape);
            WN_kid0(escape) = WN_CreateParm
                (Pointer_Mtype,
                 WN_CreateLda(OPR_LDA, Pointer_Mtype, MTYPE_V,
                              0, Make_Pointer_Type(tensor_ty), private_st),
                 Make_Pointer_Type(tensor_ty),
                 WN_PARM_BY_REFERENCE | WN_PARM_READ_ONLY |
                 WN_PARM_PASSED_NOT_SAVED);
        } else if (strcmp(negative_case, "region_escape") == 0) {
            DSL_REGION region = DSL_Region_Create
                (pu, NULL, "common.group_escape", 1);
            GROUP_LOWER_CHECK
                (region != NULL && DSL_Region_Declare_Symbol
                     (region, private_st, DSL_REGION_VALUE_INPUT, 0,
                      DSL_REGION_INTERFACE_FLAG_NONE) &&
                 DSL_Region_Append_To_PU(region) &&
                 DSL_Region_Verify_PU(pu, stderr),
                 "REGION escape fixture");
        } else {
            GROUP_LOWER_CHECK
                (strcmp(negative_case, "private_cross_group") == 0 ||
                 strcmp(negative_case, "interface_escape") == 0,
                 "recognized negative case");
        }
        if (escape != NULL) {
            WN_Set_Linenum(escape, WN_Get_Linenum(definitions[5]));
            WN_INSERT_BlockLast(body, escape);
        }
        DSL_IR_NATIVE_GROUP_LOWER_RESULT unchanged[2];
        memset(unchanged, 0x5a, sizeof(unchanged));
        DSL_IR_NATIVE_GROUP_LOWER_RESULT sentinel[2];
        memcpy(sentinel, unchanged, sizeof(sentinel));
        UINT32 node_count = DSL_IR_Image_Node_Count();
        UINT32 value_count = DSL_IR_Image_Value_Count();
        UINT32 projection_count =
            DSL_Runtime_Interface_Image_Value_Count();
        GROUP_LOWER_CHECK
            (!DSL_IR_Lower_Native_Value_Groups_To_Standard_Blocks
                 (pu, requests, 2, stderr, unchanged) &&
             memcmp(unchanged, sentinel, sizeof(unchanged)) == 0 &&
             DSL_IR_Image_Node_Count() == node_count &&
             DSL_IR_Image_Value_Count() == value_count &&
             DSL_Runtime_Interface_Image_Value_Count() ==
                 projection_count &&
             WN_first(standard[0]) != NULL &&
             WN_first(standard[1]) != NULL,
             "negative case rejects before commit");
        for (UINT32 i = 0; i < 6; ++i) {
            DSL_IR_VALUE_RECORD unchanged_value;
            GROUP_LOWER_CHECK
                (Find_STID_And_Block
                     (body, DSL_Builder_Get_Value_Result_Symbol(values[i]),
                      NULL) == definitions[i] &&
                 DSL_IR_Image_Get_Value
                     (DSL_Builder_Get_Value_Image_Id(values[i]),
                      &unchanged_value) &&
                 unchanged_value.flags == DSL_IR_VALUE_FLAG_NONE,
                 "negative case retains native definitions");
        }
        printf("grouped lowering negative %s preserved tree and image\n",
               negative_case);
        return 0;
    }
    DSL_IR_NATIVE_GROUP_LOWER_RESULT results[2];
    DSL_IR_NATIVE_GROUP_LOWER_RESULT sentinel[2];
    memset(results, 0x5a, sizeof(results));
    memcpy(sentinel, results, sizeof(sentinel));
    UINT32 node_count_before = DSL_IR_Image_Node_Count();
    UINT32 value_count_before = DSL_IR_Image_Value_Count();
    DSL_IR_NATIVE_GROUP_MEMBER_REQUEST malformed[3];
    memcpy(malformed, members[1], sizeof(malformed));
    malformed[2].expected_version = 2;
    DSL_IR_NATIVE_GROUP_LOWER_REQUEST rejected[2] = {
        requests[0], requests[1]
    };
    rejected[1].members = malformed;
    GROUP_LOWER_CHECK
        (!DSL_IR_Lower_Native_Value_Groups_To_Standard_Blocks
              (pu, rejected, 2, NULL, results) &&
         memcmp(results, sentinel, sizeof(results)) == 0 &&
         WN_first(standard[0]) != NULL &&
         WN_first(standard[1]) != NULL &&
         DSL_IR_Image_Node_Count() == node_count_before &&
         DSL_IR_Image_Value_Count() == value_count_before &&
         DSL_IR_Image_Validate(NULL),
         "late request rejects whole array without mutation");
    for (UINT32 i = 0; i < 6; ++i)
        GROUP_LOWER_CHECK
            (Find_STID_And_Block
                 (body, DSL_Builder_Get_Value_Result_Symbol(values[i]),
                  NULL) == definitions[i],
             "rejected request retains every native definition");
    rejected[1].members = members[1];
    rejected[1].owner_pu_st = ST_IDX_ZERO;
    GROUP_LOWER_CHECK
        (!DSL_IR_Lower_Native_Value_Groups_To_Standard_Blocks
              (pu, rejected, 2, NULL, results) &&
         memcmp(results, sentinel, sizeof(results)) == 0 &&
         DSL_IR_Image_Node_Count() == node_count_before &&
         DSL_IR_Image_Value_Count() == value_count_before,
         "wrong group owner rejects without mutation");
    rejected[1].owner_pu_st = requests[1].owner_pu_st;
    DSL_IR_NATIVE_GROUP_MEMBER_REQUEST duplicate[3];
    memcpy(duplicate, members[1], sizeof(duplicate));
    duplicate[1] = duplicate[0];
    rejected[1].members = duplicate;
    GROUP_LOWER_CHECK
        (!DSL_IR_Lower_Native_Value_Groups_To_Standard_Blocks
              (pu, rejected, 2, NULL, results) &&
         memcmp(results, sentinel, sizeof(results)) == 0 &&
         DSL_IR_Image_Node_Count() == node_count_before &&
         DSL_IR_Image_Value_Count() == value_count_before,
         "duplicate group member rejects without mutation");

    WN *address = WN_CreateEval
        (WN_CreateLda(OPR_LDA, Pointer_Mtype, MTYPE_V, 0,
                      Make_Pointer_Type(tensor_ty),
                      DSL_Builder_Get_Value_Result_Symbol(values[0])));
    WN_INSERT_BlockAfter(body, definitions[5], address);
    GROUP_LOWER_CHECK
        (!DSL_IR_Lower_Native_Value_Groups_To_Standard_Blocks
              (pu, requests, 2, NULL, results) &&
         memcmp(results, sentinel, sizeof(results)) == 0 &&
         WN_first(standard[0]) != NULL &&
         WN_first(standard[1]) != NULL &&
         DSL_IR_Image_Node_Count() == node_count_before &&
         DSL_IR_Image_Value_Count() == value_count_before &&
         DSL_IR_Image_Validate(NULL),
         "private member address escape rejects");
    for (UINT32 i = 0; i < 6; ++i)
        GROUP_LOWER_CHECK
            (Find_STID_And_Block
                 (body, DSL_Builder_Get_Value_Result_Symbol(values[i]),
                  NULL) == definitions[i],
             "address escape retains every native definition");
    printf("grouped lowering rejections preserved results, blocks, "
           "definitions, and image counts\n");
    WN_EXTRACT_FromBlock(body, address);
    WN_DELETE_Tree(address);

    SRCPOS group_position = WN_Get_Linenum(definitions[5]);
    DSL_REGION grouped_region = NULL;
    if (getenv("OPEN64_DSL_GROUP_LOWER_REGION_OUTPUT") != NULL) {
        grouped_region = DSL_Region_Create
            (pu, NULL, "cnn.basic_block", 1);
        GROUP_LOWER_CHECK
            (grouped_region != NULL &&
             DSL_Region_Declare_Symbol
                 (grouped_region,
                  DSL_Builder_Get_Value_Result_Symbol(values[5]),
                  DSL_REGION_VALUE_OUTPUT | DSL_REGION_VALUE_RESULT,
                  0, DSL_REGION_INTERFACE_FLAG_NONE) &&
             DSL_Region_Set_Source_Position(grouped_region, group_position),
             "group output REGION interface");
        for (UINT32 i = 0; i < 6; ++i) {
            GROUP_LOWER_CHECK
                (WN_EXTRACT_FromBlock(body, definitions[i]) == definitions[i] &&
                 DSL_Region_Append_Statement(grouped_region, definitions[i]),
                 "group members enter one REGION block");
        }
        GROUP_LOWER_CHECK
            (DSL_Region_Append_To_PU(grouped_region) &&
             DSL_Region_Verify_PU(pu, stderr),
             "group output REGION ownership");
    }
    GROUP_LOWER_CHECK
        (DSL_IR_Lower_Native_Value_Groups_To_Standard_Blocks
             (pu, requests, 2, stderr, results) &&
         !DSL_Gatekeeper_Verify_No_Native_PU(pu, stderr) &&
         DSL_IR_Image_Validate(stderr) &&
         DSL_IR_Image_Validate_Lowered_Relations(stderr) &&
         results[0].owner_pu_st == PU_Info_proc_sym(pu) &&
         results[0].retired_member_count == 3 &&
         results[1].retired_member_count == 3 &&
         results[0].semantic_source_value_id ==
             DSL_Builder_Get_Value_Image_Id(seed),
         "two-group atomic commit");
    if (grouped_region != NULL) {
        DSL_REGION_INTERFACE_RECORD interface_record;
        GROUP_LOWER_CHECK
            (DSL_Region_Interface_Count(pu) == 1 &&
             DSL_Region_Get_Interface(pu, 1, &interface_record) &&
             interface_record.st == projections[1].handle_st &&
             DSL_Region_Verify_PU(pu, stderr),
             "group result REGION interface follows standard handle");
    }
    for (UINT32 i = 0; i < 6; ++i)
        GROUP_LOWER_CHECK
            (Find_STID_And_Block
                 (body, DSL_Builder_Get_Value_Result_Symbol(values[i]),
                  NULL) == NULL,
             "private native definition removed");
    if (root_alias) {
        GROUP_LOWER_CHECK
            (WN_operator(WN_kid0(result_store)) == OPR_LDID &&
             WN_st_idx(result_load) == projections[1].handle_st &&
             result_store == Find_STID_And_Block
                 (body, WN_st_idx(result_store), NULL),
             "retired output reads the defined group handle");
        WN *seed_definition = Find_STID_And_Block
            (body, DSL_Builder_Get_Value_Result_Symbol(seed), NULL);
        DSL_IR_NATIVE_VALUE_LOWER_REQUEST seed_request;
        DSL_IR_NATIVE_VALUE_LOWER_RESULT seed_result;
        memset(&seed_request, 0, sizeof(seed_request));
        memset(&seed_result, 0, sizeof(seed_result));
        seed_request.native_definition = seed_definition;
        seed_request.source_value_id = DSL_Builder_Get_Value_Image_Id(seed);
        seed_request.expected_operator = OPR_DSLTENSORCONST;
        seed_request.expected_version = 1;
        seed_request.mode =
            DSL_IR_NATIVE_LOWER_VERIFIED_DEAD_SOURCE_ELISION;
        seed_request.relation.relation_kind =
            DSL_IR_LOWER_RELATION_VERIFIED_DEAD_SOURCE;
        GROUP_LOWER_CHECK
            (seed_definition != NULL &&
             DSL_IR_Lower_Native_Values_To_Standard_Blocks
                 (pu, &seed_request, 1, stderr, &seed_result) &&
             DSL_Gatekeeper_Verify_No_Native_PU(pu, stderr) &&
             DSL_Program_Interface_Validate_Lowered_PU(pu, stderr),
             "retired output terminal handle closure");
        WN_st_idx(result_load) = alias_projection.handle_st;
        GROUP_LOWER_CHECK
            (!DSL_Program_Interface_Validate_Lowered_PU(pu, NULL),
             "terminal verifier rejects undefined alias handle");
        WN_st_idx(result_load) = projections[1].handle_st;
        GROUP_LOWER_CHECK
            (DSL_Program_Interface_Validate_Lowered_PU(pu, stderr) &&
             Write_Runtime_Interface_Artifact(artifact, pu, NULL),
             "retired output mapped artifact");
        printf("DSL grouped retired output alias contract passed\n");
        return 0;
    }
    if (getenv("OPEN64_DSL_GROUP_LOWER_REGION_TERMINAL") != NULL) {
        WN *seed_definition = Find_STID_And_Block
            (body, DSL_Builder_Get_Value_Result_Symbol(seed), NULL);
        DSL_IR_NATIVE_VALUE_LOWER_REQUEST seed_request;
        DSL_IR_NATIVE_VALUE_LOWER_RESULT seed_result;
        memset(&seed_request, 0, sizeof(seed_request));
        memset(&seed_result, 0, sizeof(seed_result));
        seed_request.native_definition = seed_definition;
        seed_request.source_value_id = DSL_Builder_Get_Value_Image_Id(seed);
        seed_request.expected_operator = OPR_DSLTENSORCONST;
        seed_request.expected_version = 1;
        seed_request.mode =
            DSL_IR_NATIVE_LOWER_VERIFIED_DEAD_SOURCE_ELISION;
        seed_request.relation.relation_kind =
            DSL_IR_LOWER_RELATION_VERIFIED_DEAD_SOURCE;
        GROUP_LOWER_CHECK
            (grouped_region != NULL && terminal_artifact != NULL &&
             seed_definition != NULL &&
             DSL_IR_Lower_Native_Values_To_Standard_Blocks
                 (pu, &seed_request, 1, stderr, &seed_result) &&
             seed_result.source_value_id == seed_request.source_value_id &&
             DSL_Gatekeeper_Verify_No_Native_PU(pu, stderr) &&
             DSL_Region_Verify_PU(pu, stderr),
             "grouped REGION terminal preflight");
        (void) unlink(terminal_artifact);
        Irb_File_Name = (char *)terminal_artifact;
        GROUP_LOWER_CHECK
            (Open_Standard_Only_Output_Info(Irb_File_Name, pu) != NULL,
             "grouped REGION terminal output");
        Write_PU_Info(pu);
        Write_Global_Info(pu);
        Close_Output_Info();
        GROUP_LOWER_CHECK
            (access(terminal_artifact, F_OK) == 0,
             "grouped REGION terminal artifact");
        printf("DSL grouped REGION terminal WHIRL passed\n");
        return 0;
    }
    if (getenv("OPEN64_DSL_GROUP_LOWER_TERMINAL_NATIVE") != NULL) {
        GROUP_LOWER_CHECK
            (terminal_artifact != NULL &&
             Open_Standard_Only_Output_Info
                 ((char *)terminal_artifact, pu) != NULL,
             "native terminal rejection output");
        Write_PU_Info(pu);
        fprintf(stderr, "native terminal PU unexpectedly accepted\n");
        return 1;
    }
    WN *saved_tree = PU_Info_tree_ptr(pu);
    WN *standard_body = WN_CreateBlock();
    WN *standard_eval = WN_CreateEval(WN_Intconst(MTYPE_I4, 0));
    WN_Set_Linenum(standard_eval, group_position);
    WN_INSERT_BlockLast(standard_body, standard_eval);
    Set_PU_Info_tree_ptr(pu, standard_body);
    BOOL bare_block_rejected =
        !DSL_Gatekeeper_Verify_No_Native_PU(pu, NULL);
    Set_PU_Info_tree_ptr(pu, saved_tree);
    WN *standard_tree = WN_CreateEntry
        (0, PU_Info_proc_sym(pu), standard_body,
         WN_CreateBlock(), WN_CreateBlock());
    Set_PU_Info_tree_ptr(pu, standard_tree);
    if (getenv("OPEN64_DSL_GROUP_LOWER_TERMINAL_REGION") != NULL) {
        DSL_REGION region = DSL_Region_Create
            (pu, NULL, "cnn.basic_block", 1);
        GROUP_LOWER_CHECK
            (region != NULL && DSL_Region_Declare_Symbol
                 (region, projections[0].handle_st,
                  DSL_REGION_VALUE_OUTPUT | DSL_REGION_VALUE_RESULT,
                  0, DSL_REGION_INTERFACE_FLAG_NONE),
             "terminal REGION interface");
        if (getenv("OPEN64_DSL_GROUP_LOWER_TERMINAL_REGION_INVALID_ST") != NULL) {
            ST_IDX invalid_st = make_ST_IDX
                (ST_Table_Size(CURRENT_SYMTAB) + 1, CURRENT_SYMTAB);
            GROUP_LOWER_CHECK
                (DSL_Region_Declare_Symbol
                     (region, invalid_st, DSL_REGION_VALUE_INPUT, 1,
                      DSL_REGION_INTERFACE_FLAG_NONE),
                 "terminal invalid-ST fixture");
        }
        if (getenv("OPEN64_DSL_GROUP_LOWER_TERMINAL_REGION_STALE") == NULL) {
            WN *result = WN_CreateStid
                (OPR_STID, MTYPE_V, Pointer_Mtype, 0,
                 projections[0].handle_st, projections[0].handle_ty,
                 WN_Intconst(Pointer_Mtype, 0));
            WN_Set_Linenum(result, group_position);
            GROUP_LOWER_CHECK
                (DSL_Region_Append_Statement(region, result),
                 "terminal REGION result");
        }
        GROUP_LOWER_CHECK
            (DSL_Region_Set_Source_Position(region, group_position) &&
             (getenv("OPEN64_DSL_GROUP_LOWER_TERMINAL_REGION_DETACHED") != NULL ||
              DSL_Region_Append_To_PU(region)) &&
             DSL_Region_Verify_PU(pu, stderr),
             "terminal REGION tree");
    }
    BOOL standard_control_valid =
        DSL_Gatekeeper_Verify_No_Native_PU(pu, stderr);
    BOOL terminal_written = FALSE;
    if (standard_control_valid && terminal_artifact != NULL &&
        terminal_artifact[0] != '\0') {
        DSL_BUILDER_PROGRAM_UNIT terminal_second =
            DSL_Builder_Create_Minimal_PU("group_terminal_second");
        GROUP_LOWER_CHECK
            (terminal_second != NULL &&
             PU_Info_next(pu) == terminal_second &&
             DSL_Builder_Select_PU(pu),
             "two-PU standard-only fixture");
        (void) unlink(terminal_artifact);
        Irb_File_Name = (char *)terminal_artifact;
        if (Open_Standard_Only_Output_Info(Irb_File_Name, pu) != NULL) {
            Write_PU_Info(pu);
            if (getenv("OPEN64_DSL_GROUP_LOWER_TERMINAL_INCOMPLETE") != NULL)
                Write_Global_Info(pu);
            GROUP_LOWER_CHECK
                (DSL_Builder_Select_PU(terminal_second) &&
                 DSL_Gatekeeper_Verify_No_Native_PU
                     (terminal_second, stderr),
                 "second standard PU");
            Write_PU_Info(terminal_second);
            Write_Global_Info(pu);
            Close_Output_Info();
            terminal_written = access(terminal_artifact, F_OK) == 0;
        }
    }
    Set_PU_Info_tree_ptr(pu, saved_tree);
    WN_DELETE_Tree(standard_tree);
    GROUP_LOWER_CHECK
        (bare_block_rejected && standard_control_valid &&
         (terminal_artifact == NULL || terminal_written),
         "standard-WHIRL control tree has no native DSL node");
    if (terminal_artifact == NULL) {
        (void) unlink(artifact);
        GROUP_LOWER_CHECK(Write_Runtime_Interface_Artifact
                              (artifact, pu, NULL) &&
                          access(artifact, F_OK) == 0,
                          "mapped grouped artifact");
    }
    printf("DSL grouped native lowering contract passed\n");
    printf("DSL terminal preflight rejected live tensor seed and accepted "
           "standard control tree\n");
#undef GROUP_LOWER_CHECK
    return 0;
}

/* Exercise the public dead-constant batch boundary after consumers are gone. */
static int
Check_Dead_Native_Constant_Batch(void)
{
#define DEAD_BATCH_CHECK(condition, stage) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "dead constant batch failed: %s\n", stage); \
            return 1; \
        } \
    } while (0)
    const char *artifact = getenv("OPEN64_DSL_DEAD_CONSTANT_ARTIFACT");
    const char *negative = getenv("OPEN64_DSL_DEAD_CONSTANT_NEGATIVE");
    BOOL discard = getenv("OPEN64_DSL_DEAD_CONSTANT_DISCARD") != NULL;
    DEAD_BATCH_CHECK(artifact != NULL && artifact[0] != '\0' &&
                     DSL_Builder_Begin_Program(), "program and output");
    DSL_Opcode_Register_Common_Substrate();
    DSL_BUILDER_TENSOR_TYPE_CORE core;
    memset(&core, 0, sizeof(core));
    core.kind = "tensor";
    core.dtype = "float32";
    core.rank = 2;
    core.logical_shape = "[2,2]";
    TY_IDX tensor_ty = DSL_Builder_Create_Tensor_Type_Core
        ("dead_batch_f32_2x2", MTYPE_To_TY(MTYPE_F4), &core);
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("dead_constant_batch");
    UINT32 file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    DSL_BUILDER_SOURCE_POSITION position;
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = __LINE__ + 1;
    position.statement_begin = 1;
    DEAD_BATCH_CHECK(tensor_ty != TY_IDX_ZERO && TY_tensor_seal(tensor_ty) &&
                     pu != NULL && file_id != 0, "tensor and PU");
    DSL_BUILDER_VALUE constants[2];
    constants[0] = DSL_Builder_Create_Tensor_Constant
        ("dead_zero", tensor_ty, "float32", 2, "[2,2]", "zero_init", "0");
    constants[1] = DSL_Builder_Create_Tensor_Constant
        ("dead_one", tensor_ty, "float32", 2, "[2,2]", "one_init", "1");
    DEAD_BATCH_CHECK
        (constants[0] != NULL && constants[1] != NULL &&
         DSL_Builder_Set_Value_Source_Position(constants[0], &position),
         "constant values");
    ++position.line;
    DEAD_BATCH_CHECK
        (DSL_Builder_Set_Value_Source_Position(constants[1], &position) &&
         DSL_Builder_Append_PU_Value(pu, constants[0]) &&
         DSL_Builder_Append_PU_Value(pu, constants[1]) &&
         DSL_Builder_Select_PU(pu), "constant definitions");

    WN *body = WN_func_body(PU_Info_tree_ptr(pu));
    WN *definitions[2];
    DSL_IR_DEAD_NATIVE_CONSTANT_REQUEST requests[2];
    memset(requests, 0, sizeof(requests));
    for (UINT32 i = 0; i < 2; ++i) {
        DSL_IR_VALUE_RECORD value;
        definitions[i] = Find_STID_And_Block
            (body, DSL_Builder_Get_Value_Result_Symbol(constants[i]), NULL);
        DEAD_BATCH_CHECK
            (definitions[i] != NULL &&
             DSL_IR_Image_Get_Value
                 (DSL_Builder_Get_Value_Image_Id(constants[i]), &value),
             "constant identity");
        requests[i].owner_pu_st = PU_Info_proc_sym(pu);
        requests[i].native_definition = definitions[i];
        requests[i].node_id = value.producer_node_id;
        requests[i].value_id = value.id;
        requests[i].st = value.st;
        requests[i].ty = value.ty;
        requests[i].expected_version = 1;
    }
    if (negative != NULL && strcmp(negative, "wrong_identity") == 0)
        requests[1].value_id = requests[0].value_id;
    if (negative != NULL && strcmp(negative, "duplicate") == 0)
        requests[1] = requests[0];
    if (negative != NULL && strcmp(negative, "live") == 0) {
        WN *address = WN_CreateEval
            (WN_CreateLda(OPR_LDA, Pointer_Mtype, MTYPE_V, 0,
                          Make_Pointer_Type(tensor_ty), requests[1].st));
        WN_INSERT_BlockLast(body, address);
    }
    if (negative != NULL && strcmp(negative, "region") == 0) {
        DSL_REGION region = DSL_Region_Create
            (pu, NULL, "cnn.basic_block", 1);
        DEAD_BATCH_CHECK
            (region != NULL && DSL_Region_Declare_Symbol
                 (region, requests[1].st, DSL_REGION_VALUE_INPUT, 0,
                  DSL_REGION_INTERFACE_FLAG_NONE) &&
             DSL_Region_Set_Source_Position(region, position.line) &&
             DSL_Region_Append_To_PU(region) &&
             DSL_Region_Verify_PU(pu, stderr), "live REGION input");
    }
    if (negative != NULL && strcmp(negative, "call") == 0) {
        DSL_BUILDER_PROGRAM_UNIT callee =
            DSL_Builder_Create_Minimal_PU("dead_constant_callee");
        UINT32 callee_file = DSL_Builder_Register_Source_File
            (callee, __FILE__);
        position.file_id = callee_file;
        DSL_BUILDER_VALUE formal = DSL_Builder_Declare_PU_Formal
            (callee, "constant_input", 0, tensor_ty, &position);
        DEAD_BATCH_CHECK
            (callee != NULL && callee_file != 0 && formal != NULL &&
             DSL_Builder_Return_PU_Values(callee, NULL, 0),
             "callee signature");
        DSL_BUILDER_CALLSITE_INFO callsite;
        memset(&callsite, 0, sizeof(callsite));
        callsite.canonical_class_name = "DeadConstantCallee";
        callsite.instance_path = "model.dead_constant";
        callsite.context_identity = "DeadConstantCallee.call";
        callsite.source_position = position;
        callsite.source_position.file_id = file_id;
        DSL_BUILDER_CALL call = DSL_Builder_Create_PU_Call
            (pu, callee, &constants[1], 1, NULL, 0, &callsite);
        DSL_CALLSITE_METADATA_RECORD call_record;
        DSL_CALL_ARGUMENT_RECORD argument;
        DEAD_BATCH_CHECK
            (call != NULL &&
             DSL_Builder_Set_PU_Call_Argument_Role
                 (call, 0, 0, "test.constant_input") &&
             DSL_Call_Image_Find_Callsite(call, &call_record) &&
             DSL_Call_ABI_Image_Find_Argument
                 (call, 0, &argument) &&
             argument.argument_value_id == requests[1].value_id &&
             DSL_Builder_Select_PU(pu), "live call ABI argument");
    }

    UINT32 elided_count = 0x5a5a5a5a;
    BOOL elided = DSL_IR_Elide_Dead_Native_Constants
        (pu, requests, 2, stderr, &elided_count);
    if (negative != NULL) {
        DSL_IR_VALUE_RECORD first;
        DSL_IR_VALUE_RECORD second;
        DEAD_BATCH_CHECK
            (!elided && elided_count == 0x5a5a5a5a &&
             Find_STID_And_Block(body, requests[0].st, NULL) ==
                 definitions[0] &&
             Find_STID_And_Block
                 (body, DSL_Builder_Get_Value_Result_Symbol(constants[1]),
                  NULL) == definitions[1] &&
             DSL_IR_Image_Get_Value
                 (DSL_Builder_Get_Value_Image_Id(constants[0]), &first) &&
             DSL_IR_Image_Get_Value
                 (DSL_Builder_Get_Value_Image_Id(constants[1]), &second) &&
             first.flags == DSL_IR_VALUE_FLAG_NONE &&
             second.flags == DSL_IR_VALUE_FLAG_NONE,
             "complete-array rejection leaves both definitions live");
        return 0;
    }
    DEAD_BATCH_CHECK
        (elided && elided_count == 2 &&
         DSL_Gatekeeper_Verify_No_Native_PU(pu, stderr) &&
         DSL_IR_Image_Validate(stderr) &&
         DSL_IR_Image_Validate_Lowered_Relations(stderr),
         "batch elision and verifier");
    for (UINT32 i = 0; i < 2; ++i) {
        DSL_IR_VALUE_RECORD value;
        DSL_IR_NODE_RECORD node;
        DEAD_BATCH_CHECK
            (Find_STID_And_Block(body, requests[i].st, NULL) == NULL &&
             DSL_IR_Image_Get_Value(requests[i].value_id, &value) &&
             DSL_IR_Image_Get_Node(requests[i].node_id, &node) &&
             value.flags == DSL_IR_VALUE_FLAG_DEAD_ELIDED &&
             (node.flags & DSL_IR_NODE_FLAG_DEAD_ELIDED) != 0,
             "non-executable provenance retained");
    }
    if (discard) {
        std::string temporary(artifact);
        temporary += ".tmp";
        (void) unlink(temporary.c_str());
        DEAD_BATCH_CHECK
            (Open_Standard_Only_Output_Info
                 ((char *)temporary.c_str(), pu) != NULL,
             "incomplete standard-only output open");
        Discard_Output_Info();
        DEAD_BATCH_CHECK
            (unlink(temporary.c_str()) == 0 &&
             access(temporary.c_str(), F_OK) != 0,
             "discarded temporary output removed");
        DEAD_BATCH_CHECK
            (Open_Standard_Only_Output_Info((char *)artifact, pu) != NULL,
             "standard-only output retry");
        Write_PU_Info(pu);
        Write_Global_Info(pu);
        Close_Output_Info();
    } else {
        DEAD_BATCH_CHECK
            (Write_Runtime_Interface_Artifact(artifact, pu, NULL),
             "mapped dead-provenance image");
    }
    printf("DSL dead native constant batch passed\n");
#undef DEAD_BATCH_CHECK
    return 0;
}

static void
Init_Shape_Solver_Descriptor
        (DSL_BUILDER_TENSOR_DESCRIPTOR *descriptor,
         const char *shape)
{
    memset(descriptor, 0, sizeof(*descriptor));
    descriptor->type_core.kind = "tensor";
    descriptor->type_core.dtype = "float32";
    descriptor->type_core.rank = 2;
    descriptor->type_core.logical_shape = shape;
    descriptor->traits.traits = "activation";
    descriptor->representation.layout = "row_major";
    descriptor->representation.sharding = "replicated";
    descriptor->representation.placement = "host";
    descriptor->representation.memory = "contiguous";
    descriptor->representation.quantization = "none";
}

static int
Check_Shape_Solver(void)
{
    const char *artifact = getenv("OPEN64_DSL_SHAPE_SP3_ARTIFACT");
    DSL_BUILDER_TENSOR_DESCRIPTOR complete_descriptor;
    DSL_BUILDER_TENSOR_DESCRIPTOR pending_descriptor;
    DSL_BUILDER_TENSOR_DESCRIPTOR conflict_descriptor;
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_VALUE inputs[2];
    DSL_BUILDER_VALUE kids[2];
    DSL_BUILDER_VALUE add;
    DSL_BUILDER_VALUE relu;
    TY_IDX complete_ty;
    TY_IDX pending_ty;
    TY_IDX conflict_ty;
    DSL_SHAPE_SOLVER_RESULT first;
    DSL_SHAPE_SOLVER_RESULT second;
    UINT32 type_count;
    DSL_IR_IMAGE_HEADER image_header;
    DSL_IR_IMAGE_HEADER image_after;
    int failed = 0;

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Common_Substrate();
    Init_Shape_Solver_Descriptor(&complete_descriptor, "[2,3]");
    Init_Shape_Solver_Descriptor(&pending_descriptor, "[2,<pending>]");
    Init_Shape_Solver_Descriptor(&conflict_descriptor, "[2,4]");
    complete_ty = DSL_Builder_Intern_Tensor_Type
                      ("shape_solver_complete", MTYPE_To_TY(MTYPE_F4),
                       &complete_descriptor);
    pending_ty = DSL_Builder_Intern_Tensor_Type
                     ("shape_solver_pending", MTYPE_To_TY(MTYPE_F4),
                      &pending_descriptor);
    conflict_ty = DSL_Builder_Intern_Tensor_Type
                      ("shape_solver_conflict", MTYPE_To_TY(MTYPE_F4),
                       &conflict_descriptor);
    pu = DSL_Builder_Create_Minimal_PU("dsl_shape_solver_sp3");
    UINT32 file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    inputs[0] = DSL_Builder_Create_Model_Input
                    ("shape_input0", complete_ty, 0);
    inputs[1] = DSL_Builder_Create_Model_Input
                    ("shape_input1", complete_ty, 1);
    kids[0] = inputs[0];
    kids[1] = inputs[1];
    attribute.name = "attr.broadcast_rule";
    attribute.value = "none";
    add = DSL_Builder_Create_Operator_With_Result
              (DSL_Opcode_Find(DSL_Domain_Find("common"),
                               DSL_OPCODE_COMMON_ADD, 1),
               1, kids, 2, &attribute, 1, "shape_add",
               artifact == NULL ? pending_ty : complete_ty);
    kids[0] = add;
    relu = DSL_Builder_Create_Operator_With_Result
               (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                "common.relu", 2),
                2, kids, 1, NULL, 0, "shape_relu",
                artifact == NULL ? pending_ty : complete_ty);
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = 81;
    position.statement_begin = 1;
    if (complete_ty == TY_IDX_ZERO || pending_ty == TY_IDX_ZERO ||
        conflict_ty == TY_IDX_ZERO || pu == NULL || file_id == 0 ||
        inputs[0] == NULL || inputs[1] == NULL || add == NULL ||
        relu == NULL ||
        !DSL_Builder_Set_Value_Source_Position(add, &position) ||
        (++position.line,
         !DSL_Builder_Set_Value_Source_Position(relu, &position)) ||
        !DSL_Builder_Append_PU_Value(pu, relu)) {
        fprintf(stderr, "SP3 shape solver fixture creation failed\n");
        return 1;
    }

    type_count = TY_Table_Size();
    DSL_IR_Image_Get_Header(&image_header);
    memset(&first, 0, sizeof(first));
    memset(&second, 0, sizeof(second));
    if (!DSL_Shape_Analyze_PU
             (pu, PU_Info_tree_ptr(pu), stderr, &first) ||
        !DSL_Shape_Analyze_PU
             (pu, PU_Info_tree_ptr(pu), stderr, &second) ||
        memcmp(&first, &second, sizeof(first)) != 0 ||
        first.visited_node_count != 2 || first.value_count != 4 ||
        first.contradiction_count != 0 ||
        (artifact == NULL && first.refinable_value_count != 2) ||
        (artifact != NULL && first.unchanged_value_count != 4) ||
        first.iteration_count == 0 || TY_Table_Size() != type_count) {
        fprintf(stderr, "SP3 deterministic fixed-point result changed\n");
        failed = 1;
    }
    DSL_IR_Image_Get_Header(&image_after);
    if (memcmp(&image_header, &image_after, sizeof(image_header)) != 0) {
        fprintf(stderr, "SP3 check-only solver mutated the DSL image\n");
        failed = 1;
    }

    if (artifact == NULL) {
        kids[0] = inputs[0];
        kids[1] = inputs[1];
        DSL_BUILDER_VALUE conflict =
            DSL_Builder_Create_Operator_With_Result
                (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                 DSL_OPCODE_COMMON_ADD, 1),
                 1, kids, 2, &attribute, 1, "shape_conflict",
                 conflict_ty);
        position.line = 91;
        if (conflict == NULL ||
            !DSL_Builder_Set_Value_Source_Position(conflict, &position) ||
            !DSL_Builder_Append_PU_Value(pu, conflict)) {
            fprintf(stderr, "SP3 contradiction fixture creation failed\n");
            failed = 1;
        } else {
            char diagnostic[2048];
            memset(diagnostic, 0, sizeof(diagnostic));
            FILE *stream = tmpfile();
            DSL_SHAPE_SOLVER_RESULT contradiction;
            BOOL accepted = DSL_Shape_Analyze_PU
                                (pu, PU_Info_tree_ptr(pu), stream,
                                 &contradiction);
            rewind(stream);
            fread(diagnostic, 1, sizeof(diagnostic) - 1, stream);
            fclose(stream);
            if (accepted || contradiction.contradiction_count == 0 ||
                strstr(diagnostic, "DSL-SHAPE-002") == NULL ||
                strstr(diagnostic, "line 91") == NULL) {
                fprintf(stderr,
                        "SP3 source-positioned contradiction changed: %s\n",
                        diagnostic);
                failed = 1;
            }
        }

        DSL_Builder_Begin_Program();
        DSL_Opcode_Register_Common_Substrate();
        DSL_BUILDER_PROGRAM_UNIT empty =
            DSL_Builder_Create_Minimal_PU("dsl_shape_solver_noop");
        DSL_SHAPE_SOLVER_RESULT noop;
        if (empty == NULL ||
            !DSL_Shape_Analyze_PU
                 (empty, PU_Info_tree_ptr(empty), stderr, &noop) ||
            noop.visited_node_count != 0 || noop.value_count != 0 ||
            noop.contradiction_count != 0) {
            fprintf(stderr, "SP3 non-DSL no-op behavior changed\n");
            failed = 1;
        }
    } else if (!failed) {
        request.path = artifact;
        request.flags = 0;
        (void) unlink(artifact);
        if (!DSL_Builder_Finalize_Mapped_Image(&request)) {
            fprintf(stderr, "SP3 mapped-image finalization failed\n");
            failed = 1;
        }
    }
    if (!failed)
        printf("SP3 check-only shape solver contract passed: "
               "nodes=%u values=%u unchanged=%u refinable=%u "
               "iterations=%u\n",
               first.visited_node_count, first.value_count,
               first.unchanged_value_count, first.refinable_value_count,
               first.iteration_count);
    return failed;
}

static void
Init_Symbolic_Shape_Descriptor
        (DSL_BUILDER_TENSOR_DESCRIPTOR *descriptor,
         const char *shape)
{
    memset(descriptor, 0, sizeof(*descriptor));
    descriptor->type_core.kind = "tensor";
    descriptor->type_core.dtype = "float32";
    descriptor->type_core.rank = 4;
    descriptor->type_core.logical_shape = shape;
    descriptor->traits.traits = "activation";
    descriptor->representation.layout = "BHSD";
    descriptor->representation.sharding = "replicated";
    descriptor->representation.placement = "host";
    descriptor->representation.memory = "contiguous";
    descriptor->representation.quantization = "none";
}

static int
Check_Symbolic_Shape_Solver(void)
{
    const char *artifact = getenv("OPEN64_DSL_SHAPE_SP9_ARTIFACT");
    if (artifact == NULL)
        artifact = getenv("OPEN64_DSL_SHAPE_SP8_ARTIFACT");
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_OPERATOR_ATTRIBUTE attributes[11];
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_VALUE query;
    DSL_BUILDER_VALUE key;
    DSL_BUILDER_VALUE value;
    DSL_BUILDER_VALUE attention;
    DSL_BUILDER_VALUE dynamic_input;
    DSL_BUILDER_VALUE dynamic_relu;
    DSL_BUILDER_VALUE matmul_left;
    DSL_BUILDER_VALUE matmul_right;
    DSL_BUILDER_VALUE matmul;
    DSL_BUILDER_VALUE broadcast_left;
    DSL_BUILDER_VALUE broadcast_right;
    DSL_BUILDER_VALUE broadcast_add;
    DSL_BUILDER_VALUE broadcast_mul;
    DSL_BUILDER_STATE key_state;
    DSL_BUILDER_STATE value_state;
    DSL_BUILDER_VALUE kids[3];
    DSL_BUILDER_OPERATOR_ATTRIBUTE matmul_attributes[4];
    DSL_BUILDER_OPERATOR_ATTRIBUTE broadcast_attribute;
    DSL_SHAPE_SOLVER_RESULT solver;
    DSL_BUILDER_VERIFY_RESULT verify;
    char diagnostic[4096];
    TY_IDX query_ty;
    TY_IDX updated_cache_ty;
    TY_IDX source_cache_ty;
    TY_IDX source_cache_ty_duplicate;
    TY_IDX dynamic_ty;
    TY_IDX pending_ty;
    TY_IDX matmul_left_ty;
    TY_IDX matmul_right_ty;
    TY_IDX matmul_result_ty;
    TY_IDX matmul_wrong_batch_ty;
    TY_IDX matmul_wrong_contract_ty;
    TY_IDX broadcast_left_ty;
    TY_IDX broadcast_right_ty;
    TY_IDX broadcast_result_ty;
    TY_IDX broadcast_incompatible_ty;
    char source_shape[128];
    char updated_shape[128];
    char expected_source[128];
    char expected_updated[128];
    char expected_matmul[256];
    int failed = 0;

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Transformer_Domain();
    pu = DSL_Builder_Create_Minimal_PU("dsl_shape_symbolic_sp8");
    if (pu == NULL)
        return 1;
    key_state = DSL_Builder_Declare_State_Object_With_Flags
                    (pu, "sp8.key_cache", DSL_STATE_KIND_MUTABLE_BUFFER,
                     DSL_STATE_OBJECT_UNIQUE_OWNERSHIP);
    value_state = DSL_Builder_Declare_State_Object_With_Flags
                      (pu, "sp8.value_cache",
                       DSL_STATE_KIND_MUTABLE_BUFFER,
                       DSL_STATE_OBJECT_UNIQUE_OWNERSHIP);
    UINT32 file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    snprintf(source_shape, sizeof(source_shape), "[1,4,L,8]");
    snprintf(updated_shape, sizeof(updated_shape), "[1,4,L+1,8]");
    snprintf(expected_source, sizeof(expected_source), "[1,4,L@pu%08x,8]",
             (unsigned int)PU_Info_proc_sym(pu));
    snprintf(expected_updated, sizeof(expected_updated),
             "[1,4,L@pu%08x+1,8]",
             (unsigned int)PU_Info_proc_sym(pu));

    Init_Symbolic_Shape_Descriptor(&descriptor, "[1,4,1,8]");
    query_ty = DSL_Builder_Intern_Tensor_Type
                   ("sp8_query", MTYPE_To_TY(MTYPE_F4), &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, source_shape);
    source_cache_ty = DSL_Builder_Intern_Tensor_Type
                          ("sp8_source_cache", MTYPE_To_TY(MTYPE_F4),
                           &descriptor);
    source_cache_ty_duplicate = DSL_Builder_Intern_Tensor_Type
                                    ("sp8_source_cache_duplicate",
                                     MTYPE_To_TY(MTYPE_F4), &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, updated_shape);
    updated_cache_ty = DSL_Builder_Intern_Tensor_Type
                           ("sp8_updated_cache", MTYPE_To_TY(MTYPE_F4),
                            &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, "[1,4,?,8]");
    dynamic_ty = DSL_Builder_Intern_Tensor_Type
                     ("sp8_runtime_dynamic", MTYPE_To_TY(MTYPE_F4),
                      &descriptor);
    Init_Symbolic_Shape_Descriptor
        (&descriptor, "[1,4,<pending>,8]");
    pending_ty = DSL_Builder_Intern_Tensor_Type
                     ("sp8_pending", MTYPE_To_TY(MTYPE_F4), &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, "[B,H,M,K]");
    matmul_left_ty = DSL_Builder_Intern_Tensor_Type
                         ("sp9_matmul_left", MTYPE_To_TY(MTYPE_F4),
                          &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, "[B,H,K,N]");
    matmul_right_ty = DSL_Builder_Intern_Tensor_Type
                          ("sp9_matmul_right", MTYPE_To_TY(MTYPE_F4),
                           &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, "[B,H,M,N]");
    matmul_result_ty = DSL_Builder_Intern_Tensor_Type
                           ("sp9_matmul_result", MTYPE_To_TY(MTYPE_F4),
                            &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, "[B,X,K,N]");
    matmul_wrong_batch_ty = DSL_Builder_Intern_Tensor_Type
                                ("sp9_matmul_wrong_batch",
                                 MTYPE_To_TY(MTYPE_F4), &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, "[B,H,X,N]");
    matmul_wrong_contract_ty = DSL_Builder_Intern_Tensor_Type
                                   ("sp9_matmul_wrong_contract",
                                    MTYPE_To_TY(MTYPE_F4), &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, "[2,1,3,1]");
    broadcast_left_ty = DSL_Builder_Intern_Tensor_Type
                            ("sp9_broadcast_left", MTYPE_To_TY(MTYPE_F4),
                             &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, "[1,4,1,5]");
    broadcast_right_ty = DSL_Builder_Intern_Tensor_Type
                             ("sp9_broadcast_right", MTYPE_To_TY(MTYPE_F4),
                              &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, "[2,4,3,5]");
    broadcast_result_ty = DSL_Builder_Intern_Tensor_Type
                              ("sp9_broadcast_result",
                               MTYPE_To_TY(MTYPE_F4), &descriptor);
    Init_Symbolic_Shape_Descriptor(&descriptor, "[7,6,3,5]");
    broadcast_incompatible_ty = DSL_Builder_Intern_Tensor_Type
                                    ("sp9_broadcast_incompatible",
                                     MTYPE_To_TY(MTYPE_F4), &descriptor);
    snprintf(expected_matmul, sizeof(expected_matmul),
             "[B@pu%08x,H@pu%08x,M@pu%08x,N@pu%08x]",
             (unsigned int)PU_Info_proc_sym(pu),
             (unsigned int)PU_Info_proc_sym(pu),
             (unsigned int)PU_Info_proc_sym(pu),
             (unsigned int)PU_Info_proc_sym(pu));
    if (file_id == 0 || key_state == NULL || value_state == NULL ||
        query_ty == TY_IDX_ZERO ||
        source_cache_ty == TY_IDX_ZERO || updated_cache_ty == TY_IDX_ZERO ||
        source_cache_ty_duplicate != source_cache_ty ||
        dynamic_ty == TY_IDX_ZERO || pending_ty == TY_IDX_ZERO ||
        matmul_left_ty == TY_IDX_ZERO || matmul_right_ty == TY_IDX_ZERO ||
        matmul_result_ty == TY_IDX_ZERO ||
        matmul_wrong_batch_ty == TY_IDX_ZERO ||
        matmul_wrong_contract_ty == TY_IDX_ZERO ||
        broadcast_left_ty == TY_IDX_ZERO ||
        broadcast_right_ty == TY_IDX_ZERO ||
        broadcast_result_ty == TY_IDX_ZERO ||
        broadcast_incompatible_ty == TY_IDX_ZERO ||
        strcmp(TY_tensor_attribute
                   (source_cache_ty, TY_TENSOR_SCHEMA_SHAPE),
               expected_source) != 0 ||
        strcmp(TY_tensor_attribute
                   (updated_cache_ty, TY_TENSOR_SCHEMA_SHAPE),
               expected_updated) != 0) {
        fprintf(stderr, "SP8 symbolic type normalization failed\n");
        return 1;
    }

    query = DSL_Builder_Create_Model_Input("sp8_query", query_ty, 0);
    key = DSL_Builder_Create_Model_Input
              ("sp8_updated_key", updated_cache_ty, 1);
    value = DSL_Builder_Create_Model_Input
                ("sp8_updated_value", updated_cache_ty, 2);
    dynamic_input = DSL_Builder_Create_Model_Input
                        ("sp8_dynamic_input", dynamic_ty, 3);
    matmul_left = DSL_Builder_Create_Model_Input
                      ("sp9_matmul_left", matmul_left_ty, 4);
    matmul_right = DSL_Builder_Create_Model_Input
                       ("sp9_matmul_right", matmul_right_ty, 5);
    broadcast_left = DSL_Builder_Create_Model_Input
                         ("sp9_broadcast_left", broadcast_left_ty, 6);
    broadcast_right = DSL_Builder_Create_Model_Input
                          ("sp9_broadcast_right", broadcast_right_ty, 7);
    const char *attribute_names[11] = {
        "attr.execution_mode", "attr.mask_mode", "attr.head_layout",
        "attr.query_heads", "attr.kv_heads", "attr.head_dim",
        "attr.scale_mode", "attr.softmax_axis", "attr.softmax_accum_dtype",
        "attr.cache_mode", "attr.cache_sequence_axis"
    };
    const char *attribute_values[11] = {
        "single_token_decode", "implicit_prefix_causal", "BHSD",
        "4", "4", "8", "inverse_sqrt_head_dim", "-1", "float32",
        "functional_append", "2"
    };
    for (UINT32 i = 0; i < 11; ++i) {
        attributes[i].name = attribute_names[i];
        attributes[i].value = attribute_values[i];
    }
    kids[0] = query;
    kids[1] = key;
    kids[2] = value;
    attention = DSL_Builder_Create_Operator_With_Result
                    (DSL_Opcode_Find
                         (DSL_Domain_Find("transformer"),
                          "transformer.attention", 2),
                     2, kids, 3, attributes, 11, "sp8_attention", query_ty);
    kids[0] = dynamic_input;
    dynamic_relu = DSL_Builder_Create_Operator_With_Result
                       (DSL_Opcode_Find
                            (DSL_Domain_Find("common"), "common.relu", 2),
                        2, kids, 1, NULL, 0, "sp8_dynamic_relu", dynamic_ty);
    const char *matmul_attribute_names[4] = {
        "attr.transpose_kid0", "attr.transpose_kid1",
        "attr.batch_rule", "attr.accum_dtype"
    };
    const char *matmul_attribute_values[4] = {
        "false", "false", "exact", "float32"
    };
    for (UINT32 i = 0; i < 4; ++i) {
        matmul_attributes[i].name = matmul_attribute_names[i];
        matmul_attributes[i].value = matmul_attribute_values[i];
    }
    kids[0] = matmul_left;
    kids[1] = matmul_right;
    matmul = DSL_Builder_Create_Operator_With_Result
                 (DSL_Opcode_Find
                      (DSL_Domain_Find("common"), "common.matmul", 2),
                  2, kids, 2, matmul_attributes, 4,
                  "sp9_symbolic_matmul", matmul_result_ty);
    broadcast_attribute.name = "attr.broadcast_rule";
    broadcast_attribute.value = "numpy";
    kids[0] = broadcast_left;
    kids[1] = broadcast_right;
    broadcast_add = DSL_Builder_Create_Operator_With_Result
                        (DSL_Opcode_Find
                             (DSL_Domain_Find("common"),
                              DSL_OPCODE_COMMON_ADD, 1),
                         1, kids, 2, &broadcast_attribute, 1,
                         "sp9_broadcast_add", broadcast_result_ty);
    broadcast_mul = DSL_Builder_Create_Operator_With_Result
                        (DSL_Opcode_Find
                             (DSL_Domain_Find("common"), "common.mul", 1),
                         1, kids, 2, &broadcast_attribute, 1,
                         "sp9_broadcast_mul", broadcast_result_ty);
    if (attention == NULL || matmul_left == NULL || matmul_right == NULL ||
        matmul == NULL || broadcast_left == NULL ||
        broadcast_right == NULL || broadcast_add == NULL ||
        broadcast_mul == NULL ||
        !DSL_Builder_Add_State_Effect
             (attention, key_state, DSL_STATE_EFFECT_MODIFY) ||
        !DSL_Builder_Add_State_Effect
             (attention, value_state, DSL_STATE_EFFECT_MODIFY))
        failed = 1;
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.statement_begin = 1;
    DSL_BUILDER_VALUE values[] = {
        query, key, value, attention, dynamic_input, dynamic_relu,
        matmul_left, matmul_right, matmul, broadcast_left, broadcast_right,
        broadcast_add, broadcast_mul
    };
    for (UINT32 i = 0; i < sizeof(values) / sizeof(values[0]); ++i) {
        position.line = 100 + i;
        if (values[i] == NULL ||
            !DSL_Builder_Set_Value_Source_Position(values[i], &position) ||
            !DSL_Builder_Append_PU_Value(pu, values[i]))
            failed = 1;
    }

    memset(&solver, 0, sizeof(solver));
    memset(&verify, 0, sizeof(verify));
    memset(diagnostic, 0, sizeof(diagnostic));
    verify.diagnostic = diagnostic;
    verify.diagnostic_capacity = sizeof(diagnostic);
    if (failed || !DSL_Shape_Analyze_PU
                      (pu, PU_Info_tree_ptr(pu), stderr, &solver) ||
        solver.contradiction_count != 0 || solver.pending_value_count != 0 ||
        solver.unresolved_value_count != 0 ||
        solver.symbolic_value_count != 5 ||
        solver.runtime_dynamic_value_count != 2 ||
        !DSL_Builder_Verify_Program(&verify) || verify.error_count != 0) {
        fprintf(stderr,
                "SP8 symbolic solver/gatekeeper failed: symbolic=%u "
                "dynamic=%u pending=%u unresolved=%u\n",
                solver.symbolic_value_count,
                solver.runtime_dynamic_value_count,
                solver.pending_value_count, solver.unresolved_value_count);
        fprintf(stderr, "%s", diagnostic);
        failed = 1;
    }

    DSL_IR_VALUE_RECORD matmul_value;
    DSL_IR_NODE_RECORD matmul_node;
    DSL_SHAPE_FACT matmul_operands[2];
    DSL_SHAPE_FACT matmul_result;
    DSL_SHAPE_INFERENCE_INPUT inference;
    char inferred_shape[256];
    memset(&matmul_value, 0, sizeof(matmul_value));
    memset(&matmul_node, 0, sizeof(matmul_node));
    memset(&inference, 0, sizeof(inference));
    TY_IDX matmul_operand_types[2] = {
        matmul_left_ty, matmul_right_ty
    };
    if (!failed &&
        (!DSL_IR_Image_Find_Value
             (DSL_Builder_Get_Value_Result_Symbol(matmul),
              "sp9_symbolic_matmul", &matmul_value) ||
         !DSL_IR_Image_Get_Node
             (matmul_value.producer_node_id, &matmul_node) ||
         !DSL_Shape_Fact_From_Type
             (matmul_left_ty, &matmul_operands[0]) ||
         !DSL_Shape_Fact_From_Type
             (matmul_right_ty, &matmul_operands[1]))) {
        fprintf(stderr, "SP9 symbolic matmul setup failed\n");
        failed = 1;
    }
    inference.dsl_operator = OPR_DSLMATMUL;
    inference.version = 2;
    inference.node = &matmul_node;
    inference.operand_types = matmul_operand_types;
    inference.operand_facts = matmul_operands;
    inference.operand_count = 2;
    inference.result_ty = matmul_result_ty;
    if (!failed &&
        (DSL_Shape_Infer_Operator(&inference, &matmul_result) !=
             DSL_SHAPE_INFERENCE_COMPLETE ||
         !DSL_Shape_Format_Fact
             (&matmul_result, inferred_shape, sizeof(inferred_shape)) ||
         strcmp(inferred_shape, expected_matmul) != 0)) {
        fprintf(stderr, "SP9 symbolic matmul inference changed: %s\n",
                inferred_shape);
        failed = 1;
    }

    DSL_SHAPE_FACT invalid_operand;
    BOOL rejected_wrong_batch = FALSE;
    BOOL rejected_wrong_contract = FALSE;
    if (!failed && DSL_Shape_Fact_From_Type
                       (matmul_wrong_batch_ty, &invalid_operand)) {
        matmul_operand_types[1] = matmul_wrong_batch_ty;
        matmul_operands[1] = invalid_operand;
        rejected_wrong_batch =
            DSL_Shape_Infer_Operator(&inference, &matmul_result) ==
                DSL_SHAPE_INFERENCE_CONTRADICTION;
    }
    if (!failed && DSL_Shape_Fact_From_Type
                       (matmul_wrong_contract_ty, &invalid_operand)) {
        matmul_operand_types[1] = matmul_wrong_contract_ty;
        matmul_operands[1] = invalid_operand;
        rejected_wrong_contract =
            DSL_Shape_Infer_Operator(&inference, &matmul_result) ==
                DSL_SHAPE_INFERENCE_CONTRADICTION;
    }
    if (!failed && (!rejected_wrong_batch || !rejected_wrong_contract)) {
        fprintf(stderr,
                "SP9 symbolic matmul accepted an unproved batch or "
                "contraction\n");
        failed = 1;
    }

    DSL_SHAPE_FACT broadcast_operands[2];
    DSL_SHAPE_FACT broadcast_result;
    TY_IDX broadcast_operand_types[2] = {
        broadcast_left_ty, broadcast_incompatible_ty
    };
    inference.dsl_operator = OPR_DSLADD;
    inference.version = 1;
    inference.node = NULL;
    DSL_IR_VALUE_RECORD broadcast_value;
    DSL_IR_NODE_RECORD broadcast_node;
    memset(&broadcast_value, 0, sizeof(broadcast_value));
    memset(&broadcast_node, 0, sizeof(broadcast_node));
    if (!failed &&
        (!DSL_IR_Image_Find_Value
             (DSL_Builder_Get_Value_Result_Symbol(broadcast_add),
              "sp9_broadcast_add", &broadcast_value) ||
         !DSL_IR_Image_Get_Node
             (broadcast_value.producer_node_id, &broadcast_node) ||
         !DSL_Shape_Fact_From_Type
             (broadcast_left_ty, &broadcast_operands[0]) ||
         !DSL_Shape_Fact_From_Type
             (broadcast_incompatible_ty, &broadcast_operands[1]))) {
        fprintf(stderr, "SP9 incompatible broadcast setup failed\n");
        failed = 1;
    }
    inference.node = &broadcast_node;
    inference.operand_types = broadcast_operand_types;
    inference.operand_facts = broadcast_operands;
    inference.operand_count = 2;
    inference.result_ty = broadcast_result_ty;
    if (!failed &&
        DSL_Shape_Infer_Operator(&inference, &broadcast_result) !=
            DSL_SHAPE_INFERENCE_CONTRADICTION) {
        fprintf(stderr, "SP9 accepted an impossible NumPy broadcast\n");
        failed = 1;
    }

    if (!failed && artifact != NULL && artifact[0] != '\0') {
        DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
        request.path = artifact;
        request.flags = 0;
        (void) unlink(artifact);
        if (!DSL_Builder_Finalize_Mapped_Image(&request)) {
            fprintf(stderr, "SP8 mapped-image finalization failed\n");
            failed = 1;
        }
    }

    if (artifact == NULL) {
        char normalized[128];
        if (DSL_Shape_Normalize_Logical_Shape
                (ST_IDX_ZERO, "[L]", 1, normalized,
                 sizeof(normalized)) ||
            DSL_Shape_Normalize_Logical_Shape
                (PU_Info_proc_sym(pu), "[L*2]", 1, normalized,
                 sizeof(normalized))) {
            fprintf(stderr, "SP8 invalid symbolic forms were accepted\n");
            failed = 1;
        }

        DSL_Builder_Begin_Program();
        DSL_Opcode_Register_Common_Substrate();
        DSL_BUILDER_PROGRAM_UNIT dynamic_pu =
            DSL_Builder_Create_Minimal_PU("dsl_shape_dynamic_sp8");
        Init_Symbolic_Shape_Descriptor(&descriptor, "[1,4,?,8]");
        TY_IDX unproved_ty = DSL_Builder_Intern_Tensor_Type
                                 ("sp8_unproved", MTYPE_To_TY(MTYPE_F4),
                                  &descriptor);
        DSL_BUILDER_VALUE unproved_kids[2];
        unproved_kids[0] = DSL_Builder_Create_Model_Input
                               ("sp8_unproved0", unproved_ty, 0);
        unproved_kids[1] = DSL_Builder_Create_Model_Input
                               ("sp8_unproved1", unproved_ty, 1);
        DSL_BUILDER_OPERATOR_ATTRIBUTE broadcast;
        broadcast.name = "attr.broadcast_rule";
        broadcast.value = "none";
        DSL_BUILDER_VALUE unproved_add =
            DSL_Builder_Create_Operator_With_Result
                (DSL_Opcode_Find
                     (DSL_Domain_Find("common"), DSL_OPCODE_COMMON_ADD, 1),
                 1, unproved_kids, 2, &broadcast, 1,
                 "sp8_unproved_add", unproved_ty);
        DSL_SHAPE_SOLVER_RESULT unproved_result;
        memset(&unproved_result, 0, sizeof(unproved_result));
        if (dynamic_pu == NULL || unproved_ty == TY_IDX_ZERO ||
            unproved_kids[0] == NULL || unproved_kids[1] == NULL ||
            unproved_add == NULL ||
            !DSL_Builder_Append_PU_Value(dynamic_pu, unproved_add) ||
            DSL_Shape_Analyze_PU
                (dynamic_pu, PU_Info_tree_ptr(dynamic_pu), NULL,
                 &unproved_result) ||
            unproved_result.contradiction_count == 0) {
            fprintf(stderr,
                    "SP8 anonymous multi-operand proof did not fail closed\n");
            failed = 1;
        }

        DSL_Builder_Begin_Program();
        DSL_Opcode_Register_Common_Substrate();
        DSL_BUILDER_PROGRAM_UNIT pending_pu =
            DSL_Builder_Create_Minimal_PU("dsl_shape_pending_sp8");
        Init_Symbolic_Shape_Descriptor
            (&descriptor, "[1,4,<pending>,8]");
        TY_IDX incomplete_ty = DSL_Builder_Intern_Tensor_Type
                                   ("sp8_incomplete",
                                    MTYPE_To_TY(MTYPE_F4), &descriptor);
        DSL_BUILDER_VALUE incomplete = DSL_Builder_Create_Model_Input
                                           ("sp8_incomplete", incomplete_ty,
                                            0);
        if (pending_pu == NULL || incomplete_ty == TY_IDX_ZERO ||
            incomplete == NULL ||
            !DSL_Builder_Append_PU_Value(pending_pu, incomplete) ||
            DSL_Builder_Verify_Program(&verify)) {
            fprintf(stderr, "SP8 pending shape reached strict lowering gate\n");
            failed = 1;
        }

        DSL_Builder_Begin_Program();
        DSL_Opcode_Register_Common_Substrate();
        DSL_BUILDER_PROGRAM_UNIT scope0 =
            DSL_Builder_Create_Minimal_PU("dsl_shape_scope0_sp8");
        Init_Symbolic_Shape_Descriptor(&descriptor, "[1,4,L,8]");
        TY_IDX scope0_ty = DSL_Builder_Intern_Tensor_Type
                               ("sp8_scope0", MTYPE_To_TY(MTYPE_F4),
                                &descriptor);
        DSL_BUILDER_PROGRAM_UNIT scope1 =
            DSL_Builder_Create_Minimal_PU("dsl_shape_scope1_sp8");
        TY_IDX scope1_ty = DSL_Builder_Intern_Tensor_Type
                               ("sp8_scope1", MTYPE_To_TY(MTYPE_F4),
                                &descriptor);
        const char *scope0_shape = scope0_ty == TY_IDX_ZERO ? NULL :
            TY_tensor_attribute(scope0_ty, TY_TENSOR_SCHEMA_SHAPE);
        const char *scope1_shape = scope1_ty == TY_IDX_ZERO ? NULL :
            TY_tensor_attribute(scope1_ty, TY_TENSOR_SCHEMA_SHAPE);
        if (scope0 == NULL || scope1 == NULL || scope0_shape == NULL ||
            scope1_shape == NULL || strcmp(scope0_shape, scope1_shape) == 0 ||
            strstr(scope0_shape, "L@pu") == NULL ||
            strstr(scope1_shape, "L@pu") == NULL) {
            fprintf(stderr, "SP8 per-PU symbol scoping failed\n");
            failed = 1;
        }
    }

    if (!failed) {
        printf("SP8 symbolic shape contract passed: symbolic=%u "
               "runtime_dynamic=%u\n",
               solver.symbolic_value_count,
               solver.runtime_dynamic_value_count);
        if (getenv("OPEN64_DSL_SHAPE_SP9_ONLY") != NULL)
            printf("SP9 broadcast and symbolic matmul contract passed\n");
    }
    return failed;
}

static unsigned char *
Capture_DSL_IR_Image (UINT64 *image_size)
{
    DSL_IR_IMAGE_HEADER header;
    DSL_IR_Image_Get_Header(&header);
    UINT64 size = DSL_IR_IMAGE_HEADER_SIZE +
        (UINT64)header.opcode_descriptor_count *
            DSL_IR_OPCODE_DESCRIPTOR_RECORD_SIZE +
        (UINT64)header.node_count * DSL_IR_NODE_RECORD_SIZE +
        (UINT64)header.attribute_count * DSL_IR_ATTRIBUTE_RECORD_SIZE +
        (UINT64)header.value_count * DSL_IR_VALUE_RECORD_SIZE +
        (UINT64)header.value_reference_count *
            DSL_IR_VALUE_REFERENCE_RECORD_SIZE;
    unsigned char *bytes = new unsigned char[size];
    unsigned char *cursor = bytes;
    memcpy(cursor, &header, sizeof(header));
    cursor += DSL_IR_IMAGE_HEADER_SIZE;
    for (UINT32 i = 1; i <= header.opcode_descriptor_count; ++i) {
        DSL_IR_OPCODE_DESCRIPTOR_RECORD record;
        DSL_IR_Image_Get_Opcode_Descriptor(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_IR_OPCODE_DESCRIPTOR_RECORD_SIZE;
    }
    for (UINT32 i = 1; i <= header.node_count; ++i) {
        DSL_IR_NODE_RECORD record;
        DSL_IR_Image_Get_Node(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_IR_NODE_RECORD_SIZE;
    }
    for (UINT32 i = 1; i <= header.attribute_count; ++i) {
        DSL_IR_ATTRIBUTE_RECORD record;
        DSL_IR_Image_Get_Attribute(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_IR_ATTRIBUTE_RECORD_SIZE;
    }
    for (UINT32 i = 1; i <= header.value_count; ++i) {
        DSL_IR_VALUE_RECORD record;
        DSL_IR_Image_Get_Value(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_IR_VALUE_RECORD_SIZE;
    }
    for (UINT32 i = 1; i <= header.value_reference_count; ++i) {
        DSL_IR_VALUE_REFERENCE_RECORD record;
        DSL_IR_Image_Get_Value_Reference(i, &record);
        memcpy(cursor, &record, sizeof(record));
        cursor += DSL_IR_VALUE_REFERENCE_RECORD_SIZE;
    }
    *image_size = size;
    return bytes;
}

static int
Check_DSL_Value_Retirement(void)
{
    const char *artifact = getenv("OPEN64_DSL_VALUE_RETIRE_ARTIFACT");
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_SOURCE_POSITION position;
    DSL_BUILDER_PROGRAM_UNIT pu;
    DSL_BUILDER_VALUE input;
    DSL_BUILDER_VALUE values[3];
    DSL_BUILDER_VALUE kid[1];
    DSL_IR_NATIVE_VALUE_RETIRE_REQUEST request;
    DSL_IR_NODE_RECORD retired_node;
    DSL_IR_VALUE_RECORD retired_value;
    DSL_IR_VALUE_ID target;
    DSL_BUILDER_MAPPED_IMAGE_REQUEST image_request;
    WN *body;
    WN *replacement_definition;
    WN *retiring_definition;
    WN *consumer_definition;
    WN *address_use;
    WN *nested_block;
    WN *nested_if;
    TY_IDX ty;
    TY_IDX pointer_ty;
    int failed = 0;
#define RETIRE_CHECK(condition, message) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "DSL retirement check failed: %s\n", message); \
            failed = 1; \
        } \
    } while (0)

    RETIRE_CHECK(DSL_Builder_Begin_Program(), "program initialization");
    DSL_Opcode_Register_Common_Substrate();
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 2;
    descriptor.type_core.logical_shape = "[2,2]";
    descriptor.traits.traits = "activation";
    descriptor.representation.layout = "row_major";
    descriptor.representation.sharding = "replicated";
    descriptor.representation.placement = "host";
    descriptor.representation.memory = "contiguous";
    descriptor.representation.quantization = "none";
    ty = DSL_Builder_Intern_Tensor_Type
             ("retire_f32_2x2", MTYPE_To_TY(MTYPE_F4), &descriptor);
    pu = DSL_Builder_Create_Minimal_PU("dsl_value_retirement");
    UINT32 file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    input = DSL_Builder_Create_Model_Input("input", ty, 0);
    kid[0] = input;
    values[0] = DSL_Builder_Create_Operator_With_Result
                    (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                     "common.relu", 2),
                     2, kid, 1, NULL, 0, "relu_first", ty);
    kid[0] = values[0];
    values[1] = DSL_Builder_Create_Operator_With_Result
                    (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                     "common.relu", 2),
                     2, kid, 1, NULL, 0, "relu_retired", ty);
    kid[0] = values[1];
    values[2] = DSL_Builder_Create_Operator_With_Result
                    (DSL_Opcode_Find(DSL_Domain_Find("common"),
                                     "common.relu", 2),
                     2, kid, 1, NULL, 0, "relu_consumer", ty);
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = __LINE__ + 1;
    position.statement_begin = 1;
    RETIRE_CHECK(ty != TY_IDX_ZERO && pu != NULL && file_id != 0 &&
                 input != NULL && values[0] != NULL && values[1] != NULL &&
                 values[2] != NULL,
                 "retirement fixture creation");
    DSL_Builder_Set_Value_Source_Position(input, &position);
    for (UINT32 i = 0; i < 3; ++i) {
        ++position.line;
        DSL_Builder_Set_Value_Source_Position(values[i], &position);
    }
    RETIRE_CHECK(DSL_Builder_Append_PU_Value(pu, values[2]),
                 "materialize expression chain");

    body = WN_func_body(PU_Info_tree_ptr(pu));
    replacement_definition = Find_STID_In_Block
        (body, DSL_Builder_Get_Value_Result_Symbol(values[0]));
    retiring_definition = Find_STID_In_Block
        (body, DSL_Builder_Get_Value_Result_Symbol(values[1]));
    consumer_definition = Find_STID_In_Block
        (body, DSL_Builder_Get_Value_Result_Symbol(values[2]));
    memset(&request, 0, sizeof(request));
    request.replacement_definition = replacement_definition;
    request.replacement_value_id = DSL_Builder_Get_Value_Image_Id(values[0]);
    request.retiring_definition = retiring_definition;
    request.retiring_value_id = DSL_Builder_Get_Value_Image_Id(values[1]);
    request.expected_retiring_operator = OPR_DSLRELU;
    request.expected_retiring_version = 2;
    request.replacement_operand_ordinal = 0;
    pointer_ty = Make_Pointer_Type(ty);
    address_use = WN_CreateEval
        (WN_CreateLda(OPR_LDA, Pointer_Mtype, MTYPE_V, 0, pointer_ty,
                      DSL_Builder_Get_Value_Result_Symbol(values[1])));
    WN_INSERT_BlockAfter(body, retiring_definition, address_use);
    RETIRE_CHECK
        (!DSL_IR_Redirect_And_Retire_Native_Value
              (pu, &request) &&
         Find_STID_In_Block
             (body, DSL_Builder_Get_Value_Result_Symbol(values[1])) != NULL &&
         WN_st_idx(WN_kid0(WN_kid0(consumer_definition))) ==
             DSL_Builder_Get_Value_Result_Symbol(values[1]),
         "address-taken value rejects without mutation");
    WN_EXTRACT_FromBlock(body, address_use);
    WN_DELETE_Tree(address_use);
    WN_EXTRACT_FromBlock(body, replacement_definition);
    WN_EXTRACT_FromBlock(body, retiring_definition);
    nested_block = WN_CreateBlock();
    WN_INSERT_BlockLast(nested_block, replacement_definition);
    WN_INSERT_BlockLast(nested_block, retiring_definition);
    nested_if = WN_CreateIf(WN_Intconst(MTYPE_I4, 1), nested_block,
                            WN_CreateBlock());
    WN_INSERT_BlockBefore(body, consumer_definition, nested_if);
    RETIRE_CHECK
        (!DSL_IR_Redirect_And_Retire_Native_Value
              (pu, &request) &&
         Find_STID_In_Block
             (nested_block,
              DSL_Builder_Get_Value_Result_Symbol(values[1])) != NULL &&
         WN_st_idx(WN_kid0(WN_kid0(consumer_definition))) ==
             DSL_Builder_Get_Value_Result_Symbol(values[1]),
         "use outside the defining block rejects without mutation");
    WN_EXTRACT_FromBlock(nested_block, replacement_definition);
    WN_EXTRACT_FromBlock(nested_block, retiring_definition);
    WN_EXTRACT_FromBlock(body, nested_if);
    WN_DELETE_Tree(nested_if);
    WN_INSERT_BlockBefore(body, consumer_definition, replacement_definition);
    WN_INSERT_BlockAfter(body, replacement_definition, retiring_definition);
    RETIRE_CHECK
        (replacement_definition != NULL && retiring_definition != NULL &&
         consumer_definition != NULL &&
         DSL_IR_Redirect_And_Retire_Native_Value
             (pu, &request),
         "redirect and retire pure value");
    RETIRE_CHECK
        (Find_STID_In_Block
             (body, DSL_Builder_Get_Value_Result_Symbol(values[1])) == NULL &&
         WN_st_idx(WN_kid0(WN_kid0(consumer_definition))) ==
             DSL_Builder_Get_Value_Result_Symbol(values[0]) &&
         DSL_IR_Image_Executable_Node_Count() + 1 ==
             DSL_IR_Image_Node_Count(),
         "tree use and executable count reflect retirement");
    RETIRE_CHECK
        (DSL_IR_Image_Get_Value(request.retiring_value_id, &retired_value) &&
         DSL_IR_Image_Get_Node(retired_value.producer_node_id, &retired_node) &&
         (retired_node.flags & DSL_IR_NODE_FLAG_RETIRED) != 0 &&
         (retired_value.flags & DSL_IR_VALUE_FLAG_REDIRECTED) != 0 &&
         DSL_IR_Image_Value_Redirect_Target(retired_value.id, &target) &&
         target == request.replacement_value_id &&
         DSL_IR_Image_Validate(stderr),
         "retirement evidence remains mapped-image valid");

    UINT64 image_size = 0;
    unsigned char *image_bytes = Capture_DSL_IR_Image(&image_size);
    DSL_IR_IMAGE_HEADER *header = (DSL_IR_IMAGE_HEADER *)image_bytes;
    DSL_IR_OPCODE_DESCRIPTOR_RECORD *descriptors =
        (DSL_IR_OPCODE_DESCRIPTOR_RECORD *)
            (image_bytes + DSL_IR_IMAGE_HEADER_SIZE);
    DSL_IR_NODE_RECORD *nodes = (DSL_IR_NODE_RECORD *)
        ((unsigned char *)descriptors +
         (UINT64)header->opcode_descriptor_count *
             DSL_IR_OPCODE_DESCRIPTOR_RECORD_SIZE);
    DSL_IR_ATTRIBUTE_RECORD *attributes = (DSL_IR_ATTRIBUTE_RECORD *)
        ((unsigned char *)nodes +
         (UINT64)header->node_count * DSL_IR_NODE_RECORD_SIZE);
    DSL_IR_VALUE_RECORD *image_values = (DSL_IR_VALUE_RECORD *)
        ((unsigned char *)attributes +
         (UINT64)header->attribute_count * DSL_IR_ATTRIBUTE_RECORD_SIZE);
    DSL_IR_VALUE_REFERENCE_RECORD *references =
        (DSL_IR_VALUE_REFERENCE_RECORD *)
            ((unsigned char *)image_values +
             (UINT64)header->value_count * DSL_IR_VALUE_RECORD_SIZE);
    DSL_IR_NODE_RECORD &retired_image_node =
        nodes[retired_value.producer_node_id - 1];
    UINT32 redirect_ordinal =
        (retired_image_node.flags & DSL_IR_NODE_REDIRECT_ORDINAL_MASK) >>
        DSL_IR_NODE_REDIRECT_ORDINAL_SHIFT;
    DSL_IR_VALUE_REFERENCE_RECORD &redirect_reference =
        references[retired_image_node.first_operand_reference_id - 1 +
                   redirect_ordinal];
    DSL_IR_VALUE_RECORD &redirect_value =
        image_values[redirect_reference.value_id - 1];
    DSL_IR_OPCODE_DESCRIPTOR_RECORD &retired_descriptor =
        descriptors[retired_image_node.opcode_descriptor_id - 1];
    DSL_IR_VALUE_ID saved_target = redirect_reference.value_id;
    TY_IDX saved_target_ty = redirect_value.ty;
    UINT32 saved_target_flags = redirect_value.flags;
    UINT32 saved_effect_model = retired_descriptor.effect_model;

    redirect_reference.value_id = retired_value.id;
    RETIRE_CHECK(!DSL_IR_Image_Load_Mapped(image_bytes, image_size, NULL),
                 "self redirect target rejects on mapped load");
    redirect_reference.value_id = saved_target;
    redirect_value.ty = MTYPE_To_TY(MTYPE_I4);
    RETIRE_CHECK(!DSL_IR_Image_Load_Mapped(image_bytes, image_size, NULL),
                 "wrong-TY redirect target rejects on mapped load");
    redirect_value.ty = saved_target_ty;
    redirect_value.flags = DSL_IR_VALUE_FLAG_REDIRECTED;
    RETIRE_CHECK(!DSL_IR_Image_Load_Mapped(image_bytes, image_size, NULL),
                 "redirect chain rejects on mapped load");
    redirect_value.flags = saved_target_flags;
    retired_descriptor.effect_model = DSL_EFFECT_MODEL_RUNTIME_EFFECT;
    RETIRE_CHECK(!DSL_IR_Image_Load_Mapped(image_bytes, image_size, NULL),
                 "effectful retired node rejects on mapped load");
    retired_descriptor.effect_model = saved_effect_model;
    RETIRE_CHECK(DSL_IR_Image_Load_Mapped(image_bytes, image_size, stderr),
                 "valid retired image reloads after malformed inputs");
    delete [] image_bytes;

    DSL_BUILDER_VALUE collision[3];
    kid[0] = input;
    collision[0] = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(DSL_Domain_Find("common"), "common.relu", 2),
         2, kid, 1, NULL, 0, "region_collision_first", ty);
    kid[0] = collision[0];
    collision[1] = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(DSL_Domain_Find("common"), "common.relu", 2),
         2, kid, 1, NULL, 0, "region_collision_retired", ty);
    kid[0] = collision[1];
    collision[2] = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(DSL_Domain_Find("common"), "common.relu", 2),
         2, kid, 1, NULL, 0, "region_collision_consumer", ty);
    RETIRE_CHECK(collision[0] != NULL && collision[1] != NULL &&
                 collision[2] != NULL &&
                 DSL_Builder_Append_PU_Value(pu, collision[2]),
                 "REGION collision fixture values");
    DSL_REGION collision_region =
        DSL_Region_Create(pu, NULL, "cnn.basic_block", 1);
    RETIRE_CHECK
        (collision_region != NULL &&
         DSL_Region_Declare_Symbol
             (collision_region,
              DSL_Builder_Get_Value_Result_Symbol(collision[0]),
              DSL_REGION_VALUE_INPUT, 0, DSL_REGION_INTERFACE_FLAG_NONE) &&
         DSL_Region_Declare_Symbol
             (collision_region,
              DSL_Builder_Get_Value_Result_Symbol(collision[1]),
              DSL_REGION_VALUE_INPUT, 1, DSL_REGION_INTERFACE_FLAG_NONE) &&
         DSL_Region_Append_To_PU(collision_region) &&
         DSL_Region_Verify_PU(pu, stderr),
         "valid REGION interfaces before redirect");
    char region_before[2048];
    char region_after[2048];
    FILE *region_dump = tmpfile();
    RETIRE_CHECK(region_dump != NULL, "REGION preflight trace creation");
    size_t region_before_size = 0;
    if (region_dump != NULL) {
        DSL_Region_Print_PU(region_dump, pu);
        rewind(region_dump);
        region_before_size = fread(region_before, 1,
                                   sizeof(region_before) - 1, region_dump);
        region_before[region_before_size] = '\0';
        fclose(region_dump);
    }
    replacement_definition = Find_STID_In_Block
        (body, DSL_Builder_Get_Value_Result_Symbol(collision[0]));
    retiring_definition = Find_STID_In_Block
        (body, DSL_Builder_Get_Value_Result_Symbol(collision[1]));
    consumer_definition = Find_STID_In_Block
        (body, DSL_Builder_Get_Value_Result_Symbol(collision[2]));
    request.replacement_definition = replacement_definition;
    request.replacement_value_id =
        DSL_Builder_Get_Value_Image_Id(collision[0]);
    request.retiring_definition = retiring_definition;
    request.retiring_value_id = DSL_Builder_Get_Value_Image_Id(collision[1]);
    UINT32 collision_node_count = DSL_IR_Image_Node_Count();
    BOOL collision_rejected = !DSL_IR_Redirect_And_Retire_Native_Value
        (pu, &request);
    region_dump = tmpfile();
    size_t region_after_size = 0;
    if (region_dump != NULL) {
        DSL_Region_Print_PU(region_dump, pu);
        rewind(region_dump);
        region_after_size = fread(region_after, 1,
                                  sizeof(region_after) - 1, region_dump);
        region_after[region_after_size] = '\0';
        fclose(region_dump);
    }
    RETIRE_CHECK
        (collision_rejected && region_dump != NULL &&
         region_before_size == region_after_size &&
         strcmp(region_before, region_after) == 0 &&
         DSL_IR_Image_Node_Count() == collision_node_count &&
         Find_STID_In_Block
             (body, DSL_Builder_Get_Value_Result_Symbol(collision[1])) !=
                 NULL &&
         WN_st_idx(WN_kid0(WN_kid0(consumer_definition))) ==
             DSL_Builder_Get_Value_Result_Symbol(collision[1]) &&
         DSL_Region_Verify_PU(pu, stderr),
         "REGION redirect collision rejects without mutation");
    if (!failed && artifact != NULL && artifact[0] != '\0') {
        image_request.path = artifact;
        image_request.flags = 0;
        (void) unlink(artifact);
        RETIRE_CHECK(DSL_Builder_Finalize_Mapped_Image(&image_request),
                     "mapped-image finalization");
    }
    if (!failed)
        printf("DSL native value retirement contract passed\n");
#undef RETIRE_CHECK
    return failed;
}

static int
Check_DSL_View_Retirement(BOOL region_collision_only)
{
#define VIEW_CHECK(condition, stage) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "DSL view retirement failed: %s\n", stage); \
            return 1; \
        } \
    } while (0)

    const char *artifact = getenv("OPEN64_DSL_VIEW_RETIRE_ARTIFACT");
    VIEW_CHECK(DSL_Builder_Begin_Program(), "program initialization");
    DSL_Opcode_Register_Common_Substrate();
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 4;
    descriptor.type_core.logical_shape = "[1,64,1,1]";
    descriptor.traits.traits = "activation";
    descriptor.representation.layout = "NCHW";
    descriptor.representation.sharding = "replicated";
    descriptor.representation.placement = "host";
    descriptor.representation.memory = "contiguous";
    descriptor.representation.quantization = "none";
    TY_IDX pool_ty = DSL_Builder_Intern_Tensor_Type
        ("view_pool_f32_1x64x1x1", MTYPE_To_TY(MTYPE_F4), &descriptor);
    descriptor.type_core.rank = 2;
    descriptor.type_core.logical_shape = "[1,64]";
    TY_IDX flatten_ty = DSL_Builder_Intern_Tensor_Type
        ("view_flatten_f32_1x64", MTYPE_To_TY(MTYPE_F4), &descriptor);
    descriptor.type_core.logical_shape = "[1,63]";
    TY_IDX wrong_count_ty = DSL_Builder_Intern_Tensor_Type
        ("view_bad_f32_1x63", MTYPE_To_TY(MTYPE_F4), &descriptor);
    descriptor.type_core.logical_shape = "[1,64]";
    descriptor.representation.layout = "NC";
    TY_IDX wrong_layout_ty = DSL_Builder_Intern_Tensor_Type
        ("view_bad_layout_f32_1x64", MTYPE_To_TY(MTYPE_F4), &descriptor);
    descriptor.type_core.dtype = "float64";
    descriptor.representation.layout = "NCHW";
    TY_IDX wrong_dtype_ty = DSL_Builder_Intern_Tensor_Type
        ("view_bad_dtype_f64_1x64", MTYPE_To_TY(MTYPE_F8), &descriptor);
    VIEW_CHECK(pool_ty != TY_IDX_ZERO && flatten_ty != TY_IDX_ZERO &&
               pool_ty != flatten_ty &&
               DSL_Shape_Representation_Preserving_View
                   (pool_ty, flatten_ty) &&
               !DSL_Shape_Representation_Preserving_View
                   (pool_ty, wrong_count_ty) &&
               !DSL_Shape_Representation_Preserving_View
                   (pool_ty, wrong_layout_ty),
               "static representation contract");
    VIEW_CHECK(wrong_dtype_ty != TY_IDX_ZERO &&
               !DSL_Shape_Representation_Preserving_View
                   (pool_ty, wrong_dtype_ty) &&
               !DSL_Shape_Zero_Motion_View_Operator
                   (OPR_DSLTRANSPOSE, 1),
               "static representation contract");

    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("dsl_cross_ty_view_retirement");
    UINT32 file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    DSL_BUILDER_VALUE input =
        DSL_Builder_Create_Model_Input("pool_input", pool_ty, 0);
    DSL_BUILDER_VALUE kids[1] = { input };
    DSL_BUILDER_VALUE pool = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(DSL_Domain_Find("common"), "common.relu", 2),
         2, kids, 1, NULL, 0, "pool_result", pool_ty);
    DSL_BUILDER_OPERATOR_ATTRIBUTE attrs[2] = {
        { "attr.start_dim", "1" }, { "attr.end_dim", "-1" }
    };
    kids[0] = pool;
    DSL_BUILDER_VALUE view = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(DSL_Domain_Find("common"), "common.flatten", 2),
         2, kids, 1, attrs, 2, "flatten_view", flatten_ty);
    kids[0] = view;
    DSL_BUILDER_VALUE consumer = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(DSL_Domain_Find("common"), "common.flatten", 2),
         2, kids, 1, attrs, 2, "view_consumer", flatten_ty);
    VIEW_CHECK(pu != NULL && file_id != 0 && input != NULL && pool != NULL &&
               view != NULL && consumer != NULL,
               "view chain creation");
    DSL_BUILDER_SOURCE_POSITION position;
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = __LINE__ + 1;
    position.statement_begin = 1;
    DSL_Builder_Set_Value_Source_Position(input, &position);
    ++position.line;
    DSL_Builder_Set_Value_Source_Position(pool, &position);
    ++position.line;
    DSL_Builder_Set_Value_Source_Position(view, &position);
    ++position.line;
    DSL_Builder_Set_Value_Source_Position(consumer, &position);
    VIEW_CHECK(DSL_Builder_Append_PU_Value(pu, consumer),
               "materialize view chain");

    DSL_RUNTIME_VALUE_PROJECTION_REQUEST projected[2];
    memset(projected, 0, sizeof(projected));
    DSL_BUILDER_VALUE projected_values[2] = { pool, view };
    TY_IDX handle_ty = Create_Runtime_Interface_Handle_TY
        ("view_runtime_handle_v1");
    for (UINT32 i = 0; i < 2; ++i) {
        projected[i].owner_pu_st = PU_Info_proc_sym(pu);
        projected[i].source_value_id =
            DSL_Builder_Get_Value_Image_Id(projected_values[i]);
        projected[i].expected_source_st =
            DSL_Builder_Get_Value_Result_Symbol(projected_values[i]);
        projected[i].expected_source_ty = i == 0 ? pool_ty : flatten_ty;
        projected[i].handle_ty = handle_ty;
        projected[i].binding_kind = DSL_RUNTIME_BINDING_LOCAL_VALUE;
        projected[i].formal_ordinal =
            DSL_RUNTIME_INTERFACE_INVALID_ORDINAL;
    }
    DSL_RUNTIME_INTERFACE_PLAN plan;
    memset(&plan, 0, sizeof(plan));
    plan.values = projected;
    plan.value_count = 2;
    DSL_RUNTIME_INTERFACE_RESULT applied;
    VIEW_CHECK(handle_ty != TY_IDX_ZERO &&
               DSL_Runtime_Interface_Plan_Validate(&plan, stderr) &&
               DSL_Runtime_Interface_Apply_PU(pu, &plan, stderr, &applied) &&
               DSL_Runtime_Interface_Image_Validate(stderr),
               "local runtime projections");

    WN *body = WN_func_body(PU_Info_tree_ptr(pu));
    ST_IDX view_st = DSL_Builder_Get_Value_Result_Symbol(view);
    ST_IDX pool_st = DSL_Builder_Get_Value_Result_Symbol(pool);
    WN *pool_def = Find_STID_In_Block(body, pool_st);
    WN *view_def = Find_STID_In_Block(body, view_st);
    WN *consumer_def = Find_STID_In_Block
        (body, DSL_Builder_Get_Value_Result_Symbol(consumer));
    VIEW_CHECK(pool_def != NULL && view_def != NULL && consumer_def != NULL,
               "physical definitions");
    DSL_IR_NATIVE_VALUE_RETIRE_REQUEST request;
    memset(&request, 0, sizeof(request));
    request.replacement_definition = pool_def;
    request.replacement_value_id = DSL_Builder_Get_Value_Image_Id(pool);
    request.retiring_definition = view_def;
    request.retiring_value_id = DSL_Builder_Get_Value_Image_Id(view);
    request.expected_retiring_operator = OPR_DSLFLATTEN;
    request.expected_retiring_version = 2;
    request.replacement_operand_ordinal = 0;
    request.expected_retiring_version = 1;
    VIEW_CHECK(!DSL_IR_Redirect_And_Retire_Native_View(pu, &request) &&
               Find_STID_In_Block(body, view_st) == view_def &&
               WN_st_idx(WN_kid0(WN_kid0(consumer_def))) == view_st,
               "malformed request leaves tree unchanged");
    request.expected_retiring_version = 2;
    if (region_collision_only) {
        DSL_REGION collision = DSL_Region_Create
            (pu, NULL, "cnn.basic_block", 1);
        VIEW_CHECK(collision != NULL &&
                   DSL_Region_Declare_Symbol
                       (collision, pool_st, DSL_REGION_VALUE_INPUT, 0,
                        DSL_REGION_INTERFACE_FLAG_NONE) &&
                   DSL_Region_Declare_Symbol
                       (collision, view_st, DSL_REGION_VALUE_INPUT, 1,
                        DSL_REGION_INTERFACE_FLAG_NONE) &&
                   DSL_Region_Append_To_PU(collision) &&
                   DSL_Region_Verify_PU(pu, stderr),
                   "REGION collision setup");
        VIEW_CHECK(!DSL_IR_Redirect_And_Retire_Native_View(pu, &request) &&
                   Find_STID_In_Block(body, view_st) == view_def &&
                   WN_st_idx(WN_kid0(WN_kid0(consumer_def))) == view_st &&
                   DSL_IR_Image_Validate(stderr) &&
                   DSL_Runtime_Interface_Image_Validate(stderr) &&
                   DSL_Region_Verify_PU(pu, stderr),
                   "REGION collision leaves all owners unchanged");
        printf("DSL cross-TY view REGION rollback passed\n");
        return 0;
    }
    DSL_REGION region = DSL_Region_Create
        (pu, NULL, "cnn.basic_block", 1);
    VIEW_CHECK(region != NULL &&
               DSL_Region_Declare_Symbol
                   (region, view_st, DSL_REGION_VALUE_INPUT, 0,
                    DSL_REGION_INTERFACE_FLAG_NONE) &&
               DSL_Region_Append_To_PU(region) &&
               DSL_Region_Verify_PU(pu, stderr) &&
               DSL_Region_Symbol_Use_Count(pu, view_st) == 1,
               "single view REGION interface");
    VIEW_CHECK(DSL_IR_Redirect_And_Retire_Native_View(pu, &request),
               "commit cross-TY view retirement");
    WN *consumer_operand = WN_kid0(WN_kid0(consumer_def));
    DSL_IR_VALUE_RECORD retired_value;
    DSL_IR_NODE_RECORD retired_node;
    DSL_RUNTIME_VALUE_PROJECTION_RECORD projection;
    VIEW_CHECK(Find_STID_In_Block(body, view_st) == NULL &&
               WN_st_idx(consumer_operand) == pool_st &&
               WN_ty(consumer_operand) == pool_ty &&
               DSL_IR_Image_Get_Value(request.retiring_value_id,
                                      &retired_value) &&
               DSL_IR_Image_Get_Node(retired_value.producer_node_id,
                                     &retired_node) &&
               (retired_node.flags & DSL_IR_NODE_FLAG_RETIRED_VIEW) != 0 &&
               (retired_value.flags & DSL_IR_VALUE_FLAG_REDIRECTED) != 0 &&
               DSL_Runtime_Interface_Image_Get_Value(2, &projection) &&
               (projection.flags &
                DSL_RUNTIME_VALUE_PROJECTION_FLAG_RETIRED_VIEW) != 0 &&
               !DSL_Runtime_Interface_Image_Find_Value
                   (PU_Info_proc_sym(pu), retired_value.id, NULL) &&
               DSL_Region_Symbol_Use_Count(pu, view_st) == 0 &&
               DSL_Region_Symbol_Use_Count(pu, pool_st) == 1 &&
               DSL_Region_Verify_PU(pu, stderr) &&
               DSL_IR_Image_Validate(stderr) &&
               DSL_Runtime_Interface_Image_Validate(stderr),
               "view provenance and live use");
    DSL_GATEKEEPER_RESULT gatekeeper;
    VIEW_CHECK(DSL_Gatekeeper_Verify_Program(pu, stderr, &gatekeeper),
               "post-retirement gatekeeper");

    UINT64 runtime_size = 0;
    unsigned char *runtime =
        Capture_Runtime_Interface_Image(&runtime_size);
    DSL_RUNTIME_VALUE_PROJECTION_RECORD *runtime_values =
        (DSL_RUNTIME_VALUE_PROJECTION_RECORD *)
            (runtime + DSL_RUNTIME_INTERFACE_IMAGE_HEADER_SIZE);

    UINT64 image_size = 0;
    unsigned char *image = Capture_DSL_IR_Image(&image_size);
    DSL_IR_IMAGE_HEADER *header = (DSL_IR_IMAGE_HEADER *)image;
    DSL_IR_OPCODE_DESCRIPTOR_RECORD *descriptors =
        (DSL_IR_OPCODE_DESCRIPTOR_RECORD *)
            (image + DSL_IR_IMAGE_HEADER_SIZE);
    DSL_IR_NODE_RECORD *nodes = (DSL_IR_NODE_RECORD *)
        ((unsigned char *)descriptors +
         (UINT64)header->opcode_descriptor_count *
             DSL_IR_OPCODE_DESCRIPTOR_RECORD_SIZE);
    DSL_IR_ATTRIBUTE_RECORD *attributes = (DSL_IR_ATTRIBUTE_RECORD *)
        ((unsigned char *)nodes +
         (UINT64)header->node_count * DSL_IR_NODE_RECORD_SIZE);
    DSL_IR_VALUE_RECORD *image_values = (DSL_IR_VALUE_RECORD *)
        ((unsigned char *)attributes +
         (UINT64)header->attribute_count *
             DSL_IR_ATTRIBUTE_RECORD_SIZE);
    DSL_IR_NODE_RECORD &view_node =
        nodes[retired_value.producer_node_id - 1];
    UINT32 saved_flags = view_node.flags;
    view_node.flags &= ~DSL_IR_NODE_FLAG_RETIRED_VIEW;
    VIEW_CHECK(!DSL_IR_Image_Load_Mapped(image, image_size, NULL) &&
               DSL_IR_Image_Validate(stderr),
               "unmarked cross-TY mapped redirect rejects atomically");
    view_node.flags = saved_flags;
    TY_IDX saved_ty =
        image_values[request.replacement_value_id - 1].ty;
    image_values[request.replacement_value_id - 1].ty = wrong_count_ty;
    VIEW_CHECK(!DSL_IR_Image_Load_Mapped(image, image_size, NULL) &&
               DSL_IR_Image_Validate(stderr),
               "wrong-element-count mapped view rejects atomically");
    image_values[request.replacement_value_id - 1].ty = saved_ty;
    image_values[request.replacement_value_id - 1].ty = wrong_layout_ty;
    VIEW_CHECK(!DSL_IR_Image_Load_Mapped(image, image_size, NULL) &&
               DSL_IR_Image_Validate(stderr),
               "wrong-layout mapped view rejects atomically");
    image_values[request.replacement_value_id - 1].ty = saved_ty;
    VIEW_CHECK(DSL_IR_Image_Load_Mapped(image, image_size, stderr),
               "valid cross-TY image reopens");
    delete [] image;

    VIEW_CHECK(DSL_Runtime_Interface_Image_Load_Mapped
                   (runtime, runtime_size, stderr),
               "valid runtime view reopens");
    runtime_values[1].flags = 0;
    VIEW_CHECK(!DSL_Runtime_Interface_Image_Load_Mapped
                   (runtime, runtime_size, NULL) &&
               DSL_Runtime_Interface_Image_Validate(stderr),
               "unmarked runtime view rejects atomically");
    runtime_values[1].flags =
        DSL_RUNTIME_VALUE_PROJECTION_FLAG_RETIRED_VIEW;
    VIEW_CHECK(DSL_Runtime_Interface_Image_Load_Mapped
                   (runtime, runtime_size, stderr),
               "valid runtime view reopens");
    delete [] runtime;
    if (artifact != NULL && artifact[0] != '\0') {
        VIEW_CHECK(Write_Runtime_Interface_Artifact(artifact, pu, NULL),
                   "mapped view artifact");
    }
    printf("DSL cross-TY view retirement passed\n");
#undef VIEW_CHECK
    return 0;
}

static int
Check_PU_Clone_Image_Rows(void)
{
#define CLONE_IMAGE_CHECK(condition, stage) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "DSL PU clone image failed: %s\n", stage); \
            return 1; \
        } \
    } while (0)
    CLONE_IMAGE_CHECK(DSL_Builder_Begin_Program(), "program init");
    DSL_Opcode_Register_Common_Substrate();
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "float32";
    descriptor.type_core.rank = 1;
    descriptor.type_core.logical_shape = "[2]";
    TY_IDX ty = DSL_Builder_Intern_Tensor_Type
                    ("pu_clone_image_tensor", MTYPE_To_TY(MTYPE_F4),
                     &descriptor);
    DSL_BUILDER_PROGRAM_UNIT source =
        DSL_Builder_Create_Minimal_PU("pu_clone_image_source");
    UINT32 file_id = DSL_Builder_Register_Source_File(source, __FILE__);
    DSL_BUILDER_PU_SOURCE_IDENTITY source_identity;
    memset(&source_identity, 0, sizeof(source_identity));
    source_identity.canonical_definition_name = "PUCloneImage.source";
    source_identity.defining_module = "dsl_builder_contract_test";
    source_identity.defining_file = __FILE__;
    source_identity.defining_line = __LINE__;
    CLONE_IMAGE_CHECK
        (source != NULL && file_id != 0 &&
         DSL_Builder_Set_PU_Source_Identity(source, &source_identity),
         "source identity");
    DSL_BUILDER_SOURCE_POSITION position;
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = __LINE__;
    position.column = 1;
    position.statement_begin = 1;
    DSL_BUILDER_VALUE input = DSL_Builder_Declare_PU_Formal
        (source, "clone_input", 0, ty, &position);
    DSL_BUILDER_VALUE relu = DSL_Builder_Create_Operator_With_Result
        (DSL_Opcode_Find(DSL_Domain_Find("common"), "common.relu", 2),
         2, &input, 1, NULL, 0, "clone_relu", ty);
    CLONE_IMAGE_CHECK(ty != TY_IDX_ZERO && input != NULL,
                      "source formal");
    CLONE_IMAGE_CHECK(relu != NULL, "source ReLU");
    CLONE_IMAGE_CHECK
        (DSL_Builder_Set_Value_Source_Position(relu, &position) &&
         DSL_Builder_Append_PU_Value(source, relu),
         "source materialization");

    ST_IDX source_st = PU_Info_proc_sym(source);
    PU_IDX clone_pu_idx;
    PU &clone_pu = New_PU(clone_pu_idx);
    clone_pu = Pu_Table[ST_pu(St_Table[source_st])];
    ST *clone_st = New_ST(GLOBAL_SYMTAB);
    ST_Init(clone_st, Save_Str("pu_clone_image_variant"), CLASS_FUNC,
            SCLASS_TEXT, EXPORT_LOCAL, clone_pu_idx);
    Set_ST_Srcpos(*clone_st, ST_Srcpos(St_Table[source_st]));
    ST_IDX clone_st_idx = ST_st_idx(*clone_st);

    UINT32 nodes_before = DSL_IR_Image_Node_Count();
    UINT32 values_before = DSL_IR_Image_Value_Count();
    UINT32 formals_before = DSL_PU_Interface_Image_Formal_Count();
    UINT32 identities_before = DSL_Call_Image_PU_Identity_Count();
    DSL_PU_CLONE_VALUE_PAIR pairs[8];
    UINT32 pair_count = 0;
    DSL_PU_CLONE_IMAGE_SAVEPOINT savepoint;
    CLONE_IMAGE_CHECK
        (!DSL_IR_Image_Clone_PU_Values
             (source_st, ST_name(St_Table[source_st]),
              clone_st_idx, ST_name(St_Table[clone_st_idx]),
              pairs, 0, &pair_count,
              &savepoint) &&
         DSL_IR_Image_Node_Count() == nodes_before &&
         DSL_IR_Image_Value_Count() == values_before &&
         DSL_PU_Interface_Image_Formal_Count() == formals_before,
         "capacity rejection without mutation");
    CLONE_IMAGE_CHECK
        (DSL_IR_Image_Clone_PU_Values
             (source_st, ST_name(St_Table[source_st]),
              clone_st_idx, ST_name(St_Table[clone_st_idx]),
              pairs, 8, &pair_count,
              &savepoint) &&
         pair_count == 2 &&
         DSL_IR_Image_Node_Count() == nodes_before + 1 &&
         DSL_IR_Image_Value_Count() == values_before + 2 &&
         DSL_PU_Interface_Image_Formal_Count() == formals_before + 1 &&
         DSL_Call_Image_PU_Identity_Count() == identities_before + 1 &&
         DSL_IR_Image_Validate(stderr),
         "clone mapped rows");
    DSL_IR_VALUE_RECORD cloned_relu;
    CLONE_IMAGE_CHECK
        (DSL_IR_Image_Find_PU_Value
             (DSL_Builder_Get_Value_Result_Symbol(relu), "clone_relu",
              ST_name(St_Table[clone_st_idx]), &cloned_relu) &&
         cloned_relu.id != DSL_Builder_Get_Value_Image_Id(relu),
         "distinct cloned result identity");
    DSL_IR_Image_Clone_PU_Restore(&savepoint);
    CLONE_IMAGE_CHECK
        (DSL_IR_Image_Node_Count() == nodes_before &&
         DSL_IR_Image_Value_Count() == values_before &&
         DSL_PU_Interface_Image_Formal_Count() == formals_before &&
         DSL_Call_Image_PU_Identity_Count() == identities_before &&
         DSL_IR_Image_Validate(stderr),
         "rollback restores image rows");
    printf("DSL PU clone image rows passed\n");
#undef CLONE_IMAGE_CHECK
    return 0;
}

static int
Check_PU_Scalar_Bound_Call_ABI(void)
{
#define SCALAR_ABI_CHECK(condition, stage) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "DSL scalar bound ABI failed: %s\n", stage); \
            return 1; \
        } \
    } while (0)
    SCALAR_ABI_CHECK(DSL_Builder_Begin_Program(), "program init");
    DSL_BUILDER_PROGRAM_UNIT callee =
        DSL_Builder_Create_Minimal_PU("scalar_bound_callee");
    DSL_BUILDER_PROGRAM_UNIT caller =
        DSL_Builder_Create_Minimal_PU("scalar_bound_caller");
    UINT32 file_id = DSL_Builder_Register_Source_File(caller, __FILE__);
    DSL_BUILDER_SOURCE_POSITION position;
    memset(&position, 0, sizeof(position));
    position.file_id = file_id;
    position.line = __LINE__;
    position.column = 1;
    position.statement_begin = 1;
    DSL_BUILDER_CALLSITE_INFO callsite_info;
    memset(&callsite_info, 0, sizeof(callsite_info));
    callsite_info.canonical_class_name = "ScalarBound";
    callsite_info.instance_path = "scalar.bound";
    callsite_info.context_identity = "scalar.bound.call";
    callsite_info.call_ordinal = 1;
    callsite_info.source_position = position;
    SCALAR_ABI_CHECK(callee != NULL && caller != NULL && file_id != 0 &&
                     DSL_Builder_Select_PU(callee) &&
                     DSL_Builder_Return_PU_Values(callee, NULL, 0),
                     "two PUs and return");
    WN *old_call = DSL_Builder_Create_PU_Call
        (caller, callee, NULL, 0, NULL, 0, &callsite_info);
    DSL_CALLSITE_METADATA_RECORD callsite;
    SCALAR_ABI_CHECK(old_call != NULL &&
                     DSL_Call_Image_Find_Callsite(old_call, &callsite),
                     "managed call");

    TY_IDX bound_ty = MTYPE_To_TY(MTYPE_F8);
    SCALAR_ABI_CHECK(bound_ty != TY_IDX_ZERO &&
                     DSL_Builder_Select_PU(callee), "callee activation");
    ST *formal_st = New_ST(CURRENT_SYMTAB);
    ST_Init(formal_st, Save_Str("bound_b"), CLASS_VAR, SCLASS_FORMAL,
            EXPORT_LOCAL, bound_ty);
    Set_ST_is_value_parm(formal_st);
    Set_ST_Srcpos(*formal_st, WN_Get_Linenum(PU_Info_tree_ptr(callee)));
    ST_IDX formal_idx = ST_st_idx(*formal_st);
    WN *old_entry = PU_Info_tree_ptr(callee);
    WN *new_entry = WN_CreateEntry
        (1, PU_Info_proc_sym(callee), WN_func_body(old_entry),
         WN_func_pragmas(old_entry), WN_func_varrefs(old_entry));
    WN_formal(new_entry, 0) = WN_CreateIdname(0, formal_idx);
    Set_PU_Info_tree_ptr(callee, new_entry);
    DSL_IR_VALUE_RECORD formal_value;
    DSL_IR_Value_Record_Init(&formal_value);
    formal_value.value_kind = DSL_IR_VALUE_SYMBOL;
    formal_value.ty = bound_ty;
    formal_value.st = formal_idx;
    formal_value.name = Save_Str("bound_b");
    formal_value.metadata = Save_Str("owner_pu=scalar_bound_callee");
    DSL_IR_VALUE_ID formal_value_id =
        DSL_IR_Image_Add_Value(&formal_value);
    DSL_PU_FORMAL_RECORD formal;
    memset(&formal, 0, sizeof(formal));
    formal.owner_pu_st = PU_Info_proc_sym(callee);
    formal.formal_value_id = formal_value_id;
    formal.formal_ordinal = 0;
    formal.formal_st = formal_idx;
    formal.formal_ty = bound_ty;
    SCALAR_ABI_CHECK
        (formal_value_id != DSL_IR_VALUE_INVALID_ID &&
         DSL_PU_Interface_Image_Add_Formal(&formal) !=
             DSL_PU_FORMAL_INVALID_ID &&
         DSL_PU_Interface_Image_Validate_PU(callee, stderr),
         "typed scalar formal");

    SCALAR_ABI_CHECK(DSL_Builder_Select_PU(caller), "caller activation");
    ST *actual_st = New_ST(CURRENT_SYMTAB);
    ST_Init(actual_st, Save_Str("bound_actual"), CLASS_VAR, SCLASS_AUTO,
            EXPORT_LOCAL, bound_ty);
    Set_ST_Srcpos(*actual_st, WN_Get_Linenum(old_call));
    ST_IDX actual_idx = ST_st_idx(*actual_st);
    TCON_IDX bound_tcon = Enter_tcon
        (Host_To_Targ_Float(MTYPE_F8, 2.0));
    ST_IDX constant_st = ST_st_idx(*New_Const_Sym(bound_tcon, bound_ty));
    WN *initialize = WN_CreateStid
        (OPR_STID, MTYPE_V, MTYPE_F8, 0, actual_idx, bound_ty,
         WN_CreateConst(OPR_CONST, MTYPE_F8, MTYPE_V, constant_st));
    WN_Set_Linenum(initialize, WN_Get_Linenum(old_call));
    WN *new_call = WN_Create(OPR_CALL, MTYPE_V, MTYPE_V, 1);
    WN_st_idx(new_call) = PU_Info_proc_sym(callee);
    WN_Set_Call_Default_Flags(new_call);
    WN_Set_Linenum(new_call, WN_Get_Linenum(old_call));
    WN *load = WN_CreateLdid(OPR_LDID, MTYPE_F8, MTYPE_F8, 0,
                             actual_idx, bound_ty);
    WN_kid(new_call, 0) = WN_CreateParm
        (MTYPE_F8, load, bound_ty,
         WN_PARM_BY_VALUE | WN_PARM_READ_ONLY |
         WN_PARM_PASSED_NOT_SAVED);
    WN *body = WN_func_body(PU_Info_tree_ptr(caller));
    WN_INSERT_BlockBefore(body, old_call, initialize);
    WN_INSERT_BlockBefore(body, old_call, new_call);
    SCALAR_ABI_CHECK
        (DSL_Call_Image_Replace_Call_WN(callsite.id, old_call, new_call),
         "call association");
    WN_DELETE_FromBlock(body, old_call);
    DSL_IR_VALUE_RECORD actual_value;
    DSL_IR_Value_Record_Init(&actual_value);
    actual_value.value_kind = DSL_IR_VALUE_SYMBOL;
    actual_value.ty = bound_ty;
    actual_value.st = actual_idx;
    actual_value.name = Save_Str("bound_actual");
    actual_value.metadata = Save_Str("owner_pu=scalar_bound_caller");
    DSL_IR_VALUE_ID actual_value_id =
        DSL_IR_Image_Add_Value(&actual_value);
    DSL_CALL_ARGUMENT_RECORD argument;
    memset(&argument, 0, sizeof(argument));
    argument.callsite_id = callsite.id;
    argument.argument_value_id = actual_value_id;
    argument.actual_ordinal = 0;
    argument.callee_formal_ordinal = 0;
    argument.semantic_role = Save_Str("fhe.relu.bound");
    SCALAR_ABI_CHECK
        (actual_value_id != DSL_IR_VALUE_INVALID_ID &&
         DSL_Call_ABI_Image_Add_Argument(new_call, &argument) !=
             DSL_CALL_ARGUMENT_INVALID_ID &&
         DSL_Call_ABI_Image_Validate_PU(caller, stderr) &&
         DSL_Builder_Select_PU(callee) &&
         DSL_Call_ABI_Image_Validate_PU(callee, stderr),
         "exact scalar by-value ABI");
    SCALAR_ABI_CHECK(DSL_Builder_Select_PU(caller),
                     "caller negative activation");
    WN *parm = WN_kid(new_call, 0);
    TY_IDX saved_ty = WN_ty(parm);
    WN_set_ty(parm, MTYPE_To_TY(MTYPE_F4));
    SCALAR_ABI_CHECK(!DSL_Call_ABI_Image_Validate_PU(caller, NULL),
                     "wrong scalar TY rejects");
    WN_set_ty(parm, saved_ty);
    WN_parm_flag(parm) &= ~WN_PARM_READ_ONLY;
    SCALAR_ABI_CHECK(!DSL_Call_ABI_Image_Validate_PU(caller, NULL),
                     "writable scalar rejects");
    WN_parm_flag(parm) |= WN_PARM_READ_ONLY;
    SCALAR_ABI_CHECK(DSL_Call_ABI_Image_Validate_PU(caller, stderr),
                     "exact scalar ABI restored");
    printf("DSL scalar bound call ABI passed\n");
#undef SCALAR_ABI_CHECK
    return 0;
}

static int
Check_PU_Clone_Region_Store(void)
{
#define CLONE_REGION_CHECK(condition, stage) \
    do { \
        if (!(condition)) { \
            fprintf(stderr, "DSL PU clone REGION failed: %s\n", stage); \
            return 1; \
        } \
    } while (0)
    CLONE_REGION_CHECK(DSL_Builder_Begin_Program(), "program init");
    DSL_BUILDER_PROGRAM_UNIT source =
        DSL_Builder_Create_Minimal_PU("clone_region_source");
    DSL_BUILDER_PROGRAM_UNIT clone =
        DSL_Builder_Create_Minimal_PU("clone_region_target");
    CLONE_REGION_CHECK(source != NULL && clone != NULL &&
                       DSL_Builder_Select_PU(source), "two PUs");
    DSL_REGION region = DSL_Region_Create
                            (source, NULL, "cnn.basic_block", 1);
    CLONE_REGION_CHECK(region != NULL &&
                       DSL_Region_Append_To_PU(region) &&
                       DSL_Region_Verify_PU(source, stderr),
                       "source REGION");
    CLONE_REGION_CHECK(DSL_Builder_Select_PU(clone), "clone activation");
    WN *tree = WN_COPY_Tree(PU_Info_tree_ptr(source));
    CLONE_REGION_CHECK(tree != NULL, "tree copy");
    WN_st_idx(tree) = PU_Info_proc_sym(clone);
    Set_PU_Info_tree_ptr(clone, tree);
    CLONE_REGION_CHECK(DSL_Region_Clone_PU_Store(source, clone) &&
                       DSL_Region_Verify_PU(clone, stderr),
                       "cloned REGION store");
    WN *cloned_region = WN_first(WN_func_body(tree));
    CLONE_REGION_CHECK(cloned_region != NULL &&
                       cloned_region != DSL_Region_WN(region) &&
                       DSL_Region_Is_Managed_WN(clone, cloned_region),
                       "independent REGION owner");
    DSL_Region_Discard_PU_Store(clone);
    CLONE_REGION_CHECK(!DSL_Region_Is_Managed_WN(clone, cloned_region) &&
                       DSL_Region_Is_Managed_WN
                           (source, DSL_Region_WN(region)),
                       "clone rollback preserves source");
    printf("DSL PU clone REGION store passed\n");
#undef CLONE_REGION_CHECK
    return 0;
}

/* Reuse the production builder in one process across begin and abort
 * boundaries. Each fresh image restarts DST file indices, while a second PU
 * shares the current CU. Optional output retains each independent .B image.
 */
static int
Check_Builder_DST_Lifecycle(void)
{
    const char *artifact_dir = getenv("OPEN64_DSL_DST_ARTIFACT_DIR");
    for (UINT32 program = 0; program < 3; ++program) {
        if (program == 2)
            DSL_Builder_Abort_Program();
        else if (!DSL_Builder_Begin_Program())
            return 1;
        DSL_BUILDER_PROGRAM_UNIT first =
            DSL_Builder_Create_Minimal_PU("dst_lifecycle_first");
        if (first == NULL ||
            DSL_Builder_Register_Source_File(first, __FILE__) != 1 ||
            !DSL_Builder_Return_PU_Values(first, NULL, 0)) {
            fprintf(stderr, "DST lifecycle first PU/source registration failed\n");
            return 1;
        }
        DSL_BUILDER_PROGRAM_UNIT second =
            DSL_Builder_Create_Minimal_PU("dst_lifecycle_second");
        if (second == NULL ||
            DSL_Builder_Register_Source_File(second, __FILE__) != 1 ||
            !DSL_Builder_Return_PU_Values(second, NULL, 0) ||
            DST_number_of_files() != 1 ||
            DST_number_of_include_dirs() != 1 ||
            DST_IS_NULL(PU_Info_cu_dst(first)) ||
            !DST_ARE_EQUAL(PU_Info_cu_dst(first), PU_Info_cu_dst(second)) ||
            !DSL_Builder_Select_PU(first)) {
            fprintf(stderr, "DST lifecycle shared CU/file identity failed\n");
            return 1;
        }
        USRCPOS source_position;
        USRCPOS_clear(source_position);
        USRCPOS_filenum(source_position) = 1;
        USRCPOS_linenum(source_position) = __LINE__;
        USRCPOS_column(source_position) = 1;
        PU_Info *program_units[2] = { first, second };
        for (UINT32 ordinal = 0; ordinal < 2; ++ordinal) {
            WN *entry = PU_Info_tree_ptr(program_units[ordinal]);
            Set_ST_Srcpos(St_Table[PU_Info_proc_sym(program_units[ordinal])],
                          USRCPOS_srcpos(source_position));
            WN_Set_Linenum(entry, USRCPOS_srcpos(source_position));
            WN_Set_Linenum(WN_last(WN_func_body(entry)),
                           USRCPOS_srcpos(source_position));
        }
        if (artifact_dir != NULL) {
            char path[4096];
            snprintf(path, sizeof(path), "%s/dst_program_%u.B",
                     artifact_dir, program);
            DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
            request.path = path;
            request.flags = 0;
            if (!DSL_Builder_Finalize_Mapped_Image(&request))
                return 1;
        }
    }
    printf("DSL builder DST lifecycle passed: begin/begin/abort, two PUs per image\n");
    return 0;
}

/* Dispatch focused lanes or the legacy combined suite in one initialized
 * compiler process; aggregate failures without weakening production checks.
 */
int
main(void)
{
    int failed = 0;

    Initialize_Test_Context();
    if (getenv("OPEN64_DSL_DST_LIFECYCLE_ONLY") != NULL)
        return Check_Builder_DST_Lifecycle();
    if (getenv("OPEN64_DSL_Q1_REGISTRY_ONLY") != NULL) {
        failed |= Check_Tensor_Type_And_Descriptor();
        failed |= Check_Operator_Creation();
        failed |= Check_Production_Native_Builder();
        failed |= Check_Native_DSL_Node_Layout();
        return failed;
    }
    /* Writer/reader tests own separate process lifetimes, just as ingestion
     * certification does; do not reuse a written global/DST image here. */
    if (getenv("OPEN64_DSL_Q1_IMAGE_ONLY") != NULL)
        return Check_DSL_IR_Image_Tables();
    if (getenv("OPEN64_DSL_INGESTION_API_ONLY") != NULL)
        return Check_Upgraded_Ingestion_APIs();
    if (getenv("OPEN64_DSL_TENSOR_ALIGNMENT_ONLY") != NULL)
        return Check_Tensor_Type_And_Descriptor();
    if (getenv("OPEN64_DEVICE_SYMBOL_ONLY") != NULL)
        return Check_Device_Symbol_Attribute();
    if (getenv("OPEN64_DSL_PRODUCTION_NATIVE_ONLY") != NULL)
        return Check_Operator_Creation() |
               Check_Production_Native_Builder();
    if (getenv("OPEN64_DSL_PU_CLONE_IMAGE_ONLY") != NULL)
        return Check_PU_Clone_Image_Rows();
    if (getenv("OPEN64_DSL_PU_SCALAR_ABI_ONLY") != NULL)
        return Check_PU_Scalar_Bound_Call_ABI();
    if (getenv("OPEN64_DSL_PU_CLONE_REGION_ONLY") != NULL)
        return Check_PU_Clone_Region_Store();
    if (getenv("OPEN64_DSL_CKKS_OPCODE_ONLY") != NULL)
        return Check_CKKS_Logical_Operators();
    if (getenv("OPEN64_DSL_CKKS_EVENT_ONLY") != NULL)
        return Check_CKKS_Event_Image();
    if (getenv("OPEN64_DSL_CKKS_EXPAND_ONLY") != NULL)
        return Check_CKKS_Expansion_Transaction();
    if (getenv("OPEN64_DSL_CKKS_REGION_ONLY") != NULL)
        return Check_CKKS_Expansion_Call_Region(FALSE);
    if (getenv("OPEN64_DSL_CKKS_RUNTIME_CALL_ONLY") != NULL)
        return Check_CKKS_Expansion_Call_Region(TRUE);
    if (getenv("OPEN64_DSL_LLAMA2_COMMON_ONLY") != NULL)
        return Check_Llama2_Common_Substrate();
    if (getenv("OPEN64_DSL_LLAMA2_TRANSFORMER_ONLY") != NULL)
        return Check_Llama2_Transformer_Expressions();
    if (getenv("OPEN64_DSL_LLAMA2_REGIONS_ONLY") != NULL)
        return Check_Llama2_Transformer_Regions();
    if (getenv("OPEN64_DSL_LLAMA2_DECODE_CONTRACT_ONLY") != NULL)
        return Check_Llama2_Decode_Contract_Registry() |
               Check_Llama2_Decode_Gatekeeper_Profile();
    if (getenv("OPEN64_DSL_STRUCTURED_REGION_ONLY") != NULL)
        return Check_Structured_Region_Builder();
    if (getenv("OPEN64_DSL_STATE_EFFECT_ONLY") != NULL)
        return Check_Abstract_State_Effects();
    if (getenv("OPEN64_DSL_DECODE_STATE_ONLY") != NULL)
        return Check_Llama2_Decode_State_Region();
    if (getenv("OPEN64_DSL_MULTI_PU_ONLY") != NULL)
        return Check_Multiple_Program_Units();
    if (getenv("OPEN64_DSL_RUNTIME_INTERFACE_ONLY") != NULL)
        return Check_Runtime_Interface_Projection();
    if (getenv("OPEN64_DSL_PROGRAM_INTERFACE_CYCLE_ONLY") != NULL)
        return Check_Program_Interface_Cycle_Rejection();
    if (getenv("OPEN64_DSL_PROGRAM_INTERFACE_ONLY") != NULL)
        return Check_Program_Interface_Evolution();
    if (getenv("OPEN64_DSL_STANDARD_LOWER_ONLY") != NULL)
        return Check_Native_To_Standard_Lowering();
    if (getenv("OPEN64_DSL_GROUP_LOWER_ONLY") != NULL)
        return Check_Grouped_Native_Lowering();
    if (getenv("OPEN64_DSL_DEAD_CONSTANT_ONLY") != NULL)
        return Check_Dead_Native_Constant_Batch();
    if (getenv("OPEN64_DSL_CANONICALIZATION_ONLY") != NULL)
        return Check_Algebraic_Canonicalization();
    if (getenv("OPEN64_DSL_TENSOR_FOLD_M3_ONLY") != NULL)
        return Check_Construction_Tensor_Folding();
    if (getenv("OPEN64_DSL_SIMPLIFIER_ONLY") != NULL)
        return Check_DSL_Simplifier_Bridge();
    if (getenv("OPEN64_DSL_TENSOR_TCON_ONLY") != NULL)
        return Check_Tensor_TCON_Mapped_Image();
    if (getenv("OPEN64_DSL_SHAPE_SP2_ONLY") != NULL)
        return Check_Tensor_Interner_Mapped_Image();
    if (getenv("OPEN64_DSL_SHAPE_SP3_ONLY") != NULL)
        return Check_Shape_Solver();
    if (getenv("OPEN64_DSL_SHAPE_SP8_ONLY") != NULL)
        return Check_Symbolic_Shape_Solver();
    if (getenv("OPEN64_DSL_SHAPE_SP9_ONLY") != NULL)
        return Check_Symbolic_Shape_Solver();
    if (getenv("OPEN64_DSL_FHE_SYNC1_ONLY") != NULL)
        return Check_FHE_SYNC1_Mapped_Image();
    if (getenv("OPEN64_DSL_FHE_SYNC3_PLAN_ONLY") != NULL)
        return Check_FHE_SYNC3_Plan_Image();
    if (getenv("OPEN64_DSL_FHE_SYNC3_REWRITE_ONLY") != NULL)
        return Check_FHE_SYNC3_Native_Rewrite();
    if (getenv("OPEN64_DSL_EXTERNAL_TENSOR_REWRITE_ONLY") != NULL)
        return Check_External_Tensor_Materialization();
    if (getenv("OPEN64_DSL_VALUE_RETIRE_ONLY") != NULL)
        return Check_DSL_Value_Retirement();
    if (getenv("OPEN64_DSL_VIEW_RETIRE_ONLY") != NULL)
        return Check_DSL_View_Retirement(FALSE);
    if (getenv("OPEN64_DSL_VIEW_REGION_ONLY") != NULL)
        return Check_DSL_View_Retirement(TRUE);

    failed |= Check_Tensor_Type_And_Descriptor();
    failed |= Check_Symbol_Metadata();
    failed |= Check_Operator_Creation();
    failed |= Check_Mapped_Image_Finalizer();
    failed |= Check_Program_Unit_Value_Attach();
    failed |= Check_Pre_PU_Native_Value_Compatibility();
    failed |= Check_Production_Native_Builder();
    failed |= Check_Llama2_Common_Substrate();
    failed |= Check_Llama2_Transformer_Expressions();
    failed |= Check_Llama2_Transformer_Regions();
    failed |= Check_Llama2_Decode_Contract_Registry();
    failed |= Check_Llama2_Decode_Gatekeeper_Profile();
    failed |= Check_Structured_Region_Builder();
    failed |= Check_Abstract_State_Effects();
    failed |= Check_Llama2_Decode_State_Region();
    failed |= Check_Native_DSL_Node_Layout();
    failed |= Check_DSL_IR_Image_Tables();
    failed |= Check_FHE_SYNC1_Mapped_Image();
    failed |= Check_FHE_SYNC3_Plan_Image();
    failed |= Check_FHE_SYNC3_Native_Rewrite();
    failed |= Check_External_Tensor_Materialization();
    failed |= Check_DSL_Value_Retirement();
    failed |= Check_DSL_Simplifier_Bridge();
    failed |= Check_Shape_Solver();
    failed |= Check_Symbolic_Shape_Solver();
    failed |= Check_Builder_DST_Lifecycle();

    return failed;
}
