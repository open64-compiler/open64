/*
 * VHO lowering fixtures use explicit compiler program lifetime boundaries.
 * Reset managed image state before constructing a standalone fixture; retain
 * program-wide gatekeeper counts and all deliberate negative checks. Production
 * lowering and .B contracts are unchanged. The mixed REGION fixture publishes
 * child-isolated mapped checkpoints around the existing VHO transformation.
 * Design: doc/VHO-DSL-OPTIMIZATION-PLAN.md and
 * doc/AI-COMPILER-DSL-REGION-COMPAT-CLEANUP-v0.1.md and
 * doc/AI-COMPILER-DSL-REGION-DRR3-CALLABLE.md and
 * doc/AI-COMPILER-DSL-REGION-DRR3-REENTRY.md.
 */

#include <stdio.h>
#include "../../../common/ir_image/dsl_image_service.h"
#include <stdarg.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <errno.h>
#include <sys/wait.h>
#if !defined(BUILD_OS_DARWIN)
#include <elf.h>
#endif

#include "defs.h"
#include "mempool.h"
#include "wn.h"
#include "stab.h"
#include "pu_info.h"
#include "ir_reader.h"
#include "ir_bwrite.h"
#include "glob.h"
#include "erglob.h"
#include "errors.h"
#include "err_host.tab"
#include "config.h"
#include "config_dsl.h"
#include "controls.h"
#include "config_targ_opt.h"
#include "dwarf_DST_mem.h"
#include "dsl_builder.h"
#include "dsl_gatekeeper.h"
#include "dsl_lower.h"
#include "dsl_opt.h"
#include "dsl_region.h"
#include "dsl_runtime_interface.h"
#include "dsl_pu_interface_verify.h"
#include "dsl_program_interface_internal.h"
#include "open64_dsl_runtime_abi.h"
#include "irbdata.h"

BOOL Run_vsaopt = FALSE;
INT8 Debug_Level = 0;

/* The standalone fixture has no interrupted driver output to recover. */
void
Signal_Cleanup(INT sig) {}

/* Fixture diagnostics do not require host-specific parameter formatting. */
const char *
Host_Format_Parm(INT kind, MEM_PTR parm)
{
    return "";
}

/* Initialize native compiler tables with the configured target ABI, matching
 * the builder fixture; a RISC-V run must not emit an invalid n64 diagnostic. */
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

/* Construct a test-owned tensor type and attach its requested representation;
 * return zero if the shared builder rejects the descriptor. */
static TY_IDX
Create_Shaped_Tensor_Type
        (const char *name,
         const char *dtype,
         TY_IDX element_ty,
         INT32 rank,
         const char *shape,
         const char *placement,
         const char *memory)
{
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    memset(&type_core, 0, sizeof(type_core));
    memset(&descriptor, 0, sizeof(descriptor));

    type_core.kind = "tensor";
    type_core.dtype = dtype;
    type_core.rank = rank;
    type_core.logical_shape = shape;
    TY_IDX tensor_ty = DSL_Builder_Create_Tensor_Type_Core
                           (name, element_ty, &type_core);
    descriptor.type_core = type_core;
    descriptor.representation.layout = "contiguous";
    descriptor.representation.sharding = "replicated";
    descriptor.representation.placement = placement;
    descriptor.representation.memory = memory;
    descriptor.representation.quantization = "none";
    descriptor.representation.runtime_state = "static";
    if (!DSL_Builder_Attach_Tensor_Descriptor(tensor_ty, &descriptor))
        return TY_IDX_ZERO;
    return tensor_ty;
}

/* Specialize the shared fixture constructor for a 2x2 int32 tensor. */
static TY_IDX
Create_Tensor_Type_With_Representation
        (const char *name,
         const char *placement,
         const char *memory)
{
    return Create_Shaped_Tensor_Type
               (name, "int32", MTYPE_To_TY(MTYPE_I4), 2, "[2,2]",
                placement, memory);
}

/* Leave representation unspecified for legacy compatibility comparisons. */
static TY_IDX
Create_Tensor_Type(void)
{
    return Create_Tensor_Type_With_Representation
               ("dsl_lower_i32_2x2", NULL, NULL);
}

/* Inspect the complete owned tree, including BLOCK statement lists, without
 * mutation; lowered fixtures must contain no native DSL carrier. */
static BOOL
Tree_Has_Native_DSL (WN *wn)
{
    if (wn == NULL)
        return FALSE;
    if (DSL_WN_Is_Native(wn))
        return TRUE;
    if (WN_operator(wn) == OPR_BLOCK) {
        for (WN *statement = WN_first(wn); statement != NULL;
             statement = WN_next(statement)) {
            if (Tree_Has_Native_DSL(statement))
                return TRUE;
        }
        return FALSE;
    }
    for (INT kid = 0; kid < WN_kid_count(wn); ++kid) {
        if (Tree_Has_Native_DSL(WN_kid(wn, kid)))
            return TRUE;
    }
    return FALSE;
}

/* Append a bounded comparison fragment; on truncation leave the offset
 * unchanged and report failure so no partial signature can pass. */
static BOOL
Append_Signature
        (char *signature,
         size_t signature_size,
         size_t *offset,
         const char *format,
         ...)
{
    if (*offset >= signature_size)
        return FALSE;
    va_list args;
    va_start(args, format);
    int written = vsnprintf(signature + *offset, signature_size - *offset,
                            format, args);
    va_end(args);
    if (written < 0 || (size_t)written >= signature_size - *offset)
        return FALSE;
    *offset += written;
    return TRUE;
}

/* Verify the fixture's runtime call order, arguments and distinct result
 * captures, then describe them without pointer identities for native/legacy
 * parity. Inspect only the supplied body; reject unexpected statements. */
static BOOL
Verify_Lowered_Body
        (WN *body,
         char *signature,
         size_t signature_size)
{
    const char *expected_calls[] = {
        "__open64_dsl_tensor_const_v1",
        "__open64_dsl_tensor_const_v1",
        "__open64_dsl_add_v1",
        "__open64_dsl_matmul_v1"
    };
    UINT32 call_count = 0;
    UINT32 comment_count = 0;
    UINT32 capture_count = 0;
    PREG_NUM result_pregs[4] = { 0, 0, 0, 0 };
    size_t signature_offset = 0;

    if (signature == NULL || signature_size == 0)
        return FALSE;
    signature[0] = '\0';

    for (WN *statement = WN_first(body); statement != NULL;
         statement = WN_next(statement)) {
        OPERATOR opr = WN_operator(statement);
        if (opr == OPR_COMMENT) {
            if (!WN_Is_DSL_Comment(statement))
                return FALSE;
            ++comment_count;
            continue;
        }
        if (opr == OPR_CALL) {
            if (call_count >= 4 ||
                strcmp(ST_name(WN_st(statement)),
                       expected_calls[call_count]) != 0)
                return FALSE;

            UINT32 expected_parameters = call_count < 2 ? 2 : 4;
            if (WN_kid_count(statement) != expected_parameters)
                return FALSE;
            if (!Append_Signature(signature, signature_size,
                                  &signature_offset, "%s(",
                                  expected_calls[call_count]))
                return FALSE;
            for (UINT32 kid = 0; kid < expected_parameters; ++kid) {
                if (WN_operator(WN_kid(statement, kid)) != OPR_PARM)
                    return FALSE;
                WN *parameter = WN_kid0(WN_kid(statement, kid));
                if (WN_operator(parameter) == OPR_LDA) {
                    if (!Append_Signature
                             (signature, signature_size, &signature_offset,
                              "%sdescriptor", kid == 0 ? "" : ","))
                        return FALSE;
                } else if (WN_operator(parameter) == OPR_LDID) {
                    UINT32 producer = 0;
                    while (producer < capture_count &&
                           result_pregs[producer] != WN_load_offset(parameter))
                        ++producer;
                    if (producer == capture_count ||
                        !Append_Signature
                             (signature, signature_size, &signature_offset,
                              "%svalue%u", kid == 0 ? "" : ",", producer))
                        return FALSE;
                } else if (WN_operator(parameter) == OPR_INTCONST) {
                    if (!Append_Signature
                             (signature, signature_size, &signature_offset,
                              "%sconstant%lld", kid == 0 ? "" : ",",
                              (long long)WN_const_val(parameter)))
                        return FALSE;
                } else {
                    return FALSE;
                }
            }
            if (!Append_Signature(signature, signature_size,
                                  &signature_offset, ");"))
                return FALSE;
            if (call_count < 2) {
                if (WN_operator(WN_kid0(WN_kid(statement, 0))) != OPR_LDA ||
                    WN_operator(WN_kid0(WN_kid(statement, 1))) != OPR_LDA)
                    return FALSE;
            } else {
                if (WN_operator(WN_kid0(WN_kid(statement, 0))) != OPR_LDID ||
                    WN_operator(WN_kid0(WN_kid(statement, 1))) != OPR_LDID ||
                    WN_load_offset(WN_kid0(WN_kid(statement, 0))) !=
                        result_pregs[0] ||
                    WN_load_offset(WN_kid0(WN_kid(statement, 1))) !=
                        result_pregs[1] ||
                    WN_operator(WN_kid0(WN_kid(statement, 2))) != OPR_LDA ||
                    WN_operator(WN_kid0(WN_kid(statement, 3))) != OPR_INTCONST)
                    return FALSE;
            }
            ++call_count;
            continue;
        }
        if (opr == OPR_STID &&
            ST_class(WN_st(statement)) == CLASS_PREG) {
            if (capture_count >= 4 ||
                WN_operator(WN_kid0(statement)) != OPR_LDID ||
                WN_st(WN_kid0(statement)) != Return_Val_Preg)
                return FALSE;
            result_pregs[capture_count++] = WN_store_offset(statement);
            continue;
        }
        return FALSE;
    }

    if (call_count != 4 || comment_count != 4 || capture_count != 4 ||
        Tree_Has_Native_DSL(body))
        return FALSE;
    for (UINT32 i = 0; i < 4; ++i) {
        for (UINT32 j = i + 1; j < 4; ++j) {
            if (result_pregs[i] == result_pregs[j])
                return FALSE;
        }
    }
    return Append_Signature(signature, signature_size, &signature_offset,
                            "comments=%u", comment_count);
}

/* Build the same four-operation program with supported legacy carriers;
 * the shared lowerer must produce the native fixture's runtime signature. */
static DSL_BUILDER_PROGRAM_UNIT
Create_Compatibility_PU(void)
{
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("dsl_lower_compatibility");
    if (pu == NULL)
        return NULL;
    WN *body = WN_func_body(PU_Info_tree_ptr(pu));

    const char *zero_payload =
        "name=tensor_zero;dtype=int32;rank=2;shape=[2,2];"
        "value_kind=splat;value=0";
    const char *one_payload =
        "name=tensor_one;dtype=int32;rank=2;shape=[2,2];"
        "value_kind=splat;value=1";
    WN *tensor_zero = DSL_WN_Create_Logical_Opcode
        (OPR_DSLTENSORCONST, 1, zero_payload, NULL, 0,
         DSL_OPCODE_OUTPUT_LEGACY_XPRAGMA);
    WN *tensor_one = DSL_WN_Create_Logical_Opcode
        (OPR_DSLTENSORCONST, 1, one_payload, NULL, 0,
         DSL_OPCODE_OUTPUT_COMMENT_PROJECTION);
    WN *operands[2] = { tensor_zero, tensor_one };
    WN *add = DSL_WN_Create_Logical_Opcode
        (OPR_DSLADD, 1,
         "kid0=tensor_zero;kid1=tensor_one;attr.broadcast_rule=none",
         operands, 2, DSL_OPCODE_OUTPUT_LEGACY_EVAL);
    WN *matmul = DSL_WN_Create_Logical_Opcode
        (OPR_DSLMATMUL, 1,
         "kid0=tensor_zero;kid1=tensor_one;"
         "attr.transpose_kid0=false;attr.transpose_kid1=false",
         operands, 2, DSL_OPCODE_OUTPUT_COMMENT_PROJECTION);
    if (tensor_zero == NULL || tensor_one == NULL || add == NULL ||
        matmul == NULL)
        return NULL;

    WN_INSERT_BlockLast(body, tensor_zero);
    WN_INSERT_BlockLast(body, tensor_one);
    WN_INSERT_BlockLast(body, add);
    WN_INSERT_BlockLast(body, matmul);
    return pu;
}

/* Confirm canonical-boundary verification rejects executable native and
 * legacy carriers while excluding descriptive markers from that census. */
static BOOL
Check_Canonical_Boundary_Rejection(void)
{
    const char *payload =
        "name=boundary_tensor;dtype=int32;rank=2;shape=[2,2];"
        "value_kind=splat;value=0";
    WN *block = WN_CreateBlock();
    WN_INSERT_BlockLast
        (block, WN_CreateEval
                    (DSL_WN_Create_Native
                         (OPR_DSLTENSORCONST, 1, payload, NULL, 0)));
    WN_INSERT_BlockLast
        (block, DSL_WN_Create_Opcode
                    (DSL_OPCODE_COMMON_TENSOR_CONST, 1, payload));
    WN_INSERT_BlockLast
        (block, DSL_WN_Create_Opcode_Marker
                    (DSL_OPCODE_COMMON_TENSOR_CONST, 1, payload));

    UINT32 remaining = 0;
    return !VHO_DSL_Lowered_Tree_Is_Canonical(block, NULL, &remaining) &&
           remaining == 2;
}

/* Exercise duplicate-input and malformed-external negatives in separate fresh
 * programs so either rejection proves its own contract rather than stale rows. */
static BOOL
Check_Value_Source_Gatekeeper_Rejection(void)
{
    const BOOL prepared = DSL_Builder_Begin_Program();
    Is_True(prepared, ("DSL lower fixture: fresh program preparation failed"));
    if (!prepared)
        return FALSE;
    DSL_BUILDER_PROGRAM_UNIT duplicate_pu =
        DSL_Builder_Create_Minimal_PU("dsl_duplicate_model_inputs");
    TY_IDX input_ty = Create_Tensor_Type_With_Representation
                          ("dsl_duplicate_input_type", "host", "host");
    DSL_BUILDER_VALUE input0 = DSL_Builder_Create_Model_Input
                                   ("model_input0", input_ty, 0);
    DSL_BUILDER_VALUE input1 = DSL_Builder_Create_Model_Input
                                   ("model_input1", input_ty, 0);
    DSL_GATEKEEPER_RESULT gatekeeper_result;
    if (duplicate_pu == NULL || input0 == NULL || input1 == NULL ||
        !DSL_Builder_Append_PU_Value(duplicate_pu, input0) ||
        !DSL_Builder_Append_PU_Value(duplicate_pu, input1) ||
        DSL_Gatekeeper_Verify_Program
            (duplicate_pu, NULL, &gatekeeper_result) ||
        gatekeeper_result.error_count == 0)
        return FALSE;

    const BOOL external_prepared = DSL_Builder_Begin_Program();
    Is_True(external_prepared, ("DSL external-reference fixture: fresh program preparation failed"));
    if (!external_prepared)
        return FALSE;
    DSL_BUILDER_PROGRAM_UNIT external_pu =
        DSL_Builder_Create_Minimal_PU("dsl_bad_external_reference");
    TY_IDX external_ty = Create_Tensor_Type_With_Representation
                             ("dsl_bad_external_type", "side_file",
                              "external_data");
    DSL_BUILDER_EXTERNAL_TENSOR_REFERENCE reference;
    memset(&reference, 0, sizeof(reference));
    reference.storage_format = "safetensors";
    reference.side_file = "resnet.safetensors";
    reference.tensor_key = "layer.weight";
    reference.byte_offset = 64;
    reference.byte_length = 16;
    DSL_BUILDER_VALUE weight = DSL_Builder_Create_External_Tensor_Constant
                                   ("weight0", external_ty, &reference);
    if (external_pu == NULL || weight == NULL ||
        !DSL_Builder_Append_PU_Value(external_pu, weight))
        return FALSE;
    ST_tensor_bind_metadata
        (WN_st_idx(weight), "storage_byte_length", "0");
    return !DSL_Gatekeeper_Verify_Program
                (external_pu, NULL, &gatekeeper_result) &&
           gatekeeper_result.error_count != 0;
}

/* Check one fresh program's model/external inputs, runtime calls and captures.
 * Preserve malformed-reference negatives and metadata checks before lowering. */
static BOOL
Check_Value_Source_Lowering(void)
{
    const BOOL prepared = DSL_Builder_Begin_Program();
    Is_True(prepared, ("DSL lower fixture: fresh program preparation failed"));
    if (!prepared)
        return FALSE;
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("dsl_value_source_lowering");
    if (pu == NULL)
        return FALSE;

    TY_IDX input_ty = Create_Tensor_Type_With_Representation
                          ("dsl_model_input_type", "host", "host");
    TY_IDX external_ty = Create_Tensor_Type_With_Representation
                             ("dsl_external_type", "side_file",
                              "external_data");
    DSL_BUILDER_VALUE input = DSL_Builder_Create_Model_Input
                                  ("model_input0", input_ty, 0);
    DSL_BUILDER_EXTERNAL_TENSOR_REFERENCE reference;
    memset(&reference, 0, sizeof(reference));
    reference.storage_format = "safetensors";
    reference.side_file = "resnet.safetensors";
    reference.tensor_key = "layer.weight";
    reference.byte_offset = 64;
    reference.byte_length = 16;

    DSL_BUILDER_EXTERNAL_TENSOR_REFERENCE invalid_reference = reference;
    invalid_reference.byte_length = 0;
    if (DSL_Builder_Create_External_Tensor_Constant
            ("invalid_length", external_ty, &invalid_reference) != NULL)
        return FALSE;
    invalid_reference = reference;
    invalid_reference.byte_offset = ~(UINT64)0 - 7;
    if (DSL_Builder_Create_External_Tensor_Constant
            ("invalid_range", external_ty, &invalid_reference) != NULL)
        return FALSE;
    invalid_reference = reference;
    invalid_reference.checksum = "not-a-sha256-checksum";
    if (DSL_Builder_Create_External_Tensor_Constant
            ("invalid_checksum", external_ty, &invalid_reference) != NULL)
        return FALSE;

    DSL_BUILDER_VALUE weight = DSL_Builder_Create_External_Tensor_Constant
        ("weight0", external_ty, &reference);
    if (input == NULL || weight == NULL ||
        strcmp(ST_tensor_metadata(WN_st_idx(weight), "storage_format"),
               "safetensors") != 0 ||
        strcmp(ST_tensor_metadata(WN_st_idx(weight), "storage_file"),
               "resnet.safetensors") != 0 ||
        strcmp(ST_tensor_metadata(WN_st_idx(weight), "storage_tensor_key"),
               "layer.weight") != 0 ||
        strcmp(ST_tensor_metadata(WN_st_idx(weight), "storage_byte_offset"),
               "64") != 0 ||
        strcmp(ST_tensor_metadata(WN_st_idx(weight), "storage_byte_length"),
               "16") != 0 ||
        !DSL_Builder_Append_PU_Value(pu, input) ||
        !DSL_Builder_Append_PU_Value(pu, weight))
        return FALSE;

    DSL_GATEKEEPER_RESULT gatekeeper_result;
    if (!DSL_Gatekeeper_Verify_Program(pu, NULL, &gatekeeper_result) ||
        gatekeeper_result.native_node_count != 2 ||
        gatekeeper_result.error_count != 0)
        return FALSE;

    VHO_DSL_LOWER_RESULT result;
    WN *tree = PU_Info_tree_ptr(pu);
    if (!VHO_DSL_Lower_Verified_Program_Unit
             (pu, tree, NULL, &result) ||
        result.native_node_count != 2 || result.lowered_node_count != 2 ||
        result.remaining_executable_carrier_count != 0)
        return FALSE;

    const char *expected_calls[] = {
        "__open64_dsl_model_input_v1",
        "__open64_dsl_external_tensor_v1"
    };
    UINT32 call_count = 0;
    UINT32 capture_count = 0;
    UINT32 comment_count = 0;
    WN *body = WN_func_body(tree);
    for (WN *statement = WN_first(body); statement != NULL;
         statement = WN_next(statement)) {
        if (WN_operator(statement) == OPR_COMMENT) {
            ++comment_count;
        } else if (WN_operator(statement) == OPR_CALL) {
            if (call_count >= 2 || WN_kid_count(statement) != 2 ||
                strcmp(ST_name(WN_st(statement)),
                       expected_calls[call_count]) != 0 ||
                WN_operator(WN_kid0(WN_kid(statement, 0))) != OPR_LDA)
                return FALSE;
            WN *source = WN_kid0(WN_kid(statement, 1));
            if ((call_count == 0 && WN_operator(source) != OPR_INTCONST) ||
                (call_count == 1 && WN_operator(source) != OPR_LDA))
                return FALSE;
            ++call_count;
        } else if (WN_operator(statement) == OPR_STID &&
                   ST_class(WN_st(statement)) == CLASS_PREG) {
            ++capture_count;
        } else {
            return FALSE;
        }
    }
    return call_count == 2 && capture_count == 2 && comment_count == 2;
}

/* Reject the residual broadcast mismatch in a fresh standalone program;
 * prior negative images cannot supply an accidental rejection. */
static BOOL
Check_Simple_ResNet_Gatekeeper_Rejection(void)
{
    const BOOL prepared = DSL_Builder_Begin_Program();
    Is_True(prepared, ("DSL lower fixture: fresh program preparation failed"));
    if (!prepared)
        return FALSE;
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("dsl_bad_residual_add");
    TY_IDX tensor_ty = Create_Tensor_Type_With_Representation
                           ("dsl_bad_residual_type", "host", "host");
    DSL_BUILDER_VALUE input = DSL_Builder_Create_Model_Input
                                  ("model_input0", tensor_ty, 0);
    DSL_Opcode_Register_Common_Substrate();
    DSL_DOMAIN_ID common = DSL_Domain_Find("common");
    DSL_OPCODE_ID residual_id = DSL_Opcode_Find
                                    (common, "common.residual_add", 2);
    DSL_BUILDER_VALUE kids[2] = { input, input };
    DSL_BUILDER_OPERATOR_ATTRIBUTE attrs[3];
    attrs[0].name = "attr.broadcast_rule";
    attrs[0].value = "numpy";
    attrs[1].name = "attr.shape_check";
    attrs[1].value = "exact";
    attrs[2].name = "attr.residual_path";
    attrs[2].value = "true";
    DSL_BUILDER_VALUE residual = DSL_Builder_Create_Operator
                                     (residual_id, 2, kids, 2, attrs, 3);
    DSL_GATEKEEPER_RESULT result;
    return pu != NULL && tensor_ty != TY_IDX_ZERO && input != NULL &&
           residual_id != DSL_OPCODE_INVALID_ID && residual != NULL &&
           DSL_Builder_Append_PU_Value(pu, input) &&
           DSL_Builder_Append_PU_Value(pu, residual) &&
           !DSL_Gatekeeper_Verify_Program(pu, NULL, &result) &&
           result.error_count != 0;
}

/* Validate and lower a fresh small CNN program, retaining expected runtime
 * calls or optional terminal mapped-image evidence owned by this fixture. */
static BOOL
Check_Simple_ResNet_Vertical_Slice (BOOL artifact_only)
{
    const BOOL prepared = DSL_Builder_Begin_Program();
    Is_True(prepared, ("DSL lower fixture: fresh program preparation failed"));
    if (!prepared)
        return FALSE;
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU
            (artifact_only ? "dsl_simple_resnet_artifact" :
             "dsl_simple_resnet_lowering");
    TY_IDX tensor_ty = Create_Tensor_Type_With_Representation
                           ("dsl_simple_resnet_type", "host", "host");
    DSL_BUILDER_VALUE input = DSL_Builder_Create_Model_Input
                                  ("model_input0", tensor_ty, 0);
    DSL_Opcode_Register_Common_Substrate();
    DSL_DOMAIN_ID common = DSL_Domain_Find("common");
    DSL_OPCODE_ID relu_id = DSL_Opcode_Find(common, "common.relu", 2);
    DSL_OPCODE_ID residual_id = DSL_Opcode_Find
                                    (common, "common.residual_add", 2);
    DSL_OPCODE_ID flatten_id = DSL_Opcode_Find
                                   (common, "common.flatten", 2);
    DSL_OPCODE_ID output_id = DSL_Opcode_Find
                                  (common, "common.output_logits", 2);

    DSL_BUILDER_VALUE unary_kid[1] = { input };
    DSL_BUILDER_VALUE relu = DSL_Builder_Create_Operator
                                 (relu_id, 2, unary_kid, 1, NULL, 0);
    DSL_BUILDER_VALUE residual_kids[2] = { relu, input };
    DSL_BUILDER_OPERATOR_ATTRIBUTE residual_attrs[3];
    residual_attrs[0].name = "attr.broadcast_rule";
    residual_attrs[0].value = "none";
    residual_attrs[1].name = "attr.shape_check";
    residual_attrs[1].value = "exact";
    residual_attrs[2].name = "attr.residual_path";
    residual_attrs[2].value = "true";
    DSL_BUILDER_VALUE residual = DSL_Builder_Create_Operator
                                     (residual_id, 2, residual_kids, 2,
                                      residual_attrs, 3);
    DSL_BUILDER_VALUE flatten_kid[1] = { residual };
    DSL_BUILDER_OPERATOR_ATTRIBUTE flatten_attrs[2];
    flatten_attrs[0].name = "attr.start_dim";
    flatten_attrs[0].value = "0";
    flatten_attrs[1].name = "attr.end_dim";
    flatten_attrs[1].value = "1";
    DSL_BUILDER_VALUE flatten = DSL_Builder_Create_Operator
                                    (flatten_id, 2, flatten_kid, 1,
                                     flatten_attrs, 2);
    DSL_BUILDER_VALUE output_kid[1] = { flatten };
    DSL_BUILDER_OPERATOR_ATTRIBUTE output_attr;
    output_attr.name = "attr.semantic";
    output_attr.value = "logits";
    DSL_BUILDER_VALUE output = DSL_Builder_Create_Operator
                                   (output_id, 2, output_kid, 1,
                                    &output_attr, 1);

    if (pu == NULL || tensor_ty == TY_IDX_ZERO || input == NULL ||
        relu_id == DSL_OPCODE_INVALID_ID ||
        residual_id == DSL_OPCODE_INVALID_ID ||
        flatten_id == DSL_OPCODE_INVALID_ID ||
        output_id == DSL_OPCODE_INVALID_ID || relu == NULL ||
        residual == NULL || flatten == NULL || output == NULL ||
        TY_tensor_rank(WN_ty(flatten)) != 1 ||
        strcmp(TY_tensor_attribute
                   (WN_ty(flatten), TY_TENSOR_SCHEMA_SHAPE), "[4]") != 0) {
        fprintf(stderr, "simple ResNet construction or flatten shape failed\n");
        return FALSE;
    }

    DSL_BUILDER_VALUE values[5] = {
        input, relu, residual, flatten, output
    };
    for (UINT32 i = 0; i < 5; ++i) {
        if (!DSL_Builder_Append_PU_Value(pu, values[i])) {
            fprintf(stderr, "simple ResNet PU append %u failed\n", i);
            return FALSE;
        }
    }

    DSL_IR_IMAGE_HEADER header;
    DSL_IR_Image_Get_Header(&header);
    if (header.opcode_descriptor_count != 5 || header.node_count != 5 ||
        header.attribute_count != 7 || header.value_count != 5 ||
        header.value_reference_count != 5 ||
        !DSL_IR_Image_Validate(stderr)) {
        fprintf(stderr,
                "simple ResNet image counts are %u/%u/%u/%u/%u\n",
                header.opcode_descriptor_count, header.node_count,
                header.attribute_count, header.value_count,
                header.value_reference_count);
        return FALSE;
    }

    FILE *dump = tmpfile();
    if (dump == NULL)
        return FALSE;
    fdump_tree(dump, PU_Info_tree_ptr(pu));
    DSL_IR_Image_Print(dump);
    rewind(dump);
    char dump_text[32768];
    size_t dump_size = fread(dump_text, 1, sizeof(dump_text) - 1, dump);
    dump_text[dump_size] = '\0';
    fclose(dump);
    if (strstr(dump_text, "OPR_DSLRELU") == NULL ||
        strstr(dump_text, "OPR_DSLRESIDUALADD") == NULL ||
        strstr(dump_text, "OPR_DSLFLATTEN") == NULL ||
        strstr(dump_text, "OPR_DSLOUTPUTLOGITS") == NULL ||
        strstr(dump_text, "stable_name=common.relu version=2") == NULL ||
        strstr(dump_text, "stable_name=common.residual_add version=2") ==
            NULL ||
        strstr(dump_text, "stable_name=common.flatten version=2") == NULL ||
        strstr(dump_text, "stable_name=common.output_logits version=2") ==
            NULL ||
        strstr(dump_text, "shape=[4]") == NULL ||
        strstr(dump_text, "no_alias=true") == NULL ||
        strstr(dump_text, "OPR_DSL ") != NULL ||
        strstr(dump_text, "MDSL ") != NULL) {
        fprintf(stderr, "simple ResNet logical dump evidence is incomplete\n");
        return FALSE;
    }

    DSL_GATEKEEPER_RESULT gatekeeper_result;
    if (!DSL_Gatekeeper_Verify_Program(pu, stderr, &gatekeeper_result) ||
        gatekeeper_result.native_node_count != 5 ||
        gatekeeper_result.error_count != 0) {
        fprintf(stderr, "simple ResNet gatekeeper counts are invalid\n");
        return FALSE;
    }

    if (artifact_only) {
        const char *retained_artifact =
            getenv("OPEN64_DSL_M2_TEST_ARTIFACT");
        DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
        request.path = retained_artifact == NULL ||
                       retained_artifact[0] == '\0' ?
                       "simple_resnet_contract_test.B" : retained_artifact;
        request.flags = 0;
        (void)unlink(request.path);
        if (!DSL_Builder_Finalize_Mapped_Image(&request) ||
            access(request.path, F_OK) != 0) {
            fprintf(stderr, "simple ResNet mapped-image output failed\n");
            return FALSE;
        }
        if (retained_artifact == NULL || retained_artifact[0] == '\0')
            (void)unlink(request.path);
        return TRUE;
    }

    VHO_DSL_LOWER_RESULT lower_result;
    WN *tree = PU_Info_tree_ptr(pu);
    if (!VHO_DSL_Lower_Verified_Program_Unit
             (pu, tree, stderr, &lower_result) ||
        lower_result.native_node_count != 5 ||
        lower_result.lowered_node_count != 5 ||
        lower_result.remaining_executable_carrier_count != 0) {
        fprintf(stderr, "simple ResNet lowering counts are invalid\n");
        return FALSE;
    }

    const char *expected_calls[] = {
        "__open64_dsl_model_input_v1",
        "__open64_dsl_relu_v1",
        "__open64_dsl_residual_add_v1",
        "__open64_dsl_flatten_v1",
        "__open64_dsl_output_logits_v1"
    };
    const UINT32 expected_parameters[] = { 2, 2, 3, 4, 3 };
    UINT32 call_count = 0;
    UINT32 capture_count = 0;
    UINT32 comment_count = 0;
    WN *body = WN_func_body(tree);
    for (WN *statement = WN_first(body); statement != NULL;
         statement = WN_next(statement)) {
        if (WN_operator(statement) == OPR_COMMENT) {
            ++comment_count;
        } else if (WN_operator(statement) == OPR_CALL) {
            if (call_count >= 5 ||
                strcmp(ST_name(WN_st(statement)),
                       expected_calls[call_count]) != 0 ||
                WN_kid_count(statement) !=
                    expected_parameters[call_count]) {
                fprintf(stderr, "simple ResNet runtime call %u is invalid\n",
                        call_count);
                return FALSE;
            }
            ++call_count;
        } else if (WN_operator(statement) == OPR_STID &&
                   ST_class(WN_st(statement)) == CLASS_PREG) {
            ++capture_count;
        } else {
            fprintf(stderr, "simple ResNet lowered body has unexpected %s\n",
                    OPERATOR_name(WN_operator(statement)));
            return FALSE;
        }
    }
    return call_count == 5 && capture_count == 5 && comment_count == 5;
}

/* Attach a test side-file slice through the public builder; the builder owns
 * copied reference data, and a rejected range returns no value. */
static DSL_BUILDER_VALUE
Create_ResNet_External_Tensor
        (const char *name,
         TY_IDX tensor_ty,
         const char *tensor_key,
         UINT64 byte_offset,
         UINT64 byte_length)
{
    DSL_BUILDER_EXTERNAL_TENSOR_REFERENCE reference;
    memset(&reference, 0, sizeof(reference));
    reference.storage_format = "safetensors";
    reference.side_file = "resnet_parameters.safetensors";
    reference.tensor_key = tensor_key;
    reference.byte_offset = byte_offset;
    reference.byte_length = byte_length;
    return DSL_Builder_Create_External_Tensor_Constant
               (name, tensor_ty, &reference);
}

/* Exercise a complete CNN program's shape rejection/repair and lowering.
 * Fresh image state keeps the full program census meaningful; terminal image
 * publication seals repaired descriptors only after the shape negatives,
 * independently of earlier fixtures. */
static BOOL
Check_Complete_ResNet_Vertical_Slice (BOOL artifact_only)
{
    const BOOL prepared = DSL_Builder_Begin_Program();
    Is_True(prepared, ("DSL lower fixture: fresh program preparation failed"));
    if (!prepared)
        return FALSE;
    DSL_BUILDER_PROGRAM_UNIT pu = DSL_Builder_Create_Minimal_PU
        (artifact_only ? "dsl_complete_resnet_artifact" :
         "dsl_complete_resnet_lowering");
    TY_IDX input_ty = Create_Shaped_Tensor_Type
        ("resnet_input_type", "float32", MTYPE_To_TY(MTYPE_F4), 4,
         "[1,3,8,8]", "host", "dense");
    TY_IDX conv_weight_ty = Create_Shaped_Tensor_Type
        ("resnet_conv_weight_type", "float32", MTYPE_To_TY(MTYPE_F4), 4,
         "[4,3,3,3]", "side_file", "external_data");
    TY_IDX channel_ty = Create_Shaped_Tensor_Type
        ("resnet_channel_type", "float32", MTYPE_To_TY(MTYPE_F4), 1,
         "[4]", "side_file", "external_data");
    TY_IDX linear_weight_ty = Create_Shaped_Tensor_Type
        ("resnet_linear_weight_type", "float32", MTYPE_To_TY(MTYPE_F4), 2,
         "[10,4]", "side_file", "external_data");
    TY_IDX linear_bias_ty = Create_Shaped_Tensor_Type
        ("resnet_linear_bias_type", "float32", MTYPE_To_TY(MTYPE_F4), 1,
         "[10]", "side_file", "external_data");
    if (pu == NULL || input_ty == TY_IDX_ZERO ||
        conv_weight_ty == TY_IDX_ZERO || channel_ty == TY_IDX_ZERO ||
        linear_weight_ty == TY_IDX_ZERO || linear_bias_ty == TY_IDX_ZERO) {
        fprintf(stderr, "complete ResNet tensor type construction failed\n");
        return FALSE;
    }
    TY_tensor_bind_attribute
        (conv_weight_ty, TY_TENSOR_SCHEMA_LAYOUT, "OIHW");
    TY_tensor_bind_attribute(channel_ty, TY_TENSOR_SCHEMA_LAYOUT, "C");
    TY_tensor_bind_attribute
        (linear_weight_ty, TY_TENSOR_SCHEMA_LAYOUT, "OI");
    TY_tensor_bind_attribute
        (linear_bias_ty, TY_TENSOR_SCHEMA_LAYOUT, "C");

    DSL_BUILDER_VALUE input = DSL_Builder_Create_Model_Input
                                  ("model_input0", input_ty, 0);
    DSL_BUILDER_VALUE conv_weight = Create_ResNet_External_Tensor
        ("conv_weight", conv_weight_ty, "conv.weight", 0, 432);
    DSL_BUILDER_VALUE conv_bias = Create_ResNet_External_Tensor
        ("conv_bias", channel_ty, "conv.bias", 432, 16);
    DSL_BUILDER_VALUE bn_scale = Create_ResNet_External_Tensor
        ("bn_scale", channel_ty, "bn.weight", 448, 16);
    DSL_BUILDER_VALUE bn_bias = Create_ResNet_External_Tensor
        ("bn_bias", channel_ty, "bn.bias", 464, 16);
    DSL_BUILDER_VALUE bn_mean = Create_ResNet_External_Tensor
        ("bn_mean", channel_ty, "bn.running_mean", 480, 16);
    DSL_BUILDER_VALUE bn_variance = Create_ResNet_External_Tensor
        ("bn_variance", channel_ty, "bn.running_variance", 496, 16);
    DSL_BUILDER_VALUE linear_weight = Create_ResNet_External_Tensor
        ("linear_weight", linear_weight_ty, "fc.weight", 512, 160);
    DSL_BUILDER_VALUE linear_bias = Create_ResNet_External_Tensor
        ("linear_bias", linear_bias_ty, "fc.bias", 672, 40);
    if (input == NULL || conv_weight == NULL || conv_bias == NULL ||
        bn_scale == NULL || bn_bias == NULL || bn_mean == NULL ||
        bn_variance == NULL || linear_weight == NULL || linear_bias == NULL) {
        fprintf(stderr, "complete ResNet value source construction failed\n");
        return FALSE;
    }

    DSL_Opcode_Register_Common_Substrate();
    DSL_Opcode_Register_Domain_Wrapper_Examples();
    DSL_DOMAIN_ID common = DSL_Domain_Find("common");
    DSL_DOMAIN_ID cnn = DSL_Domain_Find("cnn");
    DSL_OPCODE_ID conv_id = DSL_Opcode_Find(cnn, "cnn.conv2d", 2);
    DSL_OPCODE_ID batch_norm_id = DSL_Opcode_Find
                                      (cnn, "cnn.batch_norm_infer", 2);
    DSL_OPCODE_ID relu_id = DSL_Opcode_Find(common, "common.relu", 2);
    DSL_OPCODE_ID residual_id = DSL_Opcode_Find
                                    (common, "common.residual_add", 2);
    DSL_OPCODE_ID max_pool_id = DSL_Opcode_Find
                                    (cnn, "cnn.max_pool2d", 2);
    DSL_OPCODE_ID global_pool_id = DSL_Opcode_Find
                                       (cnn, "cnn.global_avg_pool2d", 2);
    DSL_OPCODE_ID flatten_id = DSL_Opcode_Find
                                   (common, "common.flatten", 2);
    DSL_OPCODE_ID linear_id = DSL_Opcode_Find
                                  (common, "common.linear", 2);
    DSL_OPCODE_ID output_id = DSL_Opcode_Find
                                  (common, "common.output_logits", 2);

    DSL_BUILDER_OPERATOR_ATTRIBUTE conv_attrs[8] = {
        { "attr.kernel_shape", "3,3" },
        { "attr.stride", "1,1" },
        { "attr.padding", "1,1" },
        { "attr.dilation", "1,1" },
        { "attr.groups", "1" },
        { "attr.input_layout", "NCHW" },
        { "attr.weight_layout", "OIHW" },
        { "attr.output_layout", "NCHW" }
    };
    DSL_BUILDER_VALUE conv_kids[3] = {
        input, conv_weight, conv_bias
    };
    DSL_BUILDER_VALUE conv = DSL_Builder_Create_Operator
        (conv_id, 2, conv_kids, 3, conv_attrs, 8);

    DSL_BUILDER_OPERATOR_ATTRIBUTE batch_norm_attrs[4] = {
        { "attr.epsilon", "0.00001" },
        { "attr.training", "false" },
        { "attr.input_layout", "NCHW" },
        { "attr.channel_axis", "1" }
    };
    DSL_BUILDER_VALUE batch_norm_kids[5] = {
        conv, bn_scale, bn_bias, bn_mean, bn_variance
    };
    DSL_BUILDER_VALUE batch_norm = DSL_Builder_Create_Operator
        (batch_norm_id, 2, batch_norm_kids, 5, batch_norm_attrs, 4);

    DSL_BUILDER_VALUE unary_kid[1] = { batch_norm };
    DSL_BUILDER_VALUE relu = DSL_Builder_Create_Operator
        (relu_id, 2, unary_kid, 1, NULL, 0);
    DSL_BUILDER_VALUE residual_kids[2] = { relu, batch_norm };
    DSL_BUILDER_OPERATOR_ATTRIBUTE residual_attrs[3] = {
        { "attr.broadcast_rule", "none" },
        { "attr.shape_check", "exact" },
        { "attr.residual_path", "true" }
    };
    DSL_BUILDER_VALUE residual = DSL_Builder_Create_Operator
        (residual_id, 2, residual_kids, 2, residual_attrs, 3);

    DSL_BUILDER_VALUE max_pool_kid[1] = { residual };
    DSL_BUILDER_OPERATOR_ATTRIBUTE max_pool_attrs[5] = {
        { "attr.kernel_shape", "2,2" },
        { "attr.stride", "2,2" },
        { "attr.padding", "0,0" },
        { "attr.dilation", "1,1" },
        { "attr.ceil_mode", "false" }
    };
    DSL_BUILDER_VALUE max_pool = DSL_Builder_Create_Operator
        (max_pool_id, 2, max_pool_kid, 1, max_pool_attrs, 5);

    DSL_BUILDER_VALUE global_pool_kid[1] = { max_pool };
    DSL_BUILDER_OPERATOR_ATTRIBUTE global_pool_attrs[2] = {
        { "attr.output_size", "1,1" },
        { "attr.reduction_axes", "spatial" }
    };
    DSL_BUILDER_VALUE global_pool = DSL_Builder_Create_Operator
        (global_pool_id, 2, global_pool_kid, 1, global_pool_attrs, 2);

    DSL_BUILDER_VALUE flatten_kid[1] = { global_pool };
    DSL_BUILDER_OPERATOR_ATTRIBUTE flatten_attrs[2] = {
        { "attr.start_dim", "1" },
        { "attr.end_dim", "-1" }
    };
    DSL_BUILDER_VALUE flatten = DSL_Builder_Create_Operator
        (flatten_id, 2, flatten_kid, 1, flatten_attrs, 2);

    DSL_BUILDER_VALUE linear_kids[3] = {
        flatten, linear_weight, linear_bias
    };
    DSL_BUILDER_OPERATOR_ATTRIBUTE linear_attrs[4] = {
        { "attr.has_bias", "true" },
        { "attr.transpose_input", "false" },
        { "attr.transpose_weight", "true" },
        { "attr.weight_layout", "OI" }
    };
    DSL_BUILDER_VALUE linear = DSL_Builder_Create_Operator
        (linear_id, 2, linear_kids, 3, linear_attrs, 4);

    DSL_BUILDER_VALUE output_kid[1] = { linear };
    DSL_BUILDER_OPERATOR_ATTRIBUTE output_attr = {
        "attr.semantic", "logits"
    };
    DSL_BUILDER_VALUE output = DSL_Builder_Create_Operator
        (output_id, 2, output_kid, 1, &output_attr, 1);

    if (conv_id == DSL_OPCODE_INVALID_ID ||
        batch_norm_id == DSL_OPCODE_INVALID_ID ||
        relu_id == DSL_OPCODE_INVALID_ID ||
        residual_id == DSL_OPCODE_INVALID_ID ||
        max_pool_id == DSL_OPCODE_INVALID_ID ||
        global_pool_id == DSL_OPCODE_INVALID_ID ||
        flatten_id == DSL_OPCODE_INVALID_ID ||
        linear_id == DSL_OPCODE_INVALID_ID ||
        output_id == DSL_OPCODE_INVALID_ID || conv == NULL ||
        batch_norm == NULL || relu == NULL || residual == NULL ||
        max_pool == NULL || global_pool == NULL || flatten == NULL ||
        linear == NULL || output == NULL ||
        strcmp(TY_tensor_attribute
                   (WN_ty(conv), TY_TENSOR_SCHEMA_SHAPE), "[1,4,8,8]") != 0 ||
        strcmp(TY_tensor_attribute
                   (WN_ty(max_pool), TY_TENSOR_SCHEMA_SHAPE), "[1,4,4,4]") != 0 ||
        strcmp(TY_tensor_attribute
                   (WN_ty(global_pool), TY_TENSOR_SCHEMA_SHAPE),
               "[1,4,1,1]") != 0 ||
        strcmp(TY_tensor_attribute
                   (WN_ty(flatten), TY_TENSOR_SCHEMA_SHAPE), "[1,4]") != 0 ||
        strcmp(TY_tensor_attribute
                   (WN_ty(linear), TY_TENSOR_SCHEMA_SHAPE), "[1,10]") != 0) {
        fprintf(stderr,
                "complete ResNet operator construction failed: "
                "ids=%u/%u/%u/%u/%u/%u/%u/%u/%u "
                "values=%p/%p/%p/%p/%p/%p/%p/%p/%p\n",
                conv_id, batch_norm_id, relu_id, residual_id, max_pool_id,
                global_pool_id, flatten_id, linear_id, output_id,
                conv, batch_norm, relu, residual, max_pool, global_pool,
                flatten, linear, output);
        return FALSE;
    }

    DSL_BUILDER_VALUE values[18] = {
        input, conv_weight, conv_bias, bn_scale, bn_bias, bn_mean,
        bn_variance, linear_weight, linear_bias, conv, batch_norm, relu,
        residual, max_pool, global_pool, flatten, linear, output
    };
    for (UINT32 i = 0; i < 18; ++i) {
        if (!DSL_Builder_Append_PU_Value(pu, values[i])) {
            fprintf(stderr, "complete ResNet PU append %u failed\n", i);
            return FALSE;
        }
    }

    DSL_GATEKEEPER_RESULT gatekeeper_result;
    TY_tensor_bind_attribute
        (WN_ty(conv), TY_TENSOR_SCHEMA_SHAPE, "[1,4,7,7]");
    if (DSL_Gatekeeper_Verify_Program
            (pu, NULL, &gatekeeper_result) ||
        gatekeeper_result.error_count == 0) {
        fprintf(stderr, "invalid convolution result shape was accepted\n");
        return FALSE;
    }
    TY_tensor_bind_attribute
        (WN_ty(conv), TY_TENSOR_SCHEMA_SHAPE, "[1,4,8,8]");
    if (!DSL_Gatekeeper_Verify_Program(pu, stderr, &gatekeeper_result) ||
        gatekeeper_result.native_node_count != 18 ||
        gatekeeper_result.error_count != 0)
        return FALSE;

    FILE *dump = tmpfile();
    if (dump == NULL)
        return FALSE;
    fdump_tree(dump, PU_Info_tree_ptr(pu));
    DSL_IR_Image_Print(dump);
    rewind(dump);
    char dump_text[65536];
    size_t dump_size = fread(dump_text, 1, sizeof(dump_text) - 1, dump);
    dump_text[dump_size] = '\0';
    fclose(dump);
    const char *dump_evidence[] = {
        "OPR_DSLCONV2D", "OPR_DSLBATCHNORMINFER", "OPR_DSLMAXPOOL2D",
        "OPR_DSLGLOBALAVGPOOL2D", "OPR_DSLLINEAR",
        "stable_name=cnn.conv2d version=2",
        "stable_name=cnn.batch_norm_infer version=2",
        "stable_name=common.linear version=2", "shape=[1,10]",
        "no_alias=true"
    };
    for (UINT32 i = 0;
         i < sizeof(dump_evidence) / sizeof(dump_evidence[0]); ++i) {
        if (strstr(dump_text, dump_evidence[i]) == NULL)
            return FALSE;
    }
    if (strstr(dump_text, "OPR_DSL ") != NULL ||
        strstr(dump_text, "MDSL ") != NULL)
        return FALSE;

    if (artifact_only) {
        // Mutation-based shape negatives above need unsealed descriptors.
        // Admission to the mapped boundary requires their repaired canonical form.
        for (UINT32 i = 0; i < 18; ++i) {
            const BOOL sealed = TY_tensor_seal(WN_ty(values[i]));
            Is_True(sealed, ("DSL ResNet publication fixture: descriptor sealing failed"));
            if (!sealed)
                return FALSE;
        }
        char diagnostic[8192];
        DSL_BUILDER_VERIFY_RESULT verified = {};
        verified.diagnostic = diagnostic;
        verified.diagnostic_capacity = sizeof(diagnostic);
        if (!DSL_Builder_Verify_Program(&verified)) {
            fprintf(stderr, "complete ResNet publication preflight: %s\n", diagnostic);
            return FALSE;
        }
        const char *retained_artifact =
            getenv("OPEN64_DSL_RESNET_TEST_ARTIFACT");
        DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
        request.path = retained_artifact == NULL ||
                       retained_artifact[0] == '\0' ?
                       "complete_resnet_contract_test.B" : retained_artifact;
        request.flags = 0;
        (void)unlink(request.path);
        if (!DSL_Builder_Finalize_Mapped_Image(&request) ||
            access(request.path, F_OK) != 0)
            return FALSE;
        if (retained_artifact == NULL || retained_artifact[0] == '\0')
            (void)unlink(request.path);
        return TRUE;
    }

    VHO_DSL_LOWER_RESULT lower_result;
    if (!VHO_DSL_Lower_Verified_Program_Unit
             (pu, PU_Info_tree_ptr(pu), stderr, &lower_result) ||
        lower_result.native_node_count != 18 ||
        lower_result.lowered_node_count != 18 ||
        lower_result.remaining_executable_carrier_count != 0)
        return FALSE;
    const char *expected_calls[18] = {
        "__open64_dsl_model_input_v1",
        "__open64_dsl_external_tensor_v1",
        "__open64_dsl_external_tensor_v1",
        "__open64_dsl_external_tensor_v1",
        "__open64_dsl_external_tensor_v1",
        "__open64_dsl_external_tensor_v1",
        "__open64_dsl_external_tensor_v1",
        "__open64_dsl_external_tensor_v1",
        "__open64_dsl_external_tensor_v1",
        "__open64_dsl_conv2d_v1",
        "__open64_dsl_batch_norm_infer_v1",
        "__open64_dsl_relu_v1",
        "__open64_dsl_residual_add_v1",
        "__open64_dsl_max_pool2d_v1",
        "__open64_dsl_global_avg_pool2d_v1",
        "__open64_dsl_flatten_v1",
        "__open64_dsl_linear_v1",
        "__open64_dsl_output_logits_v1"
    };
    const UINT32 expected_parameters[18] = {
        2, 2, 2, 2, 2, 2, 2, 2, 2, 16, 9, 2, 3, 11, 5, 4, 6, 3
    };
    UINT32 call_count = 0;
    UINT32 capture_count = 0;
    UINT32 comment_count = 0;
    WN *body = WN_func_body(PU_Info_tree_ptr(pu));
    for (WN *statement = WN_first(body); statement != NULL;
         statement = WN_next(statement)) {
        if (WN_operator(statement) == OPR_COMMENT) {
            ++comment_count;
        } else if (WN_operator(statement) == OPR_CALL) {
            if (call_count >= 18 ||
                strcmp(ST_name(WN_st(statement)),
                       expected_calls[call_count]) != 0 ||
                WN_kid_count(statement) != expected_parameters[call_count])
                return FALSE;
            ++call_count;
        } else if (WN_operator(statement) == OPR_STID &&
                   ST_class(WN_st(statement)) == CLASS_PREG) {
            ++capture_count;
        } else {
            return FALSE;
        }
    }
    return call_count == 18 && capture_count == 18 && comment_count == 18;
}

/* Validate and lower a fresh prefill expression program with its own source,
 * layout and numerical contracts; retain all expected runtime checks. */
static BOOL
Check_Llama2_Prefill_Expression_Lowering(void)
{
    const BOOL prepared = DSL_Builder_Begin_Program();
    Is_True(prepared, ("DSL lower fixture: fresh program preparation failed"));
    if (!prepared)
        return FALSE;
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("dsl_llama2_prefill_lowering");
    TY_IDX token_ty = Create_Shaped_Tensor_Type
        ("llama_token_type", "int64", MTYPE_To_TY(MTYPE_I8), 2,
         "[1,8]", "host", "dense");
    TY_IDX embedding_weight_ty = Create_Shaped_Tensor_Type
        ("llama_embedding_weight_type", "float32",
         MTYPE_To_TY(MTYPE_F4), 2, "[128,32]", "host", "dense");
    TY_IDX scale_ty = Create_Shaped_Tensor_Type
        ("llama_scale_type", "float32", MTYPE_To_TY(MTYPE_F4), 1,
         "[32]", "host", "dense");
    TY_IDX qkv_ty = Create_Shaped_Tensor_Type
        ("llama_qkv_type", "float32", MTYPE_To_TY(MTYPE_F4), 4,
         "[1,4,8,8]", "host", "dense");
    TY_IDX rope_ty = Create_Shaped_Tensor_Type
        ("llama_rope_type", "float32", MTYPE_To_TY(MTYPE_F4), 4,
         "[1,1,8,8]", "host", "dense");
    TY_IDX swiglu_ty = Create_Shaped_Tensor_Type
        ("llama_swiglu_type", "float32", MTYPE_To_TY(MTYPE_F4), 3,
         "[1,8,88]", "host", "dense");
    if (pu == NULL || token_ty == TY_IDX_ZERO ||
        embedding_weight_ty == TY_IDX_ZERO || scale_ty == TY_IDX_ZERO ||
        qkv_ty == TY_IDX_ZERO || rope_ty == TY_IDX_ZERO ||
        swiglu_ty == TY_IDX_ZERO)
        return FALSE;

    DSL_Opcode_Register_Transformer_Domain();
    DSL_DOMAIN_ID common = DSL_Domain_Find("common");
    DSL_DOMAIN_ID transformer = DSL_Domain_Find("transformer");
    DSL_OPCODE_ID embedding_id = DSL_Opcode_Find
        (transformer, "transformer.token_embedding", 1);
    DSL_OPCODE_ID rms_id = DSL_Opcode_Find
        (transformer, "transformer.rms_norm", 1);
    DSL_OPCODE_ID rotary_id = DSL_Opcode_Find
        (transformer, "transformer.rotary_embedding", 1);
    DSL_OPCODE_ID attention_id = DSL_Opcode_Find
        (transformer, "transformer.attention", 1);
    DSL_OPCODE_ID swiglu_id = DSL_Opcode_Find
        (transformer, "transformer.swiglu", 1);
    DSL_OPCODE_ID reshape_id = DSL_Opcode_Find
        (common, "common.reshape", 1);
    DSL_OPCODE_ID transpose_id = DSL_Opcode_Find
        (common, "common.transpose", 1);
    DSL_OPCODE_ID matmul_id = DSL_Opcode_Find
        (common, "common.matmul", 2);
    DSL_OPCODE_ID linear_id = DSL_Opcode_Find
        (common, "common.linear", 3);
    DSL_OPCODE_ID output_id = DSL_Opcode_Find
        (common, "common.output_logits", 3);
    if (embedding_id == DSL_OPCODE_INVALID_ID ||
        rms_id == DSL_OPCODE_INVALID_ID ||
        rotary_id == DSL_OPCODE_INVALID_ID ||
        attention_id == DSL_OPCODE_INVALID_ID ||
        swiglu_id == DSL_OPCODE_INVALID_ID ||
        reshape_id == DSL_OPCODE_INVALID_ID ||
        transpose_id == DSL_OPCODE_INVALID_ID ||
        matmul_id == DSL_OPCODE_INVALID_ID ||
        linear_id == DSL_OPCODE_INVALID_ID ||
        output_id == DSL_OPCODE_INVALID_ID)
        return FALSE;

    DSL_BUILDER_VALUE values[21];
    values[0] = DSL_Builder_Create_Model_Input("token_ids", token_ty, 0);
    values[1] = DSL_Builder_Create_Tensor_Constant
        ("embedding_weight", embedding_weight_ty, "float32", 2,
         "[128,32]", "splat", "1");
    DSL_BUILDER_OPERATOR_ATTRIBUTE embedding_attrs[2] = {
        { "attr.padding_idx", "none" },
        { "attr.bounds_policy", "runtime_check" }
    };
    DSL_BUILDER_VALUE kids[3] = { values[0], values[1], NULL };
    values[2] = DSL_Builder_Create_Operator
        (embedding_id, 1, kids, 2, embedding_attrs, 2);

    values[3] = DSL_Builder_Create_Tensor_Constant
        ("rms_scale", scale_ty, "float32", 1, "[32]", "splat", "1");
    DSL_BUILDER_OPERATOR_ATTRIBUTE rms_attrs[3] = {
        { "attr.axis", "-1" },
        { "attr.epsilon", "0.00001" },
        { "attr.accum_dtype", "float32" }
    };
    kids[0] = values[2];
    kids[1] = values[3];
    values[4] = DSL_Builder_Create_Operator
        (rms_id, 1, kids, 2, rms_attrs, 3);

    values[5] = DSL_Builder_Create_Model_Input("query", qkv_ty, 1);
    values[6] = DSL_Builder_Create_Model_Input("key", qkv_ty, 2);
    values[7] = DSL_Builder_Create_Model_Input("value", qkv_ty, 3);
    values[8] = DSL_Builder_Create_Tensor_Constant
        ("rope_cos", rope_ty, "float32", 4, "[1,1,8,8]", "splat", "1");
    values[9] = DSL_Builder_Create_Tensor_Constant
        ("rope_sin", rope_ty, "float32", 4, "[1,1,8,8]", "splat", "0");
    DSL_BUILDER_OPERATOR_ATTRIBUTE rotary_attrs[6] = {
        { "attr.head_layout", "BHSD" },
        { "attr.sequence_axis", "2" },
        { "attr.feature_axis", "3" },
        { "attr.pairing", "half_split" },
        { "attr.position_mode", "zero_based_static" },
        { "attr.position_offset", "0" }
    };
    kids[0] = values[5];
    kids[1] = values[8];
    kids[2] = values[9];
    values[10] = DSL_Builder_Create_Operator
        (rotary_id, 1, kids, 3, rotary_attrs, 6);
    kids[0] = values[6];
    values[11] = DSL_Builder_Create_Operator
        (rotary_id, 1, kids, 3, rotary_attrs, 6);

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
    kids[0] = values[10];
    kids[1] = values[11];
    kids[2] = values[7];
    values[12] = DSL_Builder_Create_Operator
        (attention_id, 1, kids, 3, attention_attrs, 10);

    values[13] = DSL_Builder_Create_Model_Input
        ("gate_projection", swiglu_ty, 4);
    values[14] = DSL_Builder_Create_Model_Input
        ("up_projection", swiglu_ty, 5);
    DSL_BUILDER_OPERATOR_ATTRIBUTE swiglu_attr = {
        "attr.activation", "silu"
    };
    kids[0] = values[13];
    kids[1] = values[14];
    values[15] = DSL_Builder_Create_Operator
        (swiglu_id, 1, kids, 2, &swiglu_attr, 1);

    DSL_BUILDER_OPERATOR_ATTRIBUTE reshape_attr = {
        "attr.target_shape", "1,8,32"
    };
    kids[0] = values[5];
    values[16] = DSL_Builder_Create_Operator
        (reshape_id, 1, kids, 1, &reshape_attr, 1);
    DSL_BUILDER_OPERATOR_ATTRIBUTE transpose_attr = {
        "attr.permutation", "0,2,1,3"
    };
    kids[0] = values[5];
    values[17] = DSL_Builder_Create_Operator
        (transpose_id, 1, kids, 1, &transpose_attr, 1);
    DSL_BUILDER_OPERATOR_ATTRIBUTE matmul_attrs[4] = {
        { "attr.transpose_kid0", "false" },
        { "attr.transpose_kid1", "true" },
        { "attr.batch_rule", "exact" },
        { "attr.accum_dtype", "float32" }
    };
    kids[0] = values[5];
    kids[1] = values[6];
    values[18] = DSL_Builder_Create_Operator
        (matmul_id, 2, kids, 2, matmul_attrs, 4);
    DSL_BUILDER_OPERATOR_ATTRIBUTE linear_attrs[4] = {
        { "attr.has_bias", "false" },
        { "attr.transpose_input", "false" },
        { "attr.transpose_weight", "true" },
        { "attr.weight_layout", "OI" }
    };
    kids[0] = values[2];
    kids[1] = values[1];
    values[19] = DSL_Builder_Create_Operator
        (linear_id, 3, kids, 2, linear_attrs, 4);
    DSL_BUILDER_OPERATOR_ATTRIBUTE output_attrs[3] = {
        { "attr.semantic", "token_logits" },
        { "attr.sequence_axis", "-2" },
        { "attr.vocabulary_axis", "-1" }
    };
    kids[0] = values[19];
    values[20] = DSL_Builder_Create_Operator
        (output_id, 3, kids, 1, output_attrs, 3);

    for (UINT32 i = 0; i < 21; ++i) {
        if (values[i] == NULL || !DSL_Builder_Append_PU_Value(pu, values[i]))
            return FALSE;
    }
    DSL_GATEKEEPER_RESULT gatekeeper_result;
    if (!DSL_Gatekeeper_Verify_Program(pu, stderr, &gatekeeper_result) ||
        gatekeeper_result.native_node_count != 21 ||
        gatekeeper_result.error_count != 0)
        return FALSE;

    VHO_DSL_LOWER_RESULT lower_result;
    if (!VHO_DSL_Lower_Verified_Program_Unit
             (pu, PU_Info_tree_ptr(pu), stderr, &lower_result) ||
        lower_result.native_node_count != 21 ||
        lower_result.lowered_node_count != 21 ||
        lower_result.remaining_executable_carrier_count != 0)
        return FALSE;

    const char *expected_calls[21] = {
        "__open64_dsl_model_input_v1",
        "__open64_dsl_tensor_const_v1",
        "__open64_dsl_token_embedding_v1",
        "__open64_dsl_tensor_const_v1",
        "__open64_dsl_rms_norm_v1",
        "__open64_dsl_model_input_v1",
        "__open64_dsl_model_input_v1",
        "__open64_dsl_model_input_v1",
        "__open64_dsl_tensor_const_v1",
        "__open64_dsl_tensor_const_v1",
        "__open64_dsl_rotary_embedding_v1",
        "__open64_dsl_rotary_embedding_v1",
        "__open64_dsl_attention_v1",
        "__open64_dsl_model_input_v1",
        "__open64_dsl_model_input_v1",
        "__open64_dsl_swiglu_v1",
        "__open64_dsl_reshape_v1",
        "__open64_dsl_transpose_v1",
        "__open64_dsl_matmul_v1",
        "__open64_dsl_linear_v1",
        "__open64_dsl_output_logits_v1"
    };
    const UINT32 expected_parameters[21] = {
        2, 2, 3, 2, 5, 2, 2, 2, 2, 2, 4, 4, 7, 2, 2, 3, 2, 3,
        4, 6, 3
    };
    UINT32 call_count = 0;
    UINT32 capture_count = 0;
    UINT32 comment_count = 0;
    WN *body = WN_func_body(PU_Info_tree_ptr(pu));
    for (WN *statement = WN_first(body); statement != NULL;
         statement = WN_next(statement)) {
        if (WN_operator(statement) == OPR_COMMENT) {
            ++comment_count;
        } else if (WN_operator(statement) == OPR_CALL) {
            if (call_count >= 21 ||
                strcmp(ST_name(WN_st(statement)),
                       expected_calls[call_count]) != 0 ||
                WN_kid_count(statement) != expected_parameters[call_count])
                return FALSE;
            if (call_count == 19 &&
                (WN_operator(WN_kid0(WN_kid(statement, 2))) != OPR_INTCONST ||
                 WN_const_val(WN_kid0(WN_kid(statement, 2))) != 0 ||
                 WN_operator(WN_kid0(WN_kid(statement, 3))) != OPR_LDA))
                return FALSE;
            if (call_count == 20 &&
                (WN_operator(WN_kid0(WN_kid(statement, 2))) != OPR_INTCONST ||
                 WN_const_val(WN_kid0(WN_kid(statement, 2))) !=
                     OPEN64_DSL_OUTPUT_SEMANTIC_TOKEN_LOGITS))
                return FALSE;
            ++call_count;
        } else if (WN_operator(statement) == OPR_STID &&
                   ST_class(WN_st(statement)) == CLASS_PREG) {
            ++capture_count;
        } else {
            return FALSE;
        }
    }
    if (call_count != 21 || capture_count != 21 || comment_count != 21 ||
        Tree_Has_Native_DSL(body))
        return FALSE;

    const char *trace_path = getenv("OPEN64_DSL_LLAMA2_LOWER_TRACE");
    if (trace_path != NULL && trace_path[0] != '\0') {
        FILE *trace = fopen(trace_path, "w");
        if (trace == NULL)
            return FALSE;
        fprintf(trace, "WHIRL after verified Llama 2 prefill VHO DSL lowering\n");
        fdump_tree(trace, PU_Info_tree_ptr(pu));
        fclose(trace);
    }
    return TRUE;
}

/* Write a closed same-PU checkpoint in a child because mapped finalization
 * mutates tables. The parent retains its live WNs, maps and subsection state.
 * Refuse existing output or temporary paths; publish by no-replace link and
 * remove a failed child's temporary output, never an existing valid image. */
static BOOL
DSL_region_test_checkpoint(PU_Info *pu, const char *path)
{
    char temporary[4096];
    int length = snprintf(temporary, sizeof(temporary), "%s.tmp", path);
    if (length < 0 || (size_t)length >= sizeof(temporary) ||
        access(path, F_OK) == 0 || access(temporary, F_OK) == 0)
        return FALSE;

    fflush(NULL);
    pid_t child = fork();
    if (child < 0)
        return FALSE;
    if (child == 0) {
        Irb_File_Name = temporary;
        if (Open_Output_Info(Irb_File_Name) == NULL)
            _exit(1);
        Write_PU_Info(pu);
        Write_Global_Info(pu);
        Close_Output_Info();
        if (link(temporary, path) != 0)
            _exit(1);
        _exit(unlink(temporary) == 0 ? 0 : 1);
    }

    int status = 0;
    pid_t waited;
    do {
        waited = waitpid(child, &status, 0);
    } while (waited < 0 && errno == EINTR);
    if (waited == child && WIFEXITED(status) && WEXITSTATUS(status) == 0)
        return TRUE;
    (void)unlink(temporary);
    return FALSE;
}

/* Verify and lower a fresh mixed managed/native REGION program in one PU.
 * Optional checkpoints bracket that same invocation without consuming parent
 * state. Ordinary REGION identity, relative order and body must survive; this
 * fixture neither switches producers nor proves EH/MP or DRR1 graph semantics. */
static BOOL
Check_Managed_Region_Lowering(void)
{
    const BOOL prepared = DSL_Builder_Begin_Program();
    Is_True(prepared, ("DSL lower fixture: fresh program preparation failed"));
    if (!prepared)
        return FALSE;
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("dsl_managed_region_lowering");
    if (pu == NULL)
        return FALSE;
    DSL_BUILDER_SOURCE_POSITION position = {};
    position.file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    position.line = __LINE__ + 1;
    position.column = 1;
    position.statement_begin = 1;
    TY_IDX tensor_ty = Create_Tensor_Type_With_Representation
                           ("dsl_region_lowering_type", "host", "host");
    DSL_BUILDER_VALUE input = DSL_Builder_Create_Model_Input
                                  ("region_input", tensor_ty, 0);
    DSL_Opcode_Register_Common_Substrate();
    DSL_DOMAIN_ID common = DSL_Domain_Find("common");
    DSL_OPCODE_ID relu_id = DSL_Opcode_Find(common, "common.relu", 2);
    DSL_BUILDER_VALUE kid[1] = { input };
    DSL_BUILDER_VALUE relu = DSL_Builder_Create_Operator
                                 (relu_id, 2, kid, 1, NULL, 0);
    DSL_BUILDER_REGION region = DSL_Builder_Create_Region
        (pu, NULL, "test.lowering", 1);
    WN *canonical_pragmas = WN_CreateBlock();
    WN_INSERT_BlockLast
        (canonical_pragmas,
         WN_CreatePragma(WN_PRAGMA_OPAQUE, ST_IDX_ZERO, 0, 0));
    WN *canonical_region = WN_CreateRegion
        (REGION_KIND_PRAGMA, WN_CreateBlock(), canonical_pragmas,
         WN_CreateBlock(), -1, INITO_IDX_ZERO);
    WN *canonical_note = WN_CreateComment("ordinary REGION body retained");
    TY_IDX scalar_ty = MTYPE_To_TY(MTYPE_I4);
    ST *canonical_symbol = New_ST(CURRENT_SYMTAB);
    ST_Init(canonical_symbol, Save_Str("ordinary_region_scalar"), CLASS_VAR,
            SCLASS_AUTO, EXPORT_LOCAL, scalar_ty);
    WN *canonical_store = WN_Stid
        (MTYPE_I4, 0, canonical_symbol, scalar_ty, WN_Intconst(MTYPE_I4, 7));
    if (tensor_ty == TY_IDX_ZERO || input == NULL ||
        relu_id == DSL_OPCODE_INVALID_ID || relu == NULL || region == NULL ||
        canonical_region == NULL || canonical_note == NULL ||
        position.file_id == 0 ||
        !DSL_Builder_Set_Value_Source_Position(input, &position) ||
        !DSL_Builder_Set_Value_Source_Position(relu, &position) ||
        !DSL_Builder_Set_Region_Source_Position(region, &position) ||
        !DSL_Builder_Append_PU_Value(pu, input))
        return FALSE;

    WN_Set_Linenum(canonical_region, WN_Get_Linenum(input));
    WN_Set_Linenum(canonical_note, WN_Get_Linenum(input));
    Set_ST_Srcpos(*WN_st(canonical_note), WN_Get_Linenum(input));
    WN_Set_Linenum(canonical_store, WN_Get_Linenum(input));
    Set_ST_Srcpos(*canonical_symbol, WN_Get_Linenum(input));
    WN_INSERT_BlockLast(WN_region_body(canonical_region), canonical_note);
    WN_INSERT_BlockLast(WN_region_body(canonical_region), canonical_store);
    WN_INSERT_BlockLast
        (WN_func_body(PU_Info_tree_ptr(pu)), canonical_region);
    if (!DSL_Builder_Append_Region_Value(region, relu) ||
        !DSL_Builder_Append_PU_Region(pu, region) ||
        !DSL_Region_Verify_PU(pu, stderr))
        return FALSE;

    DSL_GATEKEEPER_RESULT gatekeeper_result;
    if (!DSL_Gatekeeper_Verify_Program(pu, stderr, &gatekeeper_result) ||
        gatekeeper_result.native_node_count != 2)
        return FALSE;

    const char *before_image = getenv("OPEN64_DSL_REGION_BEFORE_ARTIFACT");
    const char *after_image = getenv("OPEN64_DSL_REGION_AFTER_ARTIFACT");
    if ((before_image == NULL) != (after_image == NULL) ||
        (before_image != NULL &&
         (before_image[0] == '\0' || after_image[0] == '\0' ||
          !DSL_region_test_checkpoint(pu, before_image))))
        return FALSE;

    VHO_DSL_LOWER_RESULT lower_result;
    WN *tree = PU_Info_tree_ptr(pu);
    if (!VHO_DSL_Lower_Verified_Program_Unit
             (pu, tree, stderr, &lower_result) ||
        lower_result.native_node_count != 2 ||
        lower_result.lowered_node_count != 2 ||
        PU_Info_state(pu, WT_REGIONS) != Subsect_Missing ||
        PU_Info_regions_ptr(pu) != NULL)
        return FALSE;

    UINT32 call_count = 0;
    UINT32 canonical_region_count = 0;
    WN *body = WN_func_body(tree);
    for (WN *statement = WN_first(body); statement != NULL;
         statement = WN_next(statement)) {
        if (WN_operator(statement) == OPR_REGION) {
            if (statement != canonical_region ||
                DSL_Region_Is_Managed_WN(pu, statement) || call_count != 1 ||
                WN_first(WN_region_body(statement)) != canonical_note ||
                WN_next(canonical_note) != canonical_store ||
                WN_next(canonical_store) != NULL ||
                WN_st(canonical_store) != canonical_symbol ||
                WN_ty(canonical_store) != scalar_ty ||
                WN_operator(WN_kid0(canonical_store)) != OPR_INTCONST ||
                WN_const_val(WN_kid0(canonical_store)) != 7 ||
                WN_Get_Linenum(canonical_store) != WN_Get_Linenum(canonical_note) ||
                WN_Get_Linenum(statement) != WN_Get_Linenum(canonical_note))
                return FALSE;
            ++canonical_region_count;
        }
        if (WN_operator(statement) == OPR_CALL) {
            const char *expected = call_count == 0 ?
                "__open64_dsl_model_input_v1" : "__open64_dsl_relu_v1";
            if (call_count >= 2 || strcmp(ST_name(WN_st(statement)), expected) != 0 ||
                WN_Get_Linenum(statement) != WN_Get_Linenum(canonical_note))
                return FALSE;
            ++call_count;
        }
    }

    if (call_count != 2 || canonical_region_count != 1 ||
        Tree_Has_Native_DSL(body))
        return FALSE;
    if (after_image != NULL && !DSL_region_test_checkpoint(pu, after_image))
        return FALSE;

    const char *trace_path = getenv("OPEN64_DSL_REGION_LOWER_TRACE");
    if (trace_path != NULL && trace_path[0] != '\0') {
        FILE *trace = fopen(trace_path, "w");
        if (trace == NULL)
            return FALSE;
        fprintf(trace, "WHIRL after managed DSL REGION body splicing\n");
        fprintf(trace, "managed_regions=0 canonical_regions=%u "
                       "WT_REGIONS=missing\n", canonical_region_count);
        fdump_tree(trace, tree);
        fclose(trace);
    }

    return TRUE;
}

/* Verify explicit read/modify effects become the ordered by-reference runtime
 * arguments with the proper read-only/output flags in this fresh PU. */
static BOOL
Check_Abstract_State_Lowering(void)
{
    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Common_Substrate();
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("dsl_abstract_state_lowering");
    TY_IDX tensor_ty = Create_Tensor_Type_With_Representation
                           ("dsl_state_lowering_type", "host", "host");
    if (tensor_ty != TY_IDX_ZERO && !TY_tensor_seal(tensor_ty))
        return FALSE;
    DSL_BUILDER_VALUE values[3];
    values[0] = DSL_Builder_Create_Model_Input("buffer", tensor_ty, 0);
    values[1] = DSL_Builder_Create_Model_Input("indices", tensor_ty, 1);
    values[2] = DSL_Builder_Create_Model_Input("updates", tensor_ty, 2);
    DSL_DOMAIN_ID common = DSL_Domain_Find("common");
    DSL_OPCODE_ID scatter_id = DSL_Opcode_Find
                                   (common, "common.scatter", 1);
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute = { "attr.axis", "0" };
    DSL_BUILDER_VALUE scatter = DSL_Builder_Create_Operator_With_Result
        (scatter_id, 1, values, 3, &attribute, 1,
         "stateful_scatter", tensor_ty);
    DSL_BUILDER_STATE runtime_status = DSL_Builder_Declare_State_Object
        (pu, "runtime_status", DSL_STATE_KIND_RUNTIME_STATUS);
    DSL_BUILDER_STATE random_state = DSL_Builder_Declare_State_Object
        (pu, "random_state", DSL_STATE_KIND_RANDOM);
    DSL_BUILDER_STATE mutable_buffer = DSL_Builder_Declare_State_Object
        (pu, "mutable_buffer", DSL_STATE_KIND_MUTABLE_BUFFER);
    if (pu == NULL || tensor_ty == TY_IDX_ZERO ||
        scatter_id == DSL_OPCODE_INVALID_ID || scatter == NULL ||
        runtime_status == NULL || random_state == NULL ||
        mutable_buffer == NULL) {
        fprintf(stderr, "state lowering construction failed: "
                "pu=%d ty=%u scatter_id=%u scatter=%d states=%d/%d/%d\n",
                pu != NULL, (UINT32)tensor_ty, scatter_id, scatter != NULL,
                runtime_status != NULL, random_state != NULL,
                mutable_buffer != NULL);
        return FALSE;
    }
    for (UINT32 i = 0; i < 3; ++i) {
        if (!DSL_Builder_Append_PU_Value(pu, values[i])) {
            fprintf(stderr, "state lowering input append %u failed\n", i);
            return FALSE;
        }
    }
    if (!DSL_Builder_Add_State_Effect
             (scatter, runtime_status, DSL_STATE_EFFECT_READ) ||
        !DSL_Builder_Add_State_Effect
             (scatter, random_state, DSL_STATE_EFFECT_MODIFY) ||
        !DSL_Builder_Add_State_Effect
             (scatter, mutable_buffer, DSL_STATE_EFFECT_MODIFY) ||
        !DSL_Builder_Append_PU_Value(pu, scatter)) {
        fprintf(stderr, "state lowering effect or scatter append failed: "
                "effects=%u\n",
                DSL_Effect_Image_State_Effect_Count());
        return FALSE;
    }

    DSL_GATEKEEPER_RESULT gatekeeper;
    if (!DSL_Gatekeeper_Verify_Program(pu, stderr, &gatekeeper)) {
        fprintf(stderr, "state lowering gatekeeper failed: errors=%u\n",
                gatekeeper.error_count);
        return FALSE;
    }
    VHO_DSL_LOWER_RESULT result;
    WN *tree = PU_Info_tree_ptr(pu);
    if (!VHO_DSL_Lower_Verified_Program_Unit
             (pu, tree, stderr, &result) ||
        result.state_read_count != 1 || result.state_modify_count != 2) {
        fprintf(stderr, "state lowering failed: native=%u lowered=%u "
                "malformed=%u unsupported=%u reads=%u modifies=%u\n",
                result.native_node_count, result.lowered_node_count,
                result.malformed_node_count, result.unsupported_node_count,
                result.state_read_count, result.state_modify_count);
        return FALSE;
    }

    WN *scatter_call = NULL;
    for (WN *statement = WN_first(WN_func_body(tree)); statement != NULL;
         statement = WN_next(statement)) {
        if (WN_operator(statement) == OPR_CALL &&
            strcmp(ST_name(WN_st(statement)),
                   "__open64_dsl_scatter_v1") == 0)
            scatter_call = statement;
    }
    if (scatter_call == NULL || WN_kid_count(scatter_call) != 8) {
        fprintf(stderr, "scatter lowering call mismatch: call=%p kids=%d\n",
                scatter_call,
                scatter_call == NULL ? -1 : WN_kid_count(scatter_call));
        return FALSE;
    }
    const char *state_names[3] = {
        "runtime_status", "random_state", "mutable_buffer"
    };
    for (UINT32 i = 0; i < 3; ++i) {
        WN *parm = WN_kid(scatter_call, 5 + i);
        WN *address = WN_kid0(parm);
        if (WN_operator(parm) != OPR_PARM ||
            WN_operator(address) != OPR_LDA ||
            strcmp(ST_name(WN_st(address)), state_names[i]) != 0 ||
            !WN_Parm_By_Reference(parm) ||
            !WN_Parm_Passed_Not_Saved(parm) ||
            (i == 0 && !WN_Parm_Read_Only(parm)) ||
            (i != 0 && !WN_Parm_Out(parm))) {
            fprintf(stderr, "state parameter %u contract mismatch: "
                    "parm=%s address=%s flags=0x%x name=%s\n", i,
                    OPERATOR_name(WN_operator(parm)),
                    OPERATOR_name(WN_operator(address)), WN_parm_flag(parm),
                    WN_operator(address) == OPR_LDA ?
                        ST_name(WN_st(address)) : "<none>");
            return FALSE;
        }
    }

    const char *trace_path = getenv("OPEN64_DSL_STATE_LOWER_TRACE");
    if (trace_path != NULL && trace_path[0] != '\0') {
        FILE *trace = fopen(trace_path, "w");
        if (trace == NULL)
            return FALSE;
        fprintf(trace, "WHIRL after abstract-state VHO DSL lowering\n");
        fprintf(trace, "state_reads=%u state_modifies=%u\n",
                result.state_read_count, result.state_modify_count);
        fdump_tree(trace, tree);
        fclose(trace);
    }
    return TRUE;
}

/* Lower a legacy cached decoder with distinct declared K/V states; inspect
 * runtime operand roles and effect counts after its managed wrapper is spliced.
 * This is a lowering contract, not independent state-authority derivation. */
static BOOL
Check_Llama2_Decode_Lowering(void)
{
    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Transformer_Domain();
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("dsl_llama2_decode_lowering");
    TY_IDX query_ty = Create_Shaped_Tensor_Type
        ("decode_query_type", "float32", MTYPE_To_TY(MTYPE_F4), 4,
         "[1,4,1,8]", "host", "dense");
    TY_IDX cache_ty = Create_Shaped_Tensor_Type
        ("decode_cache_type", "float32", MTYPE_To_TY(MTYPE_F4), 4,
         "[1,4,4,8]", "host", "dense");
    TY_IDX rope_ty = Create_Shaped_Tensor_Type
        ("decode_rope_type", "float32", MTYPE_To_TY(MTYPE_F4), 4,
         "[1,1,8,8]", "host", "dense");
    TY_IDX position_ty = Create_Shaped_Tensor_Type
        ("decode_position_type", "int64", MTYPE_To_TY(MTYPE_I8), 1,
         "[1]", "host", "dense");
    if (pu == NULL || query_ty == TY_IDX_ZERO || cache_ty == TY_IDX_ZERO ||
        rope_ty == TY_IDX_ZERO || position_ty == TY_IDX_ZERO) {
        fprintf(stderr, "decode lowering type construction failed\n");
        return FALSE;
    }
    if (!TY_tensor_seal(query_ty) || !TY_tensor_seal(cache_ty) ||
        !TY_tensor_seal(rope_ty) || !TY_tensor_seal(position_ty)) {
        fprintf(stderr, "decode lowering type sealing failed\n");
        return FALSE;
    }

    DSL_DOMAIN_ID transformer = DSL_Domain_Find("transformer");
    DSL_OPCODE_ID rotary_id = DSL_Opcode_Find
        (transformer, "transformer.rotary_embedding", 2);
    DSL_OPCODE_ID attention_id = DSL_Opcode_Find
        (transformer, "transformer.attention", 2);
    DSL_BUILDER_REGION decoder = DSL_Builder_Create_Region
        (pu, NULL, "transformer.decoder_layer", 2);
    DSL_BUILDER_STATE key_state =
        DSL_Builder_Declare_State_Object_With_Flags
            (pu, "layer0.key_cache", DSL_STATE_KIND_MUTABLE_BUFFER,
             DSL_STATE_OBJECT_UNIQUE_OWNERSHIP);
    DSL_BUILDER_STATE value_state =
        DSL_Builder_Declare_State_Object_With_Flags
            (pu, "layer0.value_cache", DSL_STATE_KIND_MUTABLE_BUFFER,
             DSL_STATE_OBJECT_UNIQUE_OWNERSHIP);
    if (rotary_id == DSL_OPCODE_INVALID_ID ||
        attention_id == DSL_OPCODE_INVALID_ID || decoder == NULL ||
        key_state == NULL || value_state == NULL) {
        fprintf(stderr, "decode lowering contract construction failed\n");
        return FALSE;
    }

    DSL_BUILDER_VALUE inputs[6];
    TY_IDX input_types[6] = {
        query_ty, cache_ty, cache_ty, rope_ty, rope_ty, position_ty
    };
    const char *input_names[6] = {
        "query", "key_cache", "value_cache", "rope_cos", "rope_sin",
        "cache_position"
    };
    for (UINT32 i = 0; i < 6; ++i) {
        inputs[i] = DSL_Builder_Create_Model_Input
                        (input_names[i], input_types[i], i);
        if (inputs[i] == NULL ||
            !DSL_Builder_Append_PU_Value(pu, inputs[i])) {
            fprintf(stderr, "decode lowering input %u failed\n", i);
            return FALSE;
        }
    }

    DSL_BUILDER_OPERATOR_ATTRIBUTE rotary_attrs[5] = {
        { "attr.head_layout", "BHSD" },
        { "attr.sequence_axis", "2" },
        { "attr.feature_axis", "3" },
        { "attr.pairing", "half_split" },
        { "attr.position_mode", "explicit_operand" }
    };
    DSL_BUILDER_VALUE rotary_kids[4] = {
        inputs[0], inputs[3], inputs[4], inputs[5]
    };
    DSL_BUILDER_VALUE positioned_query =
        DSL_Builder_Create_Operator_With_Result
            (rotary_id, 2, rotary_kids, 4, rotary_attrs, 5,
             "positioned_query", query_ty);

    DSL_BUILDER_OPERATOR_ATTRIBUTE attention_attrs[11] = {
        { "attr.execution_mode", "single_token_decode" },
        { "attr.mask_mode", "implicit_prefix_causal" },
        { "attr.head_layout", "BHSD" },
        { "attr.query_heads", "4" },
        { "attr.kv_heads", "4" },
        { "attr.head_dim", "8" },
        { "attr.scale_mode", "inverse_sqrt_head_dim" },
        { "attr.softmax_axis", "-1" },
        { "attr.softmax_accum_dtype", "float32" },
        { "attr.cache_mode", "functional_append" },
        { "attr.cache_sequence_axis", "2" }
    };
    DSL_BUILDER_VALUE attention_kids[3] = {
        positioned_query, inputs[1], inputs[2]
    };
    DSL_BUILDER_VALUE attention = DSL_Builder_Create_Operator_With_Result
        (attention_id, 2, attention_kids, 3, attention_attrs, 11,
         "cached_attention", query_ty);
    if (positioned_query == NULL || attention == NULL) {
        fprintf(stderr, "decode lowering operator construction failed: "
                "rotary=%p attention=%p\n", positioned_query, attention);
        return FALSE;
    }
    if (!DSL_Builder_Append_Region_Value(decoder, positioned_query) ||
        !DSL_Builder_Append_Region_Value(decoder, attention)) {
        fprintf(stderr, "decode lowering region value append failed\n");
        return FALSE;
    }
    if (!DSL_Builder_Add_State_Effect
             (attention, key_state, DSL_STATE_EFFECT_MODIFY) ||
        !DSL_Builder_Add_State_Effect
             (attention, value_state, DSL_STATE_EFFECT_MODIFY)) {
        fprintf(stderr, "decode lowering state effect construction failed\n");
        return FALSE;
    }

    const UINT32 state_flags = DSL_REGION_INTERFACE_UNIQUE_OWNERSHIP |
                               DSL_REGION_INTERFACE_LAYER_OWNED;
    if (!DSL_Builder_Declare_Region_State
             (decoder, key_state, DSL_STATE_EFFECT_MODIFY, 0, state_flags) ||
        !DSL_Builder_Declare_Region_State
             (decoder, value_state, DSL_STATE_EFFECT_MODIFY, 1,
              state_flags) ||
        !DSL_Builder_Append_PU_Region(pu, decoder)) {
        fprintf(stderr, "decode lowering region interface failed\n");
        return FALSE;
    }

    DSL_GATEKEEPER_RESULT gatekeeper;
    if (!DSL_Gatekeeper_Verify_Program(pu, stderr, &gatekeeper)) {
        fprintf(stderr, "decode lowering gatekeeper failed: errors=%u\n",
                gatekeeper.error_count);
        return FALSE;
    }

    VHO_DSL_LOWER_RESULT result;
    WN *tree = PU_Info_tree_ptr(pu);
    if (!VHO_DSL_Lower_Verified_Program_Unit
             (pu, tree, stderr, &result) ||
        result.state_read_count != 0 || result.state_modify_count != 2 ||
        result.remaining_executable_carrier_count != 0 ||
        Tree_Has_Native_DSL(tree)) {
        fprintf(stderr, "decode lowering failed: native=%u lowered=%u "
                "malformed=%u unsupported=%u reads=%u modifies=%u\n",
                result.native_node_count, result.lowered_node_count,
                result.malformed_node_count, result.unsupported_node_count,
                result.state_read_count, result.state_modify_count);
        return FALSE;
    }

    UINT32 region_count = 0;
    WN *rotary_call = NULL;
    WN *attention_call = NULL;
    for (WN *statement = WN_first(WN_func_body(tree)); statement != NULL;
         statement = WN_next(statement)) {
        if (WN_operator(statement) == OPR_REGION)
            ++region_count;
        if (WN_operator(statement) != OPR_CALL)
            continue;
        const char *name = ST_name(WN_st(statement));
        if (strcmp(name, "__open64_dsl_rotary_embedding_v2") == 0)
            rotary_call = statement;
        else if (strcmp(name, "__open64_dsl_attention_v2") == 0)
            attention_call = statement;
    }
    if (region_count != 0 || rotary_call == NULL || attention_call == NULL ||
        WN_kid_count(rotary_call) != 5 ||
        WN_kid_count(attention_call) != 9) {
        fprintf(stderr, "decode runtime calls mismatch: regions=%u "
                "rotary=%p/%d attention=%p/%d\n", region_count,
                rotary_call, rotary_call == NULL ? -1 :
                    WN_kid_count(rotary_call),
                attention_call, attention_call == NULL ? -1 :
                    WN_kid_count(attention_call));
        return FALSE;
    }

    const char *state_names[2] = {
        "layer0.key_cache", "layer0.value_cache"
    };
    for (UINT32 i = 0; i < 2; ++i) {
        WN *parm = WN_kid(attention_call, 7 + i);
        WN *address = WN_kid0(parm);
        if (WN_operator(parm) != OPR_PARM ||
            WN_operator(address) != OPR_LDA ||
            strcmp(ST_name(WN_st(address)), state_names[i]) != 0 ||
            !WN_Parm_By_Reference(parm) ||
            !WN_Parm_Passed_Not_Saved(parm) || !WN_Parm_Out(parm)) {
            fprintf(stderr, "decode state parameter %u mismatch\n", i);
            return FALSE;
        }
    }

    const char *trace_path = getenv("OPEN64_DSL_LLAMA2_DECODE_LOWER_TRACE");
    if (trace_path != NULL && trace_path[0] != '\0') {
        FILE *trace = fopen(trace_path, "w");
        if (trace == NULL)
            return FALSE;
        fprintf(trace, "WHIRL after verified Llama 2 decode VHO DSL lowering\n");
        fprintf(trace, "state_reads=%u state_modifies=%u\n",
                result.state_read_count, result.state_modify_count);
        fdump_tree(trace, tree);
        fclose(trace);
    }
    return TRUE;
}

/* Exercise disabled/enabled VHO canonicalization and folding independently,
 * preserve result bindings/source positions, and restore saved pass controls
 * after optional terminal publication on the successful path. */
static BOOL
Check_VHO_DSL_M4_Canonicalization(void)
{
    BOOL saved_canonicalization = VHO_DSL_Enable_Canonicalization;
    BOOL saved_algebraic = VHO_DSL_Enable_Algebraic_Simplification;
    DSL_BUILDER_TENSOR_DESCRIPTOR descriptor;
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    DSL_BUILDER_SOURCE_POSITION source_position;
    DSL_BUILDER_VALUE kids[2];
    VHO_DSL_OPT_RESULT result;

    DSL_Builder_Begin_Program();
    DSL_Opcode_Register_Common_Substrate();
    DSL_Builder_Set_Canonicalization_Enabled(FALSE);
    DSL_Builder_Set_Tensor_Folding_Enabled(FALSE);
    memset(&descriptor, 0, sizeof(descriptor));
    descriptor.type_core.kind = "tensor";
    descriptor.type_core.dtype = "int32";
    descriptor.type_core.rank = 2;
    descriptor.type_core.logical_shape = "[2,2]";
    TY_IDX tensor_ty = DSL_Builder_Intern_Tensor_Type
                           ("vho_m4_i32_2x2", MTYPE_To_TY(MTYPE_I4),
                            &descriptor);
    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("vho_dsl_m4_canonicalization");
    UINT32 file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    DSL_BUILDER_VALUE input =
        DSL_Builder_Create_Model_Input("canonical_input", tensor_ty, 0);
    DSL_BUILDER_VALUE one = DSL_Builder_Create_Tensor_Constant
                                ("canonical_one", tensor_ty, "int32", 2,
                                 "[2,2]", "splat", "1");
    DSL_BUILDER_VALUE two = DSL_Builder_Create_Tensor_Constant
                                ("fold_two", tensor_ty, "int32", 2,
                                 "[2,2]", "splat", "2");
    DSL_BUILDER_VALUE three = DSL_Builder_Create_Tensor_Constant
                                  ("fold_three", tensor_ty, "int32", 2,
                                   "[2,2]", "splat", "3");
    DSL_DOMAIN_ID common = DSL_Domain_Find("common");
    DSL_OPCODE_ID add_id =
        DSL_Opcode_Find(common, DSL_OPCODE_COMMON_ADD, 1);
    attribute.name = "attr.broadcast_rule";
    attribute.value = "none";
    kids[0] = one;
    kids[1] = input;
    DSL_BUILDER_VALUE add = DSL_Builder_Create_Operator_With_Result
                                (add_id, 1, kids, 2, &attribute, 1,
                                 "canonical_add", tensor_ty);
    kids[0] = input;
    kids[1] = input;
    DSL_BUILDER_VALUE duplicate_add =
        DSL_Builder_Create_Operator_With_Result
            (add_id, 1, kids, 2, &attribute, 1,
             "duplicate_add", tensor_ty);
    kids[0] = two;
    kids[1] = three;
    DSL_BUILDER_VALUE folded_add =
        DSL_Builder_Create_Operator_With_Result
            (add_id, 1, kids, 2, &attribute, 1, "folded_add", tensor_ty);
    kids[0] = folded_add;
    kids[1] = one;
    DSL_BUILDER_VALUE folded_parent =
        DSL_Builder_Create_Operator_With_Result
            (add_id, 1, kids, 2, &attribute, 1, "folded_parent", tensor_ty);
    if (tensor_ty == TY_IDX_ZERO || pu == NULL || input == NULL ||
        file_id == 0 ||
        one == NULL || two == NULL || three == NULL || add == NULL ||
        duplicate_add == NULL || folded_add == NULL ||
        folded_parent == NULL ||
        !DSL_Builder_Append_PU_Value(pu, input) ||
        !DSL_Builder_Append_PU_Value(pu, one) ||
        !DSL_Builder_Append_PU_Value(pu, two) ||
        !DSL_Builder_Append_PU_Value(pu, three) ||
        !DSL_Builder_Append_PU_Value(pu, add) ||
        !DSL_Builder_Append_PU_Value(pu, duplicate_add) ||
        !DSL_Builder_Append_PU_Value(pu, folded_parent) ||
        !DSL_Builder_Append_PU_Value(pu, folded_add))
        return FALSE;

    WN *tree = PU_Info_tree_ptr(pu);
    WN *expression = WN_kid0(add);
    ST_IDX folded_result_st = WN_st_idx(folded_add);
    TY_IDX folded_result_ty = WN_ty(folded_add);
    memset(&source_position, 0, sizeof(source_position));
    source_position.file_id = file_id;
    source_position.line = __LINE__ + 1;
    source_position.column = 1;
    source_position.statement_begin = 1;
    if (!DSL_Builder_Set_Value_Source_Position
             (folded_add, &source_position))
        return FALSE;
    SRCPOS folded_source_position = WN_Get_Linenum(folded_add);
    ST_IDX duplicate_result_st = WN_st_idx(duplicate_add);
    TY_IDX duplicate_result_ty = WN_ty(duplicate_add);
    ++source_position.line;
    if (!DSL_Builder_Set_Value_Source_Position
             (duplicate_add, &source_position))
        return FALSE;
    SRCPOS duplicate_source_position = WN_Get_Linenum(duplicate_add);
    if (WN_st_idx(WN_kid0(expression)) != WN_st_idx(one) ||
        WN_st_idx(WN_kid1(expression)) != WN_st_idx(input) ||
        !DSL_WN_Is_Native(WN_kid0(folded_add)) ||
        WN_kid_count(WN_kid0(folded_add)) != 2)
        return FALSE;

    VHO_DSL_Opt_Reset_Passes();
    if (!VHO_DSL_Opt_Register_Default_Passes())
        return FALSE;
    VHO_DSL_Enable_Canonicalization = FALSE;
    VHO_DSL_Enable_Algebraic_Simplification = FALSE;
    if (!VHO_DSL_Optimize_Program_Unit
             (pu, &tree, stderr, &result) ||
        result.executed_stage_count != 0 ||
        WN_st_idx(WN_kid0(WN_kid0(add))) != WN_st_idx(one))
        return FALSE;

    VHO_DSL_Enable_Canonicalization = TRUE;
    if (!VHO_DSL_Optimize_Program_Unit
             (pu, &tree, stderr, &result) ||
        result.executed_stage_count != 1)
        return FALSE;
    expression = WN_kid0(add);
    DSL_OPCODE_ANNOTATION annotation;
    DSL_LOGICAL_OPCODE duplicate_logical_opcode;
    const char *coefficient_origin =
        ST_tensor_metadata
            (WN_st_idx(WN_kid1(WN_kid0(duplicate_add))),
             "tensor_fold.origin");
    if (WN_st_idx(WN_kid0(expression)) != WN_st_idx(input) ||
        WN_st_idx(WN_kid1(expression)) != WN_st_idx(one) ||
        !DSL_WN_Get_Opcode_Annotation(expression, &annotation) ||
        strstr(annotation.payload, "kid0=canonical_input") == NULL ||
        strstr(annotation.payload, "kid1=canonical_one") == NULL ||
        WN_st_idx(duplicate_add) != duplicate_result_st ||
        WN_ty(duplicate_add) != duplicate_result_ty ||
        WN_Get_Linenum(duplicate_add) != duplicate_source_position ||
        !DSL_WN_Get_Logical_Opcode
             (WN_kid0(duplicate_add), &duplicate_logical_opcode, stderr) ||
        duplicate_logical_opcode.dsl_operator != OPR_DSLMUL ||
        WN_kid_count(WN_kid0(duplicate_add)) != 2 ||
        WN_st_idx(WN_kid0(WN_kid0(duplicate_add))) != WN_st_idx(input) ||
        coefficient_origin == NULL ||
        strcmp(coefficient_origin, "vho.coefficient_collection") != 0 ||
        !DSL_IR_Image_Validate(stderr))
        return FALSE;

    VHO_DSL_Enable_Canonicalization = FALSE;
    VHO_DSL_Enable_Algebraic_Simplification = TRUE;
    DSL_LOGICAL_OPCODE folded_logical_opcode;
    DSL_LOGICAL_OPCODE parent_logical_opcode;
    if (!VHO_DSL_Optimize_Program_Unit
             (pu, &tree, stderr, &result) ||
        result.executed_stage_count != 1 ||
        WN_st_idx(folded_add) != folded_result_st ||
        WN_ty(folded_add) != folded_result_ty ||
        WN_Get_Linenum(folded_add) != folded_source_position ||
        !DSL_WN_Is_Native(WN_kid0(folded_add)) ||
        WN_kid_count(WN_kid0(folded_add)) != 0 ||
        !DSL_WN_Get_Logical_Opcode
             (WN_kid0(folded_add), &folded_logical_opcode, stderr) ||
        folded_logical_opcode.dsl_operator != OPR_DSLTENSORCONST ||
        !DSL_WN_Get_Opcode_Annotation
             (WN_kid0(folded_add), &annotation) ||
        strstr(annotation.payload, "value_kind=splat") == NULL ||
        strstr(annotation.payload, "value=5") == NULL ||
        ST_tensor_metadata(folded_result_st, "tensor_tcon_idx") == NULL ||
        strcmp(ST_tensor_metadata
                   (folded_result_st, "tensor_fold.origin"),
               "OPR_DSLADD") != 0 ||
        !DSL_WN_Get_Logical_Opcode
             (WN_kid0(folded_parent), &parent_logical_opcode, stderr) ||
        parent_logical_opcode.dsl_operator != OPR_DSLTENSORCONST ||
        !DSL_WN_Get_Opcode_Annotation
             (WN_kid0(folded_parent), &annotation) ||
        strstr(annotation.payload, "value=6") == NULL ||
        !DSL_IR_Image_Validate(stderr))
        return FALSE;

    DSL_GATEKEEPER_RESULT gatekeeper_result;
    BOOL valid = DSL_Gatekeeper_Verify_Program
                     (pu, stderr, &gatekeeper_result) &&
                 gatekeeper_result.error_count == 0;
    const char *artifact =
        getenv("OPEN64_DSL_VHO_M4_ARTIFACT");
    if (valid && artifact != NULL && artifact[0] != '\0') {
        DSL_BUILDER_MAPPED_IMAGE_REQUEST request;
        request.path = artifact;
        request.flags = 0;
        (void)unlink(request.path);
        valid = DSL_Builder_Finalize_Mapped_Image(&request) &&
                access(request.path, F_OK) == 0;
    }
    VHO_DSL_Enable_Canonicalization = saved_canonicalization;
    VHO_DSL_Enable_Algebraic_Simplification = saved_algebraic;
    VHO_DSL_Opt_Reset_Passes();
    if (valid)
        printf("DSL VHO M4 canonicalization contract passed\n");
    return valid;
}

/* Restore a fixture-owned PU selected by this test driver. Production lowering
 * never performs this traversal or borrows another PU's resident symbol table. */
static void
DSL_callable_test_select(PU_Info *pu)
{
    Current_scope = PU_lexical_level(PU_Info_pu(pu));
    Restore_Local_Symtab(pu);
    Current_pu = &PU_Info_pu(pu);
    Current_PU_Info = pu;
    Current_Map_Tab = PU_Info_maptab(pu);
}

/* Publish a same-invocation mapped program boundary in a child. Writer table
 * finalization cannot mutate the parent; existing paths refuse, and a failed
 * child leaves diagnostics but no apparently valid image. */
static BOOL
DSL_callable_test_checkpoint(PU_Info *program, const char *path)
{
    char temporary[4096];
    if (snprintf(temporary, sizeof(temporary), "%s.tmp", path) >= sizeof(temporary) ||
        access(path, F_OK) == 0 || access(temporary, F_OK) == 0)
        return FALSE;
    fflush(NULL);
    pid_t child = fork();
    if (child < 0)
        return FALSE;
    if (child == 0) {
        Irb_File_Name = temporary;
        if (Open_Output_Info(Irb_File_Name) == NULL)
            _exit(1);
        for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
            DSL_callable_test_select(pu);
            Write_PU_Info(pu);
        }
        Write_Global_Info(program);
        Close_Output_Info();
        _exit(link(temporary, path) == 0 && unlink(temporary) == 0 ? 0 : 1);
    }
    int status = 0;
    pid_t waited;
    do { waited = waitpid(child, &status, 0); } while (waited < 0 && errno == EINTR);
    if (waited == child && WIFEXITED(status) && WEXITSTATUS(status) == 0)
        return TRUE;
    (void)unlink(temporary);
    return FALSE;
}

/* Resolve one retained source identity in the currently selected fixture PU;
 * keep original tensor ST/TY evidence distinct from the physical handle slot. */
static BOOL
DSL_callable_test_projection(PU_Info *pu, ST_IDX source_st,
                             DSL_RUNTIME_VALUE_PROJECTION_RECORD *projection)
{
    DSL_IR_VALUE_RECORD source;
    return DSL_IR_Image_Find_PU_Value(source_st, ST_name(St_Table[source_st]),
               ST_name(St_Table[PU_Info_proc_sym(pu)]), &source) &&
        ST_type(St_Table[source_st]) == source.ty &&
        DSL_Runtime_Interface_Image_Find_Value(PU_Info_proc_sym(pu), source.id, projection) &&
        projection->source_st == source_st && projection->source_ty == source.ty;
}

/* Check actual handle definitions/uses, not just absence of DSL carriers. The
 * ReLU must read the intended formal/call result; its captured return must feed
 * its local slot and hidden output. Pass-through keeps its distinct source.
 * Read-only oracle over the active PU; any mismatch refuses certification. */
static BOOL
DSL_callable_test_flow(PU_Info *pu, ST_IDX operand_st, ST_IDX computation_st,
                       ST_IDX *results, ST_IDX passthrough_st)
{
    DSL_RUNTIME_VALUE_PROJECTION_RECORD operand, computation, output0, output1, passthrough;
    if (!DSL_callable_test_projection(pu, operand_st, &operand) ||
        !DSL_callable_test_projection(pu, computation_st, &computation) ||
        (results != NULL &&
         (!DSL_callable_test_projection(pu, results[0], &output0) ||
          !DSL_callable_test_projection(pu, results[1], &output1) ||
          !DSL_callable_test_projection(pu, passthrough_st, &passthrough))))
        return FALSE;
    UINT32 reads = 0, mirrors = 0, returns = 0;
    WN *body = WN_func_body(PU_Info_tree_ptr(pu));
    for (WN *stmt = WN_first(body); stmt != NULL; stmt = WN_next(stmt)) {
        if (WN_operator(stmt) == OPR_CALL &&
            strcmp(ST_name(WN_st(stmt)), "__open64_dsl_relu_v1") == 0) {
            WN *load = WN_kid0(WN_kid0(stmt));
            WN *capture = WN_next(stmt);
            WN *mirror = capture == NULL ? NULL : WN_next(capture);
            if (WN_operator(load) != OPR_LDID || WN_st_idx(load) != operand.handle_st ||
                capture == NULL || WN_operator(capture) != OPR_STID ||
                ST_class(WN_st(capture)) != CLASS_PREG ||
                mirror == NULL || WN_operator(mirror) != OPR_STID ||
                WN_st_idx(mirror) != computation.handle_st ||
                WN_operator(WN_kid0(mirror)) != OPR_LDID ||
                WN_st_idx(WN_kid0(mirror)) != WN_st_idx(capture) ||
                WN_offset(WN_kid0(mirror)) != WN_offset(capture) ||
                WN_Get_Linenum(mirror) != WN_Get_Linenum(stmt))
                return FALSE;
            ++reads;
            ++mirrors;
        }
        if (results != NULL && WN_operator(stmt) == OPR_STID &&
            (WN_st_idx(stmt) == output0.handle_st || WN_st_idx(stmt) == output1.handle_st)) {
            WN *load = WN_kid0(stmt);
            ST_IDX expected = WN_st_idx(stmt) == output0.handle_st ?
                computation.handle_st : passthrough.handle_st;
            if (WN_operator(load) != OPR_LDID || WN_st_idx(load) != expected)
                return FALSE;
            ++returns;
        }
    }
    return reads == 1 && mirrors == 1 && returns == (results == NULL ? 0 : 2);
}

/* Exercise read-only source/projected admission without relying on producer
 * commit flags. The driver has selected this PU and owns its WN pool. Temporary
 * malformed stores/formals are restored on every path; copied RHS nodes are
 * explicitly deleted. Computed preg and pass-through outputs share one pointer
 * ABI, while wrong widths, destinations, source positions and owners refuse.
 * Empty mapped commit eligibility cannot excuse a malformed result store. */
static BOOL
DSL_callable_test_reentry(PU_Info *pu, PU_Info *other)
{
    WN *entry = PU_Info_tree_ptr(pu);
    WN *body = WN_func_body(entry);
    BOOL valid = DSL_validate_active_pu_boundaries(pu, entry, stderr);
    UINT32 result_checks = 0;
    for (UINT32 id = 1; id <= DSL_Runtime_Interface_Image_Value_Count(); ++id) {
        DSL_RUNTIME_VALUE_PROJECTION_RECORD projection;
        if (!DSL_Runtime_Interface_Image_Get_Value(id, &projection))
            return FALSE;
        if (projection.owner_pu_st != PU_Info_proc_sym(pu) ||
            projection.binding_kind != DSL_RUNTIME_BINDING_RESULT_FORMAL)
            continue;
        WN *store = NULL;
        WN *leave = NULL;
        WN *preg = NULL;
        for (WN *stmt = WN_first(body); stmt != NULL; stmt = WN_next(stmt)) {
            if (WN_operator(stmt) == OPR_STID &&
                WN_st_idx(stmt) == projection.handle_st)
                store = stmt;
            if (WN_operator(stmt) == OPR_RETURN)
                leave = stmt;
            if (WN_operator(stmt) == OPR_STID && WN_kid0(stmt) != NULL &&
                WN_operator(WN_kid0(stmt)) == OPR_LDID &&
                ST_class(WN_st(WN_kid0(stmt))) == CLASS_PREG &&
                WN_rtype(WN_kid0(stmt)) == TY_mtype(projection.handle_ty))
                preg = WN_kid0(stmt);
        }
        Is_True(store != NULL && leave != NULL && preg != NULL,
            ("DSL callable reentry: expected projected result/store/preg owner=%u value=%u",
             (UINT32)PU_Info_proc_sym(pu), projection.source_value_id));
        if (store == NULL || leave == NULL || preg == NULL)
            return FALSE;
        WN *saved_rhs = WN_kid0(store);
        WN *machine_rhs = WN_COPY_Tree(preg);
        WN_kid0(store) = machine_rhs;
        valid = valid && DSL_validate_active_pu_boundaries(pu, entry, stderr);
        WN *narrow_rhs = WN_Intconst(MTYPE_I4, 1);
        WN_kid0(store) = narrow_rhs;
        valid = valid && !DSL_validate_active_pu_boundaries(pu, entry, NULL);
        Is_True(!DSL_Program_Interface_Image_Has_Records(),
                ("DSL callable reentry: generic fixture acquired program rows"));
        DSL_Program_Interface_Mark_Mapped_Committed();
        valid = valid && !DSL_validate_active_pu_boundaries(pu, entry, NULL);
        DSL_Program_Interface_Reset_Commit_State();
        WN_kid0(store) = saved_rhs;
        WN_DELETE_Tree(narrow_rhs);
        WN_DELETE_Tree(machine_rhs);

        TY_IDX saved_ty = WN_ty(store);
        WN_set_ty(store, MTYPE_To_TY(Pointer_Mtype));
        valid = valid && !DSL_validate_active_pu_boundaries(pu, entry, NULL);
        WN_set_ty(store, saved_ty);
        WN *previous = WN_prev(store);
        WN_EXTRACT_FromBlock(body, store);
        valid = valid && !DSL_validate_active_pu_boundaries(pu, entry, NULL);
        if (previous != NULL) WN_INSERT_BlockAfter(body, previous, store);
        else WN_INSERT_BlockFirst(body, store);
        previous = WN_prev(leave);
        WN_EXTRACT_FromBlock(body, leave);
        valid = valid && !DSL_validate_active_pu_boundaries(pu, entry, NULL);
        if (previous != NULL) WN_INSERT_BlockAfter(body, previous, leave);
        else WN_INSERT_BlockFirst(body, leave);

        WN *formal = WN_formal(entry, projection.formal_ordinal);
        ST_IDX saved_st = WN_st_idx(formal);
        WN_st_idx(formal) = projection.source_st;
        valid = valid && !DSL_validate_active_pu_boundaries(pu, entry, NULL);
        WN_st_idx(formal) = saved_st;
        SRCPOS saved_position = ST_Srcpos(St_Table[projection.handle_st]);
        Set_ST_Srcpos(St_Table[projection.handle_st], saved_position ^ 1);
        valid = valid && !DSL_validate_active_pu_boundaries(pu, entry, NULL);
        Set_ST_Srcpos(St_Table[projection.handle_st], saved_position);
        valid = valid && DSL_validate_active_pu_boundaries(pu, entry, stderr);
        ++result_checks;
    }
    valid = valid && !DSL_validate_active_pu_boundaries
        (other, PU_Info_tree_ptr(other), NULL);
    valid = valid && DSL_validate_active_pu_boundaries(pu, entry, stderr);
    fprintf(stderr, "CALLABLE REENTRY owner=%u results=%u restored=%d\n",
        (UINT32)PU_Info_proc_sym(pu), result_checks, valid);
    return valid;
}

/* Build a real leaf, forwarding callee and entry using the existing two-result
 * ABI. Exercise formal ingress, direct pass-through, call-result reuse and
 * hidden output stores without an artificial grouping identity. Negative
 * rewiring/order/control cases must refuse before any projection/tree mutation;
 * positive lowering publishes before/after images and independently validates
 * each active PU, never by opening a peer scope inside the service. */
static BOOL
DSL_callable_test_lowering(const char *directory)
{
    if (!DSL_Builder_Begin_Program())
        return FALSE;
    DSL_Opcode_Register_Common_Substrate();
    TY_IDX ty = Create_Tensor_Type_With_Representation
                    ("callable_i32", "host", "dense");
    if (ty == TY_IDX_ZERO || !TY_tensor_seal(ty))
        return FALSE;
    DSL_OPCODE_ID relu_id = DSL_Opcode_Find(DSL_Domain_Find("common"), "common.relu", 2);
    PU_Info *pus[3];
    DSL_BUILDER_VALUE inputs[3], result_formals[2][2], computations[3];
    DSL_BUILDER_CALL calls[2];
    for (UINT32 i = 0; i < 3; ++i) {
        const char *names[] = { "callable_leaf", "callable_forward", "callable_entry" };
        pus[i] = DSL_Builder_Create_Minimal_PU(names[i]);
        DSL_BUILDER_PU_SOURCE_IDENTITY identity = {};
        identity.canonical_definition_name = names[i];
        identity.defining_module = "dsl_lower_contract_test";
        identity.defining_file = __FILE__;
        identity.defining_line = __LINE__;
        DSL_BUILDER_SOURCE_POSITION position = {};
        position.file_id = DSL_Builder_Register_Source_File(pus[i], __FILE__);
        position.line = __LINE__;
        position.column = 1;
        position.statement_begin = 1;
        if (pus[i] == NULL || !DSL_Builder_Set_PU_Source_Identity(pus[i], &identity))
            return FALSE;
        inputs[i] = i < 2 ? DSL_Builder_Declare_PU_Formal(pus[i], "input", 0, ty, &position) :
                            DSL_Builder_Create_Model_Input("input", ty, 0);
        if (inputs[i] == NULL)
            return FALSE;
        if (i < 2) {
            for (UINT32 ordinal = 0; ordinal < 2; ++ordinal) {
                result_formals[i][ordinal] = DSL_Builder_Declare_PU_Result
                    (pus[i], ordinal == 0 ? "computed" : "passthrough", ordinal,
                     ty, DSL_PU_RESULT_TENSOR, &position);
                if (result_formals[i][ordinal] == NULL)
                    return FALSE;
            }
        } else if (!DSL_Builder_Set_Value_Source_Position(inputs[i], &position) ||
                   !DSL_Builder_Append_PU_Value(pus[i], inputs[i])) {
            return FALSE;
        }
        DSL_BUILDER_VALUE operand = inputs[i];
        if (i != 0) {
            DSL_BUILDER_CALLSITE_INFO callsite = {};
            callsite.canonical_class_name = "Callable";
            callsite.instance_path = "source.call";
            callsite.context_identity = "two-result-boundary";
            callsite.source_position = position;
            const char *names[] = { "call_result0", "call_result1" };
            calls[i - 1] = DSL_Builder_Create_PU_Call(pus[i], pus[i - 1],
                &inputs[i], 1, names, 2, &callsite);
            if (calls[i - 1] == NULL ||
                !DSL_Builder_Set_PU_Call_Argument_Role(calls[i - 1], 0, 0, "activation") ||
                !DSL_Builder_Get_PU_Call_Result(calls[i - 1], 0, &operand))
                return FALSE;
        }
        computations[i] = DSL_Builder_Create_Operator(relu_id, 2, &operand, 1, NULL, 0);
        if (computations[i] == NULL ||
            !DSL_Builder_Set_Value_Source_Position(computations[i], &position) ||
            !DSL_Builder_Append_PU_Value(pus[i], computations[i]))
            return FALSE;
        if (i < 2) {
            DSL_BUILDER_VALUE passthrough = inputs[i];
            if (i != 0 && !DSL_Builder_Get_PU_Call_Result(calls[0], 1, &passthrough))
                return FALSE;
            DSL_BUILDER_VALUE outputs[2] = { computations[i], passthrough };
            if (!DSL_Builder_Return_PU_Values(pus[i], outputs, 2))
                return FALSE;
        }
    }
    DSL_GATEKEEPER_RESULT verified;
    for (UINT32 i = 0; i < 3; ++i) {
        DSL_callable_test_select(pus[i]);
        if (!DSL_Gatekeeper_Verify_PU(pus[i], stderr, &verified))
            return FALSE;
    }
    DSL_callable_test_select(pus[1]);
    WN *entry = PU_Info_tree_ptr(pus[1]);
    WN *definition = computations[1];
    WN *native = WN_kid0(definition);
    WN *original = WN_kid0(native);
    VHO_DSL_LOWER_RESULT result;
    UINT32 projections = DSL_Runtime_Interface_Image_Value_Count();

    /* A hidden output is not an entry input even when its tensor type matches. */
    WN_kid0(native) = WN_CopyNode(result_formals[1][0]);
    if (VHO_DSL_Lower_Verified_Program_Unit(pus[1], entry, NULL, &result) ||
        PU_Info_tree_ptr(pus[1]) != entry ||
        DSL_Runtime_Interface_Image_Value_Count() != projections)
        return FALSE;
    WN_DELETE_Tree(WN_kid0(native));
    WN_kid0(native) = original;

    /* An actual call result cannot be consumed before its call executes. */
    WN *body = WN_func_body(entry);
    WN_EXTRACT_FromBlock(body, definition);
    WN_INSERT_BlockBefore(body, calls[0], definition);
    if (VHO_DSL_Lower_Verified_Program_Unit(pus[1], entry, NULL, &result) ||
        PU_Info_tree_ptr(pus[1]) != entry ||
        DSL_Runtime_Interface_Image_Value_Count() != projections)
        return FALSE;
    WN_EXTRACT_FromBlock(body, definition);
    WN_INSERT_BlockAfter(body, calls[0], definition);

    /* A scalar IF demands a CFG proof, regardless of its constant condition. */
    WN *branch = WN_CreateIf(WN_Intconst(MTYPE_I4, 1), WN_CreateBlock(), WN_CreateBlock());
    WN_INSERT_BlockBefore(body, definition, branch);
    if (VHO_DSL_Lower_Verified_Program_Unit(pus[1], entry, NULL, &result) ||
        PU_Info_tree_ptr(pus[1]) != entry ||
        DSL_Runtime_Interface_Image_Value_Count() != projections)
        return FALSE;
    WN_DELETE_FromBlock(body, branch);

    /* Same-shaped output aliasing is not a distinct pair of result channels. */
    WN *output_address = WN_kid0(WN_kid(calls[0], 2));
    ST_IDX output_st = WN_st_idx(output_address);
    WN_st_idx(output_address) = WN_st_idx(WN_kid0(WN_kid(calls[0], 1)));
    if (VHO_DSL_Lower_Verified_Program_Unit(pus[1], entry, NULL, &result) ||
        PU_Info_tree_ptr(pus[1]) != entry ||
        DSL_Runtime_Interface_Image_Value_Count() != projections)
        return FALSE;
    WN_st_idx(output_address) = output_st;

    /* Shared physical preflight checks the PARM/address pointer contract. */
    WN *parm = WN_kid(calls[0], 0);
    TY_IDX original_ty = WN_ty(parm);
    WN_set_ty(parm, Make_Pointer_Type(MTYPE_To_TY(MTYPE_I4)));
    if (VHO_DSL_Lower_Verified_Program_Unit(pus[1], entry, NULL, &result) ||
        PU_Info_tree_ptr(pus[1]) != entry ||
        DSL_Runtime_Interface_Image_Value_Count() != projections)
        return FALSE;
    WN_set_ty(parm, original_ty);

    /* A service caller cannot provide another PU's local request. */
    DSL_RUNTIME_VALUE_PROJECTION_REQUEST foreign = {};
    foreign.owner_pu_st = PU_Info_proc_sym(pus[0]);
    DSL_RUNTIME_INTERFACE_PLAN foreign_plan = { &foreign, 1, NULL, 0 };
    DSL_RUNTIME_INTERFACE_RESULT foreign_result;
    if (DSL_runtime_interface_apply_local_pu(pus[1], &foreign_plan, NULL, &foreign_result) ||
        PU_Info_tree_ptr(pus[1]) != entry ||
        DSL_Runtime_Interface_Image_Value_Count() != projections)
        return FALSE;

    char path[4096];
    snprintf(path, sizeof(path), "%s/callable.before.B", directory);
    if (!DSL_callable_test_checkpoint(pus[0], path))
        return FALSE;
    ST_IDX operand_sts[3], passthrough_sts[3], computation_sts[3], result_sts[2][2];
    for (UINT32 i = 0; i < 3; ++i) {
        DSL_BUILDER_VALUE operand = inputs[i], passthrough = inputs[i];
        if (i != 0 &&
            (!DSL_Builder_Get_PU_Call_Result(calls[i - 1], 0, &operand) ||
             !DSL_Builder_Get_PU_Call_Result(calls[i - 1], 1, &passthrough)))
            return FALSE;
        operand_sts[i] = WN_st_idx(operand);
        passthrough_sts[i] = WN_st_idx(passthrough);
        computation_sts[i] = WN_st_idx(computations[i]);
        if (i < 2) {
            result_sts[i][0] = WN_st_idx(result_formals[i][0]);
            result_sts[i][1] = WN_st_idx(result_formals[i][1]);
        }
    }
    const UINT32 order[] = {2, 0, 1};
    WN *entries[3] = { PU_Info_tree_ptr(pus[0]), PU_Info_tree_ptr(pus[1]), PU_Info_tree_ptr(pus[2]) };
    for (UINT32 i = 0; i < 3; ++i) {
        UINT32 index = order[i];
        PU_Info *pu = pus[index];
        DSL_callable_test_select(pu);
        if (!VHO_DSL_Lower_Verified_Program_Unit(pu, PU_Info_tree_ptr(pu), stderr, &result) ||
            !DSL_Runtime_Interface_Validate_PU(pu, stderr) ||
            !DSL_Call_ABI_Image_Validate_PU(pu, stderr) ||
            !DSL_PU_Interface_Image_Validate_PU(pu, stderr) ||
            Tree_Has_Native_DSL(PU_Info_tree_ptr(pu)))
            return FALSE;
        if (!DSL_callable_test_flow(pu, operand_sts[index], computation_sts[index],
                                    index < 2 ? result_sts[index] : NULL, passthrough_sts[index]))
            return FALSE;
        entries[index] = PU_Info_tree_ptr(pu);
        for (UINT32 other = 0; other < 3; ++other) {
            if (PU_Info_tree_ptr(pus[other]) != entries[other])
                return FALSE;
        }
    }
    if (DSL_Runtime_Interface_Image_Value_Count() != 14 ||
        DSL_Runtime_Interface_Image_Call_Count() != 6)
        return FALSE;
    snprintf(path, sizeof(path), "%s/callable.after.B", directory);
    if (!DSL_callable_test_checkpoint(pus[0], path))
        return FALSE;
    /* Snapshot immediately around repeated read-only admission after all
     * temporary negative mutations are restored; expected raw diff is empty. */
    for (UINT32 i = 0; i < 3; ++i) {
        DSL_callable_test_select(pus[i]);
        if (!DSL_callable_test_reentry(pus[i], pus[(i + 1) % 3]))
            return FALSE;
    }
    snprintf(path, sizeof(path), "%s/callable.reentry.before.B", directory);
    if (!DSL_callable_test_checkpoint(pus[0], path))
        return FALSE;
    for (UINT32 round = 0; round < 2; ++round) {
        for (UINT32 i = 0; i < 3; ++i) {
            DSL_callable_test_select(pus[i]);
            if (!DSL_validate_active_pu_boundaries
                    (pus[i], PU_Info_tree_ptr(pus[i]), stderr))
                return FALSE;
        }
    }
    snprintf(path, sizeof(path), "%s/callable.reentry.after.B", directory);
    if (!DSL_callable_test_checkpoint(pus[0], path))
        return FALSE;
    puts("CALLABLE PASS: three PUs, two results per call, pass-through, owner turnover, six preflight refusals");
    return TRUE;
}

/* Publish ordinary scalar WHIRL for the same reference-write invariant. One PU
 * passes a direct local LDA, another a pointer loaded from local storage. The
 * external call may change the first value; an unrelated by-value local stays
 * nine. This is native C-like WHIRL, with no tensor/callsite/REGION metadata. */
static BOOL
DSL_callable_test_alias(const char *directory)
{
    if (!DSL_Builder_Begin_Program())
        return FALSE;
    TY_IDX scalar_ty = MTYPE_To_TY(MTYPE_U8);
    TY_IDX pointer_ty = Make_Pointer_Type(scalar_ty);
    ST *callee = New_ST(GLOBAL_SYMTAB);
    TY_IDX function_ty = Make_Function_Type(MTYPE_To_TY(MTYPE_V));
    PU_IDX callee_pu_idx;
    PU &callee_pu = New_PU(callee_pu_idx);
    PU_Init(callee_pu, function_ty, GLOBAL_SYMTAB + 1);
    Set_PU_c_lang(callee_pu);
    ST_Init(callee, Save_Str("ordinary_reference_writer"), CLASS_FUNC,
            SCLASS_EXTERN, EXPORT_PREEMPTIBLE, function_ty);
    Set_ST_pu(callee, callee_pu_idx);
    PU_Info *program = NULL;
    for (UINT32 indirect = 0; indirect < 2; ++indirect) {
        PU_Info *pu = DSL_Builder_Create_Minimal_PU
            (indirect ? "ordinary_indirect_reference" : "ordinary_direct_reference");
        if (pu == NULL)
            return FALSE;
        if (program == NULL)
            program = pu;
        DSL_BUILDER_SOURCE_POSITION position = {};
        position.file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
        position.line = __LINE__;
        position.column = 1;
        SRCPOS source_position = 0;
        SRCPOS_filenum(source_position) = position.file_id;
        SRCPOS_linenum(source_position) = position.line;
        SRCPOS_column(source_position) = position.column;
        ST *changed = New_ST(), *unchanged = New_ST(), *pointer = New_ST();
        ST_Init(changed, Save_Str("changed_slot"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, scalar_ty);
        ST_Init(unchanged, Save_Str("unrelated_slot"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, scalar_ty);
        ST_Init(pointer, Save_Str("reference_pointer"), CLASS_VAR, SCLASS_AUTO, EXPORT_LOCAL, pointer_ty);
        Set_ST_Srcpos(*changed, source_position);
        Set_ST_Srcpos(*unchanged, source_position);
        Set_ST_Srcpos(*pointer, source_position);
        Set_ST_addr_passed(changed);
        WN *body = WN_func_body(PU_Info_tree_ptr(pu));
        WN_INSERT_BlockLast(body, WN_Stid(MTYPE_U8, 0, changed, scalar_ty, WN_Intconst(MTYPE_U8, 7)));
        WN_INSERT_BlockLast(body, WN_Stid(MTYPE_U8, 0, unchanged, scalar_ty, WN_Intconst(MTYPE_U8, 9)));
        WN *address = WN_Lda(Pointer_Mtype, 0, changed);
        if (indirect) {
            Set_ST_addr_saved(changed);
            WN_INSERT_BlockLast(body, WN_Stid(Pointer_Mtype, 0, pointer, pointer_ty, address));
            address = WN_Ldid(Pointer_Mtype, 0, pointer, pointer_ty);
        }
        WN *call = WN_Call(MTYPE_V, MTYPE_V, 2, callee);
        WN_Set_Call_Default_Flags(call);
        WN_kid(call, 0) = WN_CreateParm(Pointer_Mtype, address, pointer_ty,
            WN_PARM_BY_REFERENCE | WN_PARM_PASSED_NOT_SAVED);
        WN_kid(call, 1) = WN_CreateParm(MTYPE_U8, WN_Ldid(MTYPE_U8, 0, unchanged, scalar_ty),
            scalar_ty, WN_PARM_BY_VALUE | WN_PARM_READ_ONLY | WN_PARM_PASSED_NOT_SAVED);
        WN_INSERT_BlockLast(body, call);
        const char *names[2][2] = {
            { "direct_observed_change", "direct_observed_constant" },
            { "indirect_observed_change", "indirect_observed_constant" }
        };
        for (UINT32 output = 0; output < 2; ++output) {
            ST *result = New_ST(GLOBAL_SYMTAB);
            ST_Init(result, Save_Str(names[indirect][output]), CLASS_VAR,
                    SCLASS_UGLOBAL, EXPORT_PREEMPTIBLE, scalar_ty);
            Set_ST_Srcpos(*result, source_position);
            WN_INSERT_BlockLast(body, WN_Stid(MTYPE_U8, 0, result, scalar_ty,
                WN_Ldid(MTYPE_U8, 0, output ? unchanged : changed, scalar_ty)));
        }
        WN_INSERT_BlockLast(body, WN_CreateReturn());
        for (WN *stmt = WN_first(body); stmt != NULL; stmt = WN_next(stmt))
            WN_Set_Linenum(stmt, source_position);
    }
    char path[4096];
    snprintf(path, sizeof(path), "%s/ordinary.before.B", directory);
    return DSL_callable_test_checkpoint(program, path);
}

/* Publish one callable PU for a test-only optimizer interposer. Keeping the
 * program single-PU lets child writers capture the exact driver-selected
 * boundary without restoring foreign scopes. Builder owns all WNs/symbols;
 * main retires its pool on every success/refusal path. */
static BOOL
DSL_callable_test_single(const char *directory)
{
    if (!DSL_Builder_Begin_Program())
        return FALSE;
    DSL_Opcode_Register_Common_Substrate();
    TY_IDX ty = Create_Tensor_Type_With_Representation("single_i32", "host", "dense");
    if (ty == TY_IDX_ZERO || !TY_tensor_seal(ty))
        return FALSE;
    PU_Info *pu = DSL_Builder_Create_Minimal_PU("callable_single");
    if (pu == NULL)
        return FALSE;
    DSL_BUILDER_SOURCE_POSITION position = {};
    position.file_id = DSL_Builder_Register_Source_File(pu, __FILE__);
    position.line = __LINE__;
    position.column = 1;
    position.statement_begin = 1;
    DSL_BUILDER_PU_SOURCE_IDENTITY identity = {};
    identity.canonical_definition_name = "callable_single";
    identity.defining_module = "dsl_lower_contract_test";
    identity.defining_file = __FILE__;
    identity.defining_line = position.line;
    if (!DSL_Builder_Set_PU_Source_Identity(pu, &identity))
        return FALSE;
    DSL_BUILDER_VALUE input = DSL_Builder_Declare_PU_Formal(pu, "input", 0, ty, &position);
    if (input == NULL)
        return FALSE;
    DSL_BUILDER_VALUE outputs[2];
    for (UINT32 i = 0; i < 2; ++i) {
        if (DSL_Builder_Declare_PU_Result(pu, i == 0 ? "computed" : "passthrough",
                i, ty, DSL_PU_RESULT_TENSOR, &position) == NULL)
            return FALSE;
    }
    DSL_OPCODE_ID relu = DSL_Opcode_Find(DSL_Domain_Find("common"), "common.relu", 2);
    outputs[0] = DSL_Builder_Create_Operator(relu, 2, &input, 1, NULL, 0);
    outputs[1] = input;
    if (outputs[0] == NULL ||
        !DSL_Builder_Set_Value_Source_Position(outputs[0], &position) ||
        !DSL_Builder_Append_PU_Value(pu, outputs[0]) ||
        !DSL_Builder_Return_PU_Values(pu, outputs, 2))
        return FALSE;
    char path[4096];
    snprintf(path, sizeof(path), "%s/single.source.B", directory);
    return DSL_callable_test_checkpoint(pu, path);
}

/* Publish real flat packed INITVs plus ordinary BLOCK/string controls using
 * existing table constructors. The selected fixture owns program storage and
 * source positions; the child writer leaves parent tables untouched. Deliberate
 * malformed variants test consumer refusal, never an alternate image format. */
static BOOL
DSL_callable_test_packed_initializers(const char *directory, const char *variant)
{
    if (!DSL_Builder_Begin_Program()) return FALSE;
    PU_Info *pu = DSL_Builder_Create_Minimal_PU("packed_initializer_fixture");
    if (pu == NULL) return FALSE;
    SRCPOS position = 0;
    SRCPOS_filenum(position) = DSL_Builder_Register_Source_File(pu, __FILE__);
    SRCPOS_linenum(position) = __LINE__;
    SRCPOS_column(position) = 1;
    WN_Set_Linenum(PU_Info_tree_ptr(pu), position);
    Set_ST_Srcpos(St_Table[PU_Info_proc_sym(pu)], position);
    const BOOL positive = variant == NULL || strcmp(variant, "positive") == 0;
    TY_IDX observer_ty = Make_Function_Type(MTYPE_To_TY(MTYPE_V));
    PU_IDX observer_pu;
    PU_Init(New_PU(observer_pu), observer_ty, GLOBAL_SYMTAB + 1);
    ST *observer = New_ST(GLOBAL_SYMTAB);
    ST_Init(observer, Save_Str("DSL_packed_observe"), CLASS_FUNC,
        SCLASS_EXTERN, EXPORT_PREEMPTIBLE, observer_ty);
    Set_ST_pu(observer, observer_pu);
    Set_ST_Srcpos(*observer, position);
    const char *names[4] = {"packed_unsigned", "packed_signed",
                            "block_control", "string_control"};
    for (UINT32 index = 0; index < (positive ? 4U : 1U); ++index) {
        UINT64 size = index < 2 ? 32 : 4;
        if (!positive && strcmp(variant, "oversize") == 0) size = 1;
        TY_IDX ty = Make_Array_Type(index == 1 ? MTYPE_I1 : MTYPE_U1, 1, size);
        ST *symbol = New_ST(CURRENT_SYMTAB);
        ST_Init(symbol, Save_Str(names[index]), CLASS_VAR, SCLASS_PSTATIC, EXPORT_LOCAL, ty);
        Set_ST_is_initialized(symbol);
        Set_ST_Srcpos(*symbol, position);
        INITV_IDX first = New_INITV();
        INITO_IDX inito = New_INITO(symbol, first);
        if (!positive) {
            if (strcmp(variant, "float") == 0)
                INITV_Init_Float(first, MTYPE_F4, 1.0);
            else if (strcmp(variant, "relocation") == 0)
                INITV_Init_Symoff(first, symbol, 0);
            else {
                INITV_Init_Integer(first, MTYPE_U8, 0x1234);
                if (strcmp(variant, "cycle") == 0) Set_INITV_next(first, first);
                else if (strcmp(variant, "oversize") != 0) return FALSE;
            }
        } else if (index < 2) {
            const TYPE_ID mtypes[5] = {MTYPE_U2, MTYPE_I2, MTYPE_U4, MTYPE_U8, MTYPE_U1};
            const INT64 values[5] = {0x1234, -2, 0x89abcdefLL, 0x0123456789abcdefLL, 0xa5};
            INITV_IDX previous = INITV_IDX_ZERO;
            for (UINT32 field = 0; field < 5; ++field) {
                INITV_IDX inv = field == 0 ? first : New_INITV();
                INITV_Init_Integer(inv, mtypes[field], values[field], field == 4 ? 3 : 1);
                previous = Append_INITV(inv, inito, previous);
            }
            INITV_IDX padding = New_INITV();
            INITV_Init_Pad(padding, 3);
            Append_INITV(padding, inito, previous);
        } else if (index == 2) {
            INITV_IDX child = New_INITV();
            INITV_Init_Integer(child, MTYPE_U1, 7, 2);
            INITV_Init_Block(first, child);
        } else {
            char text[4] = {'x', 'y', 0, 0};
            INITV_Init_String(first, text, sizeof(text));
        }
        WN *use = WN_Call(MTYPE_V, MTYPE_V, 3, observer);
        WN_Set_Call_Default_Flags(use);
        WN_kid(use, 0) = WN_CreateParm(MTYPE_U4, WN_Intconst(MTYPE_U4, index),
            MTYPE_To_TY(MTYPE_U4), WN_PARM_BY_VALUE);
        WN_kid(use, 1) = WN_CreateParm(MTYPE_U8, WN_Intconst(MTYPE_U8, size),
            MTYPE_To_TY(MTYPE_U8), WN_PARM_BY_VALUE);
        WN_kid(use, 2) = WN_CreateParm(Pointer_Mtype, WN_Lda(Pointer_Mtype, 0, symbol),
            Make_Pointer_Type(ty), WN_PARM_BY_VALUE | WN_PARM_READ_ONLY |
            WN_PARM_PASSED_NOT_SAVED);
        WN_Set_Linenum(use, position);
        WN_INSERT_BlockLast(WN_func_body(PU_Info_tree_ptr(pu)), use);
    }
    WN *leave = WN_CreateReturn();
    WN_Set_Linenum(leave, position);
    WN_INSERT_BlockLast(WN_func_body(PU_Info_tree_ptr(pu)), leave);
    char path[4096];
    snprintf(path, sizeof(path), "%s/packed.source.B", directory);
    if (!DSL_callable_test_checkpoint(pu, path)) return FALSE;
    printf("PACKED INIT variant=%s endian=%s\n", positive ? "positive" : variant,
        Target_Byte_Sex == LITTLE_ENDIAN ? "little" : "big");
    return TRUE;
}

/* Dispatch isolated lanes or run native/legacy parity and malformed-input
 * regressions. Each standalone program owns its fixture state; mapped output
 * at the end is terminal and any failed check returns nonzero. The callable
 * scalar and packed-initializer lanes retire builder-owned pool state on every exit. */
int
main(void)
{
    PU_Info empty_pu;
    VHO_DSL_LOWER_RESULT result;
    memset(&empty_pu, 0, sizeof(empty_pu));

    Initialize_Test_Context();
    if (getenv("OPEN64_DSL_PACKED_INIT_TEST_DIR") != NULL) {
        BOOL valid = DSL_callable_test_packed_initializers
            (getenv("OPEN64_DSL_PACKED_INIT_TEST_DIR"), getenv("OPEN64_DSL_PACKED_INIT_VARIANT"));
        DSL_Builder_Abort_Program();
        return valid ? 0 : 1;
    }
    if (getenv("OPEN64_DSL_CALLABLE_SINGLE_DIR") != NULL) {
        BOOL valid = DSL_callable_test_single(getenv("OPEN64_DSL_CALLABLE_SINGLE_DIR"));
        DSL_Builder_Abort_Program();
        return valid ? 0 : 1;
    }
    if (getenv("OPEN64_DSL_ALIAS_TEST_DIR") != NULL) {
        BOOL valid = DSL_callable_test_alias(getenv("OPEN64_DSL_ALIAS_TEST_DIR"));
        DSL_Builder_Abort_Program();
        return valid ? 0 : 1;
    }
    if (getenv("OPEN64_DSL_CALLABLE_TEST_DIR") != NULL) {
        BOOL valid = DSL_callable_test_lowering(getenv("OPEN64_DSL_CALLABLE_TEST_DIR"));
        DSL_Builder_Abort_Program();
        return valid ? 0 : 1;
    }
    if (getenv("OPEN64_DSL_VHO_M4_ONLY") != NULL)
        return Check_VHO_DSL_M4_Canonicalization() ? 0 : 1;
    if (getenv("OPEN64_DSL_LLAMA2_DECODE_LOWER_ONLY") != NULL)
        return Check_Llama2_Decode_Lowering() ? 0 : 1;
    if (getenv("OPEN64_DSL_STATE_LOWER_ONLY") != NULL)
        return Check_Abstract_State_Lowering() ? 0 : 1;
    if (getenv("OPEN64_DSL_REGION_SUBSTRATE_ONLY") != NULL)
        return Check_Managed_Region_Lowering() ? 0 : 1;

    WN *baseline = WN_CreateBlock();
    if (!VHO_DSL_Lower_Verified_Program_Unit
             (&empty_pu, baseline, NULL, &result) ||
        result.native_node_count != 0 ||
        result.lowered_node_count != 0 ||
        result.unsupported_node_count != 0) {
        fprintf(stderr, "DSL lowerer changed baseline WHIRL behavior\n");
        return 1;
    }

    DSL_BUILDER_PROGRAM_UNIT pu =
        DSL_Builder_Create_Minimal_PU("dsl_lower_contract");
    TY_IDX tensor_ty = Create_Tensor_Type();
    DSL_BUILDER_VALUE tensor_zero = DSL_Builder_Create_Tensor_Constant
        ("tensor_zero", tensor_ty, "int32", 2, "[2,2]", "splat", "0");
    DSL_BUILDER_VALUE tensor_one = DSL_Builder_Create_Tensor_Constant
        ("tensor_one", tensor_ty, "int32", 2, "[2,2]", "splat", "1");

    DSL_Opcode_Register_Common_Substrate();
    DSL_DOMAIN_ID common = DSL_Domain_Find("common");
    DSL_OPCODE_ID add_id = DSL_Opcode_Find(common, DSL_OPCODE_COMMON_ADD, 1);
    DSL_OPCODE_ID matmul_id = DSL_Opcode_Find
                                  (common, DSL_OPCODE_COMMON_MATMUL, 1);
    DSL_BUILDER_VALUE operands[2] = { tensor_zero, tensor_one };
    DSL_BUILDER_OPERATOR_ATTRIBUTE attribute;
    attribute.name = "attr.broadcast_rule";
    attribute.value = "none";
    DSL_BUILDER_VALUE add = DSL_Builder_Create_Operator
        (add_id, 1, operands, 2, &attribute, 1);
    DSL_BUILDER_OPERATOR_ATTRIBUTE matmul_attributes[2];
    matmul_attributes[0].name = "attr.transpose_kid0";
    matmul_attributes[0].value = "false";
    matmul_attributes[1].name = "attr.transpose_kid1";
    matmul_attributes[1].value = "false";
    DSL_BUILDER_VALUE matmul = DSL_Builder_Create_Operator
        (matmul_id, 1, operands, 2, matmul_attributes, 2);

    if (pu == NULL || tensor_ty == TY_IDX_ZERO || tensor_zero == NULL ||
        tensor_one == NULL || add == NULL || matmul == NULL ||
        !DSL_Builder_Append_PU_Value(pu, tensor_zero) ||
        !DSL_Builder_Append_PU_Value(pu, tensor_one) ||
        !DSL_Builder_Append_PU_Value(pu, add) ||
        !DSL_Builder_Append_PU_Value(pu, matmul)) {
        fprintf(stderr, "could not construct native DSL lowering fixture\n");
        return 1;
    }

    WN *tree = PU_Info_tree_ptr(pu);
    FILE *diagnostic = tmpfile();
    BOOL valid = VHO_DSL_Lower_Verified_Program_Unit
                     (pu, tree, diagnostic, &result);
    if (diagnostic != NULL)
        fclose(diagnostic);

    char native_signature[1024];
    if (!valid || result.native_node_count != 4 ||
        result.compatibility_node_count != 0 ||
        result.lowered_node_count != 4 ||
        result.unsupported_node_count != 0 ||
        result.malformed_node_count != 0 ||
        result.remaining_executable_carrier_count != 0 ||
        !Verify_Lowered_Body(WN_func_body(tree), native_signature,
                             sizeof(native_signature))) {
        fprintf(stderr, "native DSL topological lowering contract changed\n");
        return 1;
    }

    DSL_BUILDER_PROGRAM_UNIT compatibility_pu = Create_Compatibility_PU();
    if (compatibility_pu == NULL) {
        fprintf(stderr, "could not construct compatibility lowering fixture\n");
        return 1;
    }
    WN *compatibility_tree = PU_Info_tree_ptr(compatibility_pu);
    valid = VHO_DSL_Lower_Verified_Program_Unit
                (compatibility_pu, compatibility_tree, NULL, &result);
    char compatibility_signature[1024];
    if (!valid || result.native_node_count != 4 ||
        result.compatibility_node_count != 4 ||
        result.lowered_node_count != 4 ||
        result.unsupported_node_count != 0 ||
        result.malformed_node_count != 0 ||
        result.remaining_executable_carrier_count != 0 ||
        !Verify_Lowered_Body
             (WN_func_body(compatibility_tree), compatibility_signature,
              sizeof(compatibility_signature)) ||
        strcmp(native_signature, compatibility_signature) != 0) {
        fprintf(stderr,
                "native and compatibility lowering signatures differ: "
                "native='%s' compatibility='%s'\n",
                native_signature, compatibility_signature);
        return 1;
    }

    DSL_BUILDER_PROGRAM_UNIT malformed_pu = DSL_Builder_Create_Minimal_PU
        ("dsl_lower_malformed_compatibility");
    WN *malformed_add = DSL_WN_Create_Opcode_Marker
        (DSL_OPCODE_COMMON_ADD, 1,
         "kid0=missing;kid1=also_missing;attr.broadcast_rule=none");
    if (malformed_pu == NULL || malformed_add == NULL) {
        fprintf(stderr, "could not construct malformed compatibility fixture\n");
        return 1;
    }
    WN_INSERT_BlockLast
        (WN_func_body(PU_Info_tree_ptr(malformed_pu)), malformed_add);
    if (VHO_DSL_Lower_Verified_Program_Unit
            (malformed_pu, PU_Info_tree_ptr(malformed_pu), NULL, &result) ||
        result.compatibility_node_count != 0 ||
        result.malformed_node_count == 0) {
        fprintf(stderr, "malformed compatibility input was not rejected\n");
        return 1;
    }

    const char *newer_payload =
        "name=newer_tensor;dtype=int32;rank=2;shape=[2,2];"
        "value_kind=splat;value=0";
    DSL_BUILDER_PROGRAM_UNIT newer_pu = DSL_Builder_Create_Minimal_PU
        ("dsl_lower_newer_compatibility");
    WN *newer = DSL_WN_Create_Opcode_Marker
        (DSL_OPCODE_COMMON_TENSOR_CONST, 2, newer_payload);
    if (newer_pu == NULL || newer == NULL) {
        fprintf(stderr, "could not construct newer compatibility fixture\n");
        return 1;
    }
    WN_INSERT_BlockLast(WN_func_body(PU_Info_tree_ptr(newer_pu)), newer);
    if (VHO_DSL_Lower_Verified_Program_Unit
            (newer_pu, PU_Info_tree_ptr(newer_pu), NULL, &result) ||
        result.malformed_node_count == 0) {
        fprintf(stderr, "newer compatibility version was not rejected\n");
        return 1;
    }

    if (!Check_Canonical_Boundary_Rejection()) {
        fprintf(stderr, "executable DSL carrier boundary check changed\n");
        return 1;
    }

    if (!Check_Value_Source_Gatekeeper_Rejection()) {
        fprintf(stderr, "native DSL value-source gatekeeper changed\n");
        return 1;
    }

    if (!Check_Value_Source_Lowering()) {
        fprintf(stderr, "native DSL value-source lowering contract changed\n");
        return 1;
    }

    if (!Check_Simple_ResNet_Gatekeeper_Rejection()) {
        fprintf(stderr, "simple ResNet gatekeeper contract changed\n");
        return 1;
    }

    if (!Check_Simple_ResNet_Vertical_Slice(FALSE)) {
        fprintf(stderr, "simple ResNet lowering contract changed\n");
        return 1;
    }

    if (!Check_Complete_ResNet_Vertical_Slice(FALSE)) {
        fprintf(stderr, "complete ResNet lowering contract changed\n");
        return 1;
    }

    if (!Check_Llama2_Prefill_Expression_Lowering()) {
        fprintf(stderr, "Llama 2 prefill expression lowering changed\n");
        return 1;
    }

    if (!Check_Managed_Region_Lowering()) {
        fprintf(stderr, "managed REGION lowering contract changed\n");
        return 1;
    }

    /* Mapped-image finalization is terminal for this producer-style fixture. */
    if (!Check_Complete_ResNet_Vertical_Slice(TRUE)) {
        fprintf(stderr, "complete ResNet artifact contract changed\n");
        return 1;
    }

    return 0;
}
