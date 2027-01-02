/*
 * Copyright (C) 2026 Open64 Project
 */

/* Native frontend constructors expose opaque compiler objects and preserve
 * mapped WHIRL compatibility. Ordinary source comments are descriptive only;
 * the caller owns the active program/PU lifetime and semantic values.
 * Designs: doc/WHIRL-DSL-INFRASTRUCTURE.md and
 * doc/AI-COMPILER-DSL-REGION-DRR2.md. */
#ifndef dsl_builder_INCLUDED
#define dsl_builder_INCLUDED

#include "defs.h"
#include "pu_info.h"
#include "symtab.h"
#include "wn.h"
#include "dsl_contract.h"
#include "dsl_ir_image.h"
#include "dsl_opcode.h"
#include "../../be/com/dsl_region.h"

/*
 * Minimal C++ builder-facing DSL API.
 *
 * The future Python ingestion layer should capture model operations and hand
 * them to this native boundary.  This API intentionally creates first-class DSL
 * operators at ingestion time; intrinsic or target-specific lowering remains a
 * later compiler phase.
 *
 * Keep this boundary narrow.  Bindings may pass names, attributes, metadata,
 * and opaque Open64 handles such as TY_IDX, ST_IDX, and WN*, but Python must
 * not construct WHIRL nodes, mutate symbol/type tables, or depend on table
 * layout.  C++ owns those compiler objects.
 *
 * This header stages construction only.  Binary image finalization still uses
 * existing mapped-image / ELF WHIRL mechanisms and must not introduce a new
 * source-language file format.
 */

typedef WN *DSL_BUILDER_VALUE;
typedef WN *DSL_BUILDER_OPERATOR;
typedef WN *DSL_BUILDER_CALL;
typedef PU_Info *DSL_BUILDER_PROGRAM_UNIT;
typedef DSL_REGION DSL_BUILDER_REGION;
typedef struct dsl_builder_state *DSL_BUILDER_STATE;

typedef struct {
    const char *kind;
    const char *dtype;
    INT32 rank;
    const char *logical_shape;
} DSL_BUILDER_TENSOR_TYPE_CORE;

typedef struct {
    const char *traits;
} DSL_BUILDER_TENSOR_TRAITS;

typedef struct {
    const char *layout;
    const char *sharding;
    const char *placement;
    const char *memory;
    const char *quantization;
    const char *runtime_state;
} DSL_BUILDER_TENSOR_REPRESENTATION;

typedef struct {
    const char *lineage;
} DSL_BUILDER_TENSOR_LINEAGE;

typedef struct {
    DSL_BUILDER_TENSOR_TYPE_CORE type_core;
    DSL_BUILDER_TENSOR_TRAITS traits;
    DSL_BUILDER_TENSOR_REPRESENTATION representation;
    DSL_BUILDER_TENSOR_LINEAGE lineage;
} DSL_BUILDER_TENSOR_DESCRIPTOR;

typedef struct {
    const char *name;
    const char *value;
} DSL_BUILDER_OPERATOR_ATTRIBUTE;

typedef struct {
    const char *name;
    const char *value;
} DSL_BUILDER_COMPILER_METADATA;

typedef struct {
    const char *path;
    UINT32 flags;
} DSL_BUILDER_MAPPED_IMAGE_REQUEST;

typedef struct {
    UINT32 file_id;
    INT32 line;
    UINT16 column;
    UINT8 statement_begin;
    UINT8 basic_block_begin;
} DSL_BUILDER_SOURCE_POSITION;

typedef enum {
    DSL_PU_RESULT_INVALID = 0,
    DSL_PU_RESULT_TENSOR = 1,
    DSL_PU_RESULT_STATE = 2
} DSL_BUILDER_PU_RESULT_ROLE;

typedef struct {
    const char *canonical_definition_name;
    const char *defining_module;
    const char *defining_file;
    UINT32 defining_line;
    UINT32 flags;
} DSL_BUILDER_PU_SOURCE_IDENTITY;

/* String pointers returned by Get APIs remain valid until program reset. */

typedef struct {
    const char *canonical_class_name;
    const char *instance_path;
    const char *context_identity;
    UINT32 call_ordinal;
    DSL_BUILDER_SOURCE_POSITION source_position;
} DSL_BUILDER_CALLSITE_INFO;

typedef struct {
    UINT32 native_node_count;
    UINT32 result_symbol_count;
    UINT32 error_count;
    char *diagnostic;
    UINT32 diagnostic_capacity;
} DSL_BUILDER_VERIFY_RESULT;

typedef struct {
    const char *storage_format;
    const char *side_file;
    const char *tensor_key;
    UINT64 byte_offset;
    UINT64 byte_length;
    const char *checksum;
} DSL_BUILDER_EXTERNAL_TENSOR_REFERENCE;

typedef struct {
    const char *opcode_name;
    UINT32 opcode_name_len;
    UINT32 version;
    const char *payload;
} DSL_BUILDER_MARKER_INFO;

typedef DSL_BUILDER_MARKER_INFO DSL_BUILDER_VALUE_INFO;

/*
 * This builder control may further restrict construction-time
 * canonicalization. It must never enable work disabled by Enable_WN_Simp.
 */
extern void DSL_Builder_Set_Canonicalization_Enabled (BOOL enabled);
extern BOOL DSL_Builder_Canonicalization_Enabled (void);
extern void DSL_Builder_Set_Tensor_Folding_Enabled (BOOL enabled);
extern BOOL DSL_Builder_Tensor_Folding_Enabled (void);
extern TY_IDX DSL_Builder_Create_Tensor_Type_Core
                                (const char *name,
                                 TY_IDX element_ty,
                                 const DSL_BUILDER_TENSOR_TYPE_CORE *type_core);
extern BOOL DSL_Builder_Attach_Tensor_Descriptor
                                (TY_IDX ty,
                                 const DSL_BUILDER_TENSOR_DESCRIPTOR *descriptor);
extern TY_IDX DSL_Builder_Intern_Tensor_Type
                                (const char *name,
                                 TY_IDX element_ty,
                                 const DSL_BUILDER_TENSOR_DESCRIPTOR *descriptor);
extern BOOL DSL_Builder_Get_Tensor_Descriptor
                                (TY_IDX ty,
                                 DSL_BUILDER_TENSOR_DESCRIPTOR *descriptor);
extern BOOL DSL_Builder_Tensor_Type_Is_Canonical (TY_IDX ty);
extern ST_IDX DSL_Builder_Create_Symbol
                                (const char *name,
                                 TY_IDX ty,
                                 ST_CLASS sym_class,
                                 ST_SCLASS storage_class,
                                 ST_EXPORT export_class);
extern ST_IDX DSL_Builder_Create_Tensor_Result_Symbol
                                (const char *name,
                                 TY_IDX ty,
                                 ST_SCLASS storage_class,
                                 ST_EXPORT export_class);
extern BOOL DSL_Builder_Set_Tensor_Unique_Ownership (ST_IDX st);
extern BOOL DSL_Builder_Tensor_Has_Unique_Ownership (ST_IDX st);
extern DSL_BUILDER_VALUE DSL_Builder_Create_Tensor_Constant
                                (const char *name,
                                 TY_IDX tensor_ty,
                                 const char *dtype,
                                 UINT32 rank,
                                 const char *logical_shape,
                                 const char *value_kind,
                                 const char *value);
extern DSL_BUILDER_VALUE DSL_Builder_Create_Model_Input
                                (const char *name,
                                 TY_IDX tensor_ty,
                                 UINT32 input_ordinal);
extern DSL_BUILDER_VALUE DSL_Builder_Create_External_Tensor_Constant
                                (const char *name,
                                 TY_IDX tensor_ty,
                                 const DSL_BUILDER_EXTERNAL_TENSOR_REFERENCE
                                     *reference);
extern DSL_BUILDER_OPERATOR DSL_Builder_Create_Operator
                                (DSL_OPCODE_ID opcode_id,
                                 UINT16 version,
                                 DSL_BUILDER_VALUE *kids,
                                 UINT32 kid_count,
                                 const DSL_BUILDER_OPERATOR_ATTRIBUTE *attrs,
                                 UINT32 attr_count);
extern DSL_BUILDER_OPERATOR DSL_Builder_Create_Operator_With_Result
                                (DSL_OPCODE_ID opcode_id,
                                 UINT16 version,
                                 DSL_BUILDER_VALUE *kids,
                                 UINT32 kid_count,
                                 const DSL_BUILDER_OPERATOR_ATTRIBUTE *attrs,
                                 UINT32 attr_count,
                                 const char *result_name,
                                 TY_IDX result_ty);
extern BOOL DSL_Builder_Attach_Contract
                                (DSL_BUILDER_OPERATOR wn,
                                 DSL_CONTRACT_ID contract_id);
extern BOOL DSL_Builder_Attach_Metadata
                                (ST_IDX st,
                                 const DSL_BUILDER_COMPILER_METADATA *metadata,
                                 UINT32 metadata_count);
extern BOOL DSL_Builder_Attach_Value_Metadata
                                (DSL_BUILDER_VALUE value,
                                 const DSL_BUILDER_COMPILER_METADATA *metadata,
                                 UINT32 metadata_count);
extern BOOL DSL_Builder_Attach_Value_Lineage
                                (DSL_BUILDER_VALUE value,
                                 const char *lineage);
extern TY_IDX DSL_Builder_Get_Value_Type (DSL_BUILDER_VALUE value);
extern ST_IDX DSL_Builder_Get_Value_Result_Symbol (DSL_BUILDER_VALUE value);
extern DSL_IR_VALUE_ID DSL_Builder_Get_Value_Image_Id
                                (DSL_BUILDER_VALUE value);
/* Start an independent program in an initialized compiler context. Discard
 * prior builder handles and source-file indices and reset the DST producer;
 * multiple PUs created before the next reset share one compile unit. Retire
 * external borrows/nested WN frames before this releases prior program pools.
 */
extern BOOL DSL_Builder_Begin_Program (void);
/* Abandon the current program and its handles/source indices, including DST
 * producer state. A subsequent begin or legacy PU creation starts cleanly.
 * Retire external borrows/nested WN frames before ending program storage.
 */
extern void DSL_Builder_Abort_Program (void);
/* Borrow a resident PU from builder-owned program metadata/WN storage until
 * replacement/abort. Output does not end that lifetime; globals remain owned
 * by their ordinary compiler tables. Existing names select the same live PU.
 * Native allocation failure follows Open64 diagnostics, not partial recovery. */
extern DSL_BUILDER_PROGRAM_UNIT DSL_Builder_Create_Minimal_PU
                                (const char *name);
extern BOOL DSL_Builder_Select_PU (DSL_BUILDER_PROGRAM_UNIT pu);
extern BOOL DSL_Builder_Set_PU_Source_Identity
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 const DSL_BUILDER_PU_SOURCE_IDENTITY
                                     *identity);
extern BOOL DSL_Builder_Get_PU_Source_Identity
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 DSL_BUILDER_PU_SOURCE_IDENTITY *identity);
extern DSL_BUILDER_VALUE DSL_Builder_Declare_PU_Formal
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 const char *name,
                                 UINT32 ordinal,
                                 TY_IDX ty,
                                 const DSL_BUILDER_SOURCE_POSITION
                                     *source_position);
extern DSL_BUILDER_VALUE DSL_Builder_Declare_PU_Result
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 const char *name,
                                 UINT32 ordinal,
                                 TY_IDX ty,
                                 DSL_BUILDER_PU_RESULT_ROLE role,
                                 const DSL_BUILDER_SOURCE_POSITION
                                     *source_position);
extern BOOL DSL_Builder_Return_PU_Values
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 DSL_BUILDER_VALUE *values,
                                 UINT32 value_count);
extern DSL_BUILDER_CALL DSL_Builder_Create_PU_Call
                                (DSL_BUILDER_PROGRAM_UNIT caller,
                                 DSL_BUILDER_PROGRAM_UNIT callee,
                                 DSL_BUILDER_VALUE *arguments,
                                 UINT32 argument_count,
                                 const char *const *result_names,
                                 UINT32 result_count,
                                 const DSL_BUILDER_CALLSITE_INFO *callsite);
extern BOOL DSL_Builder_Set_PU_Call_Argument_Role
                                (DSL_BUILDER_CALL call,
                                 UINT32 actual_ordinal,
                                 UINT32 callee_formal_ordinal,
                                 const char *semantic_role);
extern BOOL DSL_Builder_Get_PU_Call_Result
                                (DSL_BUILDER_CALL call,
                                 UINT32 ordinal,
                                 DSL_BUILDER_VALUE *value);
extern BOOL DSL_Builder_Get_PU_Callsite_Info
                                (DSL_BUILDER_CALL call,
                                 DSL_BUILDER_CALLSITE_INFO *callsite);
extern UINT32 DSL_Builder_Register_Source_File
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 const char *path);
extern BOOL DSL_Builder_Set_Value_Source_Position
                                (DSL_BUILDER_VALUE value,
                                 const DSL_BUILDER_SOURCE_POSITION
                                     *source_position);
extern DSL_BUILDER_REGION DSL_Builder_Create_Region
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 DSL_BUILDER_REGION parent,
                                 const char *contract_name,
                                 UINT32 contract_version);
extern BOOL DSL_Builder_Append_Region_Value
                                (DSL_BUILDER_REGION region,
                                 DSL_BUILDER_VALUE value);
extern BOOL DSL_Builder_Append_Child_Region
                                (DSL_BUILDER_REGION parent,
                                 DSL_BUILDER_REGION child);
extern BOOL DSL_Builder_Append_PU_Region
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 DSL_BUILDER_REGION region);
extern BOOL DSL_Builder_Declare_Region_Value
                                (DSL_BUILDER_REGION region,
                                 DSL_BUILDER_VALUE value,
                                 UINT32 roles,
                                 UINT32 ordinal,
                                 UINT32 flags);
extern BOOL DSL_Builder_Set_Region_Source_Position
                                (DSL_BUILDER_REGION region,
                                 const DSL_BUILDER_SOURCE_POSITION
                                     *source_position);
extern BOOL DSL_Builder_Set_Region_Metadata
                                (DSL_BUILDER_REGION region,
                                 const char *key,
                                 const char *value);
extern DSL_BUILDER_STATE DSL_Builder_Declare_State_Object
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 const char *name,
                                 DSL_STATE_KIND kind);
extern DSL_BUILDER_STATE DSL_Builder_Declare_State_Object_With_Flags
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 const char *name,
                                 DSL_STATE_KIND kind,
                                 UINT32 flags);
extern BOOL DSL_Builder_Declare_Region_State
                                (DSL_BUILDER_REGION region,
                                 DSL_BUILDER_STATE state,
                                 DSL_STATE_EFFECT_KIND effect_kind,
                                 UINT32 ordinal,
                                 UINT32 flags);
extern BOOL DSL_Builder_Add_State_Effect
                                (DSL_BUILDER_VALUE value,
                                 DSL_BUILDER_STATE state,
                                 DSL_STATE_EFFECT_KIND effect_kind);
extern ST_IDX DSL_Builder_Get_State_Symbol (DSL_BUILDER_STATE state);
extern BOOL DSL_Builder_Verify_Program
                                (DSL_BUILDER_VERIFY_RESULT *result);
/*
 * Formal VHO DSL value representation.
 *
 * The stable API is an opaque WHIRL WN handle.  Native common operators return
 * the defining STID for a no-alias tensor result temporary; its expression kid
 * is the logical DSL operator and its operand kids are LDID references to prior
 * result temporaries.  Compatibility operators may retain annotated COMMENT,
 * EVAL, or XPRAGMA carriers.  Python and other frontends must not depend on
 * either physical representation.
 *
 * The marker-named entry points below remain compatibility wrappers for
 * earlier tests and callers.
 */
/* Append one ordinary source comment to the already selected builder PU.
 * Borrow nonempty text and a registered positive line/valid column position;
 * reject reserved __WHIRL_DSL* semantic/provenance prefixes. Create only a WN
 * and its CLASS_NAME ST, both source-positioned in builder-owned storage; no
 * value/group handle or managed row is created. FALSE precedes allocation or
 * mutation on invalid input/context; allocation failure follows compiler policy.
 * Never select a scope, traverse PUs or materialize pending semantic values. */
extern BOOL DSL_builder_append_PU_comment
    (DSL_BUILDER_PROGRAM_UNIT pu, const char *text,
     const DSL_BUILDER_SOURCE_POSITION *source_position);

extern BOOL DSL_Builder_Append_PU_Value
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 DSL_BUILDER_VALUE value);
extern UINT32 DSL_Builder_Count_PU_Values
                                (DSL_BUILDER_PROGRAM_UNIT pu);
extern BOOL DSL_Builder_Get_PU_Value
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 UINT32 index,
                                 DSL_BUILDER_VALUE_INFO *info);
extern UINT32 DSL_Builder_Count_Value_Operands
                                (DSL_BUILDER_VALUE value);
extern BOOL DSL_Builder_Get_Value_Info
                                (DSL_BUILDER_VALUE value,
                                 DSL_BUILDER_VALUE_INFO *info);
extern BOOL DSL_Builder_Get_Value_Operand
                                (DSL_BUILDER_VALUE value,
                                 UINT32 operand_index,
                                 DSL_BUILDER_VALUE_INFO *info);
extern BOOL DSL_Builder_Append_PU_Marker
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 DSL_BUILDER_VALUE marker);
extern UINT32 DSL_Builder_Count_PU_Markers
                                (DSL_BUILDER_PROGRAM_UNIT pu);
extern BOOL DSL_Builder_Get_PU_Marker
                                (DSL_BUILDER_PROGRAM_UNIT pu,
                                 UINT32 index,
                                 DSL_BUILDER_MARKER_INFO *info);
extern BOOL DSL_Builder_Finalize_Mapped_Image
                                (const DSL_BUILDER_MAPPED_IMAGE_REQUEST *request);

#endif /* dsl_builder_INCLUDED */
