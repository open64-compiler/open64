/* MMA4-H active-PU typed SIMT-to-Hopper materialization and exact postchecks.
 * All geometry, packing, participation and completion decisions precede CUDA
 * emission. No default selection, image layout or timing policy changes.
 * Design: doc/AI-COMPILER-MMA4-H-HOPPER-LOWERING.md and
 * doc/AI-COMPILER-MMA5-H-HOPPER-PIPELINE.md. */
#include "dsl_wgmma_opt.h"
#include "dsl_wgmma_pipeline_opt.h"
#include "dsl_gemm_occupancy.h"
#include "config_opt.h"
#include "pu_info.h"
#include "symtab.h"
#include "wn.h"
#include "wn_util.h"
#include "strtab.h"
#include <set>
#include <string>
#include <vector>
#include <string.h>

/* Report rejection without touching caller outputs or the source body. */
static BOOL VHO_DSL_wgmma_error(FILE *file, const char *reason)
{
    if (file) fprintf(file, "Hopper WGMMA: %s\n", reason);
    return FALSE;
}

/* Validate the caller-owned array storage, including real shared alignment. */
static BOOL VHO_DSL_wgmma_array(ST *symbol, TYPE_ID element, UINT64 count, BOOL shared)
{
    if (!symbol || ST_class(symbol) != CLASS_VAR || ST_level(symbol) != CURRENT_SYMTAB ||
        ST_sclass(symbol) != SCLASS_AUTO) return FALSE;
    TY_IDX type = ST_type(symbol);
    return TY_kind(type) == KIND_ARRAY && TY_size(type) == count * MTYPE_byte_size(element) &&
        (count || (TY_AR_ndims(type) == 1 && TY_AR_lbnd_val(type, 0) == 0 &&
            TY_AR_ubnd_val(type, 0) == -1)) &&
        TY_kind(TY_etype(type)) == KIND_SCALAR && TY_mtype(TY_etype(type)) == element &&
        !TY_is_volatile(TY_etype(type)) && TY_size(TY_etype(type)) == MTYPE_byte_size(element) &&
        ST_device_symbol_kind(*symbol) == (shared ? DEVICE_SYMBOL_SHARED : DEVICE_SYMBOL_NONE) &&
        (!shared || (TY_align(type) >= 16 && TY_is_user_align(type)));
}

/* Check explicit policy, selected panel size and active-PU bindings before
 * any WN/ST allocation. Each K64 TMA slot holds aligned A/B panels
 * populated through two live input tensor maps. Wide tiles partition one dynamic arena into
 * disjoint aligned operand rings. The packed store requires the BF16
 * register recipe and a row stride divisible by two elements. A dedicated
 * issuer uses one additional warp and a separate release barrier per slot.
 * Either delivery schedule can use the aligned BF16 pair store.
 * A native N128 atom has a distinct inventory row and 64 F4 accumulators. */
static BOOL VHO_DSL_wgmma_preflight(const DSL_TYPED_SIMT_RECORD *record,
    const DSL_NUMERICAL_CONTRACT_RECORD *numerical, const VHO_DSL_WGMMA_CONTROL *control,
    const VHO_DSL_WGMMA_BINDING *binding, FILE *diagnostic, UINT32 slots = 1)
{
    DSL_COMPUTE_PROFILE_RECORD profile;
    const UINT32 stage_k = control && control->stage_k ? control->stage_k : 16;
    const UINT32 tma_slots = control ? control->tma_slots : 0;
    const UINT32 producer_threads = control ? control->producer_threads : 0;
    const UINT32 atom_n = control && control->atom_n ? control->atom_n : 64;
    const BOOL native_wide = atom_n == 128;
    const BOOL wide = control && (control->tile_m || control->tile_n);
    if (native_wide ? (!tma_slots || control->tile_m != 64 || control->tile_n != 128 ||
            control->output_store_bits) :
        (atom_n != 64 || (wide && (!tma_slots || control->tile_m != 128 ||
            (control->tile_n != 64 && control->tile_n != 128)))))
        return VHO_DSL_wgmma_error(diagnostic, "invalid output tile for TMA");
    const UINT32 tile_m = wide ? control->tile_m : 64;
    const UINT32 tile_n = wide ? control->tile_n : 64;
    if (stage_k != 16 && (!binding || binding->fragment || slots != 1 || stage_k != 64))
        return VHO_DSL_wgmma_error(diagnostic, "invalid spatial panel recipe");
    if (producer_threads && (producer_threads != 32 || wide || tma_slots < 2 || tma_slots > 4))
        return VHO_DSL_wgmma_error(diagnostic, "invalid TMA producer geometry");
    if (tma_slots && ((!producer_threads && tma_slots != 2) ||
        stage_k != 64 || control->ptx < 806 || control->toolkit < 12080))
        return VHO_DSL_wgmma_error(diagnostic, "invalid tensor-map schedule or target");
    if (control && control->output_store_bits &&
        (control->output_store_bits != 32 || !tma_slots || !record || !numerical ||
         numerical->output_format != DSL_ACC_FORMAT_BF16 || record->problem_n % 2))
        return VHO_DSL_wgmma_error(diagnostic, "invalid packed BF16 store recipe");
    const UINT32 elements = 64 * stage_k * (tma_slots ? tma_slots : slots);
    const BOOL dynamic = wide || tma_slots > 2;
    const UINT32 ready_bytes = dynamic ? 1024 : tma_slots * MTYPE_byte_size(MTYPE_U8) *
        (producer_threads ? 2 : 1);
    if (!record || !numerical || !control || !binding || control->enable != 1 ||
        Opt_Level < 3 || control->reserved || control->acceptance_flags != VHO_DSL_WGMMA_ACCEPT_ISA ||
        !VHO_DSL_typed_simt_binding_verify(record, numerical, &binding->simt, VHO_DSL_TYPED_SIMT_GRID, diagnostic) || !Current_PU_Info ||
        record->owner_pu_st != PU_Info_proc_sym(Current_PU_Info) ||
        numerical->permissions != DSL_ACC_PERMISSION_REASSOCIATE ||
        record->problem_m % tile_m || record->problem_n % tile_n || record->problem_k % stage_k ||
        record->threads_per_cta != 128 ||
        control->shared_limit_bytes < (tile_m + tile_n) * stage_k * 2 * (tma_slots ? tma_slots : slots) + ready_bytes ||
        !DSL_compute_profile_get(control->profile_id, &profile) ||
        profile.family != DSL_COMPUTE_WGMMA || profile.arch_id != control->arch_id ||
        profile.instruction_m != 64 || profile.instruction_n != atom_n || profile.instruction_k != 16 ||
        profile.threads_per_cta != 128 || profile.cta_group != 1 || profile.descriptor_recipe != 1 ||
        profile.fragment_mapping != (native_wide ? DSL_COMPUTE_FRAGMENT_WGMMA_64_128 :
            DSL_COMPUTE_FRAGMENT_WGMMA_64_64) || profile.accumulator_registers_per_thread != atom_n / 2 ||
        profile.accumulator_format != DSL_ACC_FORMAT_F32 ||
        profile.input_format != numerical->input_format || control->ptx < profile.minimum_ptx ||
        control->toolkit < profile.minimum_toolkit)
        return VHO_DSL_wgmma_error(diagnostic, "disabled, level, exact target, shape or numerical acceptance");
    if (!VHO_DSL_wgmma_array(binding->shared_a, MTYPE_U2, dynamic ? 0 : elements, TRUE) ||
        (dynamic ? binding->shared_b != NULL : !VHO_DSL_wgmma_array(binding->shared_b, MTYPE_U2, elements, TRUE)))
        return VHO_DSL_wgmma_error(diagnostic, "shared layout or alignment");
    const BOOL registers = binding->fragment == NULL;
    if (registers ? (slots != 1 || numerical->output_format != DSL_ACC_FORMAT_BF16 ||
                     record->problem_m != 1024 || record->problem_n != 1024 || record->problem_k != 1024) :
                    !VHO_DSL_wgmma_array(binding->fragment, MTYPE_F4, VHO_DSL_WGMMA_FRAGMENT_SIZE, FALSE))
        return VHO_DSL_wgmma_error(diagnostic, "fragment storage or register recipe shape");
    ST *symbols[] = {binding->shared_a, binding->shared_b,
        binding->tid, binding->copy, binding->base, binding->row, binding->column,
        binding->fragment};
    ST *source_symbols[] = {binding->simt.input_a, binding->simt.input_b, binding->simt.output,
        binding->simt.row, binding->simt.column, binding->simt.index, binding->simt.raw,
        binding->simt.fraction, binding->simt.exponent, binding->simt.wide,
        binding->simt.a_value, binding->simt.b_value, binding->simt.product, binding->simt.accumulator};
    std::set<ST *> unique;
    for (UINT32 index = 0; index < 14; ++index) unique.insert(source_symbols[index]);
    for (UINT32 index = 0; index < (registers ? 7 : 8); ++index) {
        if (dynamic && index == 1) continue;
        ST *symbol = symbols[index];
        if (!symbol || ST_class(symbol) != CLASS_VAR || ST_level(symbol) != CURRENT_SYMTAB ||
            ST_sclass(symbol) != SCLASS_AUTO || &St_Table[ST_st_idx(symbol)] != symbol) return VHO_DSL_wgmma_error(diagnostic, "private symbol ownership");
        if (index >= 2 && index < 7 && (TY_kind(ST_type(symbol)) != KIND_SCALAR ||
            TY_mtype(ST_type(symbol)) != MTYPE_I8 || TY_size(ST_type(symbol)) != 8 ||
            TY_is_volatile(ST_type(symbol)))) return VHO_DSL_wgmma_error(diagnostic, "private scalar type");
        if (!unique.insert(symbol).second)
            return VHO_DSL_wgmma_error(diagnostic, "aliased recipe or source symbols");
    }
    for (UINT32 index = 0; index < VHO_DSL_WGMMA_MAX_FRAGMENT_SIZE; ++index) {
        ST *symbol = binding->accumulators[index];
        if (!registers || index >= atom_n / 2) {
            if (symbol) return VHO_DSL_wgmma_error(diagnostic, "mixed fragment storage");
        } else if (!symbol || ST_class(symbol) != CLASS_VAR || ST_level(symbol) != CURRENT_SYMTAB ||
                   ST_sclass(symbol) != SCLASS_AUTO || &St_Table[ST_st_idx(symbol)] != symbol ||
                   ST_type(symbol) != MTYPE_To_TY(MTYPE_F4) ||
                   ST_device_symbol_kind(*symbol) != DEVICE_SYMBOL_NONE ||
                   ST_addr_saved(symbol) || ST_addr_passed(symbol) || !unique.insert(symbol).second) {
            return VHO_DSL_wgmma_error(diagnostic, "private accumulator binding");
        }
    }
    if (tma_slots) {
        if (TY_align(ST_type(binding->shared_a)) < 1024 ||
            (!dynamic && TY_align(ST_type(binding->shared_b)) < 1024) ||
            !VHO_DSL_wgmma_array(binding->ready, MTYPE_U8, tma_slots, TRUE) ||
            &St_Table[ST_st_idx(binding->ready)] != binding->ready || !unique.insert(binding->ready).second)
            return VHO_DSL_wgmma_error(diagnostic, "tensor-map shared storage");
        if (producer_threads &&
            (!VHO_DSL_wgmma_array(binding->released, MTYPE_U8, tma_slots, TRUE) ||
             &St_Table[ST_st_idx(binding->released)] != binding->released || !unique.insert(binding->released).second))
            return VHO_DSL_wgmma_error(diagnostic, "tensor-map release-barrier storage");
        ST *maps[] = {binding->tma_a, binding->tma_b};
        for (UINT32 index = 0; index < 2; ++index) {
            ST *map = maps[index];
            if (!map || ST_class(map) != CLASS_VAR || ST_sclass(map) != SCLASS_FORMAL ||
                ST_level(map) != CURRENT_SYMTAB || &St_Table[ST_st_idx(map)] != map ||
                TY_kind(ST_type(map)) != KIND_POINTER ||
                TY_pointed(ST_type(map)) != MTYPE_To_TY(MTYPE_U1) || !unique.insert(map).second)
                return VHO_DSL_wgmma_error(diagnostic, "tensor-map formal storage");
        }
    } else if (binding->tma_a || binding->tma_b || binding->ready) {
        return VHO_DSL_wgmma_error(diagnostic, "unexpected tensor-map bindings");
    }
    if (!producer_threads && binding->released)
        return VHO_DSL_wgmma_error(diagnostic, "unexpected TMA release barrier");
    ST *coordinates[] = {binding->block_dim, binding->grid_dim};
    const char *names[] = {"blockDim", "gridDim"};
    for (UINT32 index = 0; index < 2; ++index) {
        ST *symbol = coordinates[index];
        if (!symbol || ST_class(symbol) != CLASS_VAR || ST_level(symbol) != GLOBAL_SYMTAB ||
            ST_sclass(symbol) != SCLASS_EXTERN || strcmp(ST_name(symbol), names[index]) ||
            !binding->simt.thread_idx || ST_type(symbol) != ST_type(binding->simt.thread_idx)) return VHO_DSL_wgmma_error(diagnostic, "launch builtin binding");
    }
    ST *barrier = binding->barrier;
    if (!barrier || ST_class(barrier) != CLASS_FUNC || ST_level(barrier) != GLOBAL_SYMTAB ||
        ST_sclass(barrier) != SCLASS_EXTERN || strcmp(ST_name(barrier), "__syncthreads")) return VHO_DSL_wgmma_error(diagnostic, "CTA barrier binding");
    TYLIST_IDX arguments = TY_tylist(ST_pu_type(barrier));
    if (!arguments || TYLIST_type(Tylist_Table[arguments]) != MTYPE_To_TY(MTYPE_V) ||
        TYLIST_type(Tylist_Table[arguments + 1]) != TY_IDX_ZERO) return VHO_DSL_wgmma_error(diagnostic, "CTA barrier prototype");
    return TRUE;
}

/* Every load is a fresh expression tree owned by the resulting body. */
static WN *VHO_DSL_wgmma_load(ST *symbol)
{
    return WN_Ldid(TY_mtype(ST_type(symbol)), 0, ST_st_idx(symbol), ST_type(symbol));
}

/* Take ownership of one value in a caller-owned private scalar. */
static WN *VHO_DSL_wgmma_store(ST *symbol, WN *value)
{
    return WN_Stid(MTYPE_I8, 0, symbol, ST_type(symbol), value);
}

/* Signed I8 constants keep all valid and hostile coordinate arithmetic safe. */
static WN *VHO_DSL_wgmma_int(INT64 value)
{
    return WN_Intconst(MTYPE_I8, value);
}

/* Read a verified ordinary dim3 field without truncating unsigned launch IDs. */
static WN *VHO_DSL_wgmma_dim(ST *symbol, UINT32 field)
{
    return WN_Cvt(MTYPE_U4, MTYPE_I8, WN_Ldid(MTYPE_U4, field * 4,
        ST_st_idx(symbol), ST_type(symbol), field + 1));
}

/* Array storage uses LDA, pointer formals use LDID; preserve exact byte scaling. */
static WN *VHO_DSL_wgmma_address(ST *symbol, WN *index, UINT32 bytes)
{
    WN *base = TY_kind(ST_type(symbol)) == KIND_ARRAY ? WN_Lda(Pointer_Mtype, 0, symbol, 0) :
        VHO_DSL_wgmma_load(symbol);
    return WN_Add(Pointer_Mtype, base, WN_Cvt(MTYPE_I8, Pointer_Mtype,
        WN_Mpy(MTYPE_I8, index, VHO_DSL_wgmma_int(bytes))));
}

/* Build a conventional owned ascending loop; no independent simplifier. */
static WN *VHO_DSL_wgmma_loop(ST *index, WN *start, UINT32 limit, UINT32 step, WN *body)
{
    return WN_CreateDO(WN_CreateIdname(0, index), VHO_DSL_wgmma_store(index, start),
        WN_LT(MTYPE_I8, VHO_DSL_wgmma_load(index), VHO_DSL_wgmma_int(limit)),
        VHO_DSL_wgmma_store(index, WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(index), VHO_DSL_wgmma_int(step))), body, NULL);
}

/* Build an owned K-major no-swizzle address expression. A panel contains
 * consecutive independent atom slices; the default addresses one K16 atom. */
static WN *VHO_DSL_wgmma_pack(ST *mn, ST *reduction, BOOL panel = FALSE)
{
    WN *k_group = WN_Div(MTYPE_I8, VHO_DSL_wgmma_load(reduction), VHO_DSL_wgmma_int(8));
    if (panel) k_group = WN_Binary(OPR_REM, MTYPE_I8, k_group, VHO_DSL_wgmma_int(2));
    WN *atom_index = WN_Add(MTYPE_I8,
        WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8, WN_Div(MTYPE_I8, VHO_DSL_wgmma_load(mn), VHO_DSL_wgmma_int(8)), VHO_DSL_wgmma_int(128)),
            WN_Mpy(MTYPE_I8, k_group, VHO_DSL_wgmma_int(64))),
        WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8, WN_Binary(OPR_REM, MTYPE_I8, VHO_DSL_wgmma_load(mn), VHO_DSL_wgmma_int(8)), VHO_DSL_wgmma_int(8)),
            WN_Binary(OPR_REM, MTYPE_I8, VHO_DSL_wgmma_load(reduction), VHO_DSL_wgmma_int(8))));
    if (!panel) return atom_index;
    return WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8,
        WN_Div(MTYPE_I8, VHO_DSL_wgmma_load(reduction), VHO_DSL_wgmma_int(16)),
        VHO_DSL_wgmma_int(1024)), atom_index);
}

/* Spell the selected fully waited group. Cooperative K64 slices are 128
 * descriptor units apart. The SW128 TMA recipe advances along K by 32
 * bytes in A (K-major) and 2048 bytes in B (N-major). All atoms update the
 * same tied registers; the caller sees completed results at wait zero.
 * The admitted atom width determines the exact accumulator list. */
static std::string VHO_DSL_wgmma_atom(UINT32 format, BOOL registers = FALSE,
    UINT32 atoms = 1, BOOL tma = FALSE, UINT32 atom_n = 64)
{
    std::string text = "{\n.reg .b64 desc_a, desc_b;\n";
    const UINT32 fragment_size = atom_n / 2;
    char line[96];
    if (registers) {
        snprintf(line, sizeof(line), "cvta.to.shared.u64 desc_a, %%%u;\ncvta.to.shared.u64 desc_b, %%%u;\n",
            fragment_size, fragment_size + 1);
        text += line;
    }
    else
        text += ".reg .f32 acc<32>;\ncvta.to.shared.u64 desc_a, %1;\ncvta.to.shared.u64 desc_b, %2;\n";
    text += "shr.u64 desc_a, desc_a, 4;\nshr.u64 desc_b, desc_b, 4;\n";
    text += "and.b64 desc_a, desc_a, 16383;\nand.b64 desc_b, desc_b, 16383;\n";
    if (tma) {
        // SW128 with 1024-byte stride. B's N-major leading offset skips
        // a complete 64x64 panel when followed along the output-column mode.
        text += "or.b64 desc_a, desc_a, 4611686293305294848;\n"
                "or.b64 desc_b, desc_b, 4611686293338849280;\n";
    } else {
        text += "or.b64 desc_a, desc_a, 68720001024;\nor.b64 desc_b, desc_b, 68720001024;\n";
    }
    if (!registers)
        for (UINT32 index = 0; index < VHO_DSL_WGMMA_FRAGMENT_SIZE; ++index) {
            snprintf(line, sizeof(line), "ld.f32 acc%u, [%%0+%u];\n", index, index * 4); text += line;
        }
    snprintf(line, sizeof(line), "wgmma.mma_async.sync.aligned.m64n%uk16.f32.", atom_n);
    std::string issue = line;
    issue += format == DSL_ACC_FORMAT_F16 ? "f16.f16 {" : "bf16.bf16 {";
    for (UINT32 index = 0; index < fragment_size; ++index) {
        snprintf(line, sizeof(line), "%s%s%u", index ? "," : "", registers ? "%" : "acc", index); issue += line;
    }
    issue += tma ? "}, desc_a, desc_b, 1, 1, 1, 0, 1;\n" :
                   "}, desc_a, desc_b, 1, 1, 1, 0, 0;\n";
    text += "wgmma.fence.sync.aligned;\n";
    for (UINT32 atom = 0; atom < atoms; ++atom) {
        if (atom) text += tma ? "add.u64 desc_a, desc_a, 2;\nadd.u64 desc_b, desc_b, 128;\n" :
                               "add.u64 desc_a, desc_a, 128;\nadd.u64 desc_b, desc_b, 128;\n";
        text += issue;
    }
    text += "wgmma.commit_group.sync.aligned;\nwgmma.wait_group.sync.aligned 0;\n";
    if (!registers)
        for (UINT32 index = 0; index < VHO_DSL_WGMMA_FRAGMENT_SIZE; ++index) {
            snprintf(line, sizeof(line), "st.f32 [%%0+%u], acc%u;\n", index * 4, index); text += line;
        }
    return text + "}";
}

/* Reuse standard ASM_STMT kids/flags. Explicit inputs use pointer/integer
 * constraints by default or the recipe's verified typed constraints.
 * The caller supplies the exact count of bound scalar accumulators.
 * Scratch postchecking borrows validated string identities. */
static WN *VHO_DSL_wgmma_assembly(const char *text, WN **arguments, UINT32 count, WN *seed,
    SRCPOS source, ST *const *accumulators = NULL, const char *const *constraints = NULL,
    UINT32 fragment_size = VHO_DSL_WGMMA_FRAGMENT_SIZE)
{
    const UINT32 outputs = accumulators ? fragment_size : 0;
    const UINT32 kids = count + outputs + 2;
    if (seed && (WN_operator(seed) != OPR_ASM_STMT || WN_kid_count(seed) != kids ||
        strcmp(WN_asm_string(seed), text) || WN_asm_flag(seed) != (WN_ASM_VOLATILE | WN_ASM_CLOBBERS_MEM))) return NULL;
    WN *statement = seed ? WN_Create(OPC_ASM_STMT, kids) : WN_CreateAsm_Stmt(kids, (char *)text);
    if (seed) WN_st_idx(statement) = WN_st_idx(seed);
    else Set_ST_Srcpos(*WN_st(statement), source);
    WN_asm_flag(statement) = WN_ASM_VOLATILE | WN_ASM_CLOBBERS_MEM;
    WN_kid0(statement) = WN_CreateBlock(); WN_kid1(statement) = WN_CreateBlock();
    for (UINT32 index = 0; index < count + outputs; ++index) {
        char tie[16];
        const char *constraint = "l";
        WN *value = NULL;
        if (index < count) {
            if (constraints) constraint = constraints[index];
            value = arguments[index];
        }
        else {
            snprintf(tie, sizeof(tie), "%u", index - count);
            constraint = tie;
            value = VHO_DSL_wgmma_load(accumulators[index - count]);
        }
        if (seed && (WN_operator(WN_kid(seed, index + 2)) != OPR_ASM_INPUT ||
            strcmp(WN_asm_input_constraint(WN_kid(seed, index + 2)), constraint))) return NULL;
        WN *input = seed ? WN_Create(OPC_ASM_INPUT, 1) :
            WN_CreateAsm_Input((char *)constraint, outputs + index, value);
        if (seed) { WN_st_idx(input) = WN_st_idx(WN_kid(seed, index + 2)); WN_kid0(input) = value; }
        else Set_ST_Srcpos(*WN_st(input), source);
        WN_asm_opnd_num(input) = outputs + index;
        WN_kid(statement, index + 2) = input;
    }
    if (outputs) {
        // As with frontend extended ASM, the copyout pregs name results
        // of this statement only. Tied inputs keep the F4 values live.
        ST_IDX constraint;
        if (seed) constraint = WN_pragma_arg1(WN_first(WN_asm_constraints(seed)));
        else {
            ST *symbol = New_ST(CURRENT_SYMTAB);
            ST_Init(symbol, Save_Str("f"), CLASS_NAME, SCLASS_UNKNOWN, EXPORT_LOCAL, TY_IDX_ZERO);
            Set_ST_Srcpos(*symbol, source);
            constraint = ST_st_idx(symbol);
        }
        for (UINT32 index = 0; index < outputs; ++index)
            WN_INSERT_BlockLast(WN_asm_constraints(statement),
                WN_CreatePragma(WN_PRAGMA_ASM_CONSTRAINT, ST_st_idx(MTYPE_To_PREG(MTYPE_F4)),
                    constraint, -2 - (PREG_NUM)index, index));
    }
    return statement;
}

/* Source identity records policy and exact ABI; executable work is still
 * independently checked in the real body rather than trusted from this text. */
static std::string VHO_DSL_wgmma_identity(const DSL_TYPED_SIMT_RECORD &record,
    const DSL_NUMERICAL_CONTRACT_RECORD &numerical, const VHO_DSL_WGMMA_CONTROL &control,
    BOOL registers = FALSE)
{
    char text[512];
    const UINT32 tile_m = control.tile_m ? control.tile_m : 64;
    const UINT32 tile_n = control.tile_n ? control.tile_n : 64;
    snprintf(text, sizeof(text), "MMA4_H_V1 id=%u owner=%u generation=%u contract=%u acceptance=%u freedoms=%u profile=%u arch=%u ptx=%u toolkit=%u input=%u output=%u permissions=%u max_span=%u evidence_kind=%u evidence_id=%u M=%u N=%u K=%u threads=%u smem=%u %s timing=unknown",
        record.id, record.owner_pu_st, record.generation, numerical.id, record.numerical_acceptance_id,
        control.acceptance_flags, control.profile_id, control.arch_id, control.ptx, control.toolkit,
        numerical.input_format, numerical.output_format, numerical.permissions,
        numerical.maximum_span, numerical.evidence_kind,
        numerical.evidence_id, record.problem_m, record.problem_n, record.problem_k,
        tile_m / 64 * (tile_n / (control.atom_n ? control.atom_n : 64)) * 128 + control.producer_threads,
        control.tma_slots ? (tile_m + tile_n) * 2 * control.stage_k * control.tma_slots +
            (control.tile_m || control.tma_slots > 2 ? 1024 :
                control.tma_slots * (control.producer_threads ? 16 : 8)) :
        control.stage_k ? 256 * control.stage_k : 4096,
        control.tma_slots ? "LBO_A=0 LBO_B=8192 SBO=1024 swizzle=128" : "LBO=128 SBO=256 swizzle=0");
    std::string identity = std::string(text) + (registers ? " fragment=registers" : "");
    if (control.producer_threads) {
        snprintf(text, sizeof(text), " stage_k=64 delivery=tma slots=%u producer_threads=32 B_major=N dynamic_bytes=%u",
            control.tma_slots, control.tma_slots > 2 ? 16384 * control.tma_slots : 0);
        identity += text;
    } else if (control.tma_slots) identity += " stage_k=64 delivery=tma slots=2 lead=1 B_major=N";
    else if (control.stage_k == 64) identity += " stage_k=64 copy=contiguous_rows";
    if (control.tile_m) {
        snprintf(text, sizeof(text), " tile_m=%u tile_n=%u dynamic_bytes=%u", tile_m, tile_n,
            (tile_m + tile_n) * control.stage_k * 2 * control.tma_slots);
        identity += text;
    }
    if (control.atom_n) identity += " atom=m64n128k16";
    if (control.output_store_bits) identity += " output_store=guarded_bf16_pair";
    return identity;
}

/* Propagate the caller's complete source position to all owned statements. */
static void VHO_DSL_wgmma_source(WN *node, SRCPOS source)
{
    if (OPCODE_has_next_prev(WN_opcode(node))) WN_Set_Linenum(node, source);
    if (WN_operator(node) == OPR_BLOCK) {
        for (WN *statement = WN_first(node); statement; statement = WN_next(statement)) VHO_DSL_wgmma_source(statement, source);
    } else for (INT32 index = 0; index < WN_kid_count(node); ++index) VHO_DSL_wgmma_source(WN_kid(node, index), source);
}

/* Build an owned warpgroup coordinate. Groups are ordered across N first
 * so two groups in the same CTA row use the same A panel. */
static WN *VHO_DSL_wgmma_subtile(ST *tid, BOOL along_m, UINT32 groups_n)
{
    WN *group = WN_Div(MTYPE_I8, VHO_DSL_wgmma_load(tid), VHO_DSL_wgmma_int(128));
    return along_m ? WN_Div(MTYPE_I8, group, VHO_DSL_wgmma_int(groups_n)) :
        WN_Binary(OPR_REM, MTYPE_I8, group, VHO_DSL_wgmma_int(groups_n));
}

/* Build an owned output-index tree for the fragment's disjoint subtile.
 * A negative ordinal denotes the legacy array epilogue's runtime index. */
static WN *VHO_DSL_wgmma_output_index(const DSL_TYPED_SIMT_RECORD &record,
    const VHO_DSL_WGMMA_BINDING &binding, INT32 ordinal, UINT32 tile_m, UINT32 tile_n)
{
    // Static scalar stores carry the decoded fragment offsets directly.
    // The array form retains the dynamic fragment-index expressions.
    WN *fragment_row = ordinal >= 0 ? VHO_DSL_wgmma_int((ordinal % 4) / 2 * 8) :
        WN_Mpy(MTYPE_I8, WN_Div(MTYPE_I8, WN_Binary(OPR_REM, MTYPE_I8,
            VHO_DSL_wgmma_load(binding.copy), VHO_DSL_wgmma_int(4)), VHO_DSL_wgmma_int(2)), VHO_DSL_wgmma_int(8));
    WN *fragment_column = ordinal >= 0 ? VHO_DSL_wgmma_int(ordinal / 4 * 8) :
        WN_Mpy(MTYPE_I8, WN_Div(MTYPE_I8, VHO_DSL_wgmma_load(binding.copy), VHO_DSL_wgmma_int(4)), VHO_DSL_wgmma_int(8));
    WN *fragment_pair = ordinal >= 0 ? VHO_DSL_wgmma_int(ordinal % 2) :
        WN_Binary(OPR_REM, MTYPE_I8, VHO_DSL_wgmma_load(binding.copy), VHO_DSL_wgmma_int(2));
    WN *row_base = WN_Mpy(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 1), VHO_DSL_wgmma_int(tile_m));
    WN *column_base = WN_Mpy(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 0), VHO_DSL_wgmma_int(tile_n));
    WN *local_tid = VHO_DSL_wgmma_load(binding.tid);
    if (tile_m != 64) {
        row_base = WN_Add(MTYPE_I8, row_base, WN_Mpy(MTYPE_I8,
            VHO_DSL_wgmma_subtile(binding.tid, TRUE, tile_n / 64), VHO_DSL_wgmma_int(64)));
        column_base = WN_Add(MTYPE_I8, column_base, WN_Mpy(MTYPE_I8,
            VHO_DSL_wgmma_subtile(binding.tid, FALSE, tile_n / 64), VHO_DSL_wgmma_int(64)));
        local_tid = WN_Binary(OPR_REM, MTYPE_I8, local_tid, VHO_DSL_wgmma_int(128));
    }
    WN *row = WN_Add(MTYPE_I8,
        WN_Add(MTYPE_I8, row_base,
            WN_Mpy(MTYPE_I8, WN_Div(MTYPE_I8, local_tid, VHO_DSL_wgmma_int(32)), VHO_DSL_wgmma_int(16))),
        WN_Add(MTYPE_I8, WN_Div(MTYPE_I8, WN_Binary(OPR_REM, MTYPE_I8, VHO_DSL_wgmma_load(binding.tid), VHO_DSL_wgmma_int(32)), VHO_DSL_wgmma_int(4)),
            fragment_row));
    WN *column = WN_Add(MTYPE_I8, column_base,
        WN_Add(MTYPE_I8, fragment_column,
            WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8, WN_Binary(OPR_REM, MTYPE_I8, VHO_DSL_wgmma_load(binding.tid), VHO_DSL_wgmma_int(4)), VHO_DSL_wgmma_int(2)),
                fragment_pair)));
    return WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8, row, VHO_DSL_wgmma_int(record.problem_n)), column);
}

/* Append a completed scalar result and transfer ownership of its F4 value
 * to the existing BF16 rounding path or a conventional F32 store. */
static void VHO_DSL_wgmma_result(WN *epilogue, const DSL_TYPED_SIMT_RECORD &record,
    const DSL_NUMERICAL_CONTRACT_RECORD &numerical, const VHO_DSL_WGMMA_BINDING &binding,
    INT32 ordinal, WN *value, UINT32 tile_m = 64, UINT32 tile_n = 64)
{
    WN *output_index = VHO_DSL_wgmma_output_index(record, binding, ordinal, tile_m, tile_n);
    if (numerical.output_format == DSL_ACC_FORMAT_BF16)
        VHO_DSL_typed_simt_store_result(epilogue, binding.simt, output_index, value);
    else
        WN_INSERT_BlockLast(epilogue, WN_Istore(MTYPE_F4, 0, ST_type(binding.simt.output),
            VHO_DSL_wgmma_address(binding.simt.output, output_index, 4), value));
}

/* Lower two completed F4 values to one naturally aligned little-endian
 * store. The even ordinal goes in the low half. Repair IEEE NaN sign and
 * payload to match the existing scalar rule; the native conversion handles
 * finite RNE, infinities, signed zero and subnormals. */
static const char *const VHO_DSL_wgmma_Packed_Store =
    "{\n.reg .b32 packed, raw_lo, raw_hi;\n.reg .b64 output;\n.reg .pred nan_lo, nan_hi;\n"
    "cvt.rn.bf16x2.f32 packed, %2, %1;\n"
    "testp.notanumber.f32 nan_lo, %1;\ntestp.notanumber.f32 nan_hi, %2;\n"
    "mov.b32 raw_lo, %1;\nmov.b32 raw_hi, %2;\n"
    "@nan_lo shr.u32 raw_lo, raw_lo, 16;\n@nan_lo or.b32 raw_lo, raw_lo, 64;\n"
    "@nan_lo bfi.b32 packed, raw_lo, packed, 0, 16;\n"
    "@nan_hi shr.u32 raw_hi, raw_hi, 16;\n@nan_hi or.b32 raw_hi, raw_hi, 64;\n"
    "@nan_hi bfi.b32 packed, raw_hi, packed, 16, 16;\n"
    "cvta.to.global.u64 output, %0;\nst.global.b32 [output], packed;\n}";
static const char *const VHO_DSL_wgmma_Packed_Inputs[] = {"l", "f", "f"};

/* Derive the grouping from a verified packed store and its physical element
 * type. The caller proves the width divides the store and its fragment. */
static UINT32 VHO_DSL_wgmma_store_group(const VHO_DSL_WGMMA_CONTROL &control,
    const VHO_DSL_WGMMA_BINDING &binding)
{
    const TYPE_ID type = TY_mtype(TY_pointed(ST_type(binding.simt.output)));
    return control.output_store_bits / (8 * MTYPE_byte_size(type));
}

/* Transfer an owned block to the aligned branch. The plain BF16-pointer
 * ABI still admits a two-byte-aligned output through the scalar branch.
 * Preflight binds the format-specific two-input conversion to this group. */
static WN *VHO_DSL_wgmma_packed_results(const DSL_TYPED_SIMT_RECORD &record,
    const VHO_DSL_WGMMA_CONTROL &control, const VHO_DSL_WGMMA_BINDING &binding,
    UINT32 tile_m, UINT32 tile_n, WN *scalar, WN **seeds)
{
    WN *packed = WN_CreateBlock();
    const UINT32 group = VHO_DSL_wgmma_store_group(control, binding);
    const UINT32 alignment = control.output_store_bits / 8;
    for (UINT32 ordinal = 0; ordinal < VHO_DSL_WGMMA_FRAGMENT_SIZE; ordinal += group) {
        WN *index = VHO_DSL_wgmma_output_index(record, binding, ordinal, tile_m, tile_n);
        WN *arguments[] = {VHO_DSL_wgmma_address(binding.simt.output, index, 2),
            VHO_DSL_wgmma_load(binding.accumulators[ordinal]),
            VHO_DSL_wgmma_load(binding.accumulators[ordinal + 1])};
        WN_INSERT_BlockLast(packed, VHO_DSL_wgmma_assembly(VHO_DSL_wgmma_Packed_Store, arguments,
            3, seeds ? seeds[ordinal / group] : NULL, binding.simt.source_position, NULL,
            VHO_DSL_wgmma_Packed_Inputs));
    }
    WN *aligned = WN_EQ(Pointer_Mtype,
        WN_Band(Pointer_Mtype, VHO_DSL_wgmma_load(binding.simt.output), WN_Intconst(Pointer_Mtype, alignment - 1)),
        WN_Intconst(Pointer_Mtype, 0));
    return WN_CreateIf(aligned, packed, scalar);
}

/* Append the selected terminal stores to the caller's math-thread block.
 * Every register has its original output coordinate. The alignment guard
 * owns the scalar fallback and verifier seeds start at the first packed store. */
static void VHO_DSL_wgmma_register_results(WN *output, const DSL_TYPED_SIMT_RECORD &record,
    const DSL_NUMERICAL_CONTRACT_RECORD &numerical, const VHO_DSL_WGMMA_CONTROL &control,
    const VHO_DSL_WGMMA_BINDING &binding, UINT32 fragment_size, UINT32 tile_m, UINT32 tile_n,
    WN **store_seeds)
{
    WN *scalar = control.output_store_bits ? WN_CreateBlock() : output;
    for (UINT32 index = 0; index < fragment_size; ++index)
        VHO_DSL_wgmma_result(scalar, record, numerical, binding, index,
            VHO_DSL_wgmma_load(binding.accumulators[index]), tile_m, tile_n);
    if (control.output_store_bits)
        WN_INSERT_BlockLast(output, VHO_DSL_wgmma_packed_results(record, control, binding,
            tile_m, tile_n, scalar, store_seeds));
}

/* Stage a K64 panel by walking consecutive global elements per warp.
 * Each thread owns every 128th element of a 64x64 operand. Turn the K
 * coordinate into a disjoint K16 slice and reuse the verified atom layout
 * within that slice. All addresses and stores belong to the detached body. */
static WN *VHO_DSL_wgmma_panel_copy(const DSL_TYPED_SIMT_RECORD &record,
    const VHO_DSL_WGMMA_BINDING &binding)
{
    WN *copy = WN_CreateBlock();
    ST *inputs[] = {binding.simt.input_a, binding.simt.input_b};
    ST *outputs[] = {binding.shared_a, binding.shared_b};
    for (UINT32 operand = 0; operand < 2; ++operand) {
        const BOOL is_a = operand == 0;
        WN *outer = WN_Div(MTYPE_I8, VHO_DSL_wgmma_load(binding.copy), VHO_DSL_wgmma_int(64));
        WN *inner = WN_Binary(OPR_REM, MTYPE_I8, VHO_DSL_wgmma_load(binding.copy), VHO_DSL_wgmma_int(64));
        WN_INSERT_BlockLast(copy, VHO_DSL_wgmma_store(binding.row,
            is_a ? outer : inner));
        WN_INSERT_BlockLast(copy, VHO_DSL_wgmma_store(binding.column,
            is_a ? inner : outer));
        WN *mn = WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8,
            VHO_DSL_wgmma_dim(binding.simt.block_idx, is_a ? 1 : 0), VHO_DSL_wgmma_int(64)),
            VHO_DSL_wgmma_load(binding.row));
        WN *k = WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(binding.base), VHO_DSL_wgmma_load(binding.column));
        WN *index = WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8, is_a ? mn : k,
            VHO_DSL_wgmma_int(is_a ? record.problem_k : record.problem_n)), is_a ? k : mn);
        WN_INSERT_BlockLast(copy, WN_Istore(MTYPE_U2, 0, Make_Pointer_Type(MTYPE_To_TY(MTYPE_U2)),
            VHO_DSL_wgmma_address(outputs[operand], VHO_DSL_wgmma_pack(binding.row, binding.column, TRUE), 2),
            WN_Iload(MTYPE_U2, 0, MTYPE_To_TY(MTYPE_U2), VHO_DSL_wgmma_address(inputs[operand], index, 2))));
    }
    return VHO_DSL_wgmma_loop(binding.copy, VHO_DSL_wgmma_load(binding.tid), 4096, 128, copy);
}

/* These effectful operations are the lowered backend protocol. Two TMA
 * transfers complete one barrier generation. The elected thread is the only
 * barrier initializer and issuer; every warp observes readiness before MMA. */
static const char *const VHO_DSL_wgmma_TMA_Init =
    "{\n.reg .b64 address;\n.reg .b32 bar;\n"
    "fence.proxy.tensormap::generic.acquire.sys [%1], 128;\n"
    "fence.proxy.tensormap::generic.acquire.sys [%2], 128;\n"
    "cvta.to.shared.u64 address, %0;\n"
    "cvt.u32.u64 bar, address;\nmbarrier.init.shared::cta.b64 [bar], 1;\n"
    "add.u32 bar, bar, 8;\nmbarrier.init.shared::cta.b64 [bar], 1;\n"
    "fence.mbarrier_init.release.cluster;\n}";
/* Each 64x64 operand subtile gets one transaction, sharing the completion
 * barrier with exactly the charged sum of the transaction payloads. */
static std::string VHO_DSL_wgmma_tma_issue_text(UINT32 tile_m, UINT32 tile_n)
{
    std::string text =
        "{\n.reg .b64 address;\n.reg .b32 a, b, bar, m, n, k;\n"
        "cvta.to.shared.u64 address, %0;\ncvt.u32.u64 a, address;\n"
        "cvta.to.shared.u64 address, %1;\ncvt.u32.u64 b, address;\n"
        "cvta.to.shared.u64 address, %2;\ncvt.u32.u64 bar, address;\n"
        "cvt.s32.s64 m, %5;\ncvt.s32.s64 n, %6;\ncvt.s32.s64 k, %7;\n";
    char expect[96];
    snprintf(expect, sizeof(expect), "mbarrier.arrive.expect_tx.shared::cta.b64 _, [bar], %u;\n",
        (tile_m + tile_n) * 128);
    text += expect;
    const char *load_a = "cp.async.bulk.tensor.2d.shared::cluster.global.mbarrier::complete_tx::bytes [a], [%3, {k,m}], [bar];\n";
    const char *load_b = "cp.async.bulk.tensor.2d.shared::cluster.global.mbarrier::complete_tx::bytes [b], [%4, {n,k}], [bar];\n";
    text += load_a;
    text += load_b;
    if (tile_m == 128) {
        text += "add.u32 a, a, 8192;\nadd.s32 m, m, 64;\n";
        text += load_a;
    }
    if (tile_n == 128) {
        text += "add.u32 b, b, 8192;\nadd.s32 n, n, 64;\n";
        text += load_b;
    }
    return text + "}";
}
static const char *const VHO_DSL_wgmma_TMA_Wait =
    "{\n.reg .b64 address;\n.reg .b32 bar, phase;\n.reg .pred complete;\n"
    "cvta.to.shared.u64 address, %0;\ncvt.u32.u64 bar, address;\ncvt.u32.u64 phase, %1;\n"
    "bf16_ready_loop:\nmbarrier.try_wait.parity.acquire.cta.shared::cta.b64 complete, [bar], phase;\n"
    "@!complete bra bf16_ready_loop;\n}";
static const char *const VHO_DSL_wgmma_TMA_Finish =
    "{\n.reg .b64 address;\n.reg .b32 bar;\ncvta.to.shared.u64 address, %0;\n"
    "cvt.u32.u64 bar, address;\nmbarrier.inval.shared::cta.b64 [bar];\n"
    "add.u32 bar, bar, 8;\nmbarrier.inval.shared::cta.b64 [bar];\n}";

/* Ring index and parity both derive from the active role's K induction
 * variable. A full rotation toggles a slot's generation. */
static WN *VHO_DSL_wgmma_slot(ST *base, UINT32 divisor, UINT32 modulus = 2)
{
    return WN_Binary(OPR_REM, MTYPE_I8,
        WN_Div(MTYPE_I8, VHO_DSL_wgmma_load(base), VHO_DSL_wgmma_int(divisor)),
        VHO_DSL_wgmma_int(modulus));
}

/* Partition an owned slot coordinate into a physical panel pointer. Wide
 * tiles and deeper rings use a single dynamic arena. Only consumers
 * add their warpgroup's subtile coordinate within the selected slot. */
static WN *VHO_DSL_wgmma_tma_panel(const VHO_DSL_WGMMA_BINDING &binding,
    WN *slot, BOOL along_m, UINT32 tile_m, UINT32 tile_n, BOOL consumer, UINT32 slots = 2)
{
    const UINT32 groups = (along_m ? tile_m : tile_n) / 64;
    const BOOL dynamic = tile_m != 64 || tile_n != 64 || slots > 2;
    WN *index = WN_Mpy(MTYPE_I8, slot, VHO_DSL_wgmma_int(groups));
    if (tile_m != 64 && consumer)
        index = WN_Add(MTYPE_I8, index, VHO_DSL_wgmma_subtile(binding.tid, along_m, tile_n / 64));
    if (dynamic && !along_m)
        index = WN_Add(MTYPE_I8, index, VHO_DSL_wgmma_int(slots * (tile_m / 64)));
    return VHO_DSL_wgmma_address(dynamic || along_m ? binding.shared_a : binding.shared_b,
        WN_Mpy(MTYPE_I8, index, VHO_DSL_wgmma_int(4096)), 2);
}

/* Build one elected producer's tensor copy with owned K and slot
 * operands. Its caller proves both the issue bounds and slot ownership. */
static WN *VHO_DSL_wgmma_tma_copy(const VHO_DSL_WGMMA_BINDING &binding,
    UINT32 tile_m, UINT32 tile_n, WN *slot, WN *k, WN *seed, UINT32 slots = 2)
{
    WN *arguments[] = {VHO_DSL_wgmma_tma_panel(binding, WN_COPY_Tree(slot), TRUE, tile_m, tile_n, FALSE, slots),
        VHO_DSL_wgmma_tma_panel(binding, WN_COPY_Tree(slot), FALSE, tile_m, tile_n, FALSE, slots),
        VHO_DSL_wgmma_address(binding.ready, slot, 8),
        VHO_DSL_wgmma_load(binding.tma_a), VHO_DSL_wgmma_load(binding.tma_b),
        WN_Mpy(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 1), VHO_DSL_wgmma_int(tile_m)),
        WN_Mpy(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 0), VHO_DSL_wgmma_int(tile_n)), k};
    return VHO_DSL_wgmma_assembly(VHO_DSL_wgmma_tma_issue_text(tile_m, tile_n).c_str(),
        arguments, 8, seed, binding.simt.source_position);
}

/* Startup fills slot zero. The cooperative issuer later starts the
 * alternate slot before the current WGMMA whenever a next panel exists. */
static WN *VHO_DSL_wgmma_tma_issue(const VHO_DSL_WGMMA_BINDING &binding,
    UINT32 problem_k, UINT32 tile_m, UINT32 tile_n, BOOL startup, WN *seed)
{
    WN *slot = startup ? VHO_DSL_wgmma_int(0) : WN_Sub(MTYPE_I8,
        VHO_DSL_wgmma_int(1), VHO_DSL_wgmma_slot(binding.base, 64));
    WN *k = startup ? VHO_DSL_wgmma_int(0) : WN_Add(MTYPE_I8,
        VHO_DSL_wgmma_load(binding.base), VHO_DSL_wgmma_int(64));
    WN *condition = WN_EQ(MTYPE_I8, VHO_DSL_wgmma_load(binding.tid), VHO_DSL_wgmma_int(0));
    if (!startup) condition = WN_CAND(condition,
        WN_LT(MTYPE_I8, WN_COPY_Tree(k), VHO_DSL_wgmma_int(problem_k)));
    WN *issuer = WN_CreateBlock();
    WN_INSERT_BlockLast(issuer, VHO_DSL_wgmma_tma_copy(binding, tile_m, tile_n, slot, k, seed));
    return WN_CreateIf(condition, issuer, WN_CreateBlock());
}

/* Initialize both barriers or release them after the final completed MMA
 * group. The caller puts a CTA join between initialization and first use and
 * before the last reuse/invalidation. */
static WN *VHO_DSL_wgmma_tma_lifetime(const VHO_DSL_WGMMA_BINDING &binding,
    BOOL initialize, WN *seed)
{
    WN *arguments[] = {VHO_DSL_wgmma_address(binding.ready, VHO_DSL_wgmma_int(0), 8),
        initialize ? VHO_DSL_wgmma_load(binding.tma_a) : NULL,
        initialize ? VHO_DSL_wgmma_load(binding.tma_b) : NULL};
    WN *issuer = WN_CreateBlock();
    WN_INSERT_BlockLast(issuer, VHO_DSL_wgmma_assembly(
        initialize ? VHO_DSL_wgmma_TMA_Init : VHO_DSL_wgmma_TMA_Finish, arguments,
        initialize ? 3 : 1, seed, binding.simt.source_position));
    return WN_CreateIf(WN_EQ(MTYPE_I8, VHO_DSL_wgmma_load(binding.tid), VHO_DSL_wgmma_int(0)),
        issuer, WN_CreateBlock());
}

static const char *const VHO_DSL_wgmma_TMA_Release =
    "{\n.reg .b64 address;\n.reg .b32 bar;\ncvta.to.shared.u64 address, %0;\n"
    "cvt.u32.u64 bar, address;\nmbarrier.arrive.release.cta.shared::cta.b64 _, [bar];\n}";

/* Form the producer's acquire wait with its own label within the entry.
 * It uses the same acquire operation as the consumer's full-slot wait. */
static std::string VHO_DSL_wgmma_release_wait_text()
{
    std::string text = VHO_DSL_wgmma_TMA_Wait;
    const char ready[] = "bf16_ready_loop";
    const char release[] = "bf16_release_loop";
    const size_t first = text.find(ready);
    text.replace(first, sizeof(ready) - 1, release);
    text.replace(text.find(ready, first + sizeof(release) - 1), sizeof(ready) - 1, release);
    return text;
}

/* The producer owns initialization and final invalidation. A full slot
 * expects one issuing thread, and a released slot expects one vote from
 * each of the four math warps after the WGMMA completion wait. */
static std::string VHO_DSL_wgmma_ring_lifetime_text(UINT32 slots, BOOL initialize)
{
    std::string text = "{\n.reg .b64 address;\n.reg .b32 bar;\n";
    if (initialize)
        text += "fence.proxy.tensormap::generic.acquire.sys [%2], 128;\n"
                "fence.proxy.tensormap::generic.acquire.sys [%3], 128;\n";
    for (UINT32 barrier = 0; barrier < 2; ++barrier) {
        text += barrier ? "cvta.to.shared.u64 address, %1;\n" : "cvta.to.shared.u64 address, %0;\n";
        text += "cvt.u32.u64 bar, address;\n";
        for (UINT32 index = 0; index < slots; ++index) {
            if (index) text += "add.u32 bar, bar, 8;\n";
            text += initialize ? (barrier ? "mbarrier.init.shared::cta.b64 [bar], 4;\n" :
                "mbarrier.init.shared::cta.b64 [bar], 1;\n") : "mbarrier.inval.shared::cta.b64 [bar];\n";
        }
    }
    if (initialize) text += "fence.mbarrier_init.release.cluster;\n";
    return text + "}";
}

/* Build the producer-only lifecycle action. CTA joins in the caller
 * publish barrier initialization and keep barriers live through the drain. */
static WN *VHO_DSL_wgmma_ring_lifetime(const VHO_DSL_WGMMA_BINDING &binding,
    UINT32 slots, BOOL initialize, WN *seed)
{
    WN *arguments[] = {VHO_DSL_wgmma_address(binding.ready, VHO_DSL_wgmma_int(0), 8),
        VHO_DSL_wgmma_address(binding.released, VHO_DSL_wgmma_int(0), 8),
        initialize ? VHO_DSL_wgmma_load(binding.tma_a) : NULL,
        initialize ? VHO_DSL_wgmma_load(binding.tma_b) : NULL};
    WN *issuer = WN_CreateBlock();
    WN_INSERT_BlockLast(issuer, VHO_DSL_wgmma_assembly(
        VHO_DSL_wgmma_ring_lifetime_text(slots, initialize).c_str(), arguments,
        initialize ? 4 : 2, seed, binding.simt.source_position));
    return WN_CreateIf(WN_EQ(MTYPE_I8, VHO_DSL_wgmma_load(binding.tid), VHO_DSL_wgmma_int(128)),
        issuer, WN_CreateBlock());
}

/* Materialize the reviewed group and ordered copyouts. For TMA the
 * warpgroup reads its selected panel slot, and a waited group is the
 * producer's only valid completion evidence for that slot. Result
 * copyouts consume the exact selected atom's tied register fragment. */
static void VHO_DSL_wgmma_group(WN *step, const DSL_NUMERICAL_CONTRACT_RECORD &numerical,
    const VHO_DSL_WGMMA_CONTROL &control, const VHO_DSL_WGMMA_BINDING &binding,
    UINT32 tile_m, UINT32 tile_n, WN *seed)
{
    const BOOL registers = binding.fragment == NULL;
    const UINT32 slots = control.tma_slots;
    const UINT32 atom_n = control.atom_n ? control.atom_n : 64;
    const UINT32 fragment_size = atom_n / 2;
    WN *arguments[] = {registers ? NULL : WN_Lda(Pointer_Mtype, 0, binding.fragment, 0),
        slots ? VHO_DSL_wgmma_tma_panel(binding, VHO_DSL_wgmma_slot(binding.base, 64, slots), TRUE,
            tile_m, tile_n, TRUE, slots) : WN_Lda(Pointer_Mtype, 0, binding.shared_a, 0),
        slots ? VHO_DSL_wgmma_tma_panel(binding, VHO_DSL_wgmma_slot(binding.base, 64, slots), FALSE,
            tile_m, tile_n, TRUE, slots) : WN_Lda(Pointer_Mtype, 0, binding.shared_b, 0)};
    WN_INSERT_BlockLast(step, VHO_DSL_wgmma_assembly(VHO_DSL_wgmma_atom(numerical.input_format, registers,
        control.stage_k ? control.stage_k / 16 : 1, slots != 0, atom_n).c_str(),
        arguments + (registers ? 1 : 0), registers ? 2 : 3, seed,
        binding.simt.source_position, registers ? binding.accumulators : NULL, NULL, fragment_size));
    const TY_IDX f4 = MTYPE_To_TY(MTYPE_F4);
    if (registers)
        for (UINT32 index = 0; index < fragment_size; ++index)
            WN_INSERT_BlockLast(step, WN_Stid(MTYPE_F4, 0, binding.accumulators[index], f4,
                WN_Ldid(MTYPE_F4, -2 - (PREG_NUM)index, MTYPE_To_PREG(MTYPE_F4), f4)));
}

/* Build independent producer and consumer loops. Threads in the math
 * warpgroup stay convergent for MMA. A release is sent only after every
 * reader warp has completed its group. The producer waits for the prior
 * generation before a wrapped slot is overwritten. */
static void VHO_DSL_wgmma_tma_roles(WN *work, const DSL_TYPED_SIMT_RECORD &record,
    const DSL_NUMERICAL_CONTRACT_RECORD &numerical, const VHO_DSL_WGMMA_CONTROL &control,
    const VHO_DSL_WGMMA_BINDING &binding, WN **seeds)
{
    const UINT32 slots = control.tma_slots;
    const SRCPOS source = binding.simt.source_position;
    WN_INSERT_BlockLast(work, VHO_DSL_wgmma_ring_lifetime(binding, slots, TRUE, seeds ? seeds[0] : NULL));
    WN_INSERT_BlockLast(work, WN_Call(MTYPE_V, MTYPE_V, 0, ST_st_idx(binding.barrier)));
    WN *producer = WN_CreateBlock(), *ready_to_reuse = WN_CreateBlock();
    WN *generation = WN_Div(MTYPE_I8, VHO_DSL_wgmma_load(binding.base), VHO_DSL_wgmma_int(64 * slots));
    WN *release_arguments[] = {VHO_DSL_wgmma_address(binding.released, VHO_DSL_wgmma_slot(binding.base, 64, slots), 8),
        WN_Binary(OPR_REM, MTYPE_I8, WN_Sub(MTYPE_I8, generation, VHO_DSL_wgmma_int(1)), VHO_DSL_wgmma_int(2))};
    WN_INSERT_BlockLast(ready_to_reuse, VHO_DSL_wgmma_assembly(VHO_DSL_wgmma_release_wait_text().c_str(),
        release_arguments, 2, seeds ? seeds[1] : NULL, source));
    WN_INSERT_BlockLast(producer, WN_CreateIf(WN_GE(MTYPE_I8, VHO_DSL_wgmma_load(binding.base),
        VHO_DSL_wgmma_int(64 * slots)), ready_to_reuse, WN_CreateBlock()));
    WN_INSERT_BlockLast(producer, VHO_DSL_wgmma_tma_copy(binding, 64, 64,
        VHO_DSL_wgmma_slot(binding.base, 64, slots), VHO_DSL_wgmma_load(binding.base), seeds ? seeds[2] : NULL, slots));
    WN *producer_role = WN_CreateBlock();
    WN_INSERT_BlockLast(producer_role, VHO_DSL_wgmma_loop(binding.base, VHO_DSL_wgmma_int(0), record.problem_k, 64, producer));
    WN_INSERT_BlockLast(work, WN_CreateIf(WN_EQ(MTYPE_I8, VHO_DSL_wgmma_load(binding.tid), VHO_DSL_wgmma_int(128)),
        producer_role, WN_CreateBlock()));

    WN *consumer = WN_CreateBlock(), *release = WN_CreateBlock();
    WN *wait_arguments[] = {VHO_DSL_wgmma_address(binding.ready, VHO_DSL_wgmma_slot(binding.base, 64, slots), 8),
        VHO_DSL_wgmma_slot(binding.base, 64 * slots)};
    WN_INSERT_BlockLast(consumer, VHO_DSL_wgmma_assembly(VHO_DSL_wgmma_TMA_Wait, wait_arguments, 2,
        seeds ? seeds[3] : NULL, source));
    VHO_DSL_wgmma_group(consumer, numerical, control, binding, 64, 64, seeds ? seeds[4] : NULL);
    WN *release_argument = VHO_DSL_wgmma_address(binding.released, VHO_DSL_wgmma_slot(binding.base, 64, slots), 8);
    WN_INSERT_BlockLast(release, VHO_DSL_wgmma_assembly(VHO_DSL_wgmma_TMA_Release, &release_argument, 1,
        seeds ? seeds[5] : NULL, source));
    WN_INSERT_BlockLast(consumer, WN_CreateIf(WN_EQ(MTYPE_I8,
        WN_Binary(OPR_REM, MTYPE_I8, VHO_DSL_wgmma_load(binding.tid), VHO_DSL_wgmma_int(32)),
        VHO_DSL_wgmma_int(0)), release, WN_CreateBlock()));
    WN *consumer_role = WN_CreateBlock();
    WN_INSERT_BlockLast(consumer_role, VHO_DSL_wgmma_loop(binding.base, VHO_DSL_wgmma_int(0), record.problem_k, 64, consumer));
    WN_INSERT_BlockLast(work, WN_CreateIf(WN_LT(MTYPE_I8, VHO_DSL_wgmma_load(binding.tid), VHO_DSL_wgmma_int(128)),
        consumer_role, WN_CreateBlock()));
    WN_INSERT_BlockLast(work, WN_Call(MTYPE_V, MTYPE_V, 0, ST_st_idx(binding.barrier)));
    WN_INSERT_BlockLast(work, VHO_DSL_wgmma_ring_lifetime(binding, slots, FALSE, seeds ? seeds[6] : NULL));
}

/* Build only the reviewed recipe, with the declared store after completion.
 * All rejection is preflight. TMA startup, steady state and drain use
 * explicit barriers. Cooperative delivery joins each group, and a dedicated
 * producer acquires release votes before recycling a slot. The packed
 * epilogue guards C alignment after the same K schedule. Only math threads
 * own output registers and execute the epilogue. Scratch mode
 * borrows the validated ASM seeds without interning new symbols. */
static WN *VHO_DSL_wgmma_build(const DSL_TYPED_SIMT_RECORD &record,
    const DSL_NUMERICAL_CONTRACT_RECORD &numerical, const VHO_DSL_WGMMA_CONTROL &control,
    const VHO_DSL_WGMMA_BINDING &binding, WN **seeds)
{
    const BOOL registers = binding.fragment == NULL;
    const BOOL tma = control.tma_slots != 0;
    const UINT32 tile_m = control.tile_m ? control.tile_m : 64;
    const UINT32 tile_n = control.tile_n ? control.tile_n : 64;
    const UINT32 atom_n = control.atom_n ? control.atom_n : 64;
    const UINT32 fragment_size = atom_n / 2;
    const UINT32 threads = tile_m / 64 * (tile_n / atom_n) * 128 + control.producer_threads;
    WN *body = WN_CreateBlock();
    if (!seeds) {
        WN *annotation = WN_CreateComment(VHO_DSL_wgmma_identity(record, numerical, control, registers).c_str());
        Set_ST_Srcpos(*WN_st(annotation), binding.simt.source_position);
        WN_INSERT_BlockLast(body, annotation);
    }
    WN *valid = WN_CAND(WN_EQ(MTYPE_I8, VHO_DSL_wgmma_dim(binding.block_dim, 0), VHO_DSL_wgmma_int(threads)),
        WN_CAND(WN_EQ(MTYPE_I8, VHO_DSL_wgmma_dim(binding.block_dim, 1), VHO_DSL_wgmma_int(1)),
        WN_CAND(WN_EQ(MTYPE_I8, VHO_DSL_wgmma_dim(binding.block_dim, 2), VHO_DSL_wgmma_int(1)),
        WN_EQ(MTYPE_I8, VHO_DSL_wgmma_dim(binding.grid_dim, 2), VHO_DSL_wgmma_int(1)))));
    valid = WN_CAND(valid, WN_CAND(
        WN_LT(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 0), VHO_DSL_wgmma_int(record.problem_n / tile_n)),
        WN_LT(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 1), VHO_DSL_wgmma_int(record.problem_m / tile_m))));
    WN *work = WN_CreateBlock();
    WN_INSERT_BlockLast(body, WN_CreateIf(valid, work, WN_CreateBlock()));
    WN_INSERT_BlockLast(work, VHO_DSL_wgmma_store(binding.tid, VHO_DSL_wgmma_dim(binding.simt.thread_idx, 0)));
    const TY_IDX f4 = MTYPE_To_TY(MTYPE_F4);
    if (registers) {
        for (UINT32 index = 0; index < fragment_size; ++index)
            WN_INSERT_BlockLast(work, WN_Stid(MTYPE_F4, 0, binding.accumulators[index], f4,
                WN_Floatconst(MTYPE_F4, 0.0)));
    } else {
        WN *initialize = WN_CreateBlock();
        WN_INSERT_BlockLast(initialize, WN_Istore(MTYPE_F4, 0, Make_Pointer_Type(f4),
            VHO_DSL_wgmma_address(binding.fragment, VHO_DSL_wgmma_load(binding.copy), 4), WN_Floatconst(MTYPE_F4, 0.0)));
        WN_INSERT_BlockLast(work, VHO_DSL_wgmma_loop(binding.copy, VHO_DSL_wgmma_int(0),
            VHO_DSL_WGMMA_FRAGMENT_SIZE, 1, initialize));
    }
    if (control.producer_threads) {
        VHO_DSL_wgmma_tma_roles(work, record, numerical, control, binding, seeds);
        WN *epilogue = WN_CreateBlock();
        VHO_DSL_wgmma_register_results(epilogue, record, numerical, control, binding,
            fragment_size, tile_m, tile_n, seeds && control.output_store_bits ? seeds + 7 : NULL);
        WN_INSERT_BlockLast(work, WN_CreateIf(WN_LT(MTYPE_I8, VHO_DSL_wgmma_load(binding.tid),
            VHO_DSL_wgmma_int(128)), epilogue, WN_CreateBlock()));
        WN_INSERT_BlockLast(body, WN_CreateReturn());
        VHO_DSL_wgmma_source(body, binding.simt.source_position);
        return body;
    }
    WN *step = WN_CreateBlock();
    if (tma) {
        WN_INSERT_BlockLast(work, VHO_DSL_wgmma_tma_lifetime(binding, TRUE,
            seeds ? seeds[0] : NULL));
        WN_INSERT_BlockLast(work, WN_Call(MTYPE_V, MTYPE_V, 0, ST_st_idx(binding.barrier)));
        WN_INSERT_BlockLast(work, VHO_DSL_wgmma_tma_issue(binding, record.problem_k, tile_m, tile_n, TRUE,
            seeds ? seeds[1] : NULL));
        WN_INSERT_BlockLast(step, VHO_DSL_wgmma_tma_issue(binding, record.problem_k, tile_m, tile_n, FALSE,
            seeds ? seeds[2] : NULL));
        WN *wait_arguments[] = {VHO_DSL_wgmma_address(binding.ready, VHO_DSL_wgmma_slot(binding.base, 64), 8),
            VHO_DSL_wgmma_slot(binding.base, 128)};
        WN_INSERT_BlockLast(step, VHO_DSL_wgmma_assembly(VHO_DSL_wgmma_TMA_Wait, wait_arguments, 2,
            seeds ? seeds[3] : NULL, binding.simt.source_position));
    } else if (control.stage_k == 64) {
        WN_INSERT_BlockLast(step, VHO_DSL_wgmma_panel_copy(record, binding));
    } else {
        WN *copy = WN_CreateBlock();
        WN_INSERT_BlockLast(copy, VHO_DSL_wgmma_store(binding.row, WN_Div(MTYPE_I8, VHO_DSL_wgmma_load(binding.copy), VHO_DSL_wgmma_int(16))));
        WN_INSERT_BlockLast(copy, VHO_DSL_wgmma_store(binding.column, WN_Binary(OPR_REM, MTYPE_I8, VHO_DSL_wgmma_load(binding.copy), VHO_DSL_wgmma_int(16))));
        WN *a_index = WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8,
            WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 1), VHO_DSL_wgmma_int(64)),
                VHO_DSL_wgmma_load(binding.row)), VHO_DSL_wgmma_int(record.problem_k)),
            WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(binding.base), VHO_DSL_wgmma_load(binding.column)));
        WN *b_index = WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8,
            WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(binding.base), VHO_DSL_wgmma_load(binding.column)), VHO_DSL_wgmma_int(record.problem_n)),
            WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 0), VHO_DSL_wgmma_int(64)),
                VHO_DSL_wgmma_load(binding.row)));
        ST *inputs[] = {binding.simt.input_a, binding.simt.input_b};
        ST *shared[] = {binding.shared_a, binding.shared_b};
        WN *indices[] = {a_index, b_index};
        for (UINT32 index = 0; index < 2; ++index)
            WN_INSERT_BlockLast(copy, WN_Istore(MTYPE_U2, 0, Make_Pointer_Type(MTYPE_To_TY(MTYPE_U2)),
                VHO_DSL_wgmma_address(shared[index], VHO_DSL_wgmma_pack(binding.row, binding.column), 2),
                WN_Iload(MTYPE_U2, 0, MTYPE_To_TY(MTYPE_U2), VHO_DSL_wgmma_address(inputs[index], indices[index], 2))));
        WN_INSERT_BlockLast(step, VHO_DSL_wgmma_loop(binding.copy, VHO_DSL_wgmma_load(binding.tid), 1024, 128, copy));
    }
    if (!tma) {
        WN_INSERT_BlockLast(step, VHO_DSL_wgmma_assembly("fence.proxy.async.shared::cta;", NULL, 0,
            seeds ? seeds[0] : NULL, binding.simt.source_position));
        WN_INSERT_BlockLast(step, WN_Call(MTYPE_V, MTYPE_V, 0, ST_st_idx(binding.barrier)));
    }
    // The group is waited locally. The join protects panel reuse by the CTA.
    VHO_DSL_wgmma_group(step, numerical, control, binding, tile_m, tile_n, seeds ? seeds[tma ? 4 : 1] : NULL);
    WN_INSERT_BlockLast(step, WN_Call(MTYPE_V, MTYPE_V, 0, ST_st_idx(binding.barrier)));
    WN_INSERT_BlockLast(work, VHO_DSL_wgmma_loop(binding.base, VHO_DSL_wgmma_int(0), record.problem_k,
        control.stage_k ? control.stage_k : 16, step));
    if (tma) WN_INSERT_BlockLast(work, VHO_DSL_wgmma_tma_lifetime(binding, FALSE,
        seeds ? seeds[5] : NULL));
    // A fixed fragment index at each final store avoids taking the address
    // of the register accumulators while preserving their output mapping.
    if (registers) {
        VHO_DSL_wgmma_register_results(work, record, numerical, control, binding,
            fragment_size, tile_m, tile_n, seeds && control.output_store_bits ? seeds + 6 : NULL);
    } else {
        WN *epilogue = WN_CreateBlock();
        VHO_DSL_wgmma_result(epilogue, record, numerical, binding, -1,
            WN_Iload(MTYPE_F4, 0, f4, VHO_DSL_wgmma_address(binding.fragment, VHO_DSL_wgmma_load(binding.copy), 4)));
        WN_INSERT_BlockLast(work, VHO_DSL_wgmma_loop(binding.copy, VHO_DSL_wgmma_int(0),
            VHO_DSL_WGMMA_FRAGMENT_SIZE, 1, epilogue));
    }
    WN_INSERT_BlockLast(body, WN_CreateReturn());
    VHO_DSL_wgmma_source(body, binding.simt.source_position);
    return body;
}

/* Collect the executable assembly statements in tree order. Reject malformed
 * cycles/shared children without trusting any metadata or inspection row. */
static BOOL VHO_DSL_wgmma_collect(WN *node, std::vector<WN *> &assembly, std::set<WN *> &seen)
{
    if (!node || !seen.insert(node).second) return FALSE;
    if (WN_operator(node) == OPR_ASM_STMT) assembly.push_back(node);
    if (WN_operator(node) == OPR_BLOCK) {
        for (WN *statement = WN_first(node); statement; statement = WN_next(statement))
            if (!VHO_DSL_wgmma_collect(statement, assembly, seen)) return FALSE;
    } else for (INT32 index = 0; index < WN_kid_count(node); ++index)
        if (!VHO_DSL_wgmma_collect(WN_kid(node, index), assembly, seen)) return FALSE;
    return TRUE;
}

/* Compare complete canonical trees and effects, including list links. */
static BOOL VHO_DSL_wgmma_same(WN *actual, WN *expected, std::set<WN *> &seen)
{
    if (!actual || !expected || !seen.insert(actual).second || WN_opcode(actual) != WN_opcode(expected)) return FALSE;
    OPCODE opcode = WN_opcode(actual); OPERATOR operation = WN_operator(actual);
    if (OPCODE_has_next_prev(opcode) && WN_linenum(actual) != WN_linenum(expected)) return FALSE;
    if ((OPCODE_has_sym(opcode) && WN_st_idx(actual) != WN_st_idx(expected)) ||
        (OPCODE_has_offset(opcode) && WN_offset(actual) != WN_offset(expected)) ||
        (OPCODE_has_1ty(opcode) && WN_ty(actual) != WN_ty(expected)) ||
        (OPCODE_has_2ty(opcode) && WN_load_addr_ty(actual) != WN_load_addr_ty(expected)) ||
        (operation == OPR_INTCONST && WN_const_val(actual) != WN_const_val(expected)) ||
        (operation == OPR_ASM_STMT && WN_asm_flag(actual) != WN_asm_flag(expected)) ||
        (operation == OPR_ASM_INPUT && WN_asm_opnd_num(actual) != WN_asm_opnd_num(expected)) ||
        (operation == OPR_PRAGMA && (WN_pragma(actual) != WN_pragma(expected) ||
            WN_pragma_flags(actual) != WN_pragma_flags(expected) ||
            WN_pragma_arg1(actual) != WN_pragma_arg1(expected) ||
            WN_pragma_asm_copyout_preg(actual) != WN_pragma_asm_copyout_preg(expected) ||
            WN_pragma_asm_opnd_num(actual) != WN_pragma_asm_opnd_num(expected))) ||
        (operation == OPR_CALL && WN_call_flag(actual) != WN_call_flag(expected)) ||
        ((operation == OPR_LDID || operation == OPR_ILOAD || operation == OPR_ISTORE || operation == OPR_STID) &&
            WN_field_id(actual) != WN_field_id(expected))) return FALSE;
    if (operation == OPR_BLOCK) {
        WN *left = WN_first(actual), *right = WN_first(expected), *previous = NULL;
        while (left && right) {
            if (WN_prev(left) != previous || !VHO_DSL_wgmma_same(left, right, seen)) return FALSE;
            previous = left; left = WN_next(left); right = WN_next(right);
        }
        return !left && !right && WN_last(actual) == previous;
    }
    if (WN_kid_count(actual) != WN_kid_count(expected)) return FALSE;
    for (INT32 index = 0; index < WN_kid_count(actual); ++index)
        if (!VHO_DSL_wgmma_same(WN_kid(actual, index), WN_kid(expected, index), seen)) return FALSE;
    return TRUE;
}

/* A source-compatible SIMT body is also the active-scope/type proof. Preserve
 * it on every rejection; only publish a detached body after the postcheck. */
BOOL VHO_DSL_wgmma_materialize(const DSL_TYPED_SIMT_RECORD *record,
    const DSL_NUMERICAL_CONTRACT_RECORD *numerical, const VHO_DSL_WGMMA_CONTROL *control,
    const VHO_DSL_WGMMA_BINDING *binding, WN *simt_body, WN **body, FILE *diagnostic)
{
    if (!body || !VHO_DSL_wgmma_preflight(record, numerical, control, binding, diagnostic) ||
        !VHO_DSL_typed_simt_verify(record, numerical, &binding->simt, VHO_DSL_TYPED_SIMT_GRID, simt_body, diagnostic)) return FALSE;
    WN *candidate = VHO_DSL_wgmma_build(*record, *numerical, *control, *binding, NULL);
    if (!VHO_DSL_wgmma_verify(record, numerical, control, binding, candidate, diagnostic)) { WN_DELETE_Tree(candidate); return FALSE; }
    *body = candidate;
    return TRUE;
}

/* Rebuild the selected schedule in a scratch body using checked ASM identities;
 * table sizes and the borrowed actual body remain unchanged. */
BOOL VHO_DSL_wgmma_verify(const DSL_TYPED_SIMT_RECORD *record,
    const DSL_NUMERICAL_CONTRACT_RECORD *numerical, const VHO_DSL_WGMMA_CONTROL *control,
    const VHO_DSL_WGMMA_BINDING *binding, WN *body, FILE *diagnostic)
{
    if (!body || !VHO_DSL_wgmma_preflight(record, numerical, control, binding, diagnostic) ||
        WN_operator(body) != OPR_BLOCK || !WN_first(body) || WN_operator(WN_first(body)) != OPR_COMMENT ||
        strcmp(Index_To_Str(WN_GetComment(WN_first(body))),
            VHO_DSL_wgmma_identity(*record, *numerical, *control, !binding->fragment).c_str())) return FALSE;
    const BOOL registers = !binding->fragment;
    const BOOL tma = control->tma_slots != 0;
    const BOOL producer = control->producer_threads != 0;
    const UINT32 atom_n = control->atom_n ? control->atom_n : 64;
    const std::string group = VHO_DSL_wgmma_atom(numerical->input_format, registers,
        control->stage_k ? control->stage_k / 16 : 1, tma, atom_n);
    const std::string issue = VHO_DSL_wgmma_tma_issue_text(control->tile_m ? control->tile_m : 64,
        control->tile_n ? control->tile_n : 64);
    const char *tma_assembly[] = {VHO_DSL_wgmma_TMA_Init, issue.c_str(), issue.c_str(),
        VHO_DSL_wgmma_TMA_Wait, group.c_str(), VHO_DSL_wgmma_TMA_Finish};
    const char *cooperative_assembly[] = {"fence.proxy.async.shared::cta;", group.c_str()};
    const UINT32 tma_pointers[] = {3, 8, 8, 2, 2, 1};
    const std::string ring_init = producer ? VHO_DSL_wgmma_ring_lifetime_text(control->tma_slots, TRUE) : "";
    const std::string ring_finish = producer ? VHO_DSL_wgmma_ring_lifetime_text(control->tma_slots, FALSE) : "";
    const std::string release_wait = producer ? VHO_DSL_wgmma_release_wait_text() : "";
    const char *producer_assembly[] = {ring_init.c_str(), release_wait.c_str(), issue.c_str(),
        VHO_DSL_wgmma_TMA_Wait, group.c_str(), VHO_DSL_wgmma_TMA_Release, ring_finish.c_str()};
    const UINT32 producer_pointers[] = {4, 2, 8, 2, 2, 1, 2};
    const UINT32 schedule_count = producer ? 7 : tma ? 6 : 2;
    const UINT32 store_count = control->output_store_bits ?
        VHO_DSL_WGMMA_FRAGMENT_SIZE / VHO_DSL_wgmma_store_group(*control, *binding) : 0;
    std::vector<WN *> assembly; std::set<WN *> visited;
    if (!VHO_DSL_wgmma_collect(body, assembly, visited) || assembly.size() != schedule_count + store_count) return FALSE;
    for (UINT32 index = 0; index < assembly.size(); ++index) {
        WN *statement = assembly[index];
        const BOOL packed = index >= schedule_count;
        const UINT32 outputs = index == (tma ? 4 : 1) && registers ? atom_n / 2 : 0;
        const UINT32 inputs = packed ? 3 : producer ? producer_pointers[index] :
            tma ? tma_pointers[index] : !index ? 0 : registers ? 2 : 3;
        const char *recipe = packed ? VHO_DSL_wgmma_Packed_Store :
            (producer ? producer_assembly : tma ? tma_assembly : cooperative_assembly)[index];
        if (strcmp(WN_asm_string(statement), recipe) ||
            WN_asm_flag(statement) != (WN_ASM_VOLATILE | WN_ASM_CLOBBERS_MEM) ||
            WN_kid_count(statement) != 2 + inputs + outputs || WN_operator(WN_kid0(statement)) != OPR_BLOCK ||
            WN_operator(WN_kid1(statement)) != OPR_BLOCK || WN_first(WN_kid0(statement))) return FALSE;
        WN *output = WN_first(WN_asm_constraints(statement));
        for (UINT32 ordinal = 0; ordinal < outputs; ++ordinal) {
            if (!output || WN_operator(output) != OPR_PRAGMA || WN_pragma(output) != WN_PRAGMA_ASM_CONSTRAINT ||
                strcmp(WN_pragma_asm_constraint(output), "f")) return FALSE;
            output = WN_next(output);
        }
        if (output) return FALSE;
        for (UINT32 input = 0; input < inputs + outputs; ++input) {
            char tie[16];
            const char *constraint = packed ? VHO_DSL_wgmma_Packed_Inputs[input] : "l";
            if (input >= inputs) { snprintf(tie, sizeof(tie), "%u", input - inputs); constraint = tie; }
            if (WN_operator(WN_kid(statement, input + 2)) != OPR_ASM_INPUT ||
                strcmp(WN_asm_input_constraint(WN_kid(statement, input + 2)), constraint)) return FALSE;
        }
    }
    WN *expected = VHO_DSL_wgmma_build(*record, *numerical, *control, *binding, &assembly[0]);
    WN_INSERT_BlockFirst(expected, WN_COPY_Tree(WN_first(body)));
    std::set<WN *> seen; BOOL valid = VHO_DSL_wgmma_same(body, expected, seen);
    WN_DELETE_Tree(expected);
    return valid || VHO_DSL_wgmma_error(diagnostic, "changed body, access/protocol/fragment/guard or effects");
}

/* Counts name actual executed operations in the atom and loop, not scalar
 * stand-ins, predicted native instructions, timing or GPU certification. */
BOOL VHO_DSL_wgmma_print(FILE *file, const DSL_TYPED_SIMT_RECORD *record,
    const DSL_NUMERICAL_CONTRACT_RECORD *numerical, const VHO_DSL_WGMMA_CONTROL *control,
    const VHO_DSL_WGMMA_BINDING *binding, WN *body)
{
    if (!file || !VHO_DSL_wgmma_verify(record, numerical, control, binding, body, NULL)) return FALSE;
    fprintf(file, "# What it summarizes: MMA4-H explicit fully-waited WGMMA lowering; default SIMT, native GPU/timing unknown.\n");
    const BOOL registers = !binding->fragment;
    const UINT32 transfers = registers ? 0 : VHO_DSL_WGMMA_FRAGMENT_SIZE;
    fprintf(file, "AI_WGMMA 1 CONTRACT %s\n", VHO_DSL_wgmma_identity(*record, *numerical, *control, registers).c_str());
    const UINT32 stage_k = control->stage_k ? control->stage_k : 16;
    const UINT32 tile_m = control->tile_m ? control->tile_m : 64;
    const UINT32 tile_n = control->tile_n ? control->tile_n : 64;
    fprintf(file, "AI_WGMMA 1 ACTION atom=m64n%uk16 iterations=%u cta_tiles=%llu proxy=%u barriers=%u register_fence=1 mma=%u commit=1 wait_zero=1 fragment_loads=%u fragment_stores=%u default=SIMT timing=unknown\n",
        control->atom_n ? control->atom_n : 64, record->problem_k / stage_k,
        (unsigned long long)(record->problem_m / tile_m) * (record->problem_n / tile_n),
        control->tma_slots ? 0 : 1, control->producer_threads ? 0 : control->tma_slots ? 1 : 2,
        stage_k / 16, transfers, transfers);
    return !ferror(file);
}

/* Check the existing FP32-output pipeline variant and its distinct TMA
 * storage without relaxing MMA4 acceptance, ownership or scope rules. */
static BOOL VHO_DSL_pipeline_preflight(const DSL_TYPED_SIMT_RECORD *record,
    const DSL_NUMERICAL_CONTRACT_RECORD *numerical, const VHO_DSL_WGMMA_PIPELINE_CONTROL *control,
    const VHO_DSL_WGMMA_PIPELINE_BINDING *binding, FILE *diagnostic)
{
    if (!control || !binding || !numerical || numerical->output_format != DSL_ACC_FORMAT_F32 ||
        control->reserved || control->outstanding_groups != 2 ||
        (control->delivery != VHO_DSL_WGMMA_COOPERATIVE && control->delivery != VHO_DSL_WGMMA_TMA_BULK) ||
        !VHO_DSL_wgmma_preflight(record, numerical, &control->compute, &binding->compute, diagnostic, 2)) return FALSE;
    if (control->delivery == VHO_DSL_WGMMA_COOPERATIVE)
        return !binding->raw_a && !binding->raw_b && !binding->ready;
    if (control->compute.ptx < 806 || control->compute.toolkit < 12080 ||
        control->compute.shared_limit_bytes < 16400 ||
        !VHO_DSL_wgmma_array(binding->raw_a, MTYPE_U2, 2048, TRUE) ||
        !VHO_DSL_wgmma_array(binding->raw_b, MTYPE_U2, 2048, TRUE) ||
        !VHO_DSL_wgmma_array(binding->ready, MTYPE_U8, 2, TRUE)) return FALSE;
    ST *extra[] = {binding->raw_a, binding->raw_b, binding->ready};
    ST *existing[] = {binding->compute.shared_a, binding->compute.shared_b, binding->compute.fragment};
    for (UINT32 index = 0; index < 3; ++index) {
        if (&St_Table[ST_st_idx(extra[index])] != extra[index]) return FALSE;
        for (UINT32 other = 0; other < 3; ++other)
            if (extra[index] == existing[other] || (other != index && extra[index] == extra[other])) return FALSE;
    }
    return TRUE;
}

/* Keep both dependent accumulator updates inside one effectful carrier.
 * At most two committed groups exist; neither fragment nor operands escape
 * until wait zero, including the one-atom final partial batch. */
static std::string VHO_DSL_pipeline_atom(UINT32 format)
{
    std::string atom = VHO_DSL_wgmma_atom(format);
    size_t issue = atom.find("wgmma.mma_async"), wait = atom.find("wgmma.wait_group");
    std::string second = atom.substr(issue, wait - issue);
    atom.insert(wait, "add.u64 desc_a, desc_a, 128;\nadd.u64 desc_b, desc_b, 128;\n" + second);
    return atom;
}

/* One elected issuer initializes a fresh completed-phase barrier and issues
 * aligned row copies. Raw row-major staging is separate from MMA packing;
 * bulk TMA does not pretend to provide tensor-map transpose semantics. */
static std::string VHO_DSL_pipeline_tma_issue(const DSL_TYPED_SIMT_RECORD &record)
{
    std::string text = "{\n.reg .b32 raw_a, raw_b, ready, dst;\n.reg .b64 src;\n";
    text += "cvta.to.shared.u64 src, %0;\ncvt.u32.u64 raw_a, src;\n";
    text += "cvta.to.shared.u64 src, %1;\ncvt.u32.u64 raw_b, src;\n";
    text += "cvta.to.shared.u64 src, %4;\ncvt.u32.u64 ready, src;\n";
    text += "mbarrier.init.shared::cta.b64 [ready], 1;\nfence.proxy.async.shared::cta;\n";
    text += "mbarrier.arrive.expect_tx.shared::cta.b64 _, [ready], 4096;\n";
    char line[256];
    for (UINT32 row = 0; row < 64; ++row) {
        snprintf(line, sizeof(line), "add.u32 dst, raw_a, %u;\nadd.u64 src, %%2, %llu;\ncp.async.bulk.shared::cta.global.mbarrier::complete_tx::bytes [dst], [src], 32, [ready];\n",
            row * 32, (unsigned long long)row * record.problem_k * 2); text += line;
    }
    for (UINT32 row = 0; row < 16; ++row) {
        snprintf(line, sizeof(line), "add.u32 dst, raw_b, %u;\nadd.u64 src, %%3, %llu;\ncp.async.bulk.shared::cta.global.mbarrier::complete_tx::bytes [dst], [src], 128, [ready];\n",
            row * 128, (unsigned long long)row * record.problem_n * 2); text += line;
    }
    return text + "}";
}

/* Only the issuing thread polls phase zero and invalidates the now-complete
 * barrier. The following CTA join publishes readiness, not MMA completion. */
static const char *VHO_DSL_pipeline_tma_wait()
{
    return "{\n.reg .b64 address;\n.reg .b32 ready;\n.reg .pred complete;\n"
        "cvta.to.shared.u64 address, %0;\ncvt.u32.u64 ready, address;\n"
        "ready_loop:\nmbarrier.try_wait.parity.acquire.cta.shared::cta.b64 complete, [ready], 0;\n"
        "@!complete bra ready_loop;\nmbarrier.inval.shared::cta.b64 [ready];\n}";
}

/* Reuse the existing assembly constructor and preserve each actual seed's
 * symbol identity in scratch verification. A malformed seed yields a tree
 * mismatch rather than allocating symbols or trusting an action annotation. */
static WN *VHO_DSL_pipeline_assembly(const char *text, WN **arguments, UINT32 count,
    std::vector<WN *> *seeds, UINT32 *cursor, SRCPOS source)
{
    WN *seed = seeds && *cursor < seeds->size() ? (*seeds)[*cursor] : NULL;
    ++*cursor;
    if (seeds && !seed) return WN_CreateBlock();
    WN *statement = VHO_DSL_wgmma_assembly(text, arguments, count, seed, source);
    return statement ? statement : WN_CreateBlock();
}

/* Give a slot its own generation within a batch. The uniform odd-tail test
 * excludes nonexistent copies, barriers, descriptors and compute groups. */
static WN *VHO_DSL_pipeline_slot(WN *statement, UINT32 slot, const DSL_TYPED_SIMT_RECORD &record,
    const VHO_DSL_WGMMA_BINDING &binding)
{
    if (!slot) return statement;
    WN *work = WN_CreateBlock(); WN_INSERT_BlockLast(work, statement);
    return WN_CreateIf(WN_LT(MTYPE_I8, WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(binding.base),
        VHO_DSL_wgmma_int(16)), VHO_DSL_wgmma_int(record.problem_k)), work, WN_CreateBlock());
}

/* Construct the bounded batch pipeline in WHIRL, retaining MMA4 geometry and
 * epilogue. Reuse before overwrite is joined only after actual MMA wait zero.
 * Scratch mode uses borrowed ASM symbols and never interns table records. */
static WN *VHO_DSL_pipeline_build(const DSL_TYPED_SIMT_RECORD &record,
    const DSL_NUMERICAL_CONTRACT_RECORD &numerical, const VHO_DSL_WGMMA_PIPELINE_CONTROL &control,
    const VHO_DSL_WGMMA_PIPELINE_BINDING &pipeline, std::vector<WN *> *seeds)
{
    const VHO_DSL_WGMMA_BINDING &binding = pipeline.compute;
    WN *base_seeds[2] = {NULL, NULL};
    if (seeds) for (UINT32 index = 0; index < seeds->size(); ++index) {
        if (!strcmp(WN_asm_string((*seeds)[index]), "fence.proxy.async.shared::cta;")) base_seeds[0] = (*seeds)[index];
        if (!strcmp(WN_asm_string((*seeds)[index]), VHO_DSL_wgmma_atom(numerical.input_format).c_str())) base_seeds[1] = (*seeds)[index];
    }
    if (seeds && (!base_seeds[0] || !base_seeds[1])) return NULL;
    WN *body = VHO_DSL_wgmma_build(record, numerical, control.compute, binding, seeds ? base_seeds : NULL);
    if (!seeds) {
        WN *annotation = WN_first(body); WN_EXTRACT_FromBlock(body, annotation); WN_DELETE_Tree(annotation);
    }
    WN *guard = WN_first(body), *work = WN_then(guard);
    ST *inputs[] = {binding.simt.input_a, binding.simt.input_b};
    for (UINT32 index = 0; index < 2; ++index)
        WN_if_test(guard) = WN_CAND(WN_if_test(guard), WN_EQ(Pointer_Mtype,
            WN_Band(Pointer_Mtype, VHO_DSL_wgmma_load(inputs[index]), WN_Intconst(Pointer_Mtype, 15)), WN_Intconst(Pointer_Mtype, 0)));
    WN *old_loop = WN_next(WN_next(WN_first(work)));
    WN *step = WN_CreateBlock(); UINT32 cursor = 0;
    const BOOL tma = control.delivery == VHO_DSL_WGMMA_TMA_BULK;
    if (tma) {
        WN *issuer = WN_CreateBlock();
        for (UINT32 slot = 0; slot < 2; ++slot) {
            WN *a_index = WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 1),
                VHO_DSL_wgmma_int((INT64)64 * record.problem_k)), WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(binding.base), VHO_DSL_wgmma_int(slot * 16)));
            WN *b_index = WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8,
                WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(binding.base), VHO_DSL_wgmma_int(slot * 16)), VHO_DSL_wgmma_int(record.problem_n)),
                WN_Mpy(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 0), VHO_DSL_wgmma_int(64)));
            WN *arguments[] = {VHO_DSL_wgmma_address(pipeline.raw_a, VHO_DSL_wgmma_int(slot * 1024), 2),
                VHO_DSL_wgmma_address(pipeline.raw_b, VHO_DSL_wgmma_int(slot * 1024), 2),
                VHO_DSL_wgmma_address(inputs[0], a_index, 2), VHO_DSL_wgmma_address(inputs[1], b_index, 2),
                VHO_DSL_wgmma_address(pipeline.ready, VHO_DSL_wgmma_int(slot), 8)};
            WN_INSERT_BlockLast(issuer, VHO_DSL_pipeline_slot(VHO_DSL_pipeline_assembly(
                VHO_DSL_pipeline_tma_issue(record).c_str(), arguments, 5, seeds, &cursor, binding.simt.source_position), slot, record, binding));
        }
        for (UINT32 slot = 0; slot < 2; ++slot) {
            WN *arguments[] = {VHO_DSL_wgmma_address(pipeline.ready, VHO_DSL_wgmma_int(slot), 8)};
            WN_INSERT_BlockLast(issuer, VHO_DSL_pipeline_slot(VHO_DSL_pipeline_assembly(VHO_DSL_pipeline_tma_wait(),
                arguments, 1, seeds, &cursor, binding.simt.source_position), slot, record, binding));
        }
        WN_INSERT_BlockLast(step, WN_CreateIf(WN_EQ(MTYPE_I8, VHO_DSL_wgmma_load(binding.tid), VHO_DSL_wgmma_int(0)), issuer, WN_CreateBlock()));
        WN_INSERT_BlockLast(step, WN_Call(MTYPE_V, MTYPE_V, 0, ST_st_idx(binding.barrier)));
    }
    for (UINT32 slot = 0; slot < 2; ++slot) {
        WN *copy = WN_CreateBlock();
        WN_INSERT_BlockLast(copy, VHO_DSL_wgmma_store(binding.row, WN_Div(MTYPE_I8, VHO_DSL_wgmma_load(binding.copy), VHO_DSL_wgmma_int(16))));
        WN_INSERT_BlockLast(copy, VHO_DSL_wgmma_store(binding.column, WN_Binary(OPR_REM, MTYPE_I8, VHO_DSL_wgmma_load(binding.copy), VHO_DSL_wgmma_int(16))));
        WN *a_index = WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8,
            WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 1), VHO_DSL_wgmma_int(64)),
                VHO_DSL_wgmma_load(binding.row)), VHO_DSL_wgmma_int(record.problem_k)),
            WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(binding.base), WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(binding.column), VHO_DSL_wgmma_int(slot * 16))));
        WN *b_index = WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8,
            WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(binding.base), WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(binding.column), VHO_DSL_wgmma_int(slot * 16))), VHO_DSL_wgmma_int(record.problem_n)),
            WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8, VHO_DSL_wgmma_dim(binding.simt.block_idx, 0), VHO_DSL_wgmma_int(64)), VHO_DSL_wgmma_load(binding.row)));
        WN *indices[] = {a_index, b_index}; ST *shared[] = {binding.shared_a, binding.shared_b}; ST *raw[] = {pipeline.raw_a, pipeline.raw_b};
        for (UINT32 index = 0; index < 2; ++index) {
            WN *source_index = indices[index];
            if (tma) {
                WN_DELETE_Tree(source_index);
                source_index = index ? WN_Add(MTYPE_I8, WN_Mpy(MTYPE_I8, VHO_DSL_wgmma_load(binding.column), VHO_DSL_wgmma_int(64)), VHO_DSL_wgmma_load(binding.row)) : VHO_DSL_wgmma_load(binding.copy);
                source_index = WN_Add(MTYPE_I8, source_index, VHO_DSL_wgmma_int(slot * 1024));
            }
            WN_INSERT_BlockLast(copy, WN_Istore(MTYPE_U2, 0, Make_Pointer_Type(MTYPE_To_TY(MTYPE_U2)),
                VHO_DSL_wgmma_address(shared[index], WN_Add(MTYPE_I8, VHO_DSL_wgmma_pack(binding.row, binding.column), VHO_DSL_wgmma_int(slot * 1024)), 2),
                WN_Iload(MTYPE_U2, 0, MTYPE_To_TY(MTYPE_U2), VHO_DSL_wgmma_address(tma ? raw[index] : inputs[index], source_index, 2))));
        }
        WN_INSERT_BlockLast(step, VHO_DSL_pipeline_slot(VHO_DSL_wgmma_loop(binding.copy,
            VHO_DSL_wgmma_load(binding.tid), 1024, 128, copy), slot, record, binding));
    }
    WN_INSERT_BlockLast(step, VHO_DSL_pipeline_assembly("fence.proxy.async.shared::cta;", NULL, 0, seeds, &cursor, binding.simt.source_position));
    WN_INSERT_BlockLast(step, WN_Call(MTYPE_V, MTYPE_V, 0, ST_st_idx(binding.barrier)));
    WN *two = WN_CreateBlock(), *one = WN_CreateBlock();
    for (UINT32 branch = 0; branch < 2; ++branch) {
        WN *arguments[] = {WN_Lda(Pointer_Mtype, 0, binding.fragment, 0), WN_Lda(Pointer_Mtype, 0, binding.shared_a, 0), WN_Lda(Pointer_Mtype, 0, binding.shared_b, 0)};
        WN_INSERT_BlockLast(branch ? one : two, VHO_DSL_pipeline_assembly((branch ? VHO_DSL_wgmma_atom(numerical.input_format) :
            VHO_DSL_pipeline_atom(numerical.input_format)).c_str(), arguments, 3, seeds, &cursor, binding.simt.source_position));
    }
    WN_INSERT_BlockLast(step, WN_CreateIf(WN_LT(MTYPE_I8, WN_Add(MTYPE_I8, VHO_DSL_wgmma_load(binding.base),
        VHO_DSL_wgmma_int(16)), VHO_DSL_wgmma_int(record.problem_k)), two, one));
    WN_INSERT_BlockLast(step, WN_Call(MTYPE_V, MTYPE_V, 0, ST_st_idx(binding.barrier)));
    WN_INSERT_BlockBefore(work, old_loop, VHO_DSL_wgmma_loop(binding.base, VHO_DSL_wgmma_int(0), record.problem_k, 32, step));
    WN_EXTRACT_FromBlock(work, old_loop); WN_DELETE_Tree(old_loop);
    VHO_DSL_wgmma_source(body, binding.simt.source_position);
    return body;
}

/* Bind the independent pipeline recipe to its exact source/numerical identity;
 * inspection is never used as a substitute for checking executable operations. */
static std::string VHO_DSL_pipeline_identity(const DSL_TYPED_SIMT_RECORD &record,
    const DSL_NUMERICAL_CONTRACT_RECORD &numerical, const VHO_DSL_WGMMA_PIPELINE_CONTROL &control, SRCPOS source)
{
    char suffix[128];
    USRCPOS position; USRCPOS_srcpos(position) = source;
    snprintf(suffix, sizeof(suffix), " delivery=%u slots=2 groups=2 shared=%u source_line=%u", control.delivery,
        control.delivery == VHO_DSL_WGMMA_TMA_BULK ? 16400 : 8192, USRCPOS_linenum(position));
    std::string identity = VHO_DSL_wgmma_identity(record, numerical, control.compute);
    identity.replace(0, strlen("MMA4_H_V1"), "MMA5_H_V1");
    identity.replace(identity.find("smem=4096"), strlen("smem=4096"),
        control.delivery == VHO_DSL_WGMMA_TMA_BULK ? "smem=16400" : "smem=8192");
    return identity + suffix;
}

/* Preflight all borrowed state, construct a detached tree, postcheck, then
 * publish once. Rejections leave both the caller output and SIMT tree intact. */
BOOL VHO_DSL_wgmma_pipeline_materialize(const DSL_TYPED_SIMT_RECORD *record,
    const DSL_NUMERICAL_CONTRACT_RECORD *numerical, const VHO_DSL_WGMMA_PIPELINE_CONTROL *control,
    const VHO_DSL_WGMMA_PIPELINE_BINDING *binding, WN *simt_body, WN **body, FILE *diagnostic)
{
    if (!body || !VHO_DSL_pipeline_preflight(record, numerical, control, binding, diagnostic) ||
        !VHO_DSL_typed_simt_verify(record, numerical, &binding->compute.simt, VHO_DSL_TYPED_SIMT_GRID, simt_body, diagnostic)) return FALSE;
    WN *candidate = VHO_DSL_pipeline_build(*record, *numerical, *control, *binding, NULL);
    WN *annotation = WN_CreateComment(VHO_DSL_pipeline_identity(*record, *numerical, *control, binding->compute.simt.source_position).c_str());
    Set_ST_Srcpos(*WN_st(annotation), binding->compute.simt.source_position);
    WN_Set_Linenum(annotation, binding->compute.simt.source_position); WN_INSERT_BlockFirst(candidate, annotation);
    if (!VHO_DSL_wgmma_pipeline_verify(record, numerical, control, binding, candidate, diagnostic)) { WN_DELETE_Tree(candidate); return FALSE; }
    *body = candidate;
    return TRUE;
}

/* Validate real ASM operands/effects before scratch construction, compare every
 * tree edge, and reject shared children and stale source generations. */
BOOL VHO_DSL_wgmma_pipeline_verify(const DSL_TYPED_SIMT_RECORD *record,
    const DSL_NUMERICAL_CONTRACT_RECORD *numerical, const VHO_DSL_WGMMA_PIPELINE_CONTROL *control,
    const VHO_DSL_WGMMA_PIPELINE_BINDING *binding, WN *body, FILE *diagnostic)
{
    if (!body || !VHO_DSL_pipeline_preflight(record, numerical, control, binding, diagnostic) ||
        WN_operator(body) != OPR_BLOCK || !WN_first(body) || WN_operator(WN_first(body)) != OPR_COMMENT ||
        strcmp(Index_To_Str(WN_GetComment(WN_first(body))), VHO_DSL_pipeline_identity(*record, *numerical, *control, binding->compute.simt.source_position).c_str())) return FALSE;
    std::vector<WN *> assembly; std::set<WN *> visited;
    if (!VHO_DSL_wgmma_collect(body, assembly, visited) || assembly.size() != (control->delivery == VHO_DSL_WGMMA_TMA_BULK ? 7 : 3)) return FALSE;
    for (UINT32 index = 0; index < assembly.size(); ++index) {
        WN *statement = assembly[index];
        if (WN_asm_flag(statement) != (WN_ASM_VOLATILE | WN_ASM_CLOBBERS_MEM) || WN_kid_count(statement) < 2 ||
            WN_operator(WN_kid0(statement)) != OPR_BLOCK || WN_operator(WN_kid1(statement)) != OPR_BLOCK ||
            WN_first(WN_kid0(statement)) || WN_first(WN_kid1(statement))) return FALSE;
        for (INT32 kid = 2; kid < WN_kid_count(statement); ++kid)
            if (WN_operator(WN_kid(statement, kid)) != OPR_ASM_INPUT || strcmp(WN_asm_input_constraint(WN_kid(statement, kid)), "l")) return FALSE;
    }
    WN *expected = VHO_DSL_pipeline_build(*record, *numerical, *control, *binding, &assembly);
    if (!expected) return FALSE;
    WN_INSERT_BlockFirst(expected, WN_COPY_Tree(WN_first(body)));
    std::set<WN *> seen; BOOL valid = VHO_DSL_wgmma_same(body, expected, seen);
    WN_DELETE_Tree(expected); return valid;
}

/* Inspection names actual finite groups and separate ready/done/reuse joins;
 * no elapsed time, GPU accuracy or automatic selection is inferred. */
BOOL VHO_DSL_wgmma_pipeline_print(FILE *file, const DSL_TYPED_SIMT_RECORD *record,
    const DSL_NUMERICAL_CONTRACT_RECORD *numerical, const VHO_DSL_WGMMA_PIPELINE_CONTROL *control,
    const VHO_DSL_WGMMA_PIPELINE_BINDING *binding, WN *body)
{
    if (!file || !VHO_DSL_wgmma_pipeline_verify(record, numerical, control, binding, body, NULL)) return FALSE;
    fprintf(file, "# What it summarizes: MMA5-H bounded two-slot batches; TMA ready is not MMA done; default SIMT and timing unknown.\n");
    fprintf(file, "AI_WGMMA_PIPELINE 1 CONTRACT %s\n", VHO_DSL_pipeline_identity(*record, *numerical, *control, binding->compute.simt.source_position).c_str());
    USRCPOS position; USRCPOS_srcpos(position) = binding->compute.simt.source_position;
    fprintf(file, "AI_WGMMA_PIPELINE 1 ACTION batches=%u atoms=%u slots=2 max_groups=2 tail_groups=%u delivery=%u ready_join=%u mma_done=wait_zero reuse=CTA_after_MMA_done accumulator_read=after_wait default=SIMT timing=unknown source_line=%u\n",
        (record->problem_k / 16 + 1) / 2, record->problem_k / 16, record->problem_k / 16 % 2 ? 1 : 2,
        control->delivery, control->delivery == VHO_DSL_WGMMA_TMA_BULK, USRCPOS_linenum(position));
    return !ferror(file);
}
