/* Copyright (C) 2026 Open64 Project */

/* Explicit offline driver for the DRR1-B same-PU query on retained images.
 * Establish ordinary reader/target/scope/pool lifetime and report every actual
 * managed boundary. No producer, IR, legacy row or disposition is repaired.
 * Optional entry mode checks DRR1-C admission on each selected PU without
 * changing the existing B query mode or inferring profiles from legacy code.
 * Optional cache mode reports DRR1-D state/value/grant preflight; missing
 * declarations in retained producers remain unsupported. Designs:
 * doc/AI-COMPILER-DSL-REGION-DRR1-B.md, doc/AI-COMPILER-DSL-REGION-DRR1-C.md
 * and doc/AI-COMPILER-DSL-REGION-DRR1-D.md. */
#include <stdio.h>
#include <string.h>
#include "defs.h"
#include "config.h"
#include "config_targ_opt.h"
#include "controls.h"
#include "dsl_executable_interface.h"
#include "dsl_entry_admission.h"
#include "dsl_cache_access.h"
#include "dsl_region.h"
#include "err_host.tab"
#include "errors.h"
#include "erglob.h"
#include "glob.h"
#include "ir_bread.h"
#include "ir_reader.h"
#include "mempool.h"
#include "symtab.h"
#include "wn.h"

BOOL Run_vsaopt = FALSE;
INT8 Debug_Level = 0;

/* This isolated reader publishes no compiler output needing signal cleanup. */
void Signal_Cleanup(INT) {}

/* Native diagnostics have no host-specific parameter expansion here. */
const char *Host_Format_Parm(INT, MEM_PTR) { return ""; }

/* Report derived source/physical facts only when the query produced them. */
static void
DSL_if_audit_facts(const DSL_EXECUTABLE_INTERFACE &facts)
{
    const DSL_INTERFACE_FACT *arrays[3] = {facts.inputs, facts.results, facts.escapes};
    UINT32 sizes[3] = {facts.input_count, facts.result_count, facts.escape_count};
    for (UINT32 kind = 0; kind < 3; ++kind)
        for (UINT32 i = 0; i < sizes[kind]; ++i) {
            const DSL_INTERFACE_FACT &fact = arrays[kind][i];
            printf("FACT kind=%u ordinal=%u st=%u physical=%u channel=%u ty=%u value=%u flags=%u source_ordinal=%u\n",
                kind, fact.ordinal, (UINT32)fact.st, (UINT32)fact.physical_st,
                (UINT32)fact.interface_st, (UINT32)fact.ty, fact.value_id, fact.flags, fact.source_ordinal);
        }
}

/* Walk only this driver's active body to enumerate legacy comparison targets.
 * The production derivation remains independently responsible for all facts. */
static void
DSL_if_audit_regions(PU_Info *pu, WN *wn, MEM_POOL *pool, UINT32 *count)
{
    if (wn == NULL) return;
    if (WN_operator(wn) == OPR_REGION) {
        if (DSL_Region_Is_Managed_WN(pu, wn)) {
            DSL_EXECUTABLE_INTERFACE facts = {};
            DSL_INTERFACE_STATUS status = DSL_executable_interface_compare_legacy
                (pu, wn, pool, 1000000, &facts, stderr);
            printf("REGION pu=%u index=%u status=%u derived=%u inputs=%u results=%u escapes=%u\n",
                (UINT32)PU_Info_proc_sym(pu), ++*count, (UINT32)status,
                facts.owner != 0, facts.input_count, facts.result_count, facts.escape_count);
            DSL_if_audit_facts(facts);
        }
        DSL_if_audit_regions(pu, WN_region_body(wn), pool, count);
    } else if (WN_operator(wn) == OPR_BLOCK) {
        for (WN *statement = WN_first(wn); statement != NULL; statement = WN_next(statement))
            DSL_if_audit_regions(pu, statement, pool, count);
    }
}

/* Read a matching-target artifact without generation or modification. Exit
 * zero means audit execution completed, not that every reported proof matched;
 * the companion runner must check the explicit disposition oracle. Optional
 * entry/cache modes invoke their selected-PU services, never the legacy
 * comparison or a producer/region-derived permission. */
int
main(int argc, char **argv)
{
    if (argc != 2 && (argc != 3 || (strcmp(argv[2], "entry") != 0 && strcmp(argv[2], "cache") != 0))) return 2;
    const BOOL entry_mode = argc == 3 && strcmp(argv[2], "entry") == 0;
    const BOOL cache_mode = argc == 3 && strcmp(argv[2], "cache") == 0;
    setvbuf(stdout, NULL, _IOLBF, 0);
    MEM_Initialize(); Set_Error_Tables(Phases, host_errlist); Init_Error_Handler(10);
    Set_Error_File(NULL); Set_Error_Line(ERROR_LINE_UNKNOWN);
    Preconfigure(); Init_Controls_Tbl();
#ifdef TARG_RISCV64
    static char abi[] = "lp64d", isa[] = "rv64gc";
    ABI_Name = abi; ISA_Name = isa;
#else
    static char abi[] = "n64";
    ABI_Name = abi;
#endif
#ifdef TARG_X8664
    puts("AUDIT TARGET x8664 frontend-n64");
#elif defined(TARG_MIPS)
    puts("AUDIT TARGET mips n64");
#elif defined(TARG_RISCV64)
    puts("AUDIT TARGET riscv64 lp64d");
#else
    puts("AUDIT TARGET unqualified");
#endif
    Configure(); IR_reader_init();
    if (Open_Input_Info(argv[1]) == NULL) return 1;
    Initialize_Symbol_Tables(FALSE); New_Scope(GLOBAL_SYMTAB, Malloc_Mem_Pool, FALSE);
    PU_Info *program = Read_Global_Info(NULL);
    if (program == NULL) return 1;
    Initialize_Special_Global_Symbols();
    MEM_POOL facts_pool;
    MEM_POOL_Initialize(&facts_pool, "executable interface corpus facts", TRUE);
    MEM_POOL_Push(&facts_pool);
    UINT32 pu_count = 0, region_count = 0;
    for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
        if (PU_Info_child(pu) != NULL) return 1;
        WN_Mem_Push(); MEM_POOL_Push(MEM_pu_nz_pool_ptr); MEM_POOL_Push(MEM_pu_pool_ptr);
        Read_Local_Info(MEM_pu_nz_pool_ptr, pu);
        Current_PU_Info = pu; Current_pu = &PU_Info_pu(pu); Current_Map_Tab = PU_Info_maptab(pu);
        if (cache_mode) {
            VHO_DSL_CACHE_ACCESS_RESULT facts = {};
            DSL_INTERFACE_STATUS status = VHO_DSL_cache_access_check(pu, &facts_pool, 1000000, &facts, stderr);
            printf("CACHE owner=%u index=%u status=%u bindings=%u reads=%u effects=%u\n",
                (UINT32)PU_Info_proc_sym(pu), ++pu_count, (UINT32)status,
                facts.binding_count, facts.read_count, facts.effect_count);
        } else if (entry_mode) {
            DSL_INTERFACE_STATUS status = VHO_DSL_entry_admit(pu, stderr);
            printf("ENTRY owner=%u index=%u status=%u\n",
                (UINT32)PU_Info_proc_sym(pu), ++pu_count, (UINT32)status);
        } else {
            DSL_EXECUTABLE_INTERFACE facts = {};
            DSL_INTERFACE_STATUS status = DSL_executable_interface_derive
                (pu, WN_func_body(PU_Info_tree_ptr(pu)), &facts_pool, 1000000, &facts, stderr);
            printf("PU owner=%u index=%u status=%u derived=%u inputs=%u results=%u escapes=%u\n",
                (UINT32)PU_Info_proc_sym(pu), ++pu_count, (UINT32)status, facts.owner != 0,
                facts.input_count, facts.result_count, facts.escape_count);
            DSL_if_audit_facts(facts);
            DSL_if_audit_regions(pu, WN_func_body(PU_Info_tree_ptr(pu)), &facts_pool, &region_count);
        }
        DSL_Region_Discard_PU_Store(pu); Free_Local_Info(pu);
        MEM_POOL_Pop(MEM_pu_pool_ptr); MEM_POOL_Pop(MEM_pu_nz_pool_ptr); WN_Mem_Pop();
    }
    MEM_POOL_Pop(&facts_pool); MEM_POOL_Delete(&facts_pool); Free_Input_Info();
    printf("AUDIT COMPLETE pus=%u regions=%u\n", pu_count, region_count);
    return 0;
}
