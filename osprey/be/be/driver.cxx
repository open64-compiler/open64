/*
 *  Copyright (C) 2019-2022 Xcalibyte (Shenzhen) Limited.
 */

/* 
 * Copyright (C) 2010, Hewlett-Packard Development Company, L.P. All Rights Reserved.
 */

/*
 * Copyright (C) 2008-2011 Advanced Micro Devices, Inc.  All Rights Reserved.
 */

/*
 * Copyright 2003, 2004, 2005, 2006 PathScale, Inc.  All Rights Reserved.
 */

/*

  Copyright (C) 2000, 2001 Silicon Graphics, Inc.  All Rights Reserved.

  This program is free software; you can redistribute it and/or modify it
  under the terms of version 2 of the GNU General Public License as
  published by the Free Software Foundation.

  This program is distributed in the hope that it would be useful, but
  WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  

  Further, this software is distributed without any warranty that it is
  free of the rightful claim of any third person regarding infringement 
  or the like.  Any license provided herein, whether implied or 
  otherwise, applies only to this software file.  Patent licenses, if 
  any, provided herein do not apply to combinations of this program with 
  other software, or any other product whatsoever.  

  You should have received a copy of the GNU General Public License along
  with this program; if not, write the Free Software Foundation, Inc., 59
  Temple Place - Suite 330, Boston MA 02111-1307, USA.

  Contact information:  Silicon Graphics, Inc., 1600 Amphitheatre Pky,
  Mountain View, CA 94043, or:

  http://www.sgi.com

  For further information regarding this notice, see:

  http://oss.sgi.com/projects/GenInfo/NoticeExplan

*/


/* ====================================================================
 * ====================================================================
 *
 * Module: driver.cxx
 * $Source: /scratch/mee/2.4-65/kpro64-pending/be/be/SCCS/s.driver.cxx $
 *
 * Revision history:
 *  13-Feb-95 - Original Version
 *
 * Description:
 *  Main driver for the entire backend.
 *
 * ====================================================================
 * ====================================================================
 */

/* LN4's opt-in request checkpoint owns PU lifetimes here, not in WOPT.
 * Design: doc/AI-COMPILER-LAYERNORM-DRIVER-REQUEST-v0.1.md. */
#include <sys/types.h>
#include "../../common/ir_image/dsl_image_service.h"
#include "../com/dsl_pu_interface_verify.h"
#include "../com/dsl_program_interface.h"
#include "../com/dsl_external_tensor.h"
#if ! defined(BUILD_OS_DARWIN)
#include <elf.h>		    /* for wn.h */
#endif /* ! defined(BUILD_OS_DARWIN) */
#include <cmplrs/rcodes.h>
#include <dirent.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <string>
#include <vector>
#include <unistd.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <fcntl.h>
#include <errno.h>
#ifndef __MINGW32__
#include <libgen.h>
#endif

#include "defs.h"
#if !defined(SHARED_BUILD)
#define load_so(a,b,c)
#else
#include "dso.h"		    /* for load_so() */
#endif
#include "errors.h"		    /* Set_Error_Tables(), etc. */
#include "err_host.tab"		    /* load all the error messages */
#include "erglob.h"		    /* for EC_ errmsg */
#include "erauxdesc.h"		    /* for BE error messages */
#include "mempool.h"		    /* for MEM_Initialze()  */
#include "phase.h"		    /* for PHASE_CG */
#include "be_util.h"                /* for Reset_Current_PU_Count(), etc */
#include "wn.h"			    /* for WN */
#include "driver_util.h"	    /* for Process_Command_Line() */
#include "timing.h"		    /* for Reset_Timer(), etc. */
#include "glob.h"		    /* for Show_Progress */
#include "stab.h"            /* for ir_bread.h */
#ifdef TARG_RISCV64
#include "targ_sim.h"
#ifdef TARG_RISCV64
#include "atomic_rmw.h"
#endif
#endif
#include "pu_info.h"		    /* for PU_Info */
#include "ir_bread.h"		    /* for Read_Global_Info() */
#include "ir_bwrite.h"		    /* for Write_Global_Info(), etc. */
#include "dwarf_DST_mem.h"          /* for an independent device-image DST */
#include "config.h"		    /* for LNO_Path, etc. */
#include "config_opt.h"             /* for Instrumentation_Enabled */
#include "config_list.h"	    /* for List_Enabled, etc. */
#include "config_clist.h"        /* for CLIST_cuda */
#include "config_dsl.h"          /* for the AI trace control */
#include "dsl_memory_hierarchy.h" /* exact H1a device/ISA admission */
#include "dsl_gpu_plan.h"
#include "dsl_movement_cost.h"
#include "dsl_gpu_profile.h"      /* sealed driver-owned H1b context */
#include "normalization_driver.h"
#include "quantized_driver.h"
#include "../lno/dsl_q1_preopt.h"
#include "opt_dsl_normalization_request.h"

#if defined(SHARED_BUILD) && !defined(BUILD_FAST_BIN) && \
    (defined(__linux__) || defined(BUILD_OS_DARWIN) || defined(__CYGWIN__) || defined(__MINGW32__))
extern const WOPT_DSL_NORMALIZATION_DRIVER_API *WOPT_DSL_normalization_driver_api_p;
#define BE_DSL_NORMALIZATION_API WOPT_DSL_normalization_driver_api_p
#else
#define BE_DSL_NORMALIZATION_API (&WOPT_DSL_normalization_driver_api)
#endif
#include "config_lno.h"		    /* for LNO_Run_Lego, etc. */
#include "config_cache.h"           /* for Mhd and Mhd_Options */
#include "config_product.h"         /* for so names, etc. */
#include "file_util.h"		    /* for New_Extension () */
#include "xstats.h"		    /* for Print_Stats () */
#include "data_layout.h"	    /* for Initialize_Stack_Frame() */
#include "opt_alias_interface.h"    /* for ALIAS_MANAGER stuff */
#include "wn_lower.h"		    /* for WN_Lower() */
#ifdef TARG_RISCV64
#include "wn_util.h"
#endif
#include "cgdriver.h"		    /* for CG_Init, etc. */
#include "optimizer.h"		    /* for alias manager, etc. */
#include "ori.h"		    /* for Olimit_Region_Insertion */
#include "wodriver.h"		    /* for wopt_main, etc. */
#ifndef BUILD_SKIP_LNO
#include "lnodriver.h"		    /* for lno_main, etc. */
#include "ipl_driver.h"		    /* for ipl_main. etc. */
#endif
#ifndef BUILD_SKIP_WHIRL2C
#include "w2c_driver.h"		    /* for W2C_Process_Command_Line, etc. */
#endif
#ifndef BUILD_SKIP_WHIRL2F
#include "w2f_driver.h"		    /* for W2F_Process_Command_Line, etc. */
#endif
#include "region_util.h"	    /* for Regions_Around_Inner_Loops */
#include "region_main.h"	    /* for REGION_* driver specific routines */
#include "cg/cg.h"	            /* for CG PU-level routines */
#include "tracing.h"                /* For the trace routines */
#include "ir_reader.h"              /* For fdump_tree */
#include "dwarf_DST.h"	    	    /* for Orig_PU_Name */
#include "fb_whirl.h"		    /* for FEEDBACK */
#include "eh_region.h"		    /* for EH_Generate_Range_List, etc. */
#include "vho_lower.h"
#include "../vho/tensor_selected_key.h"
#include "../vho/tensor_quantized_device.h"
#include "dsl_lower.h"
#include "dsl_shape_refine.h"
#include "dsl_entry_admission.h"
#include "../com/dsl_program_interface_internal.h"
#include "dsl_pu_transaction.h"
#include "dsl_ir_image.h"
#include "dsl_ckks_event.h"
#include "../com/dsl_region.h"
#include "fhe_checkpoint.h"
#include "fhe_ckks_conv_specialize.h"
#include "fhe_convert.h"
#include "fhe_image.h"
#include "fhe_plan.h"
#include "fhe_materialize.h"
#include "fhe_runtime_lower.h"
#include "dsl_ckks_event.h"
#include "fhe_ckks2c_checkpoint.h"
#include "fhe_unlowered_gate.h"
#include "iter.h"		    /* PU iterator for loops */
#include "dra_export.h"             /* for DRA routines */
#include "ti_init.h"		    /* for targ_info */
#include "opt_alias_interface.h"    /* for Create_Alias_Manager */
#include "alias_analyzer.h"         /* for AliasAnalyzer */
#include "omp_lower.h"              /* for OMP pre-lowering interface */
#include "cxx_memory.h"		    /* CXX_NEW */
#include "options_stack.h"	    /* for Options_Stack */
#include "be_symtab.h"		    /* for Be_preg_tab */
#include "wb_omp.h"		    /* whirl browser for omp prelowerer */
#include "wb_lwr.h"		    /* whirl browser for lowerer */ 
#include "wn_instrument.h"          /* whirl instrumenter */
#include "mem_ctr.h"
#ifndef ipl_reorder_INCLUDED // for Preprocess_struct_access()
#include "ipl_reorder.h"
#endif
#include "config_ipa.h"    /*for IPA_Enable_Reorder*/
#ifdef KEY
#include "config_wopt.h"    // for WOPT_Enable_Simple_If_Conv
#include "config_vho.h"     // for VHO_Struct_Opt
#include "output_func_start_profiler.h"
#include "goto_conv.h"
#endif
#include "be_memop_annot.h"
#if defined(TARG_SL)  || defined(TARG_MIPS)
#include <dlfcn.h>
#include "topcode.h"
#include "ti_si.h"
#include "isr.h"
#endif
#include "wn_mp.h"    // for Verify_No_MP()
#include "comp_decl.h"
#include "report.h"
#include "config_vsa.h"
#include "config_dsl.h"
#include "config_fhe.h"

extern ERROR_DESC EDESC_BE[], EDESC_CG[];

#ifdef KEY
#include "demangle.h"
extern "C" char *cplus_demangle (const char *, int);
extern void Recompute_addr_saved_stmt (WN *);
extern void Set_addr_saved_stmt (WN *, BOOL);
extern void CYG_Instrument_Driver(WN *);
#endif

extern void Initialize_Targ_Info(void);

// symbols defined in cg.so
#if defined(SHARED_BUILD)
#if defined(__linux__) || defined(BUILD_OS_DARWIN) || defined(__CYGWIN__) || defined(__MINGW32__)
#if !defined(BUILD_FAST_BIN)
extern void (*CG_Process_Command_Line_p) (INT, char **, INT, char **);
#define CG_Process_Command_Line (*CG_Process_Command_Line_p)

extern void (*CG_Init_p) ();
#define CG_Init (*CG_Init_p)

extern void (*CG_Fini_p) ();
#define CG_Fini (*CG_Fini_p)

extern void (*CG_PU_Initialize_p) (WN*);
#define CG_PU_Initialize (*CG_PU_Initialize_p)

extern void (*CG_PU_Finalize_p) ();
#define CG_PU_Finalize (*CG_PU_Finalize_p)

extern WN* (*CG_Generate_Code_p) (WN*, ALIAS_MANAGER*, DST_IDX, BOOL);
#define CG_Generate_Code (*CG_Generate_Code_p)

extern void (*EH_Generate_Range_List_p) (WN *);
#define EH_Generate_Range_List (*EH_Generate_Range_List_p)

// used to dump information of EH related INITO
extern void (*EH_Dump_INITOs_p) (WN *, FILE *);
#define EH_Dump_INITOs (*EH_Dump_INITOs_p)
#else
extern void CG_Process_Command_Line (INT, char **, INT, char **);
extern void CG_Init ();
extern void CG_Fini ();
extern void CG_PU_Initialize (WN*);
extern void CG_PU_Finalize ();
extern WN* CG_Generate_Code (WN*, ALIAS_MANAGER*, DST_IDX, BOOL);
extern void EH_Generate_Range_List (WN *);
#endif //BUILD_FAST_BIN

#else

#pragma weak CG_Process_Command_Line
#pragma weak CG_Init
#pragma weak CG_Fini
#pragma weak CG_PU_Finalize
#pragma weak CG_PU_Initialize
#pragma weak CG_Generate_Code
#pragma weak EH_Generate_Range_List
#pragma weak EH_Dump_INITOs

#endif // __linux__
#endif // SHARED_BUILD

// symbols defined in wopt.so
#if defined(SHARED_BUILD)
#if defined(__linux__) || defined(BUILD_OS_DARWIN)|| defined(__CYGWIN__) || defined(__MINGW32__)

#if !defined(BUILD_FAST_BIN)
extern void (*wopt_main_p) (INT argc, char **argv, INT, char **);
#define wopt_main (*wopt_main_p)

extern void (*Wopt_Init_p) ();
#define Wopt_Init (*Wopt_Init_p)

extern void (*Wopt_Fini_p) ();
#define Wopt_Fini (*Wopt_Fini_p)

extern WN* (*Perform_Preopt_Optimization_p) (WN *, WN *);
#define Perform_Preopt_Optimization (*Perform_Preopt_Optimization_p)

extern WN* (*Perform_Global_Optimization_p) (WN *, WN *, ALIAS_MANAGER *);
#define Perform_Global_Optimization (*Perform_Global_Optimization_p)

extern WN* (*Pre_Optimizer_p) (INT32, WN*, DU_MANAGER*, ALIAS_MANAGER*);
#define Pre_Optimizer (*Pre_Optimizer_p)

extern void (*Init_ipsa_context_p) (void);
#define Init_ipsa_context (*Init_ipsa_context_p)

extern void (*IPSA_analyze_p) (void);
#define IPSA_analyze (*IPSA_analyze_p)

extern void (*IPSA_emit_p) (char *);
#define IPSA_emit (*IPSA_emit_p)

extern BOOL (*IPSA_insession_p) (void);
#define IPSA_insession (*IPSA_insession_p)

class DNA_NODE;
extern DNA_NODE* (*Get_cur_dna_p) (void);
#define Get_cur_dna (*Get_cur_dna_p)

extern void (*IPSA_verify_p) (void);
#define IPSA_verify (*IPSA_verify_p)

extern void (*IPSA_build_cha_begin_p) (void);
#define IPSA_build_cha_begin (*IPSA_build_cha_begin_p)

extern void (*IPSA_build_cha_end_p) (void);
#define IPSA_build_cha_end (*IPSA_build_cha_end_p)

extern void (*IPSA_build_cha_p) (void);
#define IPSA_build_cha (*IPSA_build_cha_p)

extern void (*Terminate_ipsa_context_p) (void);
#define Terminate_ipsa_context (*Terminate_ipsa_context_p)

extern void (*choose_from_complete_struct_for_relayout_candidates_p)();
#define choose_from_complete_struct_for_relayout_candidates (*choose_from_complete_struct_for_relayout_candidates_p)

extern DU_MANAGER* (*Create_Du_Manager_p) (MEM_POOL *);
#define Create_Du_Manager (*Create_Du_Manager_p)

extern void (*Delete_Du_Manager_p) (DU_MANAGER *, MEM_POOL *);
#define Delete_Du_Manager (*Delete_Du_Manager_p)

extern BOOL (*Verify_alias_p) (ALIAS_MANAGER *, WN *);
#define Verify_alias (*Verify_alias_p)
#else
extern void wopt_main (INT argc, char **argv, INT, char **);
extern void Wopt_Init ();
extern void Wopt_Fini ();
extern WN* Perform_Preopt_Optimization (WN *, WN *);
extern WN* Perform_Global_Optimization (WN *, WN *, ALIAS_MANAGER *);
extern WN* Pre_Optimizer (INT32, WN*, DU_MANAGER*, ALIAS_MANAGER*);
extern void Init_ipsa_context(void);
extern void IPSA_analyze(void);
extern void IPSA_emit(char *);
extern BOOL IPSA_insession(void);
extern void IPSA_verify(void);
extern void Terminate_ipsa_context(void);
extern void choose_from_complete_struct_for_relayout_candidates();
extern DU_MANAGER* Create_Du_Manager (MEM_POOL *);
extern void Delete_Du_Manager (DU_MANAGER *, MEM_POOL *);
extern BOOL Verify_alias (ALIAS_MANAGER *, WN *);
#endif // BUILD_FAST_BIN
#else

#pragma weak wopt_main
#pragma weak Wopt_Init
#pragma weak Wopt_Fini
#pragma weak Perform_Global_Optimization
#pragma weak Perform_Preopt_Optimization
#pragma weak Pre_Optimizer
#pragma weak Init_ipsa_context
#pragma weak IPSA_analyze
#pragma weak IPSA_emit
#pragma weak IPSA_insession
#pragma weak IPSA_verify
#pragma weak Terminate_ipsa_context
#pragma weak choose_from_complete_struct_for_relayout_candidates
#pragma weak Create_Du_Manager
#pragma weak Delete_Du_Manager
#pragma weak Verify_alias

#endif // __linux__
#endif // SHARED_BUILD

// symbols defined in lno.so
#ifndef BUILD_SKIP_LNO
#if defined(__linux__) || defined(BUILD_OS_DARWIN)

extern void (*lno_main_p) (INT, char**, INT, char**);
#define lno_main (*lno_main_p)

extern void (*Lno_Init_p) ();
#define Lno_Init (*Lno_Init_p)

extern void (*Lno_Fini_p) ();
#define Lno_Fini (*Lno_Fini_p)

extern WN* (*Perform_Loop_Nest_Optimization_p) (PU_Info*, WN*, WN*, BOOL);
#define Perform_Loop_Nest_Optimization (*Perform_Loop_Nest_Optimization_p)

#else 

#pragma weak lno_main
#pragma weak Lno_Init
#pragma weak Lno_Fini
#pragma weak Perform_Loop_Nest_Optimization

#endif // __linux__

// symbols defined in ipl.so

#if defined(__linux__) || defined(BUILD_OS_DARWIN)

extern void (*Ipl_Extra_Output_p) (Output_File *);
#define Ipl_Extra_Output (*Ipl_Extra_Output_p)

extern void (*Ipl_Init_p) ();
#define Ipl_Init (*Ipl_Init_p)

extern void (*Ipl_Fini_p) ();
#define Ipl_Fini (*Ipl_Fini_p)

extern void (*ipl_main_p) (INT, char **);
#define ipl_main (*ipl_main_p)

extern void (*Perform_Procedure_Summary_Phase_p) (WN*, DU_MANAGER*,
						  ALIAS_MANAGER*, void*);
#define Perform_Procedure_Summary_Phase (*Perform_Procedure_Summary_Phase_p)

#ifdef KEY	// bug 3672
extern void (*Preprocess_struct_access_p)(void);
#define Preprocess_struct_access (*Preprocess_struct_access_p)
#endif

#else

#pragma weak ipl_main
#pragma weak Ipl_Init
#pragma weak Ipl_Fini
#pragma weak Ipl_Extra_Output
#pragma weak Perform_Procedure_Summary_Phase

#endif // __linux__
#endif // !BUILD_SKIP_LNO

#include "w2c_weak.h"
#include "w2f_weak.h"

#ifdef BUILD_SKIP_LNO
#define Lno_Init() Fail_FmtAssertion("lno not built")
#define Lno_Fini() Fail_FmtAssertion("lno not built")
#define lno_main(a,b,c,d) Fail_FmtAssertion("lno not built")
#define Perform_Loop_Nest_Optimization(a,b,c,d) NULL
#define Ipl_Init() Fail_FmtAssertion("lno not built")
#define Ipl_Fini() Fail_FmtAssertion("lno not built")
#define ipl_main(a,b) Fail_FmtAssertion("lno not built")
#define Perform_Procedure_Summary_Phase(a,b,c,d) Fail_FmtAssertion("lno not built")
#define Preprocess_struct_access() Fail_FmtAssertion("lno not built")
#define Ipl_Extra_Output(a) Fail_FmtAssertion("lno not built")
#endif // BUILD_SKIP_LNO

static INT ecount = 0;
static INT total_pu_count;
static BOOL need_wopt_output = FALSE;
static BOOL need_lno_output = FALSE;
static BOOL need_ipl_output = FALSE;
static BOOL need_fhe_checkpoint_output = FALSE;
static BOOL need_fhe_materialization_output = FALSE;
static BOOL need_fhe_runtime_lower_output = FALSE;
static UINT32 cuda_emitted_pu_count = 0;
static UINT32 normalization_host_emitted_pu_count = 0;
static BOOL normalization_host_selected = FALSE;
static Output_File *ir_output = 0;
static char *fhe_checkpoint_temp_name = NULL;
static BOOL fhe_codegen_owns_checkpoint_output = FALSE;
static char *dsl_pu_checkpoint_temp_name = NULL;
static UINT32 fhe_checkpoint_pu_count;
static VHO_FHE_CONVERT_RESULT fhe_checkpoint_result;
static UINT32 fhe_materialization_pu_count;
static VHO_FHE_MATERIALIZE_RESULT fhe_materialization_result;
static UINT32 fhe_runtime_lower_pu_count;
static VHO_FHE_RUNTIME_LOWER_RESULT fhe_runtime_lower_result;

// options stack for PU and region level pragmas
static OPTIONS_STACK *Options_Stack;

static BOOL reset_opt_level = FALSE;
static struct ALIAS_MANAGER *alias_mgr = NULL;

static BOOL Run_Distr_Array = FALSE;
BOOL Run_MemCtr = FALSE;

/* Keep track of which optional components are loaded, where we need
 * to do so.
 */
static BOOL   wopt_loaded = FALSE;
extern BOOL   Whirl2f_loaded;    /* Defined in cleanup.c */
extern BOOL   Whirl2c_loaded;    /* Defined in cleanup.c */

extern void *Current_Dep_Graph;
FILE *DFile = stderr;

extern char *Processor_Name;

static BOOL
FHE_Conversion_Checkpoint_Enabled (void)
{
  return VHO_FHE_Conversion_Checkpoint_Output != NULL &&
         VHO_FHE_Conversion_Checkpoint_Output[0] != '\0';
}

static BOOL
FHE_Materialization_Checkpoint_Enabled (void)
{
  return VHO_FHE_Materialization_Checkpoint_Output != NULL &&
         VHO_FHE_Materialization_Checkpoint_Output[0] != '\0';
}

static BOOL
FHE_Runtime_Lowering_Checkpoint_Enabled (void)
{
  return VHO_FHE_Runtime_Lowering_Checkpoint_Output != NULL &&
         VHO_FHE_Runtime_Lowering_Checkpoint_Output[0] != '\0';
}

static BOOL
FHE_Checkpoint_Enabled (void)
{
  return FHE_Conversion_Checkpoint_Enabled() ||
         FHE_Materialization_Checkpoint_Enabled() ||
         FHE_Runtime_Lowering_Checkpoint_Enabled();
}

static BOOL
DSL_PU_Specialization_Checkpoint_Enabled (void)
{
  return VHO_DSL_PU_Specialization_Checkpoint_Output != NULL &&
         VHO_DSL_PU_Specialization_Checkpoint_Output[0] != '\0';
}

static BOOL
FHE_Checkpoint_Output_Active (void)
{
  return need_fhe_checkpoint_output || need_fhe_materialization_output ||
         need_fhe_runtime_lower_output;
}

/* A conversion checkpoint over a certified CKKS event image is a terminal
 * read-only code-generation checkpoint.  Its committed projected interface
 * has already passed tensor shape refinement, so rerunning that earlier stage
 * would reinterpret CKKS operands as source-level tensor expressions.  See
 * doc/FHE-SYNC6-S6-0D-DETAILED-EXECUTION-PLAN.md, D3. */
static BOOL
FHE_CKKS2C_Checkpoint_Input_Active (void)
{
  return need_fhe_checkpoint_output &&
         DSL_CKKS_Event_Image_Count() != 0;
}

static void
Close_FHE_Checkpoint_Output (void)
{
  if (ir_output != NULL) {
    ir_output = NULL;
    Close_Output_Info();
  }
}

static void
Discard_FHE_Checkpoint_Output (void)
{
  if (ir_output != NULL) {
    ir_output = NULL;
    Discard_Output_Info();
  }
}

static void
Cleanup_DSL_PU_Specialization_Checkpoint (void)
{
  Register_Cleanup_Callback(NULL);
  Discard_FHE_Checkpoint_Output();
  VHO_FHE_Checkpoint_Abort();
  free(dsl_pu_checkpoint_temp_name);
  dsl_pu_checkpoint_temp_name = NULL;
}
/* Release committed checkpoint state; free the terminal path only when driver-owned. */
static void
Release_FHE_Conversion_Checkpoint (void)
{
  Register_Cleanup_Callback(NULL);
  free(fhe_checkpoint_temp_name);
  fhe_checkpoint_temp_name = NULL;
  need_fhe_checkpoint_output = FALSE;
  if (fhe_codegen_owns_checkpoint_output) {
    free(VHO_FHE_Conversion_Checkpoint_Output);
    VHO_FHE_Conversion_Checkpoint_Output = NULL;
    fhe_codegen_owns_checkpoint_output = FALSE;
  }
}

/* Select the terminal CKKS2C transaction after mapped-image inspection.
 * The route reuses the conversion-checkpoint writer and all-PU atomic
 * publication contract established by S6-0d D4.  An explicit checkpoint
 * pathname is a destination override; otherwise the input stem determines
 * the sibling .ckks2c.B commit marker.  See
 * doc/FHE-SYNC6-S6-0D-DETAILED-EXECUTION-PLAN.md, D5. */
static BOOL
Configure_FHE_CKKS2C_Route (void)
{
  if (DSL_CKKS_Event_Image_Count() == 0) {
    fprintf(stderr,
            "CFHECKKS2C-003: -FHE:codegen=ckks2c requires a certified "
            "CKKS event image; no fallback route was selected\n");
    return FALSE;
  }
  if (FHE_Materialization_Checkpoint_Enabled() ||
      FHE_Runtime_Lowering_Checkpoint_Enabled() ||
      DSL_PU_Specialization_Checkpoint_Enabled()) {
    fprintf(stderr,
            "CFHECKKS2C-005: -FHE:codegen=ckks2c conflicts with another "
            "checkpoint route; no output was selected\n");
    return FALSE;
  }
  if (!FHE_Conversion_Checkpoint_Enabled()) {
    VHO_FHE_Conversion_Checkpoint_Output =
        New_Extension(Irb_File_Name, ".ckks2c.B");
    FmtAssert(VHO_FHE_Conversion_Checkpoint_Output != NULL,
              ("could not allocate CKKS2C output pathname"));
    fhe_codegen_owns_checkpoint_output = TRUE;
  }
  fprintf(stderr,
          "FHE-CKKS2C-ROUTE: selected=ckks2c input=%s output=%s\n",
          Irb_File_Name, VHO_FHE_Conversion_Checkpoint_Output);
  return TRUE;
}

static void
Release_FHE_Materialization_Checkpoint (void)
{
  Register_Cleanup_Callback(NULL);
  free(fhe_checkpoint_temp_name);
  fhe_checkpoint_temp_name = NULL;
  need_fhe_materialization_output = FALSE;
}

static void
Release_FHE_Runtime_Lowering_Checkpoint (void)
{
  Register_Cleanup_Callback(NULL);
  free(fhe_checkpoint_temp_name);
  fhe_checkpoint_temp_name = NULL;
  need_fhe_runtime_lower_output = FALSE;
}

static void
Cleanup_FHE_Conversion_Checkpoint (void)
{
  if (!need_fhe_checkpoint_output && fhe_checkpoint_temp_name == NULL)
    return;

  Register_Cleanup_Callback(NULL);
  Discard_FHE_Checkpoint_Output();
  VHO_FHE_Convert_Checkpoint_Abort();
  Release_FHE_Conversion_Checkpoint();
}

static void
Cleanup_FHE_Materialization_Checkpoint (void)
{
  if (!need_fhe_materialization_output && fhe_checkpoint_temp_name == NULL)
    return;

  Register_Cleanup_Callback(NULL);
  Discard_FHE_Checkpoint_Output();
  VHO_FHE_Materialize_Checkpoint_Abort();
  Release_FHE_Materialization_Checkpoint();
}

static void
Cleanup_FHE_Runtime_Lowering_Checkpoint (void)
{
  if (!need_fhe_runtime_lower_output && fhe_checkpoint_temp_name == NULL)
    return;

  Register_Cleanup_Callback(NULL);
  Discard_FHE_Checkpoint_Output();
  VHO_FHE_Runtime_Lower_Checkpoint_Abort();
  Release_FHE_Runtime_Lowering_Checkpoint();
}

static void
Open_FHE_Conversion_Checkpoint (void)
{
  const char *output = VHO_FHE_Conversion_Checkpoint_Output;
  size_t length = strlen(output) + sizeof(".tmp");

  fhe_checkpoint_temp_name = (char *)malloc(length);
  FmtAssert(fhe_checkpoint_temp_name != NULL,
            ("could not allocate FHE checkpoint pathname"));
  snprintf(fhe_checkpoint_temp_name, length, "%s.tmp", output);
  remove(fhe_checkpoint_temp_name);

  if (!VHO_FHE_Convert_Checkpoint_Begin
           (fhe_checkpoint_temp_name, output, stderr)) {
    free(fhe_checkpoint_temp_name);
    fhe_checkpoint_temp_name = NULL;
    FmtAssert(FALSE, ("could not reserve FHE checkpoint output %s", output));
  }

  VHO_FHE_Convert_Result_Init(&fhe_checkpoint_result);
  fhe_checkpoint_pu_count = 0;
  need_fhe_checkpoint_output = TRUE;
  Register_Cleanup_Callback(Cleanup_FHE_Conversion_Checkpoint);
}

/* Open the checkpoint writer only after Read_Global_Info has loaded the
 * complete program and optional CKKS image.  A certified CKKS2C checkpoint is
 * terminal standard WHIRL, so its writer must validate every PU and omit the
 * private DSL/FHE sections.  Earlier conversion checkpoints retain the
 * ordinary mapped-image writer.  See
 * doc/FHE-SYNC6-S6-0D-DETAILED-EXECUTION-PLAN.md, D4. */
static void
Open_FHE_Conversion_Checkpoint_Output (PU_Info *program_root)
{
  FmtAssert(need_fhe_checkpoint_output &&
            fhe_checkpoint_temp_name != NULL && ir_output == NULL,
            ("invalid deferred FHE checkpoint output state"));

  if (DSL_CKKS_Event_Image_Count() != 0)
    ir_output = Open_Standard_Only_Output_Info
                    (fhe_checkpoint_temp_name, program_root);
  else
    ir_output = Open_Output_Info(fhe_checkpoint_temp_name);
  FmtAssert(ir_output != NULL,
            ("could not open FHE checkpoint output %s",
             fhe_checkpoint_temp_name));
}

static void
Open_FHE_Materialization_Checkpoint (void)
{
  const char *output = VHO_FHE_Materialization_Checkpoint_Output;
  size_t length = strlen(output) + sizeof(".tmp");

  fhe_checkpoint_temp_name = (char *)malloc(length);
  FmtAssert(fhe_checkpoint_temp_name != NULL,
            ("could not allocate FHE materialization pathname"));
  snprintf(fhe_checkpoint_temp_name, length, "%s.tmp", output);
  remove(fhe_checkpoint_temp_name);

  if (!VHO_FHE_Materialize_Checkpoint_Begin
           (fhe_checkpoint_temp_name, output, stderr)) {
    free(fhe_checkpoint_temp_name);
    fhe_checkpoint_temp_name = NULL;
    FmtAssert(FALSE,
              ("could not reserve FHE materialization output %s", output));
  }

  VHO_FHE_Materialize_Result_Init(&fhe_materialization_result);
  fhe_materialization_pu_count = 0;
  need_fhe_materialization_output = TRUE;
  VHO_FHE_Enable_Materialization = TRUE;
  Register_Cleanup_Callback(Cleanup_FHE_Materialization_Checkpoint);
  ir_output = Open_Output_Info(fhe_checkpoint_temp_name);
  FmtAssert(ir_output != NULL,
            ("could not open FHE materialization output %s",
             fhe_checkpoint_temp_name));
}

static void
Open_FHE_Runtime_Lowering_Checkpoint (void)
{
  const char *output = VHO_FHE_Runtime_Lowering_Checkpoint_Output;
  size_t length = strlen(output) + sizeof(".tmp");

  fhe_checkpoint_temp_name = (char *)malloc(length);
  FmtAssert(fhe_checkpoint_temp_name != NULL,
            ("could not allocate FHE runtime-lowering pathname"));
  snprintf(fhe_checkpoint_temp_name, length, "%s.tmp", output);
  remove(fhe_checkpoint_temp_name);

  if (!VHO_FHE_Runtime_Lower_Checkpoint_Begin
           (fhe_checkpoint_temp_name, output, stderr)) {
    free(fhe_checkpoint_temp_name);
    fhe_checkpoint_temp_name = NULL;
    FmtAssert(FALSE,
              ("could not reserve FHE runtime-lowering output %s", output));
  }

  VHO_FHE_Runtime_Lower_Result_Init(&fhe_runtime_lower_result);
  fhe_runtime_lower_pu_count = 0;
  need_fhe_runtime_lower_output = TRUE;
  VHO_FHE_Enable_Runtime_Lowering = TRUE;
  Register_Cleanup_Callback(Cleanup_FHE_Runtime_Lowering_Checkpoint);
  ir_output = Open_Output_Info(fhe_checkpoint_temp_name);
  FmtAssert(ir_output != NULL,
            ("could not open FHE runtime-lowering output %s",
             fhe_checkpoint_temp_name));
}

/* Select normal phases or an explicit terminal checkpoint; checkpoint requests
 * load only their required components and must not fall through into CG. */
static void
load_components (INT argc, char **argv)
{
    INT phase_argc;
    char **phase_argv;

    const BOOL normalization_checkpoint = VHO_DSL_Normalization_Request != NULL ||
                                          VHO_DSL_Normalization_Output != NULL;
    FmtAssert(!VHO_DSL_Normalization_Mode || normalization_checkpoint,
              ("normalization_mode requires the LN4 request checkpoint"));
    FmtAssert(!VHO_DSL_Normalization_Host_Entry || (Run_w2c && !CLIST_cuda && !Run_w2fc_early && !normalization_checkpoint),
              ("normalization_host_entry requires ordinary whirl2c extraction"));
    if (normalization_checkpoint) {
      FmtAssert(VHO_DSL_Normalization_Request != NULL && VHO_DSL_Normalization_Output != NULL &&
                VHO_DSL_GPU_Arch != NULL && Opt_Level >= 3 &&
                !FHE_Checkpoint_Enabled() && !DSL_PU_Specialization_Checkpoint_Enabled() &&
                VHO_DSL_CUDA_Whirl_Output == NULL && VHO_DSL_CUDA_Tile_Output == NULL &&
                !Run_ipl && !Run_ipsaopt,
                ("LN4 request requires paired options, gpu_arch, O3 and no conflicting checkpoint"));
      Run_lno = Run_autopar = Run_Distr_Array = FALSE;
      Run_preopt = Run_wopt = Run_vsaopt = Run_ipsaopt = FALSE;
      Run_cg = Run_w2c = Run_w2f = Run_w2fc_early = Run_ipl = FALSE;
      VHO_DSL_Enable_WOPT = FALSE;
      Emit_Global_Data = FALSE;
    }

    UINT32 fhe_checkpoint_count =
        (FHE_Conversion_Checkpoint_Enabled() ? 1 : 0) +
        (FHE_Materialization_Checkpoint_Enabled() ? 1 : 0) +
        (FHE_Runtime_Lowering_Checkpoint_Enabled() ? 1 : 0);
    FmtAssert(fhe_checkpoint_count <= 1,
              ("FHE conversion, materialization, and runtime-lowering "
               "checkpoints are mutually exclusive"));
    FmtAssert(!DSL_PU_Specialization_Checkpoint_Enabled() ||
              !FHE_Checkpoint_Enabled(),
              ("DSL PU specialization and FHE checkpoints are mutually "
               "exclusive"));
    if (FHE_Checkpoint_Enabled() ||
        DSL_PU_Specialization_Checkpoint_Enabled()) {
      Run_lno = Run_autopar = Run_Distr_Array = FALSE;
      Run_preopt = Run_wopt = Run_vsaopt = Run_ipsaopt = FALSE;
      Run_cg = Run_w2c = Run_w2f = Run_w2fc_early = Run_ipl = FALSE;
      if (DSL_PU_Specialization_Checkpoint_Enabled()) {
        VHO_DSL_Enable_WOPT = FALSE;
        Emit_Global_Data = FALSE;
      }
    }

    if (!(Run_lno || (Run_wopt || (Run_vsaopt || Run_ipsaopt))
	  || Run_preopt || Run_cg || Run_w2c || Run_w2f
          || Run_w2fc_early || Run_ipl) &&
        !FHE_Checkpoint_Enabled() &&
        !DSL_PU_Specialization_Checkpoint_Enabled() && !normalization_checkpoint)
      Run_cg = TRUE;		    /* if nothing is set, run CG */

    if (Run_cg || Run_lno || Run_autopar) {
      // initialize target-info before cg or lno
      Initialize_Targ_Info();
    }

    if (Run_ipl) {
      Run_lno = Run_wopt = Run_cg = Run_w2fc_early
	= Run_w2c = Run_w2f = FALSE;
    }

    if (Run_cg) {
      Get_Phase_Args (PHASE_CG, &phase_argc, &phase_argv);
#ifdef TARG_IA64
      load_so (ORC_ICT_SO_NAME, CG_Path, Show_Progress);
      load_so (ORC_INTEL_SO_NAME, CG_Path, Show_Progress);
#endif
#if !defined(BUILD_FAST_BIN)
      load_so (CG_SO_NAME, CG_Path, Show_Progress);
#endif
      CG_Process_Command_Line (phase_argc, phase_argv, argc, argv);
    }

    if ((Run_wopt || (Run_vsaopt || Run_ipsaopt))
        || Run_preopt || Run_lno || Run_autopar ||
        VHO_DSL_Enable_WOPT || normalization_checkpoint) {
      Get_Phase_Args (PHASE_WOPT, &phase_argc, &phase_argv);
#if !defined(BUILD_FAST_BIN)
      load_so (WOPT_SO_NAME, WOPT_Path, Show_Progress);
#if defined(BUILD_MASTIFF)
      load_so (VSA_SO_NAME, WOPT_Path, Show_Progress);
      load_so (RBC_SO_NAME, WOPT_Path, Show_Progress);
#endif
#endif

      if (Run_ipsaopt)
	Run_vsaopt = TRUE;  // we only keep track of vsaopt inside wopt.so
      wopt_main (phase_argc, phase_argv, argc, argv);
      wopt_loaded = TRUE;
    }

    if (Run_ipl) {
      Get_Phase_Args (PHASE_IPL, &phase_argc, &phase_argv);
      load_so (IPL_SO_NAME, Ipl_Path, Show_Progress);
      ipl_main (phase_argc, phase_argv);
    }

    if (Run_lno || Run_autopar) {
      Get_Phase_Args (PHASE_LNO, &phase_argc, &phase_argv);
      load_so (LNO_SO_NAME, LNO_Path, Show_Progress);
      lno_main (phase_argc, phase_argv, argc, argv);

      // load in ipl.so if we need to perform automatic
      // parallelization and interprocedural analysis has
      // been performed
      if (Run_autopar && LNO_IPA_Enabled) {
	  load_so(IPL_SO_NAME, Ipl_Path, Show_Progress);
      }
  }

    if (Run_w2c)
    {
      Get_Phase_Args (PHASE_W2C, &phase_argc, &phase_argv);
      load_so(WHIRL2C_SO_NAME, W2C_Path, Show_Progress);
      Whirl2c_loaded = TRUE;
      W2C_Process_Command_Line(phase_argc, phase_argv, argc, argv);
    }

    if (Run_w2f)
    {
      Get_Phase_Args (PHASE_W2F, &phase_argc, &phase_argv);
      load_so(WHIRL2F_SO_NAME, W2F_Path, Show_Progress);
      Whirl2f_loaded = TRUE;
      W2F_Process_Command_Line(phase_argc, (const char**)phase_argv, argc, (const char**)argv);
    }
} /* load_components */


/* phase-specific initializations that need to be done after reading
 * in the global symbol tables.
 */
static void
Phase_Init (void)
{
    char *output_file_name = Obj_File_Name;

    if (Run_Distr_Array      && 
        (Run_w2c || Run_w2f) &&
        !Run_lno             &&
        !(Run_wopt || (Run_vsaopt || Run_ipsaopt)) &&
        !Run_cg)
    {
       /* A special case, where it looks as though we only wish to
        * run some early phases and then put out the flist or clist.
        * Disable the turning on of subsequent phases due to the
        * Run_Distr_Array flag.
        */
       Run_Distr_Array = FALSE;
    }
    if ( LNO_Run_Lego_Set && ( LNO_Run_Lego == FALSE ) )
      Run_Distr_Array = FALSE;

    if (Run_cg)
	CG_Init ();
    if ((Run_wopt || (Run_vsaopt || Run_ipsaopt)) || Run_preopt ||
        VHO_DSL_Enable_WOPT || VHO_DSL_Normalization_Request != NULL)
	Wopt_Init ();
    if (Run_ipl)
	Ipl_Init ();
    if (Run_lno || Run_Distr_Array || Run_autopar)
	Lno_Init ();
    if ( Opt_Level > 0 ) /* run VHO at -O1 and above */
        Vho_Init ();
    if (Run_w2c) {
        FmtAssert(!CLIST_cuda || !Run_w2fc_early,
                  ("whirl2c -cuda does not support early source emission"));
        cuda_emitted_pu_count = 0;
        normalization_host_emitted_pu_count = 0;
	W2C_Outfile_Init (!CLIST_cuda/*emit_global_decls*/);
    }
    if (Run_w2f)
	W2F_Outfile_Init ();
    if ((Run_lno || Run_preopt) && !Run_cg && !(Run_wopt || (Run_vsaopt || Run_ipsaopt)))
	need_lno_output = TRUE;
    if ((Run_wopt || (Run_vsaopt || Run_ipsaopt)) && !Run_cg)
	need_wopt_output = TRUE;
    if ((Run_vsaopt || Run_ipsaopt) && strncmp(Irb_File_Name, "/tmp/", 5) == 0)
        need_wopt_output = FALSE;  // disable .O if no -keep

    if (Run_ipl) {
	need_ipl_output = TRUE;
	need_lno_output = need_wopt_output = FALSE;
#ifdef KEY
	// bug 11856: If VHO does struct transformations, then IPA cannot
	// legally optimize struct accesses.
	VHO_Struct_Opt = FALSE;
#endif
    }

    if (output_file_name == 0) {
	if (Src_File_Name)
	    output_file_name = Last_Pathname_Component (Src_File_Name);
	else
	    output_file_name = Irb_File_Name;
    }

    if (FHE_Conversion_Checkpoint_Enabled()) {
        Write_BE_Maps = FALSE;
        Open_FHE_Conversion_Checkpoint();
    }
    else if (FHE_Materialization_Checkpoint_Enabled()) {
        Write_BE_Maps = FALSE;
        Open_FHE_Materialization_Checkpoint();
    }
    else if (FHE_Runtime_Lowering_Checkpoint_Enabled()) {
        Write_BE_Maps = FALSE;
        Open_FHE_Runtime_Lowering_Checkpoint();
    }
    if (!FHE_Checkpoint_Output_Active() && need_lno_output) {
	Write_BE_Maps = TRUE;
	// Output IR after preopt to .P file, and IR after LNO to .N file.
	if (Run_lno)
	    ir_output = BE_DSL_q1_terminal()?Open_Standard_Only_Output_Info(New_Extension(output_file_name,".N"),(PU_Info *)Global_PU_Tree):Open_Output_Info(New_Extension(output_file_name,".N"));
	else
	    ir_output = BE_DSL_q1_terminal()?Open_Standard_Only_Output_Info(New_Extension(output_file_name,".P"),(PU_Info *)Global_PU_Tree):Open_Output_Info(New_Extension(output_file_name,".P"));
    }
    if (!FHE_Checkpoint_Output_Active() && need_wopt_output) {
	Write_ALIAS_CLASS_Map = TRUE;
	Write_BE_Maps = TRUE;
	ir_output = BE_DSL_q1_terminal()?Open_Standard_Only_Output_Info(New_Extension(output_file_name,".O"),(PU_Info *)Global_PU_Tree):Open_Output_Info(New_Extension(output_file_name,".O"));
    }
    if (!FHE_Checkpoint_Output_Active() && need_ipl_output) {
	Write_BE_Maps = FALSE;
	ir_output = Open_Output_Info (Obj_File_Name ?
				      Obj_File_Name :
				      New_Extension(output_file_name, ".o"));
    }
    if (!FHE_Checkpoint_Output_Active() && Emit_Global_Data) {
	Write_BE_Maps = FALSE;
	ir_output = Open_Output_Info (Global_File_Name);
    }
	
    if (Run_wopt || (Run_vsaopt || Run_ipsaopt)) {
      if (Language != LANG_KR_C) {
        Pad_Global_Arrays();
      }
    }
    if ((Run_cg || (Run_wopt || (Run_vsaopt || Run_ipsaopt))) && !Read_Global_Data)
	Allocate_File_Statics();	/* allocate globals */

#if defined(BUILD_MASTIFF)
    if (Run_vsaopt || Run_ipsaopt)
        Write_vsarpt_source(VsaRpt_File);
#endif

} /* Phase_Init */


/* Finalize exactly the components initialized for the selected driver route. */
static void
Phase_Fini (void)
{
    CURRENT_SYMTAB = GLOBAL_SYMTAB;

    /* Always finish w2c and w2f first */
    if (Run_w2c) {
	W2C_Outfile_Fini (!CLIST_cuda/*emit_global_decls*/);
        FmtAssert(!CLIST_cuda || cuda_emitted_pu_count != 0,
                  ("whirl2c -cuda found no device-attributed PU"));
        FmtAssert(!VHO_DSL_Normalization_Host_Entry || normalization_host_emitted_pu_count == 1,
                  ("LN4 host extraction requires exactly one verified dispatch PU"));
    }
    if (Run_w2f)
	W2F_Outfile_Fini ();

    if (Run_Dsm_Cloner || Run_Dsm_Common_Check)
      DRA_Finalize ();

    if ( Opt_Level > 0 ) /* run VHO at -O1 and above */
        Vho_Fini ();
    if (Run_lno || Run_Distr_Array || Run_autopar)
	Lno_Fini ();
    if (Run_ipl)
	Ipl_Fini ();
    if ((Run_wopt || (Run_vsaopt || Run_ipsaopt)) || Run_preopt ||
        VHO_DSL_Enable_WOPT || VHO_DSL_Normalization_Request != NULL)
	Wopt_Fini ();
    if (Run_cg)
	CG_Fini ();

    Verify_SYMTAB (CURRENT_SYMTAB); /* Verifies global SYmtab */
} /* Phase_Fini */

/* static */ char *
Get_Orig_PU_Name (PU_Info * current_pu)
{
    DST_IDX dst;
    DST_INFO *info;
    DST_SUBPROGRAM *PU_attr;

    dst = PU_Info_pu_dst(current_pu);

    if (DST_IS_NULL (dst)) {
       return ST_name(PU_Info_proc_sym(current_pu));
    }

    info = DST_INFO_IDX_TO_PTR (dst);

    if ( (DST_INFO_tag(info) != DW_TAG_subprogram)
        || DST_IS_declaration(DST_INFO_flag(info)) )
    {
	return ST_name(PU_Info_proc_sym(current_pu));
    }
    PU_attr = DST_ATTR_IDX_TO_PTR(DST_INFO_attributes(info), DST_SUBPROGRAM);
    if (PU_attr->def.name.byte_idx < 0) {
      return NULL;
      /* Why not the following line instead? -- RK 960808
       * return ST_name(PU_Info_proc_sym(current_pu));
       */
    }
    return DST_STR_IDX_TO_PTR(DST_SUBPROGRAM_def_name(PU_attr));
}

static void
Save_Cur_PU_Name (char *name, INT rid_id)
{
    if ( Cur_PU_Name == NULL ) {
	/* ST_name will return a pointer into the symbol table, which is
	 * mmap-ed. This causes a problem in the error message routines
	 * when an unexpected signal occurs, because as part of the cleanup
	 * files are closed. To fix the problem we just allocate some
	 * memory and make a copy.
	 * Allocate 8 extra bytes to leave room for RGN suffix.
	 */
	Cur_PU_Name = TYPE_MEM_POOL_ALLOC_N(char, &MEM_pu_nz_pool, 
		strlen(name) + 8);
	Cur_PU_Name = strcpy(Cur_PU_Name, name);
    }
    if (rid_id != 0) {
	/* add RGN suffix */
	sprintf(Cur_PU_Name,"%s.RGN%03d", name, rid_id);
    }
    else if (strlen(name) != strlen(Cur_PU_Name)) {
	/* clear RGN suffix */
	Cur_PU_Name = strcpy(Cur_PU_Name, name);
    }
}


//  Adjust/Lower optimization level based on
//   1. size of PU and Olimit
//   2. existence of non-ANSI setjmp calls
//
static WN *
Adjust_Opt_Level (PU_Info* current_pu, WN *pu, char *pu_name)
{
    INT new_opt_level = 0;
    COMPUTE_PU_OLIMIT;

#ifdef KEY
    // Demangle C++ pu_name.
    char *p, *demangled_pu_name = pu_name;
    BOOL has_demangled_pu_name = FALSE;

    if ((PU_src_lang(Get_Current_PU()) & PU_CXX_LANG) &&
	// C++ mangled names begin with "_Z".
	pu_name[0] == '_' &&
	pu_name[1] == 'Z') {
      p = cplus_demangle(pu_name, DMGL_PARAMS | DMGL_ANSI | DMGL_TYPES);
      if (p) {
	demangled_pu_name = p;
	has_demangled_pu_name = TRUE;
      }
    }
#endif

    if (Get_Trace(TKIND_INFO, TINFO_STATS)) {
	/* Print Olimit stats to trace file: */
	INT PU_Var_Cnt = ST_Table_Size (CURRENT_SYMTAB) +
	    PREG_Table_Size (CURRENT_SYMTAB); 
	fprintf (TFile, "PU_Olimit for %s is %d (bbs=%d,stms=%d,vars=%d)\n", 
		pu_name, PU_Olimit, PU_WN_BB_Cnt, PU_WN_Stmt_Cnt, PU_Var_Cnt);
    }

    if ((Opt_Level > 0 || Run_autopar) && PU_Olimit > Olimit && !Olimit_opt) {
	if (Show_OPT_Warnings)
#ifdef KEY
	  ErrMsg (EC_Olimit_Exceeded, demangled_pu_name, PU_Olimit);
#else
	  ErrMsg (EC_Olimit_Exceeded, pu_name, PU_Olimit);
#endif
	reset_opt_level = TRUE;
    }
    if (((Opt_Level > 0 || Run_autopar) || Olimit_opt)
      && Query_Skiplist ( Optimization_Skip_List, Current_PU_Count() ) )
    {
	if (Show_OPT_Warnings)
#ifdef KEY
	  ErrMsg (EC_Not_Optimized, demangled_pu_name, Current_PU_Count() );
#else
	  ErrMsg (EC_Not_Optimized, pu_name, Current_PU_Count() );
#endif
	reset_opt_level = TRUE;
    } 
    if (/* !LANG_Ansi_Setjmp_On && */ 
      /* 1. Cannot check LANG_Ansi_Setjmp_On because IPA does not pass -LANG group.
	 2. The ST_pu_calls_setjmp is not set unless LANG_Ansi_Setjmp_On = false */
	PU_calls_setjmp (Get_Current_PU ())) {
      reset_opt_level = TRUE;
      new_opt_level = 1;
#ifdef KEY
      ErrMsg (EC_Not_Ansi_Setjmp, demangled_pu_name, Current_PU_Count(),
	      new_opt_level );
#else
      ErrMsg (EC_Not_Ansi_Setjmp, pu_name, Current_PU_Count(), new_opt_level );
#endif
    } 
    if (reset_opt_level) {
	Opt_Level = new_opt_level;
	Run_lno = Run_preopt = Run_wopt = Run_vsaopt = Run_ipsaopt = Run_autopar = FALSE;
	alias_mgr = NULL;
	Olimit_opt = FALSE;
    }
#ifdef KEY
#define OLIMIT_WARN_THRESHOLD 50000
    else if (Opt_Level > 1 && !Olimit_opt && 
	     (PU_Olimit > OLIMIT_WARN_THRESHOLD) && Show_OPT_Warnings) {
#ifdef KEY
      ErrMsg (EC_Olimit_Slow, demangled_pu_name, PU_Olimit);
#else
      ErrMsg (EC_Olimit_Slow, pu_name, PU_Olimit);
#endif
    }
#endif

    if ((PU_Olimit > Olimit) && Olimit_opt) {
      /* split into regions (ORI) */
      pu = Olimit_Region_Insertion (pu, Olimit);
      /* 457243, for 7.2 throttle back LNO when Olimit is reached.
       * For 7.2 LNO runs on the PU, for 7.3 it will run on regions.
       * options: -LNO:ou=1:fusion=0
       * variables: UINT32 Outer_unroll = 1, UINT32 Fusion = 0
       * common/com/config_lno.h
       */
      if (Run_lno || Run_Distr_Array || Run_preopt || Run_autopar) {
	LNO_Outer_Unroll = 1;
	LNO_Fusion = 0;
	if (Show_OPT_Warnings)
#ifdef KEY
	  ErrMsg(EC_LNO_Backoff, demangled_pu_name, LNO_Outer_Unroll,
		 LNO_Fusion);
#else
	  ErrMsg(EC_LNO_Backoff, pu_name, LNO_Outer_Unroll, LNO_Fusion);
#endif
      }
    }

#ifdef KEY
    if (has_demangled_pu_name)
      free (demangled_pu_name);
#endif

    return pu;
} /* Adjust_Opt_Level */

static void
Ipl_Processing (PU_Info *current_pu, WN *pu)
{
    struct DU_MANAGER *du_mgr;
    struct ALIAS_MANAGER *al_mgr;

    MEM_POOL_Push (&MEM_local_pool);

    PU_adjust_addr_flags(Get_Current_PU_ST(), pu);

    if (Run_preopt) {
	du_mgr = Create_Du_Manager(MEM_pu_nz_pool_ptr);
	al_mgr = Create_Alias_Manager(MEM_pu_nz_pool_ptr, pu);
	Check_for_IR_Dump_Before_Phase(TP_IPL, pu, "Pre_Optimizer");
	pu = Pre_Optimizer(PREOPT_IPA0_PHASE, pu, du_mgr, al_mgr);
	Check_for_IR_Dump(TP_IPL, pu, "Pre_Optimizer");
#ifdef Is_True_On
	if (Get_Trace (TKIND_ALLOC, TP_IPA)) {
	    fprintf (TFile, "\n%s%s\tMemory allocation information after"
		     " IPA local pre_opt\n%s%s\n", DBar, DBar, DBar, DBar);
	    MEM_Trace ();
	}
#endif
	Delete_Alias_Manager (al_mgr, MEM_pu_nz_pool_ptr);
	Delete_Du_Manager (du_mgr, MEM_pu_nz_pool_ptr);
    } else {
	Set_Error_Phase ( "IPA Summary" );
	Perform_Procedure_Summary_Phase (pu, du_mgr, al_mgr, 0);
    }

    AliasAnalyzer::Delete_Alias_Analyzer();

    /* Write out the current proc */
    Set_PU_Info_tree_ptr(current_pu, pu);

    Write_PU_Info (current_pu);

    MEM_POOL_Pop (&MEM_local_pool);
    
} /* Ipl_Processing */

/*====================================================================*/
/* Compilation time loop: LNO			 		      */
/*====================================================================*/
static WN *
LNO_Processing (PU_Info *current_pu, WN *pu)
{
  REGION_CS_ITER rgn_iter;

  REGION_CS_ITER_init(&rgn_iter, pu);
  /* PV 457243 for Mongoose 7.2 do just the PU (RID_TYPE_func_entry),
     for Mongoose 7.3 use: RID_TYPE_olimit | RID_TYPE_pragma
     These keeps regions out of LNO for 7.2 */
  for (REGION_CS_NoEarlierSub_First(&rgn_iter, pu, RID_TYPE_func_entry);
       REGION_CS_NoEarlierSub_While(&rgn_iter);
       REGION_CS_NoEarlierSub_Next(&rgn_iter)) {

    WN *rwn;

    rwn = REGION_remove_and_mark(pu, &rgn_iter);
    Is_True(rwn != NULL,
	    ("BE driver, IR inconsistency, LNO loop"));
    if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
      fprintf(TFile,"===== BE driver, LNO loop: %s %d, stacked=%d\n",
	      REGION_CS_ITER_is_pu(&rgn_iter) ? "PU" : "RGN",
	      RID_id(REGION_get_rid(rwn)),
	      !REGION_CS_ITER_is_not_stacked(&rgn_iter));
      RID_WN_Tree_Print(TFile, rwn);
    }

    /* Don't (re-)run LNO or preopt on nested mp PU's */
    /* unless early mp processing was requested.  In which case */
    /* LNO and preopt haven't been run on the nexted mp PU's yet. */
    BOOL is_mp = PU_mp (Get_Current_PU ());
    BOOL needs_lno = PU_mp_needs_lno (Get_Current_PU ());

    if (!is_mp || Early_MP_Processing) {
      if (Run_lno || Run_autopar || (Run_Distr_Array && needs_lno)) {

	if (Early_MP_Processing && is_mp) {
          Free_Dep_Graph(); 
	  Current_Dep_Graph = PU_Info_depgraph_ptr(Current_PU_Info);
	}
	rwn = Perform_Loop_Nest_Optimization(current_pu, pu, rwn, 
          TRUE /*can use alloca*/);
	Set_PU_Info_depgraph_ptr(Current_PU_Info,Current_Dep_Graph);
	if (Current_Dep_Graph) {
	  Set_PU_Info_state(Current_PU_Info,WT_DEPGRAPH,Subsect_InMem);
        } else {
	  Set_PU_Info_state(Current_PU_Info,WT_DEPGRAPH,Subsect_Missing);
        }

	Check_for_IR_Dump(TP_LNOPT, rwn, "LNO");
	if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
	  fprintf(TFile,"===== After LNO, %s %d, stacked=%d\n",
		  REGION_CS_ITER_is_pu(&rgn_iter) ? "PU" : "RGN",
		  RID_id(REGION_get_rid(rwn)),
		  !REGION_CS_ITER_is_not_stacked(&rgn_iter));
	  RID_WN_Tree_Print(TFile, rwn);
	  fdump_tree(TFile, rwn);
	  RID_set_print(TFile,REGION_get_rid(rwn));
	}
      } else if (Run_preopt) {
        DSL_Q1_PREOPT_SESSION q1_session(rwn);
        q1_session.Before(rwn);
	rwn = Perform_Preopt_Optimization(pu, rwn);
        if(q1_session.Active()) Set_PU_Info_tree_ptr(current_pu,rwn);
        q1_session.After(rwn);q1_session.Invalidate();
	Check_for_IR_Dump(TP_GLOBOPT, rwn, "PREOPT");
	if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
	  fprintf(TFile,"===== After PREOPT (:p), %s %d, stacked=%d\n",
		  REGION_CS_ITER_is_pu(&rgn_iter) ? "PU" : "RGN",
		  RID_id(REGION_get_rid(rwn)),
		  !REGION_CS_ITER_is_not_stacked(&rgn_iter));
	  RID_WN_Tree_Print(TFile, rwn);
	  fdump_tree(TFile, rwn);
	  RID_set_print(TFile,REGION_get_rid(rwn));
	}
      }
    } else {
      Free_Dep_Graph(); 
      Current_Dep_Graph = PU_Info_depgraph_ptr(Current_PU_Info);
    }

    if (REGION_CS_ITER_is_not_stacked(&rgn_iter)) /* this is tricky */
      pu = rwn;
    REGION_replace_from_mark(rwn, &rgn_iter);

    if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
      fprintf(TFile,"------------ bottom of LNO loop: -----------\n");
      REGION_consistency_check(pu);
      RID_WN_Tree_Print(TFile,pu);
      if (Run_cg)
	fdump_region_tree(TFile,pu);
      else
	fdump_tree(TFile,pu);
      fprintf(TFile,"--------------------------------------------\n");
    }
  } /* end of compilation time region loop */

  return pu;
} /* LNO_Processing */


/* Misc. processing after LNO is done, PU exists as a whole during this
   procedure */
static void
Post_LNO_Processing (PU_Info *current_pu, WN *pu)
{
    BOOL is_user_visible_pu = (CURRENT_SYMTAB == GLOBAL_SYMTAB + 1) || 
                              ((Language == LANG_F90) &&
			       (CURRENT_SYMTAB == GLOBAL_SYMTAB + 2) &&
			       (!Is_Set_PU_Info_flags(current_pu, PU_IS_COMPILER_GENERATED))) ;

    BOOL is_cuda_device_pu = FALSE;
    if (Run_w2c && CLIST_cuda) {
        const ST& symbol = St_Table[PU_Info_proc_sym(current_pu)];
        const DEVICE_SYMBOL_KIND kind = ST_device_symbol_kind(symbol);
        is_cuda_device_pu = kind == DEVICE_SYMBOL_KERNEL ||
                            kind == DEVICE_SYMBOL_FUNCTION;
#ifdef TARG_NVISA
        if (kind == DEVICE_SYMBOL_NONE && ST_in_global_mem(&symbol))
            is_cuda_device_pu = TRUE;
#endif
    }
    
    /* Only run w2c and w2f on top-level PUs, unless otherwise requested.
     */
    if (Run_w2c && !Run_w2fc_early) {
        if (CLIST_cuda ? is_cuda_device_pu :
            (VHO_DSL_Normalization_Host_Entry ?
             normalization_host_selected :
             (W2C_Should_Emit_Nested_PUs() || is_user_visible_pu))) {
            VHO_FHE_UNLOWERED_GATE_RESULT gate_result;
            FmtAssert(VHO_FHE_Unlowered_Gate_Program_Unit
                          (current_pu, pu, stderr, &gate_result),
                      ("unlowered DSL/FHE node reached whirl2c"));
            if (Cur_PU_Feedback)
                W2C_Set_Frequency_Map(WN_MAP_FEEDBACK);
            W2C_Outfile_Translate_Pu(pu, !CLIST_cuda/*emit_global_decls*/);
            if (CLIST_cuda)
                ++cuda_emitted_pu_count;
            if (VHO_DSL_Normalization_Host_Entry)
                ++normalization_host_emitted_pu_count;
        }
    }
    if (Run_w2f && !Run_w2fc_early) {
	if (W2F_Should_Emit_Nested_PUs() || is_user_visible_pu) {
	    if (Cur_PU_Feedback)
		W2F_Set_Frequency_Map(WN_MAP_FEEDBACK);
	    W2F_Outfile_Translate_Pu(pu);
	}
    }

    /* only write .N file for PU, no need to replace region because
       REGION_remove_and_mark does nothing for pu (rwn is the pu) */
    if (need_lno_output) {
	Set_PU_Info_tree_ptr(current_pu, pu);
	Write_PU_Info(current_pu);
	Verify_SYMTAB (CURRENT_SYMTAB);
    }
} /* Post_LNO_Processing */

static WN *
WOPT_Processing (PU_Info *current_pu, WN *pu, REGION_CS_ITER *rgn_iter,
		 WN *rwn)
{
    rwn = Perform_Global_Optimization (pu, rwn, alias_mgr);
    Check_for_IR_Dump(TP_GLOBOPT, rwn, "WOPT");
    if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
      fprintf(TFile, "===== driver, after Perform_Global_Optimization");
      fprintf(TFile," RGN %d =====\n", RID_id(REGION_get_rid(rwn)));
      RID_WN_Tree_Print(TFile,pu);
      fdump_tree(TFile,rwn);
      fprintf(TFile,"===== driver ---------------------\n");
      fprintf(TFile,"#### Verify_alias, after mainopt, RGN %d\n",
	      RID_id(REGION_get_rid(rwn)));
      Verify_alias(alias_mgr, rwn);
      if (Run_cg) /* cg has to be loaded to run this routine */
	fdump_region_tree(TFile,rwn);
      fprintf(TFile,"#### Verify_alias, done\n");
    }

    return rwn;
} /* WOPT_Processing */

// Performance region loop WOPT-CG
static WN *
Do_WOPT_and_CG_with_Regions (PU_Info *current_pu, WN *pu)
{
    REGION_CS_ITER rgn_iter;
    BOOL Run_region_bounds;
    BOOL cg_one_time = TRUE;

    /* look over whole PU and set up stack model */
    if(!Run_ipsacomp)
      Initialize_Stack_Frame (pu);

    // decide whether the PU has regions that need bounds in it
    { RID *rid = REGION_get_rid(pu);
      Is_True(rid != NULL && RID_TYPE_func_entry(rid) && RID_id(rid) == 0,
	      ("Do_WOPT_and_CG_with_Regions, RID is incorrect"));
      Run_region_bounds = RID_contains_bounds(rid);
      Is_Trace(Get_Trace(TP_REGION, TT_REGION_CG_DEBUG) ||
	       Get_Trace(TP_REGION, TT_REGION_BOUND_DEBUG),
	       (TFile,"Driver, RID_contains_bounds(%s) = %c\n",
		ST_name(PU_Info_proc_sym(current_pu)),
		Run_region_bounds ? 'T' : 'F'));
    }

    // One alias_mgr for all regions (both cg and wopt need it).
    // this is the alias manager for all region instances of
    // MainOpt and CG. Preopt uses it's own local alias manager,
    // one for each region. Deleted by Post_Process_PU.
    if (((Run_wopt || (Run_vsaopt || Run_ipsaopt)) || Run_region_bounds) && alias_mgr == 0)
      alias_mgr = Create_Alias_Manager(MEM_pu_nz_pool_ptr, pu);

    // Create the region boundary sets, be/region/region_bounds.cxx
    if (Run_region_bounds) {
      Set_Error_Phase("Generate Region Boundaries");
      Generate_region_boundaries(pu, alias_mgr);
    }

    // region loop
    // 1) This iterator first finds the enclosing block for each region so
    //    the region can be replaced once it it processed.
    // 2) REGION_remove_and mark pulls the region out of the WHIRL tree
    //    so we can process it independently, put back by
    //    REGION_replace_from_mark
    // 3) Process_pragma_options changes the compile options based on region
    //    pragmas in the code.
    
    REGION_CS_ITER_init(&rgn_iter, pu);
    for (REGION_CS_NoEarlierSub_First(&rgn_iter, pu,
	   (RID_TYPE)(RID_TYPE_olimit | RID_TYPE_pragma | RID_TYPE_loop));
	 REGION_CS_NoEarlierSub_While(&rgn_iter);
	 REGION_CS_NoEarlierSub_Next(&rgn_iter)) {
      WN *rwn;
      BOOL need_options_pop = FALSE;

      rwn = REGION_remove_and_mark(pu, &rgn_iter);

      Is_True(rwn != NULL, ("BE driver, IR inconsistency, WOPT-CG loop"));
      Is_True(REGION_get_rid(rwn) != NULL, ("BE driver, NULL RID"));
      Is_True(RID_type(REGION_get_rid(rwn)) != RID_TYPE_undefined,
	      ("BE driver, undefined RID type"));

      Set_Current_Region_For_Trace( RID_id(REGION_get_rid(rwn)) );

      if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
	fprintf(TFile,"===== BE driver, WOPT-CG loop: %s %d, stacked=%d\n",
		REGION_CS_ITER_is_pu(&rgn_iter) ? "PU" : "RGN",
		RID_id(REGION_get_rid(rwn)),
		!REGION_CS_ITER_is_not_stacked(&rgn_iter));
	RID_WN_Tree_Print(TFile, rwn);
      }

#ifndef KEY
      // process any region or PU level options pragmas
      { RID *rid = REGION_get_rid(rwn);
	Is_True(rid != NULL, ("BE driver, NULL rid inside region loop"));
	if (RID_options(rid) != NULL) {
	  Options_Stack->Process_Pragma_Options(RID_options(rid));
	  need_options_pop = TRUE;
	} 
      }
#endif

      if (Show_Progress) {
	if (rwn != pu)
	  fprintf(stderr, "... compiling region (%d)\n", 
		  RID_id(REGION_get_rid(rwn)));
	else if (!cg_one_time)	/* must have had regions in pu */
	  fprintf(stderr, "... compiling program unit\n");
      }
      /* if we are processing a region, add that to the name */
      Save_Cur_PU_Name (ST_name(PU_Info_proc_sym(current_pu)), 
			RID_id(REGION_get_rid(rwn)));

      /* Add instrumentation here for wopt. */
      if (Instrumentation_Enabled
	  && (Instrumentation_Type_Num & WHIRL_PROFILE)
	  && (Instrumentation_Phase_Num == PROFILE_PHASE_BEFORE_WOPT)) {
	WN_Instrument(rwn, PROFILE_PHASE_BEFORE_WOPT); 
      } else if (Feedback_Enabled[PROFILE_PHASE_BEFORE_WOPT]) {
	WN_Annotate(rwn, PROFILE_PHASE_BEFORE_WOPT, &MEM_pu_pool);
      }
      Set_Error_Phase ( "Before WOPT" );

      if (Run_wopt/* || (Run_vsaopt || Run_ipsaopt)*/) {
	rwn = WOPT_Processing (current_pu, pu, &rgn_iter, rwn);
        if (WN_opcode(rwn) == OPC_FUNC_ENTRY)
          Verify_SYMTAB (CURRENT_SYMTAB);
	if ( Cur_PU_Feedback ) {
	  Cur_PU_Feedback->Verify("after WOPT");
	}
      }

      /* we may still have to print the .O file:		   */
      /* (Olimit stops optimization for one PU but not all)	   */
      /* only write .O file for PU, no need to replace region	   */
      /* because REGION_remove_and_mark does nothing for pu	   */
      if (need_wopt_output && REGION_CS_ITER_is_not_stacked(&rgn_iter)) {
	Set_PU_Info_tree_ptr(current_pu, rwn);
	Write_PU_Info(current_pu);
      }


      /* in case wopt cleared it (temporary backwards-compatibility) */
      Save_Cur_PU_Name (ST_name(PU_Info_proc_sym(current_pu)), 
		RID_id(REGION_get_rid(rwn)));

      /* Add instrumentation here for cg. */
      if (Instrumentation_Enabled
	  && (Instrumentation_Type_Num & WHIRL_PROFILE)
	  && (Instrumentation_Phase_Num == PROFILE_PHASE_BEFORE_CG)) {
	rwn = WN_Lower(rwn, LOWER_SCF, NULL, 
		       "Lower structured control flow");
	WN_Instrument(rwn, PROFILE_PHASE_BEFORE_CG);
      } else if (Feedback_Enabled[PROFILE_PHASE_BEFORE_CG]) {
	rwn = WN_Lower(rwn, LOWER_SCF, NULL, 
		       "Lower structured control flow");
	WN_Annotate(rwn, PROFILE_PHASE_BEFORE_CG, &MEM_pu_pool);
      }
      Set_Error_Phase ( "Before CG" );

      if (Run_cg) { /* lower for cg */
	Set_Error_Phase ("Lowering");
        WB_LWR_Initialize(rwn, alias_mgr);

    /* lowering MLDID/MSTID before lowering to CG */
	if (!Run_wopt ||
	    // OSP 421, MLDID/MSTID is not lowered.
	    Query_Skiplist (WOPT_Skip_List, Current_PU_Count()) ) {

      rwn = WN_Lower(rwn, LOWER_MLDID_MSTID, alias_mgr, 
                       "Lower MLDID/MSTID when not running WOPT");
#ifdef KEY // bug 7298: this flag could have been set by LNO's preopt
      Clear_BE_ST_pu_has_valid_addr_flags(PU_Info_proc_sym(current_pu)); 
#endif
    }
 
#if defined(EMULATE_FLOAT_POINT) && defined(TARG_SL)
 	rwn = WN_Lower(rwn, LOWER_TO_CG | LOWER_FP_EMULATE, alias_mgr, "Lowering to CG/Lowering float point emulate");
#else
	rwn = WN_Lower(rwn, LOWER_TO_CG, alias_mgr, "Lowering to CG");
#endif
#ifdef TARG_IA64
	if (Only_Unsigned_64_Bit_Ops &&
	    (!Run_wopt || Query_Skiplist (WOPT_Skip_List, Current_PU_Count()))) 	  U64_lower_wn(rwn, FALSE);
#endif
        WB_LWR_Terminate();
	if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
	  fprintf(TFile,"===== driver, after lowering\n");
	  RID_WN_Tree_Print(TFile,rwn);
	}

#ifdef TARG_NVISA
        // we want up-to-date addr_saved info
        // in case original addr_saved got optimized away,
        // in which case cg can avoid using local memory.
        Set_BE_ST_pu_needs_addr_flag_adjust(Get_Current_PU_ST());
        PU_adjust_addr_flags(Get_Current_PU_ST(), rwn);
#endif

	if ( Cur_PU_Feedback ) {
	  Cur_PU_Feedback->Verify("after LOWER_TO_CG");
	}

	if (cg_one_time) {  /* do this before processing part of PU */
	  cg_one_time = FALSE;
	  /* move data layout to after whirl lowering	*/
	  Set_Error_Phase("Data Layout");
    	  /* look over whole PU and calculate size of actual area */
    	  Calculate_Stack_Frame_Sizes (rwn);	
	  CG_PU_Initialize(pu);
	}

	if (!REGION_CS_ITER_is_not_stacked(&rgn_iter) ||
	    !REGION_CS_ITER_is_pu(&rgn_iter)) { /* pass over region */
	  DST_IDX tmp_idx;
	  WN *compiled_block;
	  tmp_idx.byte_idx = DST_INVALID_BYTE_IDX; /* mark DST as NULL */
	  FmtAssert(PU_has_region (Get_Current_PU ()),
		    ("BE driver, found region when SYMTAB_has_rgn is off"));
	  if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
	    fprintf(TFile,
		    "===== driver, before CG_Generate_Code (region)\n");
	    RID_WN_Tree_Print(TFile,rwn);
	    RID_set_print(TFile,REGION_get_rid(rwn));
	  }
	  compiled_block = CG_Generate_Code(rwn, alias_mgr, tmp_idx, TRUE);
	  rwn = compiled_block;
	  if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
	    fprintf(TFile,
		    "===== driver, after CG_Generate_Code\n");
	    RID_WN_Tree_Print(TFile,rwn);
	  }
	} // if (!REGION_CS_ITER_is_not_stacked(&rgn_iter) ||
      } // if (Run_cg)

      if (REGION_CS_ITER_is_not_stacked(&rgn_iter)) /* this is tricky */
	pu = rwn;
      REGION_replace_from_mark(rwn, &rgn_iter);
      // put options back the way they were
      if (need_options_pop)
	Options_Stack->Pop_Current_Options();
      if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
	fprintf(TFile,
		"------------ bottom of WOPT-CG loop: ------------\n");
	Is_True(REGION_consistency_check(pu),(""));
	RID_WN_Tree_Print(TFile,pu);
	if (Run_cg)
	  fdump_region_tree(TFile,pu);
	else
	  fdump_tree(TFile,pu);
	fprintf(TFile,"--------------------------------------------\n");
      }
      if (rwn != pu)
	Report_CG_Region_Timing ( Tim_File, Cur_PU_Name );
    }
    Verify_SYMTAB (CURRENT_SYMTAB);
    return pu;
} /* Do_WOPT_and_CG_with_Regions */


static void
Post_Process_Backend (PU_Info *current_pu, WN *pu)
{
  if (Run_cg) {
    if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
      fprintf(TFile,"BE driver, Post_Process_Backend "
	      "+++++++++++++++++++++++++++++++\n");
      RID_WN_Tree_Print(TFile,pu);
      fdump_region_tree(TFile,pu);
      fprintf(TFile,"BE driver, Post_Process_Backend "
	      "+++++++++++++++++++++++++++++++\n");
      fprintf(TFile,"Right before CG_Generate_Code (PU)\n");
    }

    CG_Generate_Code(pu, alias_mgr, PU_Info_pu_dst(current_pu), FALSE);
    CG_PU_Finalize();
  }
  // Delete alias manager after CG finished, PV 525127, 527977
  if (alias_mgr) {
    // do not delete alias manager, will be used in IPSA::Emit to emit whirl
    if(!Run_ipsacomp) {
      Delete_Alias_Manager(alias_mgr, MEM_pu_nz_pool_ptr);
    }
    alias_mgr = NULL;
  }

  AliasAnalyzer::Delete_Alias_Analyzer();
} /* Post_Process_Backend */



extern "C" {
  extern void Process_Fill_Align_Pragmas (WN* func_wn);
  extern void Rewrite_Pragmas_On_Structs (WN* block_wn, WN* wn);
}

/***********************************************************************
 *
 * Find all EH regions in the PU, and mark their INITOs as used.
 *
 ***********************************************************************/
static void Update_EHRegion_Inito_Used (WN *wn) {
  if (!wn) return;
  
  OPERATOR opr = WN_operator(wn);

  if (opr == OPR_REGION && WN_ereg_supp(wn)) {
    INITO_IDX ino_idx = WN_ereg_supp(wn);
#ifdef TARG_IA64
    // Note a special case of try label when
    // INITV_kind(INITO_val(ino_idx)) == INITVKIND_LABEL,
    // Shouldn't set the flag ST_IS_NOT_USED
    // Just reserve the value which gfecc pass through
    if (INITV_kind(INITO_val(ino_idx)) != INITVKIND_LABEL){                
      ST *st = INITO_st(ino_idx);
      Clear_ST_is_not_used(st);
    }
#else
    ST *st = INITO_st(ino_idx);
    Clear_ST_is_not_used(st);
#endif
  }

  // now recurse
  if (opr == OPR_BLOCK) {
    WN *kid = WN_first (wn);
    while (kid) {
      Update_EHRegion_Inito_Used(kid);
      kid = WN_next(kid);
    }
  } else {
    for (INT kidno=0; kidno<WN_kid_count(wn); kidno++) {
      Update_EHRegion_Inito_Used(WN_kid(wn,kidno));
    }
  }
}

/***********************************************************************
 *
 * This pass is called after preopt+lno+mplowering. 
 * Any of those passes may have deleted EH-regions, but left the
 * INITO sts for those regions hanging around.
 * This pass will search for all used INITOs, and mark the rest unused.
 *
 ***********************************************************************/
static void Update_EHRegion_Inito (WN *pu) {
  INT i;
  INITO *ino;

  // first mark all EH-region STs unused.
  // But as a special case when INITV_kind(INITO_val(ino)) == INITVKIND_LABEL
  // gfecc have set the flag ST_IS_NOT_USED, so though we needn't remarked 
  // it to ST_IS_NOT_USED again, but it's OK as long as don't set this flag 
  // when Update_EHRegion_Inito_Used.
  FOREACH_INITO (CURRENT_SYMTAB, ino, i) {
    ST *st = INITO_st(ino);
    if (ST_sclass(st) == SCLASS_EH_REGION ||
        ST_sclass(st) == SCLASS_EH_REGION_SUPP) {
      Set_ST_is_not_used(st);
    }
  }

  // now find INITO sts that are referenced in WHIRL,
  // and mark them used.
  // Not all the INITO sts referenced in WHIRL will be used.
  Update_EHRegion_Inito_Used (pu);
}

/* A sealed Low device product is already executable source-emission input.
 * Verify it in the driver-owned active PU before any VHO/ABI/address rewrite;
 * never recertify a changed product inside a source printer. Other inputs
 * retain their existing pipeline. No new be.so dependency is introduced.
 * Contract: doc/AI-COMPILER-SEARCH-M5-DEVICE-BRIDGE-v1.0.md. */
#include "selected_device_driver.inc"

static BOOL
BE_tensor_selected_cuda_input(WN *pu)
{
    if(!pu || WN_operator(pu)!=OPR_FUNC_ENTRY) return FALSE;
    const char *level=ST_tensor_metadata(WN_st_idx(pu),"tensor.bridge.level");
    const char *schema=ST_tensor_metadata(WN_st_idx(pu),"tensor.bridge.schema");
    const char *stamp=ST_tensor_metadata(WN_st_idx(pu),"tensor.bridge.key");
    const BOOL q6c=ST_tensor_metadata(WN_st_idx(pu),"tensor.q6c.schema")!=NULL;
    if(q6c) level=ST_tensor_metadata(WN_st_idx(pu),"tensor.q6c.level");
    if(!q6c && !level && !schema && !stamp) return FALSE;
    FmtAssert(q6c || (schema && !strcmp(schema,"selected-mla-native-v1")),("unsupported selected bridge schema"));
    FmtAssert(Run_w2c && CLIST_cuda && !Run_lno && !Run_preopt && !Run_wopt &&
        !Run_vsaopt && !Run_ipsaopt && !Run_cg && !Run_ipl && !VHO_DSL_Enable_WOPT &&
        !Instrumentation_Enabled && level && !strcmp(level,"low"),
        ("selected bridge input requires CUDA-only emission of verified Low WHIRL"));
    try {
#ifdef KEY
        FmtAssert(OPT_Cyg_Instrument==0,("selected bridge CUDA does not admit instrumentation"));
#endif
        if(q6c) VHO_q6c_check_key(pu,"low");
        else FmtAssert(stamp && VHO_tensor_bridge_key(pu)==stamp,("selected bridge driver rejected stale Low WHIRL"));
    } catch(const std::exception &error) {
        FmtAssert(FALSE,("selected bridge driver key: %s",error.what()));
    }
    return TRUE;
}

/* Run ordinary active-PU backend phases, or print an already verified Low
 * bridge product without introducing another algorithm/ABI transformation. */
static void
Backend_Processing (PU_Info *current_pu, WN *pu)
{
    if(BE_tensor_selected_cuda_input(pu)) {
        Post_LNO_Processing(current_pu,pu);
        return;
    }
    {
	/* Always process the first PU for fill-align, since that one contains
	 * the pragmas for global symbols. And, because of IPA, we cannot
	 * depend on the SYMTAB_id being 1 for the first PU.
	 */
	static BOOL done_first_pu = FALSE;
	BOOL needs_fill_align_lowering =
	    PU_needs_fill_align_lowering (Get_Current_PU ());
	if (needs_fill_align_lowering || !done_first_pu) {
	    Process_Fill_Align_Pragmas (pu);
	    done_first_pu = TRUE;
	}
    }

#ifdef KEY
    BOOL need_options_pop = FALSE;

    // process any PU level options pragmas
    WN *block = WN_func_pragmas(pu); 
    for (WN *pragwn = WN_first(block); pragwn; pragwn = WN_next(pragwn))
      if (WN_pragma(pragwn) == WN_PRAGMA_OPTIONS) {
	ST *st = WN_st(pragwn);
	TCON *tc = &Tcon_Table[ST_tcon (st)];
	Options_Stack->Process_Pragma_Options(Targ_String_Address(*tc));
	need_options_pop = TRUE;
      } 
#endif

    PU_adjust_addr_flags(Get_Current_PU_ST(), pu);

    if (Run_MemCtr)
	MemCtr_Add (pu);

    /* Make sure that RETURN_VAL nodes, Return_Val_Preg references and
       MLDID/MSTID nodes have been lowered. This requires its own pass
       because it may have to go back to change the previous CALL statement
       to add a fake parameter. */
    if (WHIRL_Return_Val_On || WHIRL_Mldid_Mstid_On) {
        Is_True(WHIRL_Return_Val_On && WHIRL_Mldid_Mstid_On,
	        ("-INTERNAL:return_val and -INTERNAL:mldid_mstid must be on the same time"));
	pu = WN_Lower (pu, LOWER_RETURN_VAL, NULL,
		       "RETURN_VAL & MLDID/MSTID lowering");
    }

#ifdef KEY // bug 9171
    if (Run_autopar && Early_MP_Processing) {
      Early_MP_Processing = FALSE;
      ErrMsg (EC_No_Apo_Early_Mp);
    }
#endif

    /* If early mp processing has been requested, then do it before running
       lno/preopt. */
    BOOL has_mp = PU_has_mp (Get_Current_PU ());
    if (has_mp && Early_MP_Processing) {
	Set_PU_Info_depgraph_ptr(Current_PU_Info,Current_Dep_Graph);
	Set_PU_Info_state(Current_PU_Info,WT_DEPGRAPH,Subsect_InMem);

	Set_Error_Phase ( "MP Lowering" );
        WB_LWR_Initialize(pu, NULL);
	pu = WN_Lower (pu, LOWER_MP, NULL, "Before MP Lowering");
        Verify_No_MP(WN_func_body(pu));
//Bug 4688
#ifdef KEY
        extern void Post_MP_Processing (WN *);
        Post_MP_Processing (PU_Info_tree_ptr(Current_PU_Info));
#endif
        WB_LWR_Terminate();
    }

    // annotation map should be constructed before LNO
    WN_MEMOP_ANNOT_MGR_Constructor mem_annot_mgr;

    /* Add instrumentation here for lno. */
    if( Instrumentation_Enabled
	&& (Instrumentation_Type_Num & WHIRL_PROFILE)
	&& (Instrumentation_Phase_Num == PROFILE_PHASE_BEFORE_LNO)) {
	WN_Instrument(pu, PROFILE_PHASE_BEFORE_LNO); 
    } else if ( Feedback_Enabled[PROFILE_PHASE_BEFORE_LNO] ) {
      WN_Annotate(pu, PROFILE_PHASE_BEFORE_LNO, &MEM_pu_pool);   
    }
    Set_Error_Phase ( "LNO Processing" );

    if (Run_lno || Run_Distr_Array || Run_preopt || Run_autopar) {
#ifdef KEY // to avoid assertion in PU that represents file-scope asm statement
	if (! (WN_operator(pu) == OPR_FUNC_ENTRY && 
	       ST_asm_function_st(*WN_st(pu)))) 
#endif
	pu = LNO_Processing (current_pu, pu);/* make -O0, -O1, -O2 a bit faster*/
#ifndef KEY 
	// Bug 7283 - the following code cannot handle the case where multiple
	// fields of struct are used in a region. Only the field pointed to by
	// the pragma offset will be replaced.
	if (Run_autopar)
	    Rewrite_Pragmas_On_Structs (NULL, WN_func_body(pu));
#endif
    }

    /* First round output (.N file, w2c, w2f, etc.) */
    BE_DSL_selected_device(current_pu,pu);
    Set_Error_Phase ( "Post LNO Processing" );
    Post_LNO_Processing (current_pu, pu);
    if (!(Run_wopt || (Run_vsaopt || Run_ipsaopt)) && !Run_cg) return;

#ifdef KEY // bug 7741
    if (Run_lno && (Run_wopt || (Run_vsaopt || Run_ipsaopt))) {
      // Adapted from code in PU_adjust_addr_flags()
      // Some LDAs may have been removed in preopt, so recompute
      // addr_saved flag.
      Clear_local_symtab_addr_flags(Scope_tab[CURRENT_SYMTAB]);
      Recompute_addr_saved_stmt (pu);
      if (!PU_ftn_lang (Get_Current_PU()))
        Set_addr_saved_stmt(pu, CXX_Alias_Const ||
           (OPT_IPA_addr_analysis && PU_ipa_addr_analysis(Get_Current_PU())));
    }
#endif

    Verify_SYMTAB (CURRENT_SYMTAB);

    /* If no early mp processing has been requested, then do it after running
     * lno/preopt. Do this whether or not wopt is to be run.
     * If we were just running LNO,
     * then the above call to Post_LNO_Processing has written out the
     * WHIRL file and thereby mangled current_pu, so we cannot do the
     * MP lowering.
     * To support an option to see post-LNO, post MP-lowered output,
     * maybe we can just move the call to the lowerer before
     * Post_LNO_Processing.
     */
    has_mp = PU_has_mp (Get_Current_PU ());
    if (has_mp && !Early_MP_Processing) {
	Set_Error_Phase ( "MP Lowering" );
        WB_LWR_Initialize(pu, NULL);
	pu = WN_Lower (pu, LOWER_MP, NULL, "Before MP Lowering");
#ifdef KEY
// Bug 4411
        extern void Post_MP_Processing (WN *);
        Post_MP_Processing (PU_Info_tree_ptr(Current_PU_Info));
#endif
        WB_LWR_Terminate();
    }

#ifdef KEY
    if (PU_cxx_lang (Get_Current_PU()) || PU_java_lang (Get_Current_PU()))
#endif
    Update_EHRegion_Inito (pu);

#if defined(TARG_IA64)
    /* Generate EH range table for PU.  The high and low labels are
     * filled in during code generation.
     */
    // trace the info of updated EH INITO      
    if (Get_Trace (TP_EH, 0x0004)) {
      fprintf (TFile, "=======================================================================\n");
      fprintf (TFile, "\t  Used EH INITO info for PU: %s \t\n", 
		      ST_name (current_pu->proc_sym));
      fprintf (TFile, "\t  (After Update_EHRegion_Inito) \t\n");
      fprintf (TFile, "=======================================================================\n");
      EH_Dump_INITOs (pu, TFile);
    }
#endif

    if (Run_cg) 
	EH_Generate_Range_List(pu);

    BOOL save_run_wopt = Run_wopt; 
    // I believe I can assert that WN_operator(pu) == OPR_FUNC_ENTRY
    // here, but I won't, simply because I don't need to. Might as
    // well check. -- RK 990713
    if (Run_wopt &&
	(WN_operator(pu) == OPR_FUNC_ENTRY) &&
	ST_asm_function_st(*WN_st(pu))) {
      // Throttle WOPT; we don't want it for PU's that merely wrap up
      // file-scope asm statements.
      Run_wopt = FALSE;
    }

    Set_Error_Phase ( "WOPT/CG Processing" );
    pu = Do_WOPT_and_CG_with_Regions (current_pu, pu);

    Run_wopt = save_run_wopt;

    Set_Error_Phase ( "Post Backend Processing" );
    Post_Process_Backend (current_pu, pu);

#ifdef KEY
    if (need_options_pop)
      Options_Stack->Pop_Current_Options();
#endif
#ifdef KEY // bug 9651
    WN_Reset_Num_Delete_Cleanup_Fns();
#endif
} /* Backend_Processing */

#if defined(TARG_SL)
BOOL Walk_And_Insert_Init_Buf(WN* wn, WN* block)
{  
  OPERATOR opr=WN_operator(wn);
  if( opr == OPR_PRAGMA && WN_pragma( wn ) == WN_PRAGMA_PREAMBLE_END ) {
    TY_IDX ty;
    ST *st;

    ty = Make_Function_Type( MTYPE_To_TY( MTYPE_V ) );
    
    if(Sl2_Ibuf_Name==NULL)		
      st = Gen_Intrinsic_Function( ty, "cmp_init_sl_buf" );
    else
      st = Gen_Intrinsic_Function( ty, Sl2_Ibuf_Name );
	
    Clear_PU_no_side_effects( Pu_Table[ST_pu( st )] );
    Clear_PU_is_pure( Pu_Table[ST_pu( st )] );
    Set_PU_no_delete( Pu_Table[ST_pu( st )] );

    WN *call_initbuf = WN_Call( MTYPE_V, MTYPE_V, 0, st );
    WN_Set_Call_Default_Flags(call_initbuf );		
    WN_INSERT_BlockBefore(block, wn, call_initbuf);
    return TRUE;
  }
  else if(opr==OPR_BLOCK) {
    for ( WN* stmt = WN_first( wn ); stmt; stmt = WN_next( wn) )
      if(Walk_And_Insert_Init_Buf( stmt, wn ))
        return TRUE;
  }
  else {
    for ( INT32 i = 0; i < WN_kid_count( wn ); i++ )
      if(Walk_And_Insert_Init_Buf( WN_kid( wn, i ), wn ))
        return TRUE;
  }
  return FALSE;

}
#endif

#ifdef TARG_RISCV64
// Recognize the contiguous sync and C/C++ atomic intrinsic
// families in intrn_entry.def. The WHIRL IDs survive frontend spelling changes.
static bool
RV64_Atomic_Intrinsic(INTRINSIC intrinsic)
{
  return (intrinsic >= INTRN_ADD_AND_FETCH_I1 && intrinsic <= INTRN_SYNCHRONIZE) ||
         (intrinsic >= INTRN_ATOM_XCHG_1 && intrinsic <= INTRN_ATOM_LOCK_FREE);
}

// Test both components of the machine-type class because complex values can
// appear in a return signature or as intermediate expression operands.
static bool
RV64_Floating_Mtype(TYPE_ID mtype)
{
  return MTYPE_is_float(mtype) || MTYPE_is_complex(mtype);
}

// Reject unsupported carriers before lowering. Only outgoing aggregate
// arguments may request a caller-owned copy. The return path separately
// selects a hidden result address through Get_Return_Info.
static const char *
RV64_ABI_Value_Rejection(TY_IDX type, bool argument = false, bool outgoing = false)
{
  if (RV64_Floating_Mtype(TY_mtype(type)) && !RV64_Real_Registers_Enabled(TY_mtype(type))) {
    return "RV64 CG does not support floating-point or complex values";
  }
  if (Is_Target_32bit() && (!Is_Simple_Type(Ty_Table[type]) ||
      (TY_size(type) > 4 && !RV64_LP64D_Real(TY_mtype(type))))) {
    return "RV32I CG does not yet support aggregate or multi-register arguments and returns";
  }
  if ((outgoing && RV64_Indirect_Aggregate(type)) ||
      (argument ? RV64_Aggregate_Argument_Words(type) : RV64_LP64_Integer_Struct_Words(type))) {
    return NULL;
  }
  if (!Is_Simple_Type(Ty_Table[type]) || TY_size(type) > 8) {
    return "RV64 CG does not support aggregate or wide calling conventions";
  }
  return NULL;
}

// A language-mandated result slot already occupies formal zero. Validate
// both ends before ordinary parameter lowering consumes that pointer once.
// ABI-classified memory returns still go through Get_Return_Info.
static bool
RV64_Explicit_Result_Slot(TY_IDX type, const WN *site)
{
  if (!site || Is_Target_32bit() || !TY_has_prototype(type) || TY_is_varargs(type) ||
      TY_mtype(TY_ret_type(type)) != MTYPE_V)
    return false;
  const TY_IDX slot = Tylist_Table[TY_parms(type)];
  if (!slot || TY_kind(slot) != KIND_POINTER ||
      TY_kind(TY_pointed(slot)) != KIND_STRUCT)
    return false;
  if (WN_operator(site) == OPR_FUNC_ENTRY) {
    if (!WN_num_formals(site))
      return false;
    const TY_IDX formal = ST_type(WN_st(WN_formal(site, 0)));
    return TY_kind(formal) == KIND_POINTER && TY_pointed(formal) == TY_pointed(slot);
  }
  if (!WN_num_actuals(site) || WN_rtype(site) != MTYPE_V)
    return false;
  const WN *addr = WN_actual(site, 0);
  return addr && WN_operator(addr) == OPR_PARM && WN_Parm_By_Value(addr) &&
         TY_kind(WN_ty(addr)) == KIND_POINTER &&
         TY_pointed(WN_ty(addr)) == TY_pointed(slot);
}

// Validate signatures before shared lowering. Entries and calls share
// ABI checks. Unprototyped direct calls may pass indirect record copies
// because their addresses require no default argument promotions.
static const char *
RV64_Prototype_Rejection(TY_IDX type, const WN *site)
{
  const WN *call = WN_operator(site) == OPR_FUNC_ENTRY ? NULL : site;
  const bool variadic = TY_is_varargs(type);
  if (variadic && (!TY_has_prototype(type) || Tylist_Table[TY_parms(type)] == 0 ||
                   TY_mtype(TY_ret_type(type)) == MTYPE_M)) {
    return "RV64 CG does not support variadic calling conventions";
  }
  if (TY_has_optional_args(type)) {
    return "RV64 CG requires fixed, prototyped scalar calls";
  }
  const TY_IDX result = TY_ret_type(type);
  if (call && !TY_has_prototype(type)) {
    if (WN_operator(call) != OPR_CALL || Tylist_Table[TY_parms(type)] != 0) {
      return "RV64 CG requires fixed, prototyped scalar calls";
    }
    for (INT i = 0; i < WN_num_actuals(call); ++i) {
      const WN *parm = WN_actual(call, i);
      if (WN_operator(parm) != OPR_PARM || !WN_Parm_By_Value(parm) ||
          !RV64_Indirect_Aggregate(WN_ty(parm)))
        return "RV64 CG requires fixed, prototyped scalar calls";
    }
  }
  if (TY_return_in_mem(result) ||
      (TY_return_to_param(type) && !RV64_Explicit_Result_Slot(type, site))) {
    return "RV64 CG does not support aggregate or wide calling conventions";
  }
  if (Is_Target_32bit() || (!RV64_Indirect_Aggregate(result) &&
                           RV64_LP64D_Mixed_Return_FP_Slot(result) < 0)) {
    if (const char *reason = RV64_ABI_Value_Rejection(result)) {
      return reason;
    }
  }
  INT float_params = 0;
  for (TYLIST_IDX parm = TY_parms(type); Tylist_Table[parm] != 0; ++parm) {
    if (variadic && TY_mtype(Tylist_Table[parm]) == MTYPE_M) {
      return "RV64 CG does not support variadic calling conventions";
    }
    const TYPE_ID mtype = TY_mtype(Tylist_Table[parm]);
    if (!call && RV64_LP64D_Complex_Formal(mtype)) {
      float_params += 2;
    } else {
      if (const char *reason = RV64_ABI_Value_Rejection(Tylist_Table[parm], true, call != NULL)) {
        return reason;
      }
      UINT64 offset = 0;
      BOOL first_fp;
      const INT pair = Target_ABI == ABI_lp64d
          ? RV64_Record_Pair(Tylist_Table[parm], first_fp) : 0;
      // Account for pairs before checking later scalar FP formals. Pairs
      // that cannot fit as a unit fall back to the integer convention.
      if (pair && float_params + pair <= MAX_NUMBER_OF_FLOAT_REGISTER_PARAMETERS)
        float_params += pair;
      if (RV64_LP64D_Real(mtype) ||
          (float_params < MAX_NUMBER_OF_FLOAT_REGISTER_PARAMETERS &&
           RV64_LP64D_Real_Record_Argument(Tylist_Table[parm], offset) != MTYPE_UNKNOWN))
        ++float_params;
    }
    if (float_params > MAX_NUMBER_OF_FLOAT_REGISTER_PARAMETERS) {
      return "RV64 LP64D CG does not support floating-point arguments outside fa0-fa7";
    }
  }
  return NULL;
}

// Inspect one mapped node while its original opcode and call type are intact.
// Admit typed modern and legacy atomic calls on A profiles and scalar F/D
// on RV64GC/V.
// Shared lowering decomposes LP64D single-precision complex expressions.
// Inline assembly statements use the common operand and clobber lowering.
// CG validates each atomic intrinsic's operands, ordering and lowering scope.
// The RISC-V multiply expander validates products after array lowering.
static const char *
RV64_Node_Rejection(const WN *wn)
{
  switch (WN_operator(wn)) {
    case OPR_FUNC_ENTRY:
      if (ST_asm_function_st(*WN_st(wn))) {
        return "RV64 CG does not support inline assembly";
      }
      return RV64_Prototype_Rejection(ST_pu_type(WN_st(wn)), wn);
    case OPR_DIV:
    case OPR_REM:
    case OPR_MOD:
      if (Is_Target_32bit()) {
        return "RV32I CG does not yet lower multiply, divide or remainder to runtime calls";
      }
      break;
    case OPR_ASM_STMT:
      return NULL;
    case OPR_ASM_EXPR:
      return "RV64 CG does not support inline assembly";
    case OPR_INTRINSIC_CALL:
    case OPR_INTRINSIC_OP:
      if (RV64_Atomic_Intrinsic(WN_intrinsic(wn))) {
        if (Is_Target_32bit()) {
          return "RV32I CG requires an atomic extension for this operation";
        }
        if (Target_ISA == TARGET_ISA_rv64im) {
          return "RV64 CG does not support atomic operations under RV64IM";
        }
        const INTRINSIC intrinsic = WN_intrinsic(wn);
        const bool read = WN_operator(wn) == OPR_INTRINSIC_OP &&
                          (intrinsic == INTRN_ATOM_LOAD_N ||
                           (intrinsic == INTRN_ATOM_LOCK_FREE && WN_kid_count(wn) == 1));
        const bool call = WN_operator(wn) == OPR_INTRINSIC_CALL &&
                          (intrinsic == INTRN_FETCH_AND_ADD_I8 || intrinsic == INTRN_FETCH_AND_XOR_I8 ||
                           intrinsic == INTRN_SYNCHRONIZE || intrinsic == INTRN_ATOM_LOAD ||
                           (intrinsic >= INTRN_ATOM_STORE_1 && intrinsic <= INTRN_ATOM_STORE_N_8) ||
                           intrinsic == INTRN_ATOM_THREAD_FENCE ||
                           intrinsic == INTRN_ATOM_SIGNAL_FENCE ||
                           (WN_kid_count(wn) == 4 && ATOMIC_Address_Exchange_Width(intrinsic) != 0));
        ATOMIC_RMW_FORM form;
        const INT count = WN_kid_count(wn);
        const bool native_rmw = WN_operator(wn) == OPR_INTRINSIC_CALL &&
                                (count == 2 || count == 3) && ATOMIC_Decode_RMW(intrinsic, form);
        bool boolean_cas = false;
        const bool compare_exchange = WN_operator(wn) == OPR_INTRINSIC_CALL &&
                                       (ATOMIC_Ordered_CAS_Width(intrinsic, count) != 0 ||
                                        ATOMIC_Legacy_CAS_Width(intrinsic, count, boolean_cas) != 0);
        if (!read && !call && !native_rmw && !compare_exchange) {
          return "RV64 CG does not support this atomic intrinsic";
        }
      }
      break;
    case OPR_CALL:
    case OPR_PICCALL:
    case OPR_ICALL: {
      const bool indirect = WN_operator(wn) == OPR_ICALL;
      const TY_IDX type = indirect ? WN_ty(wn) : ST_pu_type(WN_st(wn));
      if (TY_is_varargs(type)) {
        for (INT index = 0; index < WN_num_actuals(wn); ++index) {
          const WN *parm = WN_actual(wn, index);
          if (WN_operator(parm) != OPR_PARM || TY_mtype(WN_ty(parm)) == MTYPE_M) {
            return "RV64 CG does not support aggregate variadic arguments";
          }
        }
      }
      return RV64_Prototype_Rejection(type, wn);
    }
    case OPR_PARM:
      return RV64_ABI_Value_Rejection(WN_ty(wn), true, WN_Parm_By_Value(wn));
    case OPR_IDNAME:
      if (ST_sclass(WN_st(wn)) == SCLASS_FORMAL_REF) {
        return "RV64 CG does not support by-reference formal parameters";
      }
      break;
    default:
      break;
  }
  const TYPE_ID types[] = {WN_rtype(wn), WN_desc(wn)};
  for (UINT index = 0; index < sizeof(types) / sizeof(types[0]); ++index) {
    const TYPE_ID mtype = types[index];
    if (Is_Target_32bit() && (mtype == MTYPE_I8 || mtype == MTYPE_U8 || mtype == MTYPE_A8)) {
      return "RV32I CG does not yet support multi-register integer expressions";
    }
    if (RV64_Floating_Mtype(mtype) && !RV64_Real_Registers_Enabled(mtype) &&
        !RV64_LP64D_Complex_Formal(mtype)) {
      return "RV64 CG does not support floating-point or complex values";
    }
  }
  return NULL;
}

// Reject unsupported RISC-V input without mutating it or starting lowering.
// Release the iterator before issuing the fatal, source-positioned diagnostic.
static void
Check_RV64_CG_Admission(WN *pu)
{
  for (WN_ITER *iter = WN_WALK_TreeIter(pu); iter != NULL; iter = WN_WALK_TreeNext(iter)) {
    const WN *wn = WN_ITER_wn(iter);
    if (const char *reason = RV64_Node_Rejection(wn)) {
      const SRCPOS position = WN_Get_Linenum(wn);
      WN_WALK_Abort(iter);
      Set_Error_Phase(Is_Target_32bit() ? "RV32 admission" : "RV64 admission");
      ErrMsgSrcpos(EC_Misc_User_Abort, position, reason);
      return;
    }
  }
}
#endif

/* Establish the active PU, check RV64 input before shared lowering, and
 * validate explicit LN4 host extraction before return lowering. Both
 * checks are local to the active PU. Capture required entry obligations before
 * optional passes and revalidate every semantic handoff at all levels. */
static WN *
Preprocess_PU (PU_Info *current_pu)
{
  WN *pu = NULL;
  BOOL w2c_only = Run_w2c &&
                  !Run_lno && !Run_preopt &&
                  !Run_wopt && !Run_vsaopt && !Run_ipsaopt &&
                  !Run_cg && !Run_ipl && !VHO_DSL_Enable_WOPT;

  Initialize_PU_Stats ();  /* Needed for Olimit as well as tracing */

  Current_PU_Info = current_pu;
  if (IPSA_insession && !IPSA_insession()) {
    MEM_POOL_Push(MEM_pu_nz_pool_ptr);
    MEM_POOL_Push(MEM_pu_pool_ptr);
  }
  Cur_PU_Feedback    = NULL;

  BOOL is_mp_nested_pu = FALSE;

  /* read from mmap area */
  Start_Timer ( T_ReadIR_CU );

#ifdef TARG_LOONGSON
  if (Instrumentation_Enabled)
    Instrumentation_Enabled_Before = TRUE;
#endif
  // The current PU could already be memory as happens when the
  // compiler creates it during back end compilation of an earlier PU. 
  if (PU_Info_state (current_pu, WT_TREE) != Subsect_InMem) {
    Read_Local_Info (MEM_pu_nz_pool_ptr, current_pu);
    if (PU_Info_state (current_pu, WT_FEEDBACK) == Subsect_InMem) {
	const Pu_Hdr* pu_hdr = (const Pu_Hdr*)
	    PU_Info_feedback_ptr (current_pu);
#ifdef KEY
	Cur_PU_Feedback = CXX_NEW (FEEDBACK (PU_Info_tree_ptr (current_pu),
					     MEM_pu_nz_pool_ptr,
					     pu_hdr->pu_num_inv_entries,
					     pu_hdr->pu_num_br_entries,
					     pu_hdr->pu_num_loop_entries,
					     pu_hdr->pu_num_scircuit_entries,
					     pu_hdr->pu_num_call_entries,
					     pu_hdr->pu_num_icall_entries,
					     pu_hdr->pu_num_switch_entries,
					     pu_hdr->pu_num_value_entries,
					     pu_hdr->pu_num_value_fp_bin_entries,
					     pu_hdr->runtime_fun_address),
				   MEM_pu_nz_pool_ptr);
#else
	Cur_PU_Feedback = CXX_NEW (FEEDBACK (PU_Info_tree_ptr (current_pu),
					     MEM_pu_nz_pool_ptr,
					     pu_hdr->pu_num_inv_entries,
					     pu_hdr->pu_num_br_entries,
					     pu_hdr->pu_num_loop_entries,
					     pu_hdr->pu_num_scircuit_entries,
					     pu_hdr->pu_num_call_entries,
					     pu_hdr->pu_num_icall_entries,
					     pu_hdr->pu_num_switch_entries),
				   MEM_pu_nz_pool_ptr);
#endif
	Read_Feedback_Info (Cur_PU_Feedback, PU_Info_tree_ptr (current_pu),
			    *pu_hdr);
	// turn off other feedback I/O
	Instrumentation_Enabled = FALSE;
	BZERO (Feedback_Enabled, (PROFILE_PHASE_LAST-1) * sizeof(BOOL));
    } else
	Cur_PU_Feedback = NULL;
  } else {			    /* retrieve transferred maps */
      // change some globals to define current_pu as the current PU
    Current_Map_Tab = PU_Info_maptab(current_pu);
    Current_pu = &PU_Info_pu(current_pu);
    CURRENT_SYMTAB = PU_lexical_level(*Current_pu);
    if (BE_DSL_q1_resident(current_pu)) {
      Restore_Local_Symtab(current_pu);Cur_PU_Feedback=NULL;
    } else if ((PU_is_nested_func(*Current_pu) && PU_mp(*Current_pu)) ||
        Is_Set_PU_Info_flags(current_pu, PU_IS_DRA_CLONE)) {
      is_mp_nested_pu = TRUE;
      // hack to restore nested PU's symtab
      Restore_Local_Symtab(current_pu);

      if (PU_Info_state (current_pu, WT_FEEDBACK) == Subsect_InMem) {
              // Restore FEEDBACK object allocated by MP lowerer
	  Cur_PU_Feedback = (FEEDBACK *) PU_Info_feedback_ptr (current_pu);
	  Is_True(Cur_PU_Feedback, ("invalid PU_Info for feedback"));
              // turn off other feedback I/O
	  Instrumentation_Enabled = FALSE;
          BZERO(Feedback_Enabled, (PROFILE_PHASE_LAST-1) * sizeof(BOOL));
      } else
          Cur_PU_Feedback = NULL;
#ifdef KEY
    } else if (Is_Set_PU_Info_flags(current_pu, PU_IS_PROFILER)) {
      Restore_Local_Symtab(current_pu);
      Cur_PU_Feedback = NULL; 
#endif
    } else {
      Is_True(FALSE, ("Robert doesn't understand where symtabs come from"));
    }
  }

  BE_symtab_alloc_scope_level(CURRENT_SYMTAB);
  Scope_tab[CURRENT_SYMTAB].st_tab->Register(*Be_scope_tab[CURRENT_SYMTAB].be_st_tab);

  /* NOTE: "pu" is not defined until this point, since the actual
   * (WN *) is calculated by Read_Local_Info().
   */
  pu = PU_Info_tree_ptr(current_pu);

  // Validate high-level call/capture/return before ordinary return lowering
  // replaces negative return pregs and RETURN_VAL with ABI-specific forms.
  normalization_host_selected = FALSE;
  if (VHO_DSL_Normalization_Host_Entry &&
      !strcmp(ST_name(St_Table[PU_Info_proc_sym(current_pu)]), VHO_DSL_Normalization_Host_Entry)) {
    FmtAssert(BE_DSL_normalization_host_matches(current_pu, VHO_DSL_Normalization_Host_Entry),
              ("LN4 host extraction rejected a malformed dispatch PU"));
    normalization_host_selected = TRUE;
  }

  /* store original pu name */
  Orig_PU_Name = Get_Orig_PU_Name(current_pu);
  Save_Cur_PU_Name(ST_name(PU_Info_proc_sym(current_pu)), 0);

#ifdef KEY // ST_name can be deallocated later
  Set_Current_PU_For_Trace(Cur_PU_Name, 
			   Current_PU_Count());
#else
  Set_Current_PU_For_Trace(ST_name(PU_Info_proc_sym(current_pu)), 
			   Current_PU_Count());
#endif

  Stop_Timer (T_ReadIR_CU);

  /* If -tf is set then IR_dump_wn_addr and IR_dump_wn_id
   * won't be set in Configure().
   */
  if ( Get_Trace( TP_MISC, 0x200 ) ) {
     IR_dump_wn_addr = TRUE;
  }
  if ( Get_Trace( TP_MISC, 0x400 ) ) {
     IR_dump_wn_id = TRUE;
  }

  Check_for_IR_Dump(TP_IR_READ,pu,"IR_READ");

  /* Required entry contracts precede optional discovery/PREOPT, including O0.
   * Keep this guard across every optional mutation and early return. */
  VHO_DSL_ENTRY_GUARD entry_guard;
  if (entry_guard.Capture(current_pu, stderr) != DSL_INTERFACE_OK ||
      entry_guard.Revalidate(current_pu, stderr) != DSL_INTERFACE_OK)
    ErrMsg(EC_Misc_User_Abort, "DRR1C: mandatory entry admission failed; no optional fallback");

#ifdef TARG_RISCV64
  if (Run_cg) {
    Check_RV64_CG_Admission(pu);
  }
#endif

  if (Show_Progress) {
    fprintf(stderr, "Compiling %s(%d)",
	    ST_name(PU_Info_proc_sym(current_pu)),
	    Current_PU_Count());
#if defined(BUILD_MASTIFF)
    if (Run_vsaopt || Run_ipsaopt )
      fprintf(stderr, " Dbf:%1d Ral:%1d Aob:%1d Uiv:%1d Ddv:%1d Npd:%1d Rbc:%1d Uaf:%1d Msf:%1d Dbz:%1d Rvsa:%1d",
	      VSA_Dbf, VSA_Ral, VSA_Aob, VSA_Uiv, VSA_Ddv, VSA_Npd, VSA_Rbc, VSA_Uaf, VSA_Msf, VSA_Dbz, VSA_Rvsa);
#endif
    fprintf(stderr, "\n");
  }

  if (Get_Trace(TP_REGION,TT_REGION_ALL)) {
    fprintf(TFile,"===== BE driver, PU loop: PU %s(%d)\n",
	    ST_name(PU_Info_proc_sym(current_pu)),Current_PU_Count());
  }

  if (Tlog_File) {
    fprintf(Tlog_File,"BEGIN %s\n",ST_name(PU_Info_proc_sym(current_pu)));
  }

  if (IPSA_insession && ! IPSA_insession()) WN_Mem_Push ();

  if ((Run_wopt || (Run_vsaopt || Run_ipsaopt)) || Run_cg) {    /* PU level initialization for lowerer */
    Lowering_Initialize();
  }

  /* Keep fixed native Low expressions and collective return ABI intact. The
   * ordinary read/context/trace/symbol lifetime setup above still applies. */
  if(BE_tensor_selected_cuda_input(pu)) {
    if (entry_guard.Check_consumption(current_pu, pu, stderr) != DSL_INTERFACE_OK)
      ErrMsg(EC_Misc_User_Abort, "DRR1C: unchecked selected-device entry obligations");
    return pu;
  }

#ifdef KEY
  if (Early_Goto_Conversion &&
       // bug 14188: by default, disabled for fortran
      (!PU_ftn_lang(Get_Current_PU()) || Early_Goto_Conversion_Set))
  {
      GTABLE goto_table( pu, MEM_pu_pool_ptr );
      goto_table.Remove_Gotos();
      // goto_table gets destructed here
  }
#endif

#if defined (TARG_SL)
  if(Sl2_Inibuf) {
    if( strcmp( Cur_PU_Name, "MAIN__" ) == 0 ||
	  strcmp( Cur_PU_Name, "main" ) == 0 ) {
      WN* body=WN_func_body(pu);
      WN* stmt=NULL;
      for (stmt = WN_first( body ); stmt; stmt = WN_next( stmt ) ) {
        if(Walk_And_Insert_Init_Buf( stmt, body ))	  
          break;
      }

      FmtAssert(stmt!=NULL, ("Insert_Init_Buf failed\n")); 
    }
  }
#endif

  /* Add instrumentation here for vho lower. */
  if ( Instrumentation_Enabled
       && (Instrumentation_Type_Num & WHIRL_PROFILE)
       && (Instrumentation_Phase_Num == PROFILE_PHASE_BEFORE_VHO)) {
    if (!is_mp_nested_pu )
      WN_Instrument(pu, PROFILE_PHASE_BEFORE_VHO); 
  } else if ( Feedback_Enabled[PROFILE_PHASE_BEFORE_VHO] ) {
    WN_Annotate(pu, PROFILE_PHASE_BEFORE_VHO, &MEM_pu_pool);
  }

#ifdef KEY
  /* Insert __cyg_profile_func_enter/exit instrumentation (Bug 570) */
  if ( OPT_Cyg_Instrument > 0 && ! Run_ipl &&
       ( ! PU_no_instrument(Get_Current_PU()) ||
	 PU_has_inlines(Get_Current_PU()) ) ) {
    Set_Error_Phase ( "CYG Instrumenting" );
    CYG_Instrument_Driver( pu );
  }
#endif

  if (BE_DSL_q1_terminal() && BE_DSL_q1_resident(current_pu)) {
    pu=BE_DSL_q1_route(current_pu,pu,stderr);
    pu=VHO_Lower_Driver(current_pu,pu);
    pu=Adjust_Opt_Level(current_pu,pu,ST_name(PU_Info_proc_sym(current_pu)));
    if(wopt_loaded) Create_Restricted_Map(MEM_pu_nz_pool_ptr);
    if(!w2c_only) REGION_Initialize(pu,FALSE);
    Set_PU_Info_tree_ptr(current_pu, pu);
    if (entry_guard.Check_consumption(current_pu, pu, stderr) != DSL_INTERFACE_OK)
      ErrMsg(EC_Misc_User_Abort, "DRR1C: unchecked terminal entry obligations");
    return pu;
  }
  if (need_fhe_runtime_lower_output || need_fhe_materialization_output ||
      FHE_CKKS2C_Checkpoint_Input_Active()) {
    Set_Error_Phase ( "FHE Projected-IR Admission" );
    FmtAssert(!VHO_DSL_Enable_WOPT &&
              DSL_Program_Interface_PU_Is_Committed
                  (PU_Info_proc_sym(current_pu)),
              ("FHE projected checkpoint requires a committed projected "
               "interface and -O0 DSL pipeline"));
    Check_for_IR_Dump(TP_GLOBOPT, pu, "FHE_PROJECTED_INPUT");
  } else {
    Set_Error_Phase ( "DSL Shape Refinement" );
    pu = VHO_DSL_Shape_Refine_Driver(current_pu, pu);
    Set_PU_Info_tree_ptr(current_pu, pu);
    Check_for_IR_Dump(TP_GLOBOPT, pu, "DSL_SHAPE_REFINE");
  }

  if (!w2c_only && VHO_DSL_Enable_WOPT) {
    Is_True(wopt_loaded,
            ("DSL WOPT requested but the WOPT component is unavailable"));
    FmtAssert(VHO_DSL_Shape_Refinement_Invalidate
                  (current_pu, pu, VHO_DSL_SHAPE_TRIGGER_DSL_WOPT, stderr),
              ("could not invalidate DSL shape state before WOPT"));
    REGION_Initialize(pu, PU_has_region(Get_Current_PU()));
    Set_Error_Phase ( "DSL WOPT Processing" );
    pu = Perform_Preopt_Optimization(pu, pu);
    Is_True(pu != NULL, ("DSL WOPT returned a NULL PU"));
    Set_PU_Info_tree_ptr(current_pu, pu);
    Check_for_IR_Dump(TP_GLOBOPT, pu, "DSL_WOPT");
    REGION_Finalize();
    Set_Error_Phase ( "DSL Shape Refinement after WOPT" );
    pu = VHO_DSL_Shape_Refine_Driver(current_pu, pu);
    Set_PU_Info_tree_ptr(current_pu, pu);
    Check_for_IR_Dump(TP_GLOBOPT, pu, "DSL_SHAPE_REFINE_AFTER_WOPT");
  }
  if (entry_guard.Revalidate(current_pu, stderr) != DSL_INTERFACE_OK)
    ErrMsg(EC_Misc_User_Abort, "DRR1C: entry revalidation failed after optional preprocessing");

  if (!w2c_only) {
    VHO_FHE_CONVERT_RESULT convert_result;
    VHO_FHE_Convert_Result_Init(&convert_result);
    if (VHO_FHE_Enable_Runtime_Lowering) {
      VHO_FHE_RUNTIME_LOWER_RESULT runtime_result;
      Set_Error_Phase ( "FHE Runtime-Call Lowering" );
      BOOL lowered = VHO_FHE_Runtime_Lower_Driver_Try
                         (current_pu, &pu, &runtime_result);
      if (need_fhe_runtime_lower_output)
        VHO_FHE_Runtime_Lower_Result_Accumulate
            (&fhe_runtime_lower_result, &runtime_result);
      if (!lowered) {
        fprintf(stderr,
                "CFHELOWER-CHECKPOINT-002: runtime lowering failed before "
                "all-PU checkpoint completion\n");
        if (need_fhe_runtime_lower_output)
          Cleanup_FHE_Runtime_Lowering_Checkpoint();
        FmtAssert(FALSE, ("FHE runtime-call lowering failed"));
      }
      if (need_fhe_runtime_lower_output)
        ++fhe_runtime_lower_pu_count;
      Set_PU_Info_tree_ptr(current_pu, pu);
      Check_for_IR_Dump(TP_GLOBOPT, pu, "FHE_RUNTIME_LOWER");
    }
    else if (need_fhe_materialization_output) {
      VHO_FHE_MATERIALIZE_RESULT materialize_result;
      Set_Error_Phase ( "FHE VHO Materialization" );
      BOOL materialized = VHO_FHE_Materialize_Driver_Try
                              (current_pu, &pu, &materialize_result);
      VHO_FHE_Materialize_Result_Accumulate
          (&fhe_materialization_result, &materialize_result);
      if (!materialized) {
        fprintf(stderr,
                "CFHEMAT-CHECKPOINT-002: materialization failed before "
                "all-PU checkpoint completion\n");
        Cleanup_FHE_Materialization_Checkpoint();
        FmtAssert(FALSE, ("FHE materialization checkpoint failed"));
      }
      ++fhe_materialization_pu_count;
      Set_PU_Info_tree_ptr(current_pu, pu);
      Check_for_IR_Dump(TP_GLOBOPT, pu, "FHE_MATERIALIZE");
    }
    else {
      if (need_fhe_checkpoint_output) {
        BOOL converted;
        if (FHE_CKKS2C_Checkpoint_Input_Active()) {
          VHO_FHE_CKKS2C_LOWER_RESULT lower_result;
          Set_Error_Phase ( "FHE CKKS2C Group Lowering" );
          converted = VHO_FHE_CKKS2C_Checkpoint_Lower_Active_PU
                          (current_pu,
                           VHO_FHE_Conversion_Checkpoint_Output,
                           stderr, &lower_result);
          if (converted)
            convert_result.conversion_pass_count = 1;
          else
            convert_result.error_count = 1;
        }
        else {
          Set_Error_Phase ( "FHE VHO Conversion" );
          converted = VHO_FHE_Convert_Driver_Try
                          (current_pu, &pu, &convert_result);
        }
        VHO_FHE_Convert_Result_Accumulate
            (&fhe_checkpoint_result, &convert_result);
        if (!converted) {
          if (FHE_CKKS2C_Checkpoint_Input_Active())
            fprintf(stderr,
                    "CFHECKKS2C-004: collection failed before all-PU "
                    "checkpoint completion\n");
          else
            fprintf(stderr,
                    "CFHE-CHECKPOINT-002: conversion failed before all-PU "
                    "checkpoint completion\n");
          Cleanup_FHE_Conversion_Checkpoint();
          FmtAssert(FALSE,
                    (FHE_CKKS2C_Checkpoint_Input_Active() ?
                         "FHE CKKS2C checkpoint collection failed" :
                         "FHE conversion checkpoint failed"));
        }
        ++fhe_checkpoint_pu_count;
      }
      else {
        Set_Error_Phase ( "FHE VHO Conversion" );
        pu = VHO_FHE_Convert_Driver_With_Result
                 (current_pu, pu, &convert_result);
      }
      Set_PU_Info_tree_ptr(current_pu, pu);
      Check_for_IR_Dump(TP_GLOBOPT, pu, "FHE_CONVERT");
    }

    if (convert_result.conversion_pass_count != 0 &&
        !FHE_CKKS2C_Checkpoint_Input_Active()) {
      FmtAssert(VHO_DSL_Shape_Refinement_Invalidate
                    (current_pu, pu,
                     VHO_DSL_SHAPE_TRIGGER_FHE_CONVERSION, stderr),
                ("could not invalidate DSL shape state after FHE conversion"));
      Set_Error_Phase ( "DSL Shape Refinement after FHE Conversion" );
      pu = VHO_DSL_Shape_Refine_Driver(current_pu, pu);
      Set_PU_Info_tree_ptr(current_pu, pu);
      Check_for_IR_Dump
          (TP_GLOBOPT, pu, "DSL_SHAPE_REFINE_AFTER_FHE_CONVERT");
    }

    if (entry_guard.Revalidate(current_pu, stderr) != DSL_INTERFACE_OK)
      ErrMsg(EC_Misc_User_Abort, "DRR1C: entry revalidation failed after semantic conversion");

    if (FHE_Checkpoint_Output_Active()) {
      if (wopt_loaded)
        Create_Restricted_Map(MEM_pu_nz_pool_ptr);
      return pu;
    }

    if (!VHO_FHE_Enable_Runtime_Lowering) {
      Set_Error_Phase ( "DSL VHO Processing" );
      pu = VHO_DSL_Lower_Driver (current_pu, pu);
    }
  }

  if (entry_guard.Check_consumption(current_pu, pu, stderr) != DSL_INTERFACE_OK)
    ErrMsg(EC_Misc_User_Abort, "DRR1C: unchecked entry obligations at language VHO boundary");
  Set_Error_Phase ( "Language VHO Processing" );
  pu = VHO_Lower_Driver (current_pu, pu);

  if ( Cur_PU_Feedback ) {
    Cur_PU_Feedback->Verify("after VHO lower");
  }

  pu = Adjust_Opt_Level (current_pu, pu, ST_name(PU_Info_proc_sym(current_pu)));

  if (wopt_loaded) {
    Create_Restricted_Map(MEM_pu_nz_pool_ptr);
  }

  /* Always create region pool because there are many 
   * places where they can be introduced. Needed for PUs 
   * with no regions also */
  /* NOTE: part of what REGION_initialize does can be moved
   * to when the .B file is read in. */
  if (!w2c_only)
    REGION_Initialize (pu, PU_has_region (Get_Current_PU ()));
  return pu;
} /* Preprocess_PU */

static void
Postprocess_PU (PU_Info *current_pu)
{
  if (Tlog_File) {
    fprintf (Tlog_File, "END %s\n", ST_name(PU_Info_proc_sym(current_pu)));
  }

  if (Run_ipl != 0 && ((Run_wopt || (Run_vsaopt || Run_ipsaopt)) || Run_preopt))
    choose_from_complete_struct_for_relayout_candidates(); // among all the
    // structures marked by ipl while compiling all the functions in this file,
    // choose the most profitable one

  Current_Map_Tab = PU_Info_maptab(current_pu);
 
  if (!FHE_Checkpoint_Output_Active()) {
    if (IPSA_insession && ! IPSA_insession()) REGION_Finalize();
    else REGION_Finalize_wo_delete();
  }

  if ((Run_wopt || (Run_vsaopt || Run_ipsaopt)) || Run_cg) {
    // delete lowering map
    Lowering_Finalize();
  }

  // Delete alias manager after CG finished ? PV 525127, 527977
  if (IPSA_insession && ! IPSA_insession()) WN_Mem_Pop(); // when IPSA in session, push/pop at Perform_ipsa

  if (wopt_loaded) {
    Delete_Restricted_Map();
  }

  SYMTAB_IDX scope_level = PU_lexical_level(PU_Info_pu(current_pu));

  if (IPSA_insession && IPSA_insession()) {
    Be_scope_tab[scope_level].be_st_tab = NULL;
  }
  else {
    Scope_tab[scope_level].st_tab->
      Un_register(*Be_scope_tab[scope_level].be_st_tab);
    Be_scope_tab[scope_level].be_st_tab->Clear();
    Free_Local_Info(current_pu); // deletes all maps
    MEM_POOL_Pop(MEM_pu_nz_pool_ptr);
    MEM_POOL_Pop(MEM_pu_pool_ptr);
  }

  // total_pu_count is only set when xfa is off
  if (Show_Progress_Percent && total_pu_count > 0)
    Display_Progress(PS_WOPT_S + Current_PU_Count() * PS_WOPT_C / total_pu_count, FALSE);
} /* Postprocess_PU */

/* compile each PU through all phases before going to the next PU */
static void
Preorder_Process_PUs (PU_Info *current_pu)
{
  INT orig_opt_level = Opt_Level;
  BOOL orig_run_lno = Run_lno;
  BOOL orig_run_preopt = Run_preopt;
  BOOL orig_run_wopt = Run_wopt;
  BOOL orig_run_vsaopt = Run_vsaopt;
  BOOL orig_run_ipsaopt = Run_ipsaopt;
  BOOL orig_olimit_opt = Olimit_opt;

  WN *pu;
#ifdef TARG_X8664
  if (!Force_Frame_Pointer_Set)
  {
    const PU & func =
        Pu_Table [ST_pu (St_Table [PU_Info_proc_sym (current_pu)])];

    // C++ PU having exception regions, or with -g
    if (Debug_Level > 0 
#ifdef KEY
        || PU_has_goto_outer_block(func)
#endif
       )
      Force_Frame_Pointer = true;
    else
      Force_Frame_Pointer = false;
  }
#endif

  Start_Timer(T_BE_PU_CU);

  pu = Preprocess_PU(current_pu);

  // Quick! Before anyone risks creating any PREGs in the back end,
  // register the back end's PREG table with the main PREG table so
  // they will grow together as PREGs are created.
  Be_preg_tab_ptr = CXX_NEW(BE_PREG_TAB(Malloc_Mem_Pool), Malloc_Mem_Pool);
  Scope_tab[CURRENT_SYMTAB].preg_tab->Register(Be_preg_tab);

  WN_verifier(pu);

  Verify_SYMTAB (CURRENT_SYMTAB);

  if (FHE_Checkpoint_Output_Active()) {
    Set_PU_Info_tree_ptr(current_pu, pu);
    Write_PU_Info(current_pu);
  }
  else {
    if (!PU_mp (Get_Current_PU ()) &&
        (Run_Dsm_Cloner || Run_Dsm_Common_Check || Run_Dsm_Check))
      DRA_Processing(current_pu, pu, Cur_PU_Feedback != NULL);

    /* If SYMTAB_IPA_on is set then we have run ipl,
     * and therefore already done OMP_prelowering.
     * So don't do it again.
     */
    if (PU_has_mp (Get_Current_PU ()) && !FILE_INFO_ipa (File_info)) {
      Set_Error_Phase("OMP Pre-lowering");
      WB_OMP_Initialize(pu);
      pu = OMP_Prelower(current_pu, pu);
      WB_OMP_Terminate();
    }

    if (Run_ipl) {
      Ipl_Processing (current_pu, pu);
      Verify_SYMTAB (CURRENT_SYMTAB);
    }
    else {
      Backend_Processing (current_pu, pu);
      Verify_SYMTAB (CURRENT_SYMTAB);
    }
  }
  if (reset_opt_level) {
    Opt_Level = orig_opt_level;
    Run_lno = orig_run_lno;
    Run_vsaopt = orig_run_vsaopt;
    Run_ipsaopt = orig_run_ipsaopt;
    Run_preopt = orig_run_preopt;

    Run_wopt = orig_run_wopt;
    reset_opt_level = FALSE;
    Olimit_opt = orig_olimit_opt;
  }

  if (!Run_vsaopt && !Run_ipsaopt) {
    Scope_tab[CURRENT_SYMTAB].preg_tab->Un_register(Be_preg_tab);
    Be_preg_tab.Clear();
  }

  Stop_Timer(T_BE_PU_CU);
  Finish_BE_Timing ( Tim_File, ST_name(PU_Info_proc_sym(current_pu)) );
  Advance_Current_PU_Count();

  Cur_PU_Name = NULL;		// memory will not be leaked; eventual
                                // pop occurs in Postprocess_PU's call
                                // to WN_MEM_Pop. Reset here is
                                // required so Save_Cur_PU_Name will
                                // not misbehave.

  // Print miscellaneous statistics to trace file:
  Print_PU_Stats ();

#ifdef KEY // nested functions are no longer in the global symtab
  ST *st;
  INT i;
  FOREACH_SYMBOL (CURRENT_SYMTAB, st, i)
    if (ST_class(st) == CLASS_FUNC)
      Allocate_Object(st);
#endif

  // Now recursively process the child PU's.

  for (PU_Info *child = PU_Info_child(current_pu);
       child != NULL;
       child = PU_Info_next(child)) {
    Preorder_Process_PUs(child);
  }

  Postprocess_PU (current_pu);
} /* Preorder_Process_PUs */

/* A program-scope transaction retains source/WN frames and explicit clone
 * metadata ownership through all output. Retire wrappers and clone metadata
 * before ending source frames; normal backend traversal remains per-PU.
 * Check mandatory entry admission separately for every selected source and
 * resulting clone before the transaction or checkpoint publication. */
static void
Process_DSL_PU_Specialization_Checkpoint (PU_Info *program)
{
  if (DSL_FHE_Image_Has_Records())
    FmtAssert(VHO_FHE_CKKS_Register_Conv_Specialization(),
              ("could not register FHE Conv specialization policy"));
  DSL_PU_TRANSACTION_POLICY policy;
  FmtAssert(DSL_PU_Transaction_Get_Policy(&policy),
            ("DSL PU specialization has no registered policy"));
  FmtAssert(program != NULL,
            ("DSL PU specialization requires at least one PU"));

  PU_INFO_STORAGE clone_storage("DSL resident clone metadata");
  const BOOL storage_started = clone_storage.Begin();
  FmtAssert(storage_started, ("could not begin DSL clone metadata frame"));
  const SYMTAB_IDX saved_scope = CURRENT_SYMTAB;
  PU *saved_pu = Current_pu;
  PU_Info *saved_info = Current_PU_Info;
  WN_MAP_TAB *saved_map = Current_Map_Tab;

  WN_Mem_Push();
  MEM_POOL_Push(MEM_pu_nz_pool_ptr);
  MEM_POOL_Push(MEM_pu_pool_ptr);
  FmtAssert(DSL_PU_Transaction_Load_Mapped_Program
                (program, MEM_pu_nz_pool_ptr, stderr),
            ("could not load DSL PU specialization program"));

  const SYMTAB_IDX admission_level = CURRENT_SYMTAB;
  const SCOPE admission_scope = Scope_tab[admission_level];
  PU *admission_pu = Current_pu;
  PU_Info *admission_info = Current_PU_Info;
  WN_MAP_TAB *admission_map = Current_Map_Tab;
  for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
    Restore_Local_Symtab(pu);
    Current_pu = &PU_Info_pu(pu);
    Current_PU_Info = pu;
    Current_Map_Tab = PU_Info_maptab(pu);
    if (VHO_DSL_entry_admit(pu, stderr) != DSL_INTERFACE_OK)
      ErrMsg(EC_Misc_User_Abort, "DRR1C: specialization input has unchecked entry obligations");
  }

  /* Admission selects each source explicitly; restore the policy caller's
   * exact preflight context rather than imposing a new selected-PU contract. */
  Current_scope = admission_level;
  Scope_tab[admission_level] = admission_scope;
  Current_pu = admission_pu;
  Current_PU_Info = admission_info;
  Current_Map_Tab = admission_map;

  DSL_PU_TRANSACTION_PLAN plan;
  memset(&plan, 0, sizeof(plan));
  void *policy_state = NULL;
  BOOL valid = policy.build_plan(program, &plan, &policy_state, stderr);
  DSL_PU_TRANSACTION_RESULT *result = NULL;
  if (valid)
    valid = DSL_PU_Transaction_Apply_Resident
                (clone_storage, program, &plan, &result, stderr);
  if (valid && policy.after_apply != NULL)
    valid = policy.after_apply(program, result, policy_state, stderr);
  if (policy.release != NULL)
    policy.release(policy_state);
  DSL_PU_Transaction_Result_Delete(result);
  FmtAssert(valid,
            ("DSL PU specialization transaction failed"));

  valid = DSL_IR_Image_Validate(stderr) &&
          DSL_Call_Image_Validate(stderr) &&
          DSL_Call_ABI_Image_Validate(stderr) &&
          DSL_PU_Interface_Image_Validate(stderr) &&
          DSL_Program_Interface_Image_Validate(stderr) &&
          DSL_Effect_Image_Validate(stderr);
  for (PU_Info *pu = program; pu != NULL && valid;
       pu = PU_Info_next(pu)) {
    Restore_Local_Symtab(pu);
    Current_pu = &PU_Info_pu(pu);
    Current_Map_Tab = PU_Info_maptab(pu);
    Current_PU_Info = pu;
    valid = VHO_DSL_entry_admit(pu, stderr) == DSL_INTERFACE_OK &&
            DSL_PU_Interface_Image_Validate_PU(pu, stderr) &&
            DSL_Call_ABI_Image_Validate_PU(pu, stderr) &&
            (!DSL_Program_Interface_Image_Has_Records() ||
             DSL_Program_Interface_Validate_PU(pu, stderr)) &&
            DSL_IR_Typed_External_Tensor_Validate_PU(pu, stderr) &&
            DSL_IR_Generated_External_Tensor_Validate_PU(pu, stderr) &&
            DSL_Region_Verify_PU(pu, stderr);
  }
  FmtAssert(valid,
            ("DSL PU specialization image validation failed"));

  const char *output = VHO_DSL_PU_Specialization_Checkpoint_Output;
  size_t length = strlen(output) + sizeof(".tmp");
  dsl_pu_checkpoint_temp_name = (char *)malloc(length);
  FmtAssert(dsl_pu_checkpoint_temp_name != NULL,
            ("could not allocate DSL PU checkpoint pathname"));
  snprintf(dsl_pu_checkpoint_temp_name, length, "%s.tmp", output);
  remove(dsl_pu_checkpoint_temp_name);
  valid = VHO_FHE_Checkpoint_Begin
              (dsl_pu_checkpoint_temp_name, output,
               "DSL-PU-SPECIALIZATION", stderr);
  if (!valid) {
    free(dsl_pu_checkpoint_temp_name);
    dsl_pu_checkpoint_temp_name = NULL;
    FmtAssert(FALSE, ("could not reserve DSL PU checkpoint %s", output));
  }
  Register_Cleanup_Callback(Cleanup_DSL_PU_Specialization_Checkpoint);
  ir_output = Open_Output_Info(dsl_pu_checkpoint_temp_name);
  FmtAssert(ir_output != NULL,
            ("could not open DSL PU checkpoint %s",
             dsl_pu_checkpoint_temp_name));
  UINT32 pu_count = 0;
  for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu)) {
    Restore_Local_Symtab(pu);
    Current_pu = &PU_Info_pu(pu);
    Current_Map_Tab = PU_Info_maptab(pu);
    Write_PU_Info(pu);
    ++pu_count;
  }
  total_pu_count = pu_count;
  Write_Global_Info(program);
  Close_FHE_Checkpoint_Output();
  valid = VHO_FHE_Checkpoint_Finalize(&pu_count, stderr) &&
          VHO_FHE_Checkpoint_Publish_Artifacts(stderr) &&
          VHO_FHE_Checkpoint_Publish_Binary(stderr);
  if (!valid) {
    Cleanup_DSL_PU_Specialization_Checkpoint();
    FmtAssert(FALSE, ("could not publish DSL PU checkpoint %s", output));
  }
  Register_Cleanup_Callback(NULL);
  VHO_FHE_Checkpoint_Complete();
  free(dsl_pu_checkpoint_temp_name);
  dsl_pu_checkpoint_temp_name = NULL;
  fprintf(stderr, "DSL PU specialization checkpoint: output=%s pu=%u\n",
          output, pu_count);
  for (PU_Info *pu = program; pu != NULL; pu = PU_Info_next(pu))
    DSL_Region_Discard_PU_Store(pu);
  clone_storage.Release();
  if (CURRENT_SYMTAB != saved_scope)
    Scope_tab[CURRENT_SYMTAB].Init((ST_TAB *)NULL);
  Current_scope = saved_scope;
  Current_pu = saved_pu;
  Current_PU_Info = saved_info;
  Current_Map_Tab = saved_map;
  MEM_POOL_Pop(MEM_pu_pool_ptr);
  MEM_POOL_Pop(MEM_pu_nz_pool_ptr);
  WN_Mem_Pop();
}

struct DSL_CUDA_PROGRAM_KERNEL {
  PU_Info *pu;
  UINT32 plan_id;
  UINT32 tile_id;
  ST_IDX owner;
  DSL_FETCH_PLAN_RECORD fetch;
};

/* Publish all selected device PUs together, or leave no final image. A
 * terminal CUDA checkpoint supplies its explicit device entry and retains
 * the analysis PU that owns the mapped source interfaces. */
static BOOL
Publish_DSL_CUDA_Program_Kernels (const char *path, FILE *diagnostic,
                                 PU_Info *device = NULL, PU_Info *source = NULL)
{
  if (path == NULL || path[0] == '\0' || access(path, F_OK) == 0) {
    fprintf(diagnostic, "DSL CUDA WHIRL output requires a fresh path\n");
    return FALSE;
  }
  const UINT32 count = device ? 1 : VHO_DSL_CUDA_Program_Kernel_Count();
  if (count == 0) {
    fprintf(diagnostic, "DSL CUDA WHIRL output has no selected device PU\n");
    return FALSE;
  }
  std::vector<DSL_CUDA_PROGRAM_KERNEL> kernels;
  for (UINT32 ordinal = 0; ordinal != count; ++ordinal) {
    DSL_CUDA_PROGRAM_KERNEL kernel = {};
    if (device)
      kernel.pu = device;
    else if (!VHO_DSL_CUDA_Take_Program_Kernel
            (ordinal, &kernel.pu, &kernel.plan_id, &kernel.tile_id,
             &kernel.owner, &kernel.fetch, diagnostic))
      return FALSE;
    kernels.push_back(kernel);
  }
  for (UINT32 ordinal = 1; ordinal != count; ++ordinal)
    PU_Info_next(kernels[ordinal - 1].pu) = kernels[ordinal].pu;

  const SYMTAB_IDX level = CURRENT_SYMTAB;
  const SCOPE saved_scope = Scope_tab[level];
  PU *saved_pu = Current_pu;
  WN_MAP_TAB *saved_map = Current_Map_Tab;
  PU_Info *saved_info = Current_PU_Info;

  std::string temporary = std::string(path) + ".tmp";
  if (device) {
    temporary += ".XXXXXX";
    std::vector<char> staging(temporary.begin(), temporary.end());
    staging.push_back('\0');
    const int fd = mkstemp(staging.data());
    if (fd < 0) {
      fprintf(diagnostic, "DSL CUDA could not reserve device image staging\n");
      return FALSE;
    }
    close(fd);
    temporary = staging.data();
  }
  Output_File *output = WN_open_output((char *)temporary.c_str());
  if (output == NULL) {
    if (device)
      remove(temporary.c_str());
    fprintf(diagnostic, "could not open CUDA WHIRL image %s\n", path);
    return FALSE;
  }
  PU_Info *program = kernels[0].pu;
  if (source != NULL) {
    PU_Info_next(source) = program;
    program = source;
  }
  for (PU_Info *entry = program; entry != NULL; entry = PU_Info_next(entry)) {
    Restore_Local_Symtab(entry);
    Current_pu = &PU_Info_pu(entry);
    Current_Map_Tab = PU_Info_maptab(entry);
    Current_PU_Info = entry;
    WN_write_symtab(entry, output);
    WN_write_tree(entry, WN_MAP_UNDEFINED, output);
    // The mapped reader gives the retained source PU an SSA manager even
    // when its input had no SSA subsection. Let the writer consume it.
    if (device)
      WN_write_SSA(entry, output);
  }
  WN_write_PU_Infos(program, output);
  WN_write_globals(output);
  DST_TYPE saved_dst = Current_DST;
  WN_write_dst(device ? saved_dst : New_DST(), output);
  Current_DST = saved_dst;
  WN_write_dsl_ir_image(output);
  WN_write_dsl_effect_image(output);
  WN_write_dsl_callsite_image(output);
  WN_write_dsl_pu_interface_image(output);
  WN_write_dsl_call_abi_image(output);
  WN_write_dsl_runtime_interface_image(output);
  WN_write_dsl_program_interface_image(output);
  WN_write_dsl_fhe_image(output);
  WN_write_dsl_fhe_plan_image(output);
  WN_write_dsl_fhe_approx_profile_image(output);
  WN_write_dsl_fhe_context_state_image(output);
  WN_write_dsl_fhe_materialization_image(output);
  WN_write_dsl_ckks_event_image(output);
  WN_write_strtab(Index_To_Str(0), STR_Table_Size(), output);
  WN_write_revision(output);
  WN_close_output(output);
  const BOOL published = device ? link(temporary.c_str(), path) == 0 :
                                   rename(temporary.c_str(), path) == 0;
  if (device || !published)
    remove(temporary.c_str());

  Scope_tab[level] = saved_scope;
  Current_scope = level;
  Current_pu = saved_pu;
  Current_Map_Tab = saved_map;
  Current_PU_Info = saved_info;
  if (!published) {
    fprintf(diagnostic, "DSL CUDA WHIRL could not publish %s\n", path);
    return FALSE;
  }
  if (!device && VHO_DSL_AI_Opt_Trace && Get_Trace(TP_WOPT2, AI_OPT_TRACE_FLAG)) {
    for (UINT32 ordinal = 0; ordinal != count; ++ordinal) {
      const DSL_CUDA_PROGRAM_KERNEL &kernel = kernels[ordinal];
      fprintf(TFile, "AI_OPT 7 DEVICE_BIND %u %s %u %u %s %s\n",
              ordinal, ST_name(St_Table[kernel.owner]), kernel.plan_id,
              kernel.tile_id,
              ST_name(St_Table[PU_Info_proc_sym(kernel.pu)]), path);
      fprintf(TFile, "AI_OPT 7 PIPELINE_KERNEL %u %s %u %u %s %u %llu "
                     "%s "
                     "whirl_order=verified abi=%s\n",
              ordinal, ST_name(St_Table[kernel.owner]), kernel.plan_id,
              kernel.fetch.optimization_plan_id,
              DSL_memory_movement_name(kernel.fetch.engine),
              kernel.fetch.stage_count,
              (unsigned long long)(kernel.fetch.buffering_bytes +
                  (kernel.fetch.stage_count == 2 ? 16 : 0)),
              (kernel.fetch.flags & DSL_FETCH_PLAN_FLAG_DIRECT) != 0 ?
                  "direct_load_compute_store" : "acquire_issue_wait_compute_release",
              (kernel.fetch.flags & DSL_FETCH_PLAN_FLAG_DIRECT) != 0 ? "direct_ptr_v1" :
                  kernel.fetch.stage_count == 2 ? "tma_maps_ptr_v1" : "sync_ptr_v1");
    }
    if (count == 1)
      fprintf(TFile, "AI_OPT 7 WHIRL_KERNEL 1 %u %u %s\n",
              kernels[0].plan_id, kernels[0].tile_id, path);
    fflush(TFile);
  }
  return TRUE;
}

/* Detect the typed CUDA boundary from driver-owned mapped records without
 * restoring local symbol tables. The active source verifier will check the
 * real PU, operands and shapes before materialization. */
static BOOL
BE_has_bf16_matmul(void)
{
  for (DSL_IR_NODE_ID id = 1; id <= DSL_IR_Image_Node_Count(); ++id) {
    DSL_IR_NODE_RECORD node;
    DSL_IR_OPCODE_DESCRIPTOR_RECORD opcode;
    if (DSL_IR_Image_Get_Node(id, &node) &&
        !(node.flags & (DSL_IR_NODE_FLAG_RETIRED | DSL_IR_NODE_FLAG_LOWERED)) &&
        DSL_IR_Image_Get_Opcode_Descriptor(node.opcode_descriptor_id, &opcode) &&
        opcode.logical_operator == OPR_DSLMATMUL && opcode.version == 4)
      return TRUE;
  }
  return FALSE;
}

/* Own the single-source CUDA checkpoint. Restore the source context before
 * validating it; hand off an owned shared fixed plan before fresh-device allocation.
 * Optional shadow analysis shares one driver-owned accountant; publication
 * remains atomic and a refused request produces no CUDA image. */
static BOOL
Process_DSL_BF16_Gemm(PU_Info *program)
{
  if (VHO_DSL_GEMM_Compute && strcmp(VHO_DSL_GEMM_Compute, "hopper_wgmma") != 0 &&
      strcmp(VHO_DSL_GEMM_Compute, "hopper_wgmma_register_accumulators") != 0 &&
      strcmp(VHO_DSL_GEMM_Compute, "hopper_wgmma_spatial_locality") != 0 &&
      strcmp(VHO_DSL_GEMM_Compute, "hopper_wgmma_tma_prefetch") != 0 &&
      strcmp(VHO_DSL_GEMM_Compute, "hopper_wgmma_tma_packed_store") != 0 &&
      strcmp(VHO_DSL_GEMM_Compute, "hopper_wgmma_tma_producer_2") != 0 &&
      strcmp(VHO_DSL_GEMM_Compute, "hopper_wgmma_tma_producer_3") != 0 &&
      strcmp(VHO_DSL_GEMM_Compute, "hopper_wgmma_tma_producer_4") != 0 &&
      strcmp(VHO_DSL_GEMM_Compute, "hopper_wgmma_tma_atom_64x128") != 0 &&
      strcmp(VHO_DSL_GEMM_Compute, "hopper_wgmma_tma_tile_128x64") != 0 &&
      strcmp(VHO_DSL_GEMM_Compute, "hopper_wgmma_tma_tile_128x128") != 0) {
    fprintf(stderr, "BF16 CUDA GEMM gemm_compute expects hopper_wgmma, "
                    "hopper_wgmma_register_accumulators, hopper_wgmma_spatial_locality, "
                    "hopper_wgmma_tma_prefetch, hopper_wgmma_tma_packed_store, hopper_wgmma_tma_tile_128x64, "
                    "hopper_wgmma_tma_tile_128x128, hopper_wgmma_tma_atom_64x128, "
                    "or hopper_wgmma_tma_producer_{2,3,4}\n");
    return FALSE;
  }
  if (!program || PU_Info_next(program) || PU_Info_child(program) || Pointer_Size != 8 ||
      VHO_DSL_CUDA_Tile_Apply || VHO_DSL_CUDA_Tile_Output || VHO_DSL_GEMM_Hierarchy ||
      VHO_DSL_GEMM_Plan_Search || VHO_DSL_CUDA_TMA_Prefetch || Run_ipl || Run_ipsaopt ||
      VHO_DSL_Normalization_Request || FHE_Checkpoint_Enabled() ||
      DSL_PU_Specialization_Checkpoint_Enabled()) {
    fprintf(stderr, "BF16 CUDA GEMM requires one flat n64 PU and no conflicting checkpoint\n");
    return FALSE;
  }
  for (UINT32 section = 0; section < WT_SUBSECTIONS; ++section) {
    if (section != WT_SYMTAB && section != WT_TREE &&
        PU_Info_state(program, section) != Subsect_Missing) {
      fprintf(stderr, "BF16 CUDA GEMM has an unsupported source subsection\n");
      return FALSE;
    }
  }
  if (!DSL_PU_Transaction_Load_Mapped_Program(program, MEM_pu_nz_pool_ptr, stderr))
    return FALSE;
  Restore_Local_Symtab(program);
  Current_pu = &PU_Info_pu(program);
  Current_Map_Tab = PU_Info_maptab(program);
  Current_PU_Info = program;
  VHO_DSL_BF16_GEMM_SOURCE facts;
  if (!VHO_DSL_bf16_gemm_source(program, &facts, stderr)) {
    fprintf(stderr, "BF16 CUDA GEMM expects one verified dense BF16 matmul\n");
    return FALSE;
  }
  BOOL wgmma = FALSE;
  DSL_BF16_FIXED_PLAN plan;
  if (!VHO_DSL_bf16_gemm_plan(facts, &plan, stderr))
    return FALSE;
  DSL_H3_SEARCH shadow_accounting;
  VHO_DSL_bf16_gemm_shadow(plan, VHO_DSL_H3_Search ? VHO_DSL_H3_Search : &shadow_accounting);
  PU_Info *device = VHO_DSL_bf16_gemm_selected_device(plan, &wgmma, stderr);
  if (!device || !Publish_DSL_CUDA_Program_Kernels(VHO_DSL_CUDA_Whirl_Output,
                                                 stderr, device, program))
    return FALSE;
  fprintf(stderr, "AI_BF16_GEMM execution=%s m=%u n=%u k=%u\n",
          wgmma ? "hopper_wgmma" : Opt_Level >= 3 ? "typed_simt" : "serial",
          facts.m, facts.n, facts.k);
  return TRUE;
}

static void Print_Tlog_Header(INT argc, char **argv)
{
  INT i;
  if (Get_Trace(TP_PTRACE1, TP_PTRACE1_NOHDR))
    return; 
  fprintf(Tlog_File,"1.0\n"); /* initial version number */
  fprintf(Tlog_File,"{ ");
  for (i=0; i<argc; i++)
    fprintf(Tlog_File,"%s ", argv[i]);
  fprintf(Tlog_File,"}\n");
}

static void
Perform_ipsa(PU_Info *pu_tree)
{
  Init_ipsa_context(); // ipsa needs to preserve optimizer internal data
  WN_Mem_Push();
  MEM_POOL_Push(MEM_pu_nz_pool_ptr);
  MEM_POOL_Push(MEM_pu_pool_ptr);

  // build class hierarchy
  IPSA_build_cha_begin();
  IPSA_build_cha();
  IPSA_build_cha_end();

  for (PU_Info *current_pu = pu_tree;
       current_pu != NULL;
       current_pu = PU_Info_next(current_pu)) {
    Preorder_Process_PUs(current_pu);
  }

  IPSA_analyze();
  MEM_POOL_Pop(MEM_pu_nz_pool_ptr);
  MEM_POOL_Pop(MEM_pu_pool_ptr);
  WN_Mem_Pop();
  Terminate_ipsa_context();
}

#define FEEDBACK_PATH_MAXLEN 1024


static void
Process_Feedback_Options (OPTION_LIST* olist)
{
  if (Feedback_File_Name) {
    // this is the case where feedback files are specified implicitly.
    // We need to search the directory

    // Find last '/' in path
    INT t = strlen(Feedback_File_Name);
    Is_True(t < FEEDBACK_PATH_MAXLEN - 16,
	    ("Process_Feedback_Options: Feedback file name too long(%d)",
	     t));
    while (t > 0 && Feedback_File_Name[t - 1] != '/')
      t--;

    // Separate Feedback_File_Name into directory(path) and a file
    // name prefix.  The last character in path must be '/', so that
    // feedback file names can be appended.
    char path[FEEDBACK_PATH_MAXLEN];
    char *prefix = Feedback_File_Name + t;
    if (t > 0) {
      // Split at the '/'
      strncpy(path, Feedback_File_Name, t);
    } else {
      // No '/' in Feedback_File_Name; use "./" for current directory
      path[0] = '.';
      path[1] = '/';
      t = 2;
    }
    path[t] = '\0';
    char *dir_end = path + t;

    INT prefix_len = strlen(prefix);
    DIR* dirp = opendir(path);
#ifdef KEY
    if (dirp == NULL)
      ErrMsg(EC_FB_No_File, Feedback_File_Name);
#endif
    struct dirent* direntp;
#ifdef KEY
    INT fb_file_count = 0;
#endif
    while ((direntp = readdir(dirp)) != NULL) {
      if (strncmp(direntp->d_name, prefix, prefix_len) == 0) {
	strcpy(dir_end, direntp->d_name);
	Process_Feedback_File(path);
#ifdef KEY
	fb_file_count++;
#endif
      }
    }
    closedir(dirp);

#ifdef KEY	// bug 4837
    if (fb_file_count == 0) {
      ErrMsg(EC_FB_No_File, prefix);
    }
#endif
  }

  OPTION_LIST *ol;
  for (ol = olist; ol != NULL; ol = OLIST_next(ol)) {
    char *val = OLIST_val(ol);
    Process_Feedback_File(val);
  }
} // Process_Feedback_Options

// Provide a place to stop after components are loaded
extern "C" {
  void be_debug(void) {}
}

#ifndef LD_PLUGIN_REMOVE_MAIN

/* Admit an explicit device before opening source or loading optimizer phases.
 * Omission is a strict no-op. The borrowed baseline ISA fills only an absent
 * gpu_arch so existing consumers (including LN4) see a validated effective ISA.
 * H1b optionally imports pinned, owned facts before publishing the context.
 * Missing input preserves the exact H1a report.
 * H1c phase owners copy facts for resource guards and dependency keys; the
 * old cycle model remains a generic scenario, not physical calibration.
 * Design: doc/AI-COMPILER-H1B-GPU-PROFILE-IMPORT-v1.0.md. */
static BOOL BE_select_gpu_device(
    DSL_GPU_DEVICE_CONTEXT_OWNER *context)
{
  if (VHO_DSL_GPU_Device == NULL) {
    if (VHO_DSL_GPU_Profile || VHO_DSL_GPU_Profile_SHA256 || VHO_DSL_GPU_Profile_Toolchain) {
      fprintf(stderr, "DSL_GPU_PROFILE-001: profile import requires explicit gpu_device\n");
      return FALSE;
    }
    return TRUE;
  }
  DSL_HARDWARE_TARGET_SELECTION selected;
  if (!DSL_hardware_target_resolve(VHO_DSL_GPU_Arch, VHO_DSL_GPU_Device,
                                   &selected, stderr)) return FALSE;
  if (!DSL_gpu_profile_resolve(selected, VHO_DSL_GPU_Profile,
      VHO_DSL_GPU_Profile_SHA256, VHO_DSL_GPU_Profile_Toolchain, context, stderr)) return FALSE;
  VHO_DSL_GPU_Context = context->Context();
  if (VHO_DSL_GPU_Arch == NULL)
    VHO_DSL_GPU_Arch = const_cast<char *>(selected.architecture);
  if (context->Context()->Imported()) {
    fprintf(stderr,
        "DSL_GPU_PROFILE 1 device=%s arch=%s resource=%s resource_revision=%u "
        "partition=%s partition_kind=%s inventory=%s toolchain=%s "
        "execution=%s execution_revision=%u model=%s budget=%s budget_revision=%u "
        "resource_known=%u execution_known=%u budget_bounds_proved=%u "
        "input_sha256=%s resource_sha256=%s execution_sha256=%s budget_sha256=%s "
        "context_sha256=%s planning=generic-architecture-fallback consumer_bindings=h1c\n",
        context->Context()->Device().c_str(), context->Context()->Architecture().c_str(),
        context->Context()->Resource_id().c_str(), context->Context()->Resource_revision(),
        context->Context()->Partition_id().c_str(), context->Context()->Partition_kind().c_str(),
        context->Context()->Inventory_id().c_str(), context->Context()->Toolchain().c_str(),
        context->Context()->Execution_id().empty() ? "none" : context->Context()->Execution_id().c_str(),
        context->Context()->Execution_revision(),
        context->Context()->Model().empty() ? "none" : context->Context()->Model().c_str(),
        context->Context()->Budget_id().c_str(), context->Context()->Budget_revision(),
        context->Context()->Resource_known(),
        context->Context()->Execution_known(), unsigned(context->Context()->Budget_bounds_proved()),
        context->Context()->Input_sha256().c_str(), context->Context()->Resource_sha256().c_str(),
        context->Context()->Execution_sha256().c_str(), context->Context()->Budget_sha256().c_str(),
        context->Context()->Context_sha256().c_str());
    return TRUE;
  }
  fprintf(stderr,
          "DSL_GPU_DEVICE 1 device=%s device_revision=%u arch=%s "
          "planning=generic-architecture-fallback "
          "device_resources=unbound device_calibration=unbound\n",
          selected.device.name, selected.device.revision, selected.architecture);
  return TRUE;
}

/* Establish process options and own PU/phase lifetimes. The typed BF16
 * CUDA checkpoint owns its source and device PUs through publication. Ordinary compilation retains the per-PU cleanup protocol. */
INT
main (INT argc, char **argv)
{
  INT local_ecount, local_wcount;
  PU_Info *pu_tree;
  DSL_GPU_DEVICE_CONTEXT_OWNER gpu_device_context;
  DSL_H3_SEARCH movement_search;
#if defined(TARG_SL)   || defined(TARG_MIPS)
  void *handle;
#endif  
#ifdef __MINGW32__
  setvbuf(stdout, (char *)NULL, _IOLBF, 0);
  setvbuf(stderr, (char *)NULL, _IOLBF, 0);
#else
  setlinebuf (stdout);
  setlinebuf (stderr);
#endif
  Handle_Signals ();
  MEM_Initialize ();
  Cur_PU_Name = NULL;
  Init_Error_Handler ( 100 );
#if !defined(SHARED_BUILD)
  Set_Error_Tables ( Phases, host_errlist );
#endif
  Set_Error_Line ( ERROR_LINE_UNKNOWN );
  Set_Error_File ( NULL );
  Set_Error_Phase ( "Back End Driver" );
  Set_Error_Descriptor (EP_BE, EDESC_BE);
  Set_Error_Descriptor (EP_CG, EDESC_CG);

  Preconfigure ();
  Process_Command_Line (argc, argv);
  if (!BE_select_gpu_device(&gpu_device_context)) return RC_USER_ERROR;
  /* One pinned H3 owner spans phase consumers and PUs. Invalid input refuses
   * before native input; no supplement preserves all existing planning paths. */
  if (VHO_DSL_H3_Model || VHO_DSL_H3_Model_SHA256) {
    std::string reason;
    if (!VHO_h3_import(VHO_DSL_H3_Model,VHO_DSL_H3_Model_SHA256,
        DSL_GPU_PLAN_SNAPSHOT::Capture(VHO_DSL_GPU_Context),movement_search,reason)) {
      fprintf(stderr,"AI_H3_IMPORT REFUSE reason=%s\n",reason.c_str());return RC_USER_ERROR;
    }
    VHO_DSL_H3_Search=&movement_search;
  }

  if (Inhibit_EH_opt && Opt_Level > 1) Opt_Level = 1;
  Reset_Timers ();
  Start_Timer(T_BE_Comp);
  Prepare_Source ();
  Initialize_Stats ();
  Configure ();
  Configure_Source(NULL); /* Most configuration variables are set here */
#ifdef Is_True_On
  if (Get_Trace (TKIND_ALLOC, TP_MISC)) {
    MEM_Tracing_Enable();
  }
#endif
  if ( List_Enabled ) {
    Prepare_Listing_File ();
    List_Compile_Options ( Lst_File, "", FALSE, List_All_Options, FALSE );
  }

  if (Show_Progress_Percent)
    Display_Progress(PS_BE_INIT, FALSE);   // progress 1%

  Init_Operator_To_Opcode_Table();

  VHO_FHE_CODEGEN_MODE fhe_codegen = VHO_FHE_Codegen_Mode();
  if (fhe_codegen == VHO_FHE_CODEGEN_INVALID) {
    fprintf(stderr,
            "CFHECKKS2C-002: invalid -FHE:codegen route; "
            "expected ckks2c or poly2c\n");
    return 1;
  }
  const BOOL defer_components = fhe_codegen != VHO_FHE_CODEGEN_UNSPECIFIED;
  if (!defer_components) {
    load_components (argc, argv);
    be_debug();
    O64_Driver::GetInstance()->ProcessComponentOption();
  }
  
  MEM_POOL_Push (&MEM_src_pool);
  MEM_POOL_Push (&MEM_src_nz_pool);
  if ( Show_Progress ) {
    fprintf ( stderr, "Compiling %s (%s) -- Back End\n",
	     Src_File_Name, Irb_File_Name );
    fflush ( stderr );
  }
  Set_Error_Source (Src_File_Name);

  // Push initial file level options
  Options_Stack = CXX_NEW(OPTIONS_STACK(&MEM_src_nz_pool), &MEM_src_nz_pool);
  Options_Stack->Push_Current_Options();

  Start_Timer (T_ReadIR_Comp);
  if (Read_Global_Data) {
	// get input from two separate files
  	Irb_File = (FILE *)Open_Global_Input (Global_File_Name);
  	Irb_File = (FILE *)Open_Local_Input (Irb_File_Name);
  }
  else {
  	Irb_File = (FILE *)Open_Input_Info (Irb_File_Name);
  }
  Initialize_Symbol_Tables (FALSE);
  New_Scope (GLOBAL_SYMTAB, Malloc_Mem_Pool, FALSE);

  if (Show_Progress_Percent)
    Display_Progress(PS_BE_P1, FALSE);  // progress 5%

  INT pu_num;
  pu_tree = Read_Global_Info (&pu_num);
  total_pu_count = pu_num;

#if defined(TARG_SL)
  if (Run_ipisr) {
    isr_cg = CXX_NEW_ARRAY(ISR_NODE, pu_num, &MEM_src_nz_pool);
    Read_isr_cg(isr_cg, pu_num);
  }
#endif

  Global_PU_Tree = (void *)pu_tree; // expose this pu_tree to the optimizer
  Stop_Timer (T_ReadIR_Comp);

  Initialize_Special_Global_Symbols ();
  BE_DSL_q1_prepare_file(pu_tree,!Run_ipl && !Run_ipsaopt && !FILE_INFO_ipa(File_info) &&
      !FHE_Checkpoint_Enabled() && !VHO_DSL_Normalization_Request && !VHO_DSL_CUDA_Whirl_Output &&
      !VHO_DSL_Enable_WOPT && !Run_autopar && !Run_Distr_Array && !Instrumentation_Enabled &&
      !Feedback_Enabled[PROFILE_PHASE_BEFORE_VHO]
#ifdef KEY
      && OPT_Cyg_Instrument==0
#endif
      ,stderr);

  if (defer_components) {
    /* The image, not the option spelling, decides whether this phase owns
     * codegen. Do not load CG before a CKKS route can exit. */
    BOOL fhe_image =
        DSL_CKKS_Event_Image_Has_Records() ||
        DSL_FHE_Image_Has_Records() ||
        DSL_FHE_Plan_Image_Has_Records() ||
        DSL_FHE_Approx_Profile_Image_Has_Records() ||
        DSL_FHE_Context_State_Image_Has_Records() ||
        DSL_FHE_Materialization_Image_Has_Records();
    if (fhe_image) {
      if (fhe_codegen == VHO_FHE_CODEGEN_CKKS2C) {
        if (!Configure_FHE_CKKS2C_Route())
          return 1;
      }
      else {
        fprintf(stderr,
                "CFHECKKS2C-003: -FHE:codegen=poly2c is not yet available; "
                "no fallback route was selected\n");
        return 1;
      }
    }
    load_components (argc, argv);
    be_debug();
    O64_Driver::GetInstance()->ProcessComponentOption();
  }
  // CUDA emission reopens the selected image, which also retains the source PU.
  const BOOL bf16_cuda = !(Run_w2c && CLIST_cuda) && BE_has_bf16_matmul();
  if (bf16_cuda) {
    if (!VHO_DSL_CUDA_Whirl_Output)
      ErrMsg(EC_Misc_User_Abort, "BF16 matmul v4 requires -DSL:cuda_whirl_output");
    if (Run_ipl || Run_ipsaopt || FILE_INFO_ipa(File_info))
      ErrMsg(EC_Misc_User_Abort, "BF16 CUDA GEMM requires a non-IPA source PU");
    // Keep CPU phase initialization and finalization out of this checkpoint.
    Run_lno = Run_autopar = Run_Distr_Array = FALSE;
    Run_preopt = Run_wopt = Run_vsaopt = Run_ipsaopt = FALSE;
    Run_cg = Run_w2c = Run_w2f = Run_w2fc_early = Run_ipl = FALSE;
    VHO_DSL_Enable_WOPT = FALSE;
    Emit_Global_Data = FALSE;
  }

  // if compiling an ipa-generated file, do not instrument phases that
  // have already been done at ipl time.
  if (FILE_INFO_ipa (File_info)) {
      if (Instrumentation_Enabled
	  && (Instrumentation_Type_Num & WHIRL_PROFILE)
	  && (Instrumentation_Phase_Num <= PROFILE_PHASE_IPA_CUTOFF)) {
	Instrumentation_Enabled = FALSE;
#ifdef KEY // bug 5684: deleting branches interferes with branch profiling
	WOPT_Enable_Simple_If_Conv = FALSE;
#endif
	// Proactive loop nest transformation interferes with branch profiling.
	WOPT_Enable_Pro_Loop_Fusion_Trans = FALSE;
	WOPT_Enable_Pro_Loop_Interchange_Trans = FALSE;
	WOPT_Enable_Pro_Loop_Ext_Trans = FALSE;
	
	Instrumentation_Phase_Num = PROFILE_PHASE_NONE;
      }
  }

  Process_Feedback_Options (Feedback_Option);

  //
  // Ordinarily DRA_Initialize() would run as part of Phase_Init(),
  // but we need to run it early, right here. 
  // The reason is that this code does a pre-scan to determine whether
  // any cloning might be required, and if so, sets the mp_needs_lno
  // bit in file_info. We need to know that before we do any
  // initialization and setup processing for dra/lego (e.g. loading
  // lno/wopt, doing lego_init, etc.
  //
  if (Run_Dsm_Cloner || Run_Dsm_Common_Check) {
    DRA_Initialize();
  }
  BOOL needs_lno = FILE_INFO_needs_lno (File_info);

  if (needs_lno && !bf16_cuda && !Run_ipl && !FHE_Checkpoint_Enabled() &&
      !DSL_PU_Specialization_Checkpoint_Enabled() && VHO_DSL_Normalization_Request == NULL) {
    Run_Distr_Array = TRUE;
    if (!Run_lno && !Run_autopar) {
      /* ipl is not running, and LNO has not been loaded */
      /* Has distributed arrays, so load LNO, initialize, and setup */
      INT phase_argc;
      char **phase_argv;

      if (!(Run_wopt || (Run_vsaopt || Run_ipsaopt)) && !Run_preopt) {
	/* load wopt */
	Get_Phase_Args (PHASE_WOPT, &phase_argc, &phase_argv);
	load_so (WOPT_SO_NAME, WOPT_Path, Show_Progress);
	if (Run_ipsaopt)
	  Run_vsaopt = TRUE;  // we only keep track of vsaopt inside wopt.so
	wopt_main (phase_argc, phase_argv, argc, argv);
	wopt_loaded = TRUE;
      }

      Get_Phase_Args (PHASE_LNO, &phase_argc, &phase_argv);
      load_so (LNO_SO_NAME, LNO_Path, Show_Progress);
      lno_main (phase_argc, phase_argv, argc, argv);
    }
  }

  /* initialize the BE symtab. Note that w2cf relies on the BE_ST */
  /* during Phase_Init and Phase_Fini                             */

  BE_symtab_initialize_be_scopes();
  BE_symtab_alloc_scope_level(GLOBAL_SYMTAB);
  SYMTAB_IDX scope_level;
  for (scope_level = 0;
       scope_level <= GLOBAL_SYMTAB;
       ++scope_level) {
    // No need to deal with levels that don't have st_tab's. Currently
    // this should be only zero.
    if (Scope_tab[scope_level].st_tab != NULL) {
      Scope_tab[scope_level].st_tab->
	Register(*Be_scope_tab[scope_level].be_st_tab);
    }
    else {
      Is_True(scope_level == 0,
	      ("Nonexistent st_tab for level %d", scope_level));
    }
  }

  Phase_Init ();

  if (need_fhe_checkpoint_output)
    Open_FHE_Conversion_Checkpoint_Output(pu_tree);

  if (Tlog_File)
    Print_Tlog_Header(argc, argv);

  if (Show_Progress_Percent)
    Display_Progress(PS_BE_P2, FALSE);  // progress 8%

  if (Run_ipl)
    Preprocess_struct_access();// for field reorder
#ifdef KEY
  if (profile_arcs && pu_tree) {
      Output_Func_Start_Profiler.Set_file_name(Src_File_Name);
      Output_Func_Start_Profiler.Set_pu_tree(&pu_tree);
      Output_Func_Start_Profiler.Generate_Func_Start_Profiler_PU();
      Output_Func_Start_Profiler.Fill_In_Func_Body();
  }
#endif

  if (bf16_cuda) {
    const SYMTAB_IDX saved_scope = CURRENT_SYMTAB;
    PU *saved_pu = Current_pu;
    PU_Info *saved_info = Current_PU_Info;
    WN_MAP_TAB *saved_map = Current_Map_Tab;
    WN_Mem_Push();
    MEM_POOL_Push(MEM_pu_nz_pool_ptr);
    MEM_POOL_Push(MEM_pu_pool_ptr);
    const BOOL valid = Process_DSL_BF16_Gemm(pu_tree);
    Current_scope = saved_scope;
    Current_pu = saved_pu;
    Current_PU_Info = saved_info;
    Current_Map_Tab = saved_map;
    MEM_POOL_Pop(MEM_pu_pool_ptr);
    MEM_POOL_Pop(MEM_pu_nz_pool_ptr);
    WN_Mem_Pop();
    if (!valid)
      ErrMsg(EC_Misc_User_Abort, "BF16 GEMM CUDA checkpoint failed");
  } else if (VHO_DSL_Normalization_Request != NULL) {
    FmtAssert(BE_DSL_normalization_checkpoint
                  (pu_tree, BE_DSL_NORMALIZATION_API, Perform_Preopt_Optimization, stderr),
              ("LN4 driver request checkpoint failed"));
  } else if (DSL_PU_Specialization_Checkpoint_Enabled()) {
    Process_DSL_PU_Specialization_Checkpoint(pu_tree);
  } else {
#if defined(TARG_SL)
  if (!Run_ipisr) {
    for (PU_Info *current_pu = pu_tree;
         current_pu != NULL;
         current_pu = PU_Info_next(current_pu)) {
      Preorder_Process_PUs(current_pu);
    }
  } else {
    INT i = 0;
    for (PU_Info *current_pu = pu_tree;
         current_pu != NULL;
         current_pu = PU_Info_next(current_pu), i++) 
    {
       Merge_Parents_Regset(isr_cg[i]); 
       Preorder_Process_PUs(current_pu);
    }
  }
#else
  if (!Run_ipsaopt) {
    for (PU_Info *current_pu = pu_tree;
	 current_pu != NULL;
	 current_pu = PU_Info_next(current_pu)) {
      Preorder_Process_PUs(current_pu);
    }
  } else { // file level vsaopt here
#if defined(BUILD_MASTIFF)
    Perform_ipsa(pu_tree);
#endif
  }
#endif
  }

  if (VHO_DSL_CUDA_Whirl_Output != NULL && !bf16_cuda) {
    WN_Mem_Push();
    MEM_POOL_Push(MEM_pu_nz_pool_ptr);
    MEM_POOL_Push(MEM_pu_pool_ptr);
    FmtAssert(Publish_DSL_CUDA_Program_Kernels
                  (VHO_DSL_CUDA_Whirl_Output, stderr),
              ("could not publish selected CUDA device PU at program boundary"));
    MEM_POOL_Pop(MEM_pu_pool_ptr);
    MEM_POOL_Pop(MEM_pu_nz_pool_ptr);
    WN_Mem_Pop();
  }

  /* Terminate stdout line if showing PUs: */
  if (Show_Progress) {
    fprintf (stderr, "\n");
    fflush (stderr);
  }
  Phase_Fini ();

#ifdef KEY
  //Bug 10252: move list options to here (the end of BE), so that
  // it can show appropriate target-dependent options
  if ( List_Enabled ) {
    Mhd_Options.Merge_Options(Mhd);
    Prepare_Listing_File ();
    List_Compile_Options ( Lst_File, "", FALSE, List_All_Options, FALSE );
  }
#endif

  /* free the BE symtabs. w2cf requires BE_ST in Phase_Fini */

  Is_True(scope_level == GLOBAL_SYMTAB + 1,
	  ("scope_level must be GLOBAL_SYMTAB + 1, left from earlier loop"));

  do {
    --scope_level;
    // No need to deal with levels that don't have st_tab's. Currently
    // this should be only zero.
    if (Scope_tab[scope_level].st_tab != NULL) {
      Scope_tab[scope_level].st_tab->
	Un_register(*Be_scope_tab[scope_level].be_st_tab);
      Be_scope_tab[scope_level].be_st_tab->Clear();
    }
    else {
      Is_True(scope_level == 0,
	      ("Nonexistent st_tab for level %d", scope_level));
    }
  } while (scope_level != 0);

  BE_symtab_free_be_scopes();

  
  if (need_fhe_checkpoint_output) {
    BOOL valid = VHO_FHE_Convert_Checkpoint_Validate
                     (total_pu_count, fhe_checkpoint_pu_count,
                      &fhe_checkpoint_result, stderr);
    if (!valid) {
      Cleanup_FHE_Conversion_Checkpoint();
      FmtAssert(FALSE, ("FHE conversion checkpoint validation failed"));
    }
    if (!VHO_FHE_Convert_Checkpoint_Finalize
             (&fhe_checkpoint_result, stderr)) {
      Cleanup_FHE_Conversion_Checkpoint();
      FmtAssert(FALSE, ("FHE conversion checkpoint finalization failed"));
    }

    Write_Global_Info(pu_tree);
    Close_FHE_Checkpoint_Output();
    if (!VHO_FHE_Convert_Checkpoint_Publish_Artifacts(stderr)) {
      Cleanup_FHE_Conversion_Checkpoint();
      FmtAssert(FALSE,
                ("FHE conversion checkpoint auxiliary publication failed"));
    }
    if (!VHO_FHE_Convert_Checkpoint_Publish_Binary(stderr)) {
      Cleanup_FHE_Conversion_Checkpoint();
      FmtAssert(FALSE,
                ("could not publish FHE conversion checkpoint %s",
                 VHO_FHE_Conversion_Checkpoint_Output));
    }
    Register_Cleanup_Callback(NULL);
    VHO_FHE_Convert_Checkpoint_Complete();
    fprintf(stderr,
            "FHE conversion checkpoint: output=%s pu=%u "
            "semantic_gates=%u passes=%u source=%u converted=%u "
            "rewritten=%u batch_norm=%u approximations=%u errors=%u\n",
            VHO_FHE_Conversion_Checkpoint_Output,
            fhe_checkpoint_pu_count,
            fhe_checkpoint_result.semantic_gatekeeper_count,
            fhe_checkpoint_result.conversion_pass_count,
            fhe_checkpoint_result.source_disposition_count,
            fhe_checkpoint_result.converted_disposition_count,
            fhe_checkpoint_result.rewritten_value_count,
            fhe_checkpoint_result.folded_batch_norm_count,
            fhe_checkpoint_result.approximation_contract_count,
            fhe_checkpoint_result.error_count);
    if (fhe_codegen == VHO_FHE_CODEGEN_CKKS2C)
      fprintf(stderr,
              "FHE-CKKS2C-ROUTE: exit=ckks2c output=%s poly_entered=0\n",
              VHO_FHE_Conversion_Checkpoint_Output);
    Release_FHE_Conversion_Checkpoint();
  }
  else if (need_fhe_materialization_output) {
    BOOL valid = VHO_FHE_Materialize_Checkpoint_Validate
                     (total_pu_count, fhe_materialization_pu_count,
                      &fhe_materialization_result, stderr);
    if (!valid) {
      Cleanup_FHE_Materialization_Checkpoint();
      FmtAssert(FALSE, ("FHE materialization checkpoint validation failed"));
    }
    if (!VHO_FHE_Materialize_Checkpoint_Finalize
             (&fhe_materialization_result, stderr)) {
      Cleanup_FHE_Materialization_Checkpoint();
      FmtAssert(FALSE,
                ("FHE materialization checkpoint finalization failed"));
    }

    Write_Global_Info(pu_tree);
    Close_FHE_Checkpoint_Output();
    if (!VHO_FHE_Materialize_Checkpoint_Publish_Artifacts(stderr)) {
      Cleanup_FHE_Materialization_Checkpoint();
      FmtAssert(FALSE,
                ("FHE materialization auxiliary publication failed"));
    }
    if (!VHO_FHE_Materialize_Checkpoint_Publish_Binary(stderr)) {
      Cleanup_FHE_Materialization_Checkpoint();
      FmtAssert(FALSE,
                ("could not publish FHE materialization checkpoint %s",
                 VHO_FHE_Materialization_Checkpoint_Output));
    }
    Register_Cleanup_Callback(NULL);
    VHO_FHE_Materialize_Checkpoint_Complete();
    fprintf(stderr,
            "FHE materialization checkpoint: output=%s pu=%u "
            "semantic_gates=%u passes=%u contexts=%u operations=%u "
            "refreshes=%u errors=%u\n",
            VHO_FHE_Materialization_Checkpoint_Output,
            fhe_materialization_pu_count,
            fhe_materialization_result.semantic_gatekeeper_count,
            fhe_materialization_result.materialization_pass_count,
            fhe_materialization_result.context_count,
            fhe_materialization_result.operation_count,
            fhe_materialization_result.refresh_count,
            fhe_materialization_result.error_count);
    Release_FHE_Materialization_Checkpoint();
  }
  else if (need_fhe_runtime_lower_output) {
    BOOL valid = VHO_FHE_Runtime_Lower_Checkpoint_Validate
                     (total_pu_count, fhe_runtime_lower_pu_count,
                      &fhe_runtime_lower_result, stderr);
    if (!valid) {
      Cleanup_FHE_Runtime_Lowering_Checkpoint();
      FmtAssert(FALSE,
                ("FHE runtime-lowering checkpoint validation failed"));
    }
    if (!VHO_FHE_Runtime_Lower_Checkpoint_Finalize
             (&fhe_runtime_lower_result, stderr)) {
      Cleanup_FHE_Runtime_Lowering_Checkpoint();
      FmtAssert(FALSE,
                ("FHE runtime-lowering checkpoint finalization failed"));
    }

    Write_Global_Info(pu_tree);
    Close_FHE_Checkpoint_Output();
    if (!VHO_FHE_Runtime_Lower_Checkpoint_Publish_Artifacts(stderr)) {
      Cleanup_FHE_Runtime_Lowering_Checkpoint();
      FmtAssert(FALSE,
                ("FHE runtime-lowering auxiliary publication failed"));
    }
    if (!VHO_FHE_Runtime_Lower_Checkpoint_Publish_Binary(stderr)) {
      Cleanup_FHE_Runtime_Lowering_Checkpoint();
      FmtAssert(FALSE,
                ("could not publish FHE runtime-lowering checkpoint %s",
                 VHO_FHE_Runtime_Lowering_Checkpoint_Output));
    }
    Register_Cleanup_Callback(NULL);
    VHO_FHE_Runtime_Lower_Checkpoint_Complete();
    fprintf(stderr,
            "FHE runtime-lowering checkpoint: output=%s pu=%u "
            "semantic_gates=%u passes=%u calls=%u outputs=%u "
            "status_checks=%u errors=%u\n",
            VHO_FHE_Runtime_Lowering_Checkpoint_Output,
            fhe_runtime_lower_pu_count,
            fhe_runtime_lower_result.semantic_gatekeeper_count,
            fhe_runtime_lower_result.runtime_lowering_pass_count,
            fhe_runtime_lower_result.standard_call_count,
            fhe_runtime_lower_result.output_handle_count,
            fhe_runtime_lower_result.status_check_count,
            fhe_runtime_lower_result.error_count);
    Release_FHE_Runtime_Lowering_Checkpoint();
  }
  else if (need_wopt_output || need_lno_output || need_ipl_output) {
    Write_Global_Info (pu_tree);
    if (need_ipl_output)
      Ipl_Extra_Output (ir_output);
    Close_Output_Info ();
  }
  else if (Emit_Global_Data) {
    Write_Global_Info (NULL);	/* even if dummy pu, don't write any pu's */
    Close_Output_Info ();
  }

  /* Print miscellaneous statistics to trace file: */
  Print_Total_Stats ();
  if ((Opt_Level > 0 || Run_autopar) 
	&& Max_Src_Olimit > Olimit && !Olimit_opt && Show_OPT_Warnings) {
    ErrMsg (EC_File_Olimit_Exceeded, Max_Src_Olimit);
  }
    
  Stop_Timer(T_BE_Comp);
  Finish_Compilation_Timing ( Tim_File, Src_File_Name );

  MEM_POOL_Pop ( &MEM_src_pool );
  MEM_POOL_Pop ( &MEM_src_nz_pool );
#ifdef Is_True_On
	if (Get_Trace (TKIND_ALLOC, TP_MISC)) {
	    fprintf (TFile, "\n%s\tMemory allocation information after be\n", DBar);
	    MEM_Trace ();
	}
#endif

  /* If we've seen errors, note them and terminate: */
  if ( Get_Error_Count ( &local_ecount, &local_wcount ) ) {
    ecount += local_ecount;
  }
 
  /* No phase borrows the process context beyond normal driver cleanup. */
  movement_search.Print(stderr);
  VHO_DSL_H3_Search = NULL;
  VHO_DSL_GPU_Context = NULL;
  gpu_device_context.Reset();
  if ( ecount > 0 ) {
    Terminate(Had_Internal_Error() ? RC_INTERNAL_ERROR : RC_NORECOVER_USER_ERROR) ;
  }

  if (local_wcount && warnings_are_errors) {
    Terminate(RC_USER_ERROR);
  }

  /* Close and delete files as necessary: */
  Cleanup_Files ( TRUE, FALSE );
  exit ( RC_OKAY );
  /*NOTREACHED*/

} /* main */

#endif /* LD_PLUGIN_REMOVE_MAIN */
