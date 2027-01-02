/*
 *  Copyright (C) 2021 Xcalibyte (Shenzhen) Limited.
 */

/*
 * Copyright (C) 2008-2010 Advanced Micro Devices, Inc.  All Rights Reserved.
 */

/*
 *  Copyright (C) 2007. PathScale, LLC. All Rights Reserved.
 */
/*
 *  Copyright (C) 2006, 2007. QLogic Corporation. All Rights Reserved.
 */

/*
 * Copyright 2002, 2003, 2004, 2005, 2006 PathScale, Inc.  All Rights Reserved.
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


#include <string.h>
#include <stdlib.h>
#include <ctype.h>
#include <sys/param.h>
#if !defined(_WIN32)
#include <sys/utsname.h>
#endif
#include <unistd.h>
#include "cmplrs/rcodes.h"
#include "opt_actions.h"
#include "options.h"
#include "option_names.h"
#include "option_seen.h"
#include "lang_defs.h"
#include "errors.h"
#include "file_utils.h"
#include "file_names.h"
#include "string_utils.h"
#include "get_options.h"
#include "objects.h"
#include "pathscale_defs.h"
#include "phases.h"
#include "run.h"
#include "profile_type.h" /* for enum PROFILE_TYPE */

/* keep list of previous toggled option names, to give better messages */
typedef struct toggle_name_struct {
	int *address;
	char *name;
} toggle_name;
#define MAX_TOGGLES	50
static toggle_name toggled_names[MAX_TOGGLES];
static int last_toggle_index = 0;
static int inline_on_seen = FALSE;
int inline_t = UNDEFINED;
/* Before front-end: UNDEFINED.  After front-end: TRUE if inliner will be run.
   Bug 11325. */
int run_inline;
int malloc_algorithm = UNDEFINED;
boolean dashdash_flag = FALSE;
boolean read_stdin = FALSE;
boolean xpg_flag = FALSE;
#if defined(TARG_NVISA)
// default to modified O3 (supports unrolling)
int default_olevel = 3;
#else
int default_olevel = 3;
#endif
static int default_isa = UNDEFINED;
static int default_proc = UNDEFINED;
int instrumentation_invoked = UNDEFINED;
int profile_type = 0;
boolean ftz_crt = FALSE;
//int isa = UNDEFINED;
int proc = UNDEFINED;
#ifdef TARG_X8664
static int target_supported_abi = UNDEFINED;
static boolean target_supports_mmx = FALSE;
static boolean target_supports_sse = FALSE;
static boolean target_supports_sse2 = FALSE;
static boolean target_prefers_sse3 = FALSE;
static boolean target_supports_sse4a = FALSE;
static boolean target_supports_ssse3 = FALSE;
static boolean target_supports_sse41 = FALSE;
static boolean target_supports_sse42 = FALSE;
static boolean target_supports_aes = FALSE;
static boolean target_supports_pclmul = FALSE;
static boolean target_supports_avx = FALSE;
static boolean target_supports_xop = FALSE;
static boolean target_supports_fma4 = FALSE;
static boolean target_supports_fma = FALSE;
#endif

extern boolean parsing_default_options;
extern boolean drop_option;

static void set_cpu(char *name, m_flag flag_type);
static void add_hugepage_desc(HUGEPAGE_ALLOC, HUGEPAGE_SIZE, int);

/* Run opencc from build directory (-run-build option)  */
int run_build = 0;

void set_memory_model(char *model);
static int get_platform_abi();

#ifdef TARG_X8664
static void Get_x86_ISA();
static boolean Get_x86_ISA_extensions();
#endif

/* ====================================================================
 *
 * -Ofast targets
 *
 * Given an -Ofast option, tables which map the IP numbers to
 * processors for use in Ofast_Target below.
 *
 * See common/com/MIPS/config_platform.h.
 *
 * PV 378171:  Change this and config.c to use an external table.
 *
 * ====================================================================
 */

int ofast = UNDEFINED;	/* -Ofast toggle -- implicit in Process_Ofast */


static void
add_toggle_name (int *obj, char *name)
{
	int i;
	for (i = 0; i < last_toggle_index; i++) {
		if (obj == toggled_names[i].address) {
			break;
		}
	}
	if (i == last_toggle_index) {
		if (last_toggle_index >= MAX_TOGGLES) {
			internal_error("too many toggle names\n");
		} else {
			last_toggle_index++;
		}
	}
	toggled_names[i].address = obj;
	toggled_names[i].name = string_copy(option_name);
}

static char *
get_toggle_name (int *obj)
{
	int i;
	for (i = 0; i < last_toggle_index; i++) {
		if (obj == toggled_names[i].address) {
			return toggled_names[i].name;
		}
	}
	internal_error("no previously toggled name?");
	return "<unknown>";
}

/* return whether has been toggled yet */
boolean
is_toggled (int obj)
{
	return (obj != UNDEFINED);
}

/* set obj to value; allow many toggles; last toggle is final value */
void
toggle (int *obj, int value)
{
	// Silently drop a default option if it is already toggled on the
	// command line.
	if (parsing_default_options &&
	    is_toggled(*obj)) {
	  drop_option = TRUE;
	  return;
	}

	if (*obj != UNDEFINED && *obj != value) {
		warning ("%s conflicts with %s; using latter value (%s)", 
			get_toggle_name(obj), option_name, option_name);
	}
	*obj = value;
	add_toggle_name(obj, option_name);
}

/* ====================================================================
 *
 * Get_Group_Option_Value
 *
 * Given a group option string, search for the option with the given
 * name.  Return NULL if not found, the option value if found ("" if
 * value is empty).
 *
 * ====================================================================
 */

static char *
Get_Group_Option_Value (
  char *arg,	/* Raw option string */
  char *name,	/* Suboption full name */
  char *abbrev)	/* Suboption abbreviation */
{
  char *endc = arg;
  int n;

  while ( TRUE ) {
    n = strcspn ( arg, ":=" );
    if ( strncasecmp ( arg, abbrev, strlen(abbrev) ) == 0
      && strncasecmp ( arg, name, n ) == 0 )
    {
      endc += n;
      if ( *endc == '=' ) {
	/* Duplicate value lazily: */
	char *result = strdup ( endc+1 );

	* ( result + strcspn ( result, ":=" ) ) = 0;
	return result;
      } else {
	/* No value: */
	return "";
      }
    }
    if ( ( endc = strchr ( arg, ':' ) ) == NULL ) return NULL;
    arg = ++endc;
  }

  /* Shouldn't get here, but ... */
  /* return NULL;  compiler gets better */
}

/* ====================================================================
 *
 * Bool_Group_Value
 *
 * Given a group option value string for a Boolean group value,
 * determine whether it is TRUE or FALSE.
 *
 * ====================================================================
 */

static boolean
Bool_Group_Value ( char *val )
{
  if ( *val == 0 ) {
    /* Empty string is TRUE for group options */
    return TRUE;
  }

  if ( strcasecmp ( val, "OFF" ) == 0
    || strcasecmp ( val, "NO" ) == 0
    || strcasecmp ( val, "FALSE" ) == 0
    || strcasecmp ( val, "0" ) == 0 )
  {
    return FALSE;
  } else {
    return TRUE;
  }
}

/* ====================================================================
 *
 * Routine to process "-module dirname" and pass "-Jdirname" to Fortran
 * front end
 *
 * ====================================================================
 */
char *f90_module_dir = 0;

void
Process_module ( char *dirname )
{
  if (0 != f90_module_dir)
  {
    error("Only one -module option allowed");
  }
  strcat(
    strcpy(
      f90_module_dir = malloc(sizeof "-J" + strlen(dirname)),
      "-J"),
    dirname);
}

/* ====================================================================
 *
 * Routine to manage the implications of -Ofast.
 *
 * Turn on -O3 and -IPA.  Check_Target below will deal with the ABI and
 * ISA implications later.
 *
 * ====================================================================
 */

void
Process_Ofast ( char *ipname )
{
  int flag;
  char *suboption;

  /* -O3: */
  if (!Gen_feedback) {
     O3_flag = TRUE;
     toggle ( &olevel, 3 );
     add_option_seen ( O_O3 );

#ifdef TARG_IA64
     ftz_crt = TRUE;	// flush to zero
#endif

     /* -fno-math-errno */
     toggle ( &fmath_errno, 0);
     add_option_seen (O_fno_math_errno);

     /* -ffast-math */
     toggle ( &ffast_math, 1);
     add_option_seen (O_ffast_math);

     /* -IPA: */
     toggle ( &ipa, TRUE );
     add_option_seen ( O_IPA );

     /* -OPT:Ofast=ipname
      * We will call add_string_option using O_OPT_; if the descriptor
      * for it in OPTIONS changes, this code might require change...
      * Build the "Ofast=ipname" string, then call add_string_option:
      */
     toggle ( &ofast, TRUE );
     suboption = concat_strings ( "Ofast=", ipname );
     flag = add_string_option ( O_OPT_, suboption );
     add_option_seen ( flag );
   } else {
     suboption = concat_strings ( "platform=", ipname );
     flag = add_string_option ( O_TARG_, suboption );
     add_option_seen ( flag );
   }
}

/* ====================================================================
 *
 * Process_Opt_Group
 *
 * We've found a -OPT option group.  Inspect it for -OPT:reorg_common
 * options, and set -split_common and -ivpad accordingly.
 *
 * NOTE: We ignore anything that doesn't match what's expected --
 * the compiler will produce reasonable error messages for junk.
 *
 * ====================================================================
 */

void
Process_Opt_Group ( char *opt_args )
{
  char *optval = NULL;

  if ( debug ) {
    fprintf ( stderr, "Process_Opt_Group: %s\n", opt_args );
  }
  
  /* Go look for -OPT:instrument */
  optval = Get_Group_Option_Value ( opt_args, "instrument", "instr");
  if (optval != NULL) {
     instrumentation_invoked = TRUE;
  }

  /* Go look for -OPT:reorg_common: */
  optval = Get_Group_Option_Value ( opt_args, "reorg_common", "reorg");
  if ( optval != NULL && Bool_Group_Value(optval)) {
  }

  /* Go look for -OPT:malloc_algorithm */
  optval = Get_Group_Option_Value(opt_args, "malloc_algorithm", "malloc_alg");
  if (optval != NULL &&
      atoi(optval) > 0) {
#ifdef TARG_X8664	// Option available only for x86-64.  Bug 12431.
     malloc_algorithm = atoi(optval);
#else
     warning("ignored -OPT:malloc_algorithm because option not supported on"
	     " this architecture");
#endif
  }
}

void
Process_Default_Group (char *default_args)
{
  char *s;
  int i;

  if ( debug ) {
    fprintf ( stderr, "Process_Default_Group: %s\n", default_args );
  }

  /* Go look for -DEFAULT:isa=mipsN: */
  s = Get_Group_Option_Value ( default_args, "isa", "isa");
  if (s != NULL && same_string_prefix (s, "mips")) {
	default_isa = atoi(s + strlen("mips"));
  }
  /* Go look for -DEFAULT:opt=[0-3]: */
  s = Get_Group_Option_Value ( default_args, "opt", "opt");
  if (s != NULL) {
	default_olevel = atoi(s);
  }
  /* Go look for -DEFAULT:arith=[0-3]: */
  s = Get_Group_Option_Value ( default_args, "arith", "arith");
  if (s != NULL) {
	i = add_string_option (O_OPT_, concat_strings("IEEE_arith=", s));
	add_option_seen (i);
  }
}

/* ====================================================================
 *
 * Routines to manage the target selection (ABI, ISA, and processor).
 *
 * Make sure that the driver picks up a consistent view of the target
 * selected, based either on user options or on defaults.
 *
 * ====================================================================
 */

#ifdef TARG_RISCV64
#include "../common/com/RISCV64/riscv_scalar_align.h"

/* Record ABI spelling separately from the shared driver's pointer width. */
enum { RISCV_ABI_LP64, RISCV_ABI_LP64D, RISCV_ABI_ILP32, RISCV_ABI_ILP32D,
       RISCV_ABI_ILP32E, RISCV_ABI_LP64E, RISCV_ABI_ILP32F, RISCV_ABI_LP64F };
static int riscv_abi = UNDEFINED;
static RV64_SCALAR_ALIGNMENT riscv_scalar_alignment = RV64_SCALAR_ALIGN_DEFAULT;
static boolean riscv_zihintntl;
static const char *riscv_gc_feature;
/* Keep the validated assembler spelling separate from Clang feature strings.
 * A predefined macro can describe an ISA extension without enabling opcodes.
 */
static const char *riscv_arch_extensions;
static boolean riscv_fast_align;
static boolean riscv_explicit_tune;
static boolean riscv_save_restore;

/* Keep the final spelling until ISA, ABI and frame options are known. */
void
Set_RISCV_Save_Restore(boolean enable)
{
  riscv_save_restore = enable;
}

/* Additional positive ISA features are orthogonal to the phase ISA.
 * Entries carry Clang target features or versioned predefines for scalar
 * extensions without LLVM feature names. NULL ends forwarding. Only admit
 * complete extension groups whose base can execute the ordinary scalar expansion.
 */
typedef struct {
  const char *suffix;
  const char *features[24];
} RISCV_FEATURE_GROUP;

static const RISCV_FEATURE_GROUP riscv_gc_groups[] = {
  // Both profiles permit GC scalar expansion. No vendor builtins are enabled.
  {"xtheadint", {"-D__riscv_xtheadint=1000000"}},
  {"xtheadfmv", {"-D__riscv_xtheadfmv=1000000"}},
  {"svnapot", {"+svnapot"}},
  {"svinval", {"+svinval"}},
  {"za64rs_za128rs", {"+za64rs", "+za128rs"}},
  {"zic64b_ziccamoa_ziccif_zicclsm_ziccrse",
    {"+zic64b", "+ziccamoa", "+ziccif", "+zicclsm", "+ziccrse"}},
  {"zbb_zbc_zbkb_zbkc_zbkx", {"+zbb", "+zbc", "+zbkb", "+zbkc", "+zbkx"}},
  {"zknd_zkne_zknh_zksed_zksh", {"+zknd", "+zkne", "+zknh", "+zksed", "+zksh"}}
};
/* The hint is legal on both integer widths. Forward the canonical
 * feature for either the unversioned or versioned driver spelling.
 */
static const RISCV_FEATURE_GROUP riscv_hint_groups[] = {
  {"zihintpause", {"+zihintpause"}},
  {"zihintpause2p0", {"+zihintpause"}}
};

/* Profiles without M inherit only RV64I. Instruction selection can use
 * the integer subset even when an optional extension is present.
 */
static const RISCV_FEATURE_GROUP riscv_integer_groups[] = {
  {"smstateen", {"+smstateen", "+ssstateen", "+zicsr"}},
  {"xventanacondops", {"+xventanacondops"}},
  {"zcb", {"+zca", "+zcb"}},
  {"zbkb_zbkc_zbkx_zknd_zkne_zknh_zksed_zksh_zkr_zkt",
    {"+zbkb", "+zbkc", "+zbkx", "+zknd", "+zkne", "+zknh", "+zksed", "+zksh", "+zkr", "+zkt"}}
};
static const char *const *riscv_group_features;

/* Query flags also constrain the available arithmetic. Validate them after
 * option resolution so -march and -mabi are independent of argument order.
 */
static boolean riscv_no_div;
static boolean riscv_no_fdiv;

void
Set_RISCV_Division_Restriction(boolean floating)
{
  if (floating) riscv_no_fdiv = TRUE;
  else riscv_no_div = TRUE;
}

/* A single-float ISA owns F registers but no D operations. */
boolean
RISCV_Has_Single(void)
{
  return isa == ISA_RV32IF || isa == ISA_RV32IMAF || isa == ISA_RV64IMF;
}

/* The embedded integer ABI exposes only x0-x15. */
static boolean
RISCV_Embedded(void)
{
  return isa == ISA_RV32E || isa == ISA_RV32EM || isa == ISA_RV64EM;
}

/* Return a feature or predefine of the selected group, or NULL after the last one. */
const char *
RISCV_Profile_Feature(unsigned index)
{
  if (riscv_group_features == NULL) return NULL;
  // Named and explicit groups are NULL terminated. Never walk past the
  // terminator even for a sparse query by a phase-option consumer.
  unsigned i;
  for (i = 0; i < index; ++i)
    if (!riscv_group_features[i]) return NULL;
  return riscv_group_features[index];
}

/* Return the ABI that Check_Target has resolved for the frontend. */
char *
RISCV_ABI_Option(void)
{
  if (riscv_abi == RISCV_ABI_ILP32E) return "ilp32e";
  if (riscv_abi == RISCV_ABI_LP64E) return "lp64e";
  if (riscv_abi == RISCV_ABI_ILP32F) return "ilp32f";
  if (riscv_abi == RISCV_ABI_LP64F) return "lp64f";
  if (riscv_abi == RISCV_ABI_ILP32) return "ilp32";
  if (riscv_abi == RISCV_ABI_ILP32D) return "ilp32d";
  return riscv_abi == RISCV_ABI_LP64D ? "lp64d" : "lp64";
}

/* Identify the frontend-visible extension attached to the selected profile. */
boolean
RISCV_Has_Zihintntl(void)
{
  return isa == ISA_RV64GC && riscv_zihintntl;
}

/* Identify the selected ISA independently of the ABI. */
boolean
RISCV_Is_RV32(void)
{
  if (isa == ISA_RV32E || isa == ISA_RV32EM ||
      isa == ISA_RV32IF || isa == ISA_RV32IMAF) return TRUE;
  return isa == ISA_RV32I || RISCV_CoreV_Feature() != NULL ||
         (isa >= ISA_RV32IMAC && isa <= ISA_RV32GC_ZKSED);
}

/* The native M/A extensions are independent of the register width. */
boolean
RISCV_Has_M(void)
{
  if (isa == ISA_RV64I || isa == ISA_RV64IA) return FALSE;
  if (isa == ISA_RV32EM || isa == ISA_RV32IMAF) return TRUE;
  return !RISCV_Is_RV32() || isa == ISA_RV32IMAC ||
         (isa >= ISA_RV32GC && isa <= ISA_RV32GC_ZKSED);
}

boolean
RISCV_Has_A(void)
{
  if (isa == ISA_RV64EM || isa == ISA_RV64IMF || isa == ISA_RV32EM) return FALSE;
  return isa == ISA_RV64IA || (RISCV_Has_M() && isa != ISA_RV64IM);
}

/* F/D and C are selected by ISA, never by the calling convention. */
boolean
RISCV_Has_FD(void)
{
  return isa == ISA_RV64IMAFDC || isa == ISA_RV64GC ||
         isa == ISA_RV64GCV || isa == ISA_RV64GZK ||
         (isa >= ISA_RV32GC && isa <= ISA_RV32GC_ZKSED) ||
         RISCV_GC_Extension_Feature() != NULL;
}

boolean
RISCV_Has_C(void)
{
  return (RISCV_Has_FD() && isa != ISA_RV64GZK) ||
         isa == ISA_RV64IMAC || isa == ISA_RV32IMAC;
}

/* Return the single selected CORE-V extension as a Clang feature. */
const char *
RISCV_CoreV_Feature(void)
{
  if (isa == ISA_RV32I_XCVALU) return "+xcvalu";
  if (isa == ISA_RV32I_XCVMAC) return "+xcvmac";
  if (isa == ISA_RV32I_XCVELW) return "+xcvelw";
  return NULL;
}

/* Return the Clang feature for the selected scalar GC extension subset. */
const char *
RISCV_GC_Extension_Feature(void)
{
  if (isa == ISA_RV32GC || isa == ISA_RV64GC) return riscv_gc_feature;
  switch (isa) {
    case ISA_RV32GC_ZICBOM:
    case ISA_RV64GC_ZICBOM: return "+zicbom";
    case ISA_RV32GC_ZICBOP:
    case ISA_RV64GC_ZICBOP: return "+zicbop";
    case ISA_RV32GC_ZICBOZ:
    case ISA_RV64GC_ZICBOZ: return "+zicboz";
    case ISA_RV64GC_ZBB: return "+zbb";
    case ISA_RV32GC_ZBKB:
    case ISA_RV64GC_ZBKB: return "+zbkb";
    case ISA_RV64GC_ZTSO: return "+ztso";
    case ISA_RV32GC_ZKND:
    case ISA_RV64GC_ZKND: return "+zknd";
    case ISA_RV32GC_ZKNE:
    case ISA_RV64GC_ZKNE: return "+zkne";
    case ISA_RV32GC_ZKSED:
    case ISA_RV64GC_ZKSED: return "+zksed";
    default: return NULL;
  }
}

/* A CPU tune changes the alignment default, never an explicit restriction. */
void
Set_RISCV_Tune(const char *value)
{
  if (value == NULL || (strcmp(value, "generic") != 0 &&
      strcmp(value, "rocket") != 0 && strcmp(value, "thead-c906") != 0)) {
    error("unsupported RISC-V option -mtune=%s", value ? value : "");
    return;
  }
  riscv_explicit_tune = TRUE;
  riscv_fast_align = strcmp(value, "thead-c906") == 0;
}

/* Explicit strict alignment has precedence regardless of argument order. */
boolean
RISCV_Fast_Alignment(void)
{
  return riscv_fast_align && riscv_scalar_alignment != RV64_SCALAR_ALIGN_STRICT;
}

/* Match GCC's last-option-wins rule for the two alignment spellings. */
void
Set_RISCV_Scalar_Alignment(boolean strict)
{
  riscv_scalar_alignment = strict ? RV64_SCALAR_ALIGN_STRICT : RV64_SCALAR_ALIGN_RELAXED;
}

/* Preserve the explicit choice for the frontend's GCC-compatible macro. */
const char *
RISCV_Scalar_Alignment_Flag(void)
{
  if (RISCV_Fast_Alignment()) return "-mno-strict-align";
  if (riscv_scalar_alignment == RV64_SCALAR_ALIGN_DEFAULT) {
    return NULL;
  }
  return RV64_Allow_Unaligned_Scalar(riscv_scalar_alignment)
      ? "-mno-strict-align" : "-mstrict-align";
}

/* Keep the exact driver spellings and phase tuple in one table. */
static const struct { const char *name; int value; } riscv_profiles[] = {
  {"rv32e", ISA_RV32E},
  {"rv32em", ISA_RV32EM},
  {"rv64em", ISA_RV64EM},
  {"rv32if", ISA_RV32IF},
  {"rv32imaf", ISA_RV32IMAF},
  {"rv64imf", ISA_RV64IMF},
  {"rv32i", ISA_RV32I},
  {"rv32i2p0", ISA_RV32I},
  {"rv32i_xcvalu", ISA_RV32I_XCVALU},
  {"rv32i_xcvmac", ISA_RV32I_XCVMAC},
  {"rv32i_xcvelw", ISA_RV32I_XCVELW},
  {"rv64i", ISA_RV64I},
  {"rv64ia", ISA_RV64IA},
  {"rv64im", ISA_RV64IM},
  {"rv64ima", ISA_RV64IMA},
  {"rv64imac", ISA_RV64IMAC},
  {"rv64imafdc", ISA_RV64IMAFDC},
  {"rv64gc", ISA_RV64GC},
  {"rv64gc_zicbom", ISA_RV64GC_ZICBOM},
  {"rv64gc_zicbop", ISA_RV64GC_ZICBOP},
  {"rv64gc_zicboz", ISA_RV64GC_ZICBOZ},
  {"rv64gc_zbb", ISA_RV64GC_ZBB},
  {"rv64gc_zbkb", ISA_RV64GC_ZBKB},
  {"rv64gc_ztso", ISA_RV64GC_ZTSO},
  {"rv64gzk", ISA_RV64GZK},
  {"rv64gcv", ISA_RV64GCV},
  {"rv32imac", ISA_RV32IMAC},
  {"rv32gc", ISA_RV32GC},
  {"rv32imafdc", ISA_RV32GC},
  {"rv32gc_zicbom", ISA_RV32GC_ZICBOM},
  {"rv32gc_zicbop", ISA_RV32GC_ZICBOP},
  {"rv32gc_zicboz", ISA_RV32GC_ZICBOZ},
  {"rv32gc_zbkb", ISA_RV32GC_ZBKB},
  {"rv32gc_zknd", ISA_RV32GC_ZKND},
  {"rv32gc_zkne", ISA_RV32GC_ZKNE},
  {"rv32gc_zksed", ISA_RV32GC_ZKSED},
  {"rv64gc_zknd", ISA_RV64GC_ZKND},
  {"rv64gc_zkne", ISA_RV64GC_ZKNE},
  {"rv64gc_zksed", ISA_RV64GC_ZKSED},
};

/* Select a complete ISA spelling. Invalid input leaves the selection intact. */
static boolean
Select_RISCV_ISA(const char *value, size_t length)
{
  unsigned index;
  for (index = 0; index < sizeof(riscv_profiles) / sizeof(riscv_profiles[0]); ++index) {
    const char *name = riscv_profiles[index].name;
    if (strlen(name) == length && strncmp(value, name, length) == 0) {
      toggle(&isa, riscv_profiles[index].value);
      riscv_gc_feature = NULL;
      riscv_arch_extensions = NULL;
      riscv_group_features = NULL;
      riscv_zihintntl = FALSE;
      return TRUE;
    }
  }
  return FALSE;
}

/* Return the canonical base spelling for the phase-owned -TARG tuple. */
static const char *
RISCV_Selected_ISA(void)
{
  unsigned index;
  for (index = 0; index < sizeof(riscv_profiles) / sizeof(riscv_profiles[0]); ++index) {
    if (riscv_profiles[index].value == isa) return riscv_profiles[index].name;
  }
  return NULL;
}

/* Select a complete group only after its base spelling is validated.
 * Feature pointers refer to immutable driver tables, never to argv storage.
 */
static boolean
Select_RISCV_Group(const char *value, size_t base_length,
                   const RISCV_FEATURE_GROUP *groups, unsigned count)
{
  unsigned index;
  for (index = 0; index < count; ++index) {
    if (strcmp(value + base_length + 1, groups[index].suffix) == 0) {
      if (!Select_RISCV_ISA(value, base_length)) return FALSE;
      riscv_group_features = groups[index].features;
      riscv_arch_extensions = groups[index].suffix;
      return TRUE;
    }
  }
  return FALSE;
}

/* Match complete scalar extension groups against their legal base ISA.
 * Each group permits scalar expansion using the selected base ISA.
 * Preserve the base phase tuple and let Clang own feature predefines.
 */
static boolean
Select_RISCV_Feature_Group(const char *value)
{
  static const char *const features[] = {
    "+xtheadba", "+xtheadbb", "+xtheadbs", "+xtheadcmo", "+xtheadcondmov",
    "+xtheadfmemidx", "+xtheadmac", "+xtheadmemidx", "+xtheadmempair",
    "+xtheadsync", "+zawrs"
  };
  unsigned index;
  // Both widths inherit base I. Keep other integer profiles RV64-only.
  if ((strncmp(value, "rv32i_", 6) == 0 || strncmp(value, "rv64i_", 6) == 0) &&
      Select_RISCV_Group(value, 5, riscv_hint_groups,
          sizeof(riscv_hint_groups) / sizeof(riscv_hint_groups[0]))) return TRUE;
  if (strncmp(value, "rv64i_", 6) == 0)
    return Select_RISCV_Group(value, 5, riscv_integer_groups,
        sizeof(riscv_integer_groups) / sizeof(riscv_integer_groups[0]));
  if (strncmp(value, "rv32gc_", 7) != 0 && strncmp(value, "rv64gc_", 7) != 0)
    return FALSE;
  if (Select_RISCV_Group(value, 6, riscv_gc_groups,
        sizeof(riscv_gc_groups) / sizeof(riscv_gc_groups[0]))) return TRUE;
  for (index = 0; index < sizeof(features) / sizeof(features[0]); ++index) {
    if (strcmp(value + 7, features[index] + 1) == 0) {
      if (!Select_RISCV_ISA(value, 6)) return FALSE;
      riscv_gc_feature = features[index];
      riscv_arch_extensions = features[index] + 1;
      return TRUE;
    }
  }
  return FALSE;
}

/* Keep the phase ISA, Clang features and assembly suffix together.
 * For a compressed ISA, expansion can use the uncompressed base. The ABI
 * is validated separately, including the integer ABI on an F-capable CPU.
 */
static const struct {
  const char *name;
  const char *base;
  RISCV_FEATURE_GROUP extra;
} riscv_cpu_defaults[] = {
  {"generic", NULL, {NULL, {NULL}}},
  {"sifive-e20", "rv32i",
    {"m_c",
     {"+m", "+c"}}},
  {"sifive-e34", "rv32imaf",
    {"c",
     {"+c"}}},
  {"sifive-s51", "rv64imac", {NULL, {NULL}}},
  {"sifive-u74", "rv64imafdc", {NULL, {NULL}}},
  {"sifive-p450", "rv64gc",
    {"za64rs_zic64b_zicbom_zicbop_zicboz_ziccamoa_ziccif_zicclsm_ziccrse_zihintntl_zihintpause_zihpm_zfhmin_zba_zbb_zbs",
     {"+za64rs", "+zic64b", "+zicbom", "+zicbop",
      "+zicboz", "+ziccamoa", "+ziccif", "+zicclsm",
      "+ziccrse", "+zihintntl", "+zihintpause", "+zihpm",
      "+zfhmin", "+zba", "+zbb", "+zbs",
      "+zicsr", "+zifencei"}}},
  {"thead-c906", "rv64imafdc",
    {"xtheadba_xtheadbb_xtheadbs_xtheadcmo_xtheadcondmov_xtheadfmemidx_xtheadmac_xtheadmemidx_xtheadmempair_xtheadsync",
     {"+xtheadba", "+xtheadbb", "+xtheadbs", "+xtheadcmo",
      "+xtheadcondmov", "+xtheadfmemidx", "+xtheadmac", "+xtheadmemidx",
      "+xtheadmempair", "+xtheadsync"}}},
  {"xiangshan-nanhu", "rv64imafdc",
    {"zicbom_zicboz_zba_zbb_zbc_zbs_zbkb_zbkc_zbkx_zknd_zkne_zknh_zksed_zksh_svinval",
     {"+zicbom", "+zicboz", "+zba", "+zbb",
      "+zbc", "+zbs", "+zbkb", "+zbkc",
      "+zbkx", "+zknd", "+zkne", "+zknh",
      "+zksed", "+zksh", "+svinval"}}},
};
static unsigned riscv_cpu_index;

/* Reject unknown CPUs even if an explicit ISA supplies the architecture. */
static void
Set_RISCV_CPU(const char *value)
{
  unsigned i;
  for (i = 0; i < sizeof(riscv_cpu_defaults) / sizeof(riscv_cpu_defaults[0]); ++i) {
    if (value && strcmp(value, riscv_cpu_defaults[i].name) == 0) {
      riscv_cpu_index = i;
      return;
    }
  }
  error("unsupported RISC-V option -mcpu=%s", value ? value : "");
}

/* Resolve only missing defaults. Explicit -march and -mtune have independent
 * precedence, regardless of argument order. All feature data is driver-owned.
 */
static void
Resolve_RISCV_CPU(void)
{
  if (!riscv_explicit_tune)
    riscv_fast_align = strcmp(riscv_cpu_defaults[riscv_cpu_index].name, "thead-c906") == 0;
  const char *base = riscv_cpu_defaults[riscv_cpu_index].base;
  if (isa == UNDEFINED && base && Select_RISCV_ISA(base, strlen(base))) {
    const RISCV_FEATURE_GROUP *extra = &riscv_cpu_defaults[riscv_cpu_index].extra;
    riscv_group_features = extra->features;
    riscv_arch_extensions = extra->suffix;
  }
}

/* Select the base phase ISA and forward any explicit frontend feature. */
static void
Parse_RISCV_March(const char *value)
{
  // RV32IC overrides every CPU-derived arithmetic feature.
  if (value && strcmp(value, "rv32ic") == 0) {
    static const char *const compressed[] = {"+c", NULL};
    Select_RISCV_ISA("rv32i", 5);
    riscv_group_features = compressed;
    riscv_arch_extensions = "c";
    return;
  }
  if (value != NULL && Select_RISCV_Feature_Group(value)) return;
  if (value != NULL &&
      (strcmp(value, "rv64gc_zihintntl") == 0 || strcmp(value, "rv64gc_zihintntl1p0") == 0)) {
    Select_RISCV_ISA("rv64gc", 6);
    riscv_zihintntl = TRUE;
    riscv_arch_extensions = "zihintntl";
    return;
  }
  if (value == NULL || !Select_RISCV_ISA(value, strlen(value))) {
    error("unsupported RISC-V option -march=%s (supported: rv32e, rv32em, rv64em, rv32if, rv32imaf, rv64imf, rv32i, rv32i2p0, rv32imafdc, rv64i, rv64ia, rv32i_xcvalu, rv32i_xcvmac, rv32i_xcvelw, rv64im, rv64ima, rv64imac, rv64imafdc, rv64gc, rv64gc_zicbom, rv64gc_zicbop, rv64gc_zicboz, rv64gc_zbb, rv64gc_zbkb, rv64gc_ztso, rv64gzk, rv64gcv, rv32imac, rv32gc, rv32gc_zicbom, rv32gc_zicbop, rv32gc_zicboz, rv32gc_zbkb, rv32gc_zknd, rv32gc_zkne, rv32gc_zksed, rv64gc_zknd, rv64gc_zkne, rv64gc_zksed, rv64gc_zihintntl, rv32gc/rv64gc with a supported scalar extension group)",
          value ? value : "");
  }
}

/* Select a RISC-V ABI by its complete spelling. */
static boolean
Select_RISCV_ABI(const char *value, size_t length)
{
  if (length == sizeof("ilp32e") - 1 && strncmp(value, "ilp32e", length) == 0) {
    toggle(&riscv_abi, RISCV_ABI_ILP32E);
  } else if (length == sizeof("lp64e") - 1 && strncmp(value, "lp64e", length) == 0) {
    toggle(&riscv_abi, RISCV_ABI_LP64E);
  } else if (length == sizeof("ilp32f") - 1 && strncmp(value, "ilp32f", length) == 0) {
    toggle(&riscv_abi, RISCV_ABI_ILP32F);
  } else if (length == sizeof("lp64f") - 1 && strncmp(value, "lp64f", length) == 0) {
    toggle(&riscv_abi, RISCV_ABI_LP64F);
  } else if (length == sizeof("ilp32") - 1 && strncmp(value, "ilp32", length) == 0) {
    toggle(&riscv_abi, RISCV_ABI_ILP32);
  } else if (length == sizeof("ilp32d") - 1 && strncmp(value, "ilp32d", length) == 0) {
    toggle(&riscv_abi, RISCV_ABI_ILP32D);
  } else if (length == sizeof("lp64") - 1 && strncmp(value, "lp64", length) == 0) {
    toggle(&riscv_abi, RISCV_ABI_LP64);
  } else if (length == sizeof("lp64d") - 1 && strncmp(value, "lp64d", length) == 0) {
    toggle(&riscv_abi, RISCV_ABI_LP64D);
  } else {
    return FALSE;
  }
  return TRUE;
}

/* Parse the driver-owned -mabi spelling and diagnose unsupported ABIs. */
static void
Parse_RISCV_ABI(const char *value)
{
  if (value == NULL || !Select_RISCV_ABI(value, strlen(value))) {
    error("unsupported RISC-V option -mabi=%s (supported: ilp32, ilp32d, lp64, lp64d, ilp32e, lp64e, ilp32f, lp64f)",
          value ? value : "");
  }
}

/* Validate a complete -TARG token without consuming unrelated group options. */
static void
Validate_RISCV_Targ_Token(const char *token)
{
  const size_t token_length = strcspn(token, ":");

  if (strncasecmp(token, "isa=", 4) == 0) {
    if (!Select_RISCV_ISA(token + 4, token_length - 4)) {
      error("unsupported RISC-V -TARG option '%.*s' (supported: isa=rv32i, isa=rv32i_xcvalu, isa=rv32i_xcvmac, isa=rv32i_xcvelw, isa=rv64im, isa=rv64ima, isa=rv64imac, isa=rv64imafdc, isa=rv64gc, isa=rv64gc_zicbom, isa=rv64gc_zicbop, isa=rv64gc_zicboz, isa=rv64gc_zbb, isa=rv64gc_zbkb, isa=rv64gc_ztso, isa=rv64gzk, isa=rv64gcv, isa=rv32imac, isa=rv32gc, isa=rv32gc_zicbom, isa=rv32gc_zicbop, isa=rv32gc_zicboz, isa=rv32gc_zbkb, isa=rv32gc_zknd, isa=rv32gc_zkne, isa=rv32gc_zksed, isa=rv64gc_zknd, isa=rv64gc_zkne, isa=rv64gc_zksed)",
            (int)token_length, token);
    }
    return;
  }

  if (strncasecmp(token, "abi=", 4) == 0) {
    if (!Select_RISCV_ABI(token + 4, token_length - 4)) {
      error("unsupported RISC-V -TARG option '%.*s' (supported: abi=ilp32, abi=ilp32d, abi=lp64, abi=lp64d)",
            (int)token_length, token);
    }
    return;
  }

  if (strncasecmp(token, "processor=", 10) == 0 &&
      (token_length != sizeof("processor=generic") - 1 ||
       strncmp(token + 10, "generic", sizeof("generic") - 1) != 0)) {
    error("unsupported RISC-V -TARG option '%.*s' (supported: processor=generic)",
          (int)token_length, token);
  }
}
#endif

/* ====================================================================
 *
 * Process_Targ_Group
 *
 * We've found a -TARG option group.  Inspect it for ABI, ISA, and/or
 * processor specification, and toggle the state appropriately.
 *
 * The RISC-V driver diagnoses incompatible ISA, ABI and processor tokens here.
 * The owning compiler phases handle unrelated group options.
 *
 * ====================================================================
 */

void
Process_Targ_Group ( char *targ_args )
{
  char *cp = targ_args;	/* Skip -TARG: */
  char *cpeq;
  char *ftz;

  if ( debug ) {
    fprintf ( stderr, "Process_Targ_Group: %s\n", targ_args );
  }

  ftz = Get_Group_Option_Value ( targ_args, "flush_to_zero", "flush_to_zero");
  if ( ftz != NULL && Bool_Group_Value(ftz)) {
    /* link in ftz.o */
    ftz_crt = TRUE;
  }

  while ( *cp != 0 ) {
#ifdef TARG_RISCV64
    Validate_RISCV_Targ_Token(cp);
#endif
    switch ( *cp ) {
      case '3':
#ifdef TARG_X8664
	if (!strncasecmp(cp, "3dnow=on", 9)) {
	  add_option_seen(O_m3dnow);
	  toggle(&m3dnow, TRUE);
	} else if (!strncasecmp(cp, "3dnow=off", 10)) {
	  add_option_seen(O_mno_3dnow);
	  toggle(&m3dnow, FALSE);
	}
	break;
#endif

      case 'a':
	if ( strncasecmp ( cp, "abi", 3 ) == 0 && *(cp+3) == '=' ) {
#ifdef TARG_MIPS
	  if ( strncasecmp ( cp+4, "n32", 3 ) == 0 ) {
	    add_option_seen ( O_n32 );
	    toggle ( &abi, ABI_N32 );
	  }
#ifndef TARG_SL 
          else if ( strncasecmp ( cp+4, "64", 2 ) == 0 ) {
	    add_option_seen ( O_m64 );
	    toggle ( &abi, ABI_64 );
	  }
#endif
#endif
#ifdef TARG_X8664
	  // The driver needs to handle all the -TARG options that it gives to
	  // the back-end, even if these -TARG options are not visible to the
	  // user.  This is because IPA invokes the driver with back-end
	  // options.  Bug 5466.
	  if ( strncasecmp ( cp+4, "n32", 3 ) == 0 ) {
	    add_option_seen ( O_m32 );
	    toggle ( &abi, ABI_N32 );
	  } else if ( strncasecmp ( cp+4, "n64", 3 ) == 0 ) {
	    add_option_seen ( O_m64 );
	    toggle ( &abi, ABI_64 );
	  }
#endif
#ifdef TARG_LOONGSON
	  if ( strncasecmp ( cp+4, "n32", 3 ) == 0 ) {
            add_option_seen ( O_n32 );
            toggle ( &abi, ABI_N32 );
          } else if ( strncasecmp ( cp+4, "n64", 3 ) == 0 ) {
            add_option_seen ( O_n64 );
            toggle ( &abi, ABI_64 );
          }
#endif
#if defined(TARG_NVISA)
	  if ( strncasecmp ( cp+4, "w64", 3 ) == 0 ) {
	    add_option_seen ( O_w64 );
	    toggle ( &abi, ABI_W64 );
	  }
#endif
	} else {
#ifdef TARG_X8664
          // non abi TARG options
          // aes and avx
	  if (!strncasecmp(cp, "aes=on", 6)){
	    add_option_seen(O_maes);
	    toggle(&aes, TRUE);
	  }else if (!strncasecmp(cp, "aes=off", 7)){
	    add_option_seen(O_mno_aes);
	    toggle(&aes, FALSE);
	  }else if (!strncasecmp(cp, "avx=on", 6)){
	    add_option_seen(O_mavx);
	    toggle(&avx, TRUE);
	  }else if (!strncasecmp(cp, "avx=off", 7)){
	    add_option_seen(O_mno_avx);
	    toggle(&avx, FALSE);
          }
#endif
	}
	break;

      case 'f':
#ifdef TARG_X8664
	if (!strncasecmp(cp, "fma=on", 7)){
	  add_option_seen(O_mfma);
	  toggle(&fma3, TRUE);
	}else if (!strncasecmp(cp, "fma=off", 8)){
	  add_option_seen(O_mfma);
	  toggle(&fma3, FALSE);
        }
	if (!strncasecmp(cp, "fma4=on", 7)){
	  add_option_seen(O_mfma4);
	  toggle(&fma4, TRUE);
	}else if (!strncasecmp(cp, "fma4=off", 8)){
	  add_option_seen(O_mfma4);
	  toggle(&fma4, FALSE);
        }
#endif
	break;

      case 'i':
	/* We support both isa=mipsn and plain mipsn in group.
	 * Simply move cp to point to value, and fall through to
	 * 'm' case:
	 */
	if ( strncasecmp ( cp, "isa", 3 ) != 0 || *(cp+3) != '=' ) {
	  break;
	} else {
	  cp += 4;
	}
	/* Fall through */

      case 'm':
#ifdef TARG_MIPS
	if ( strncasecmp ( cp, "mips", 4 ) == 0 ) {
	  if ( '1' <= *(cp+4) && *(cp+4) <= '6' ) {
	    toggle ( &isa, *(cp+4) - '0' );
#ifndef TARG_SL
	    switch ( isa ) {
	      case 1:	add_option_seen ( O_mips1 );
			break;
	      case 2:	add_option_seen ( O_mips2 );
			break;
	      case 3:	add_option_seen ( O_mips3 );
			break;
	      case 4:	add_option_seen ( O_mips4 );
			break;
	      default:	error ( "invalid ISA: %s", cp );
			break;
	    }
#endif
	  }
	}
#endif
#ifdef TARG_X8664
	if (!strncasecmp(cp, "mmx=on", 6)) {
	  add_option_seen(O_mmmx);
	  toggle(&mmx, TRUE);
	} else if (!strncasecmp(cp, "mmx=off", 7)) {
	  add_option_seen(O_mno_mmx);
	  toggle(&mmx, FALSE);
	}
#endif
	break;

      case 'p':
	if (!strncasecmp(cp, "processor=", 10)) {
	  char *target = cp + 10;
	  set_cpu (target, M_ARCH);
	}
#ifdef TARG_X8664
	if (!strncasecmp(cp, "pclmul=on", 9)){
	  add_option_seen(O_mpclmul);
	  toggle(&pclmul, TRUE);
	}else if (!strncasecmp(cp, "pclmul=off", 10)){
	  add_option_seen(O_mno_pclmul);
	  toggle(&pclmul, FALSE);
        }
#endif
	break;

      case 's':
#ifdef TARG_X8664
        // all sse flags
	if (!strncasecmp(cp, "sse=on", 6)) {
	  add_option_seen(O_msse);
	  toggle(&sse, TRUE);
	} else if (!strncasecmp(cp, "sse=off", 7)) {
	  add_option_seen(O_mno_sse);
	  toggle(&sse, FALSE);
	} else if (!strncasecmp(cp, "sse2=on", 7)) {
	  add_option_seen(O_msse2);
	  toggle(&sse2, TRUE);
	} else if (!strncasecmp(cp, "sse2=off", 8)) {
	  add_option_seen(O_mno_sse2);
	  toggle(&sse2, FALSE);
	} else if (!strncasecmp(cp, "sse3=on", 7)) {
	  add_option_seen(O_msse3);
	  toggle(&sse3, TRUE);
	} else if (!strncasecmp(cp, "sse3=off", 8)) {
	  add_option_seen(O_mno_sse3);
	  toggle(&sse3, FALSE);
	}else if (!strncasecmp(cp, "sse4a=on", 8)){
	  add_option_seen(O_msse4a);
	  toggle(&sse4a, TRUE);
	}else if (!strncasecmp(cp, "sse4a=off", 9)){
	  add_option_seen(O_mno_sse4a);
	  toggle(&sse4a, FALSE);
	}else if (!strncasecmp(cp, "ssse3=on", 8)){
	  add_option_seen(O_mssse3);
	  toggle(&ssse3, TRUE);
	}else if (!strncasecmp(cp, "ssse3=off", 9)){
	  add_option_seen(O_mno_ssse3);
	  toggle(&ssse3, FALSE);
	}else if (!strncasecmp(cp, "sse41=on", 8)){
	  add_option_seen(O_msse41);
	  toggle(&sse41, TRUE);
	}else if (!strncasecmp(cp, "sse41=off", 9)){
	  add_option_seen(O_mno_sse41);
	  toggle(&sse41, FALSE);
	}else if (!strncasecmp(cp, "sse42=on", 8)){
	  add_option_seen(O_msse42);
	  toggle(&sse42, TRUE);
	}else if (!strncasecmp(cp, "sse42=off", 9)){
	  add_option_seen(O_mno_sse42);
	  toggle(&sse42, FALSE);
        }
#endif
	break;

      case 'x':
#ifdef TARG_X8664
	if (!strncasecmp(cp, "xop=on", 6)){
	  add_option_seen(O_mxop);
	  toggle(&xop, TRUE);
	}else if (!strncasecmp(cp, "xop=off", 7)){
	  add_option_seen(O_mno_xop);
	  toggle(&xop, FALSE);
	}
#endif
	break;
    }

    /* Skip to the next group option: */
    while ( *cp != 0 && *cp != ':' ) ++cp;
    if ( *cp == ':' ) ++cp;
  }
}


/* ====================================================================
 *
 * Check_Target
 *
 * Verify the target selection and set defaults. The RISC-V path installs its
 * validated ISA and ABI tuple and forwards both the PAUSE spelling and
 * effective scalar alignment policy to the owning phases.
 *
 * ====================================================================
 */

void
Check_Target ( void )
{
#ifdef TARG_RISCV64
  // Resolve once, before the normal ABI validation and shared phase tuple.
  Resolve_RISCV_CPU();
  if (isa == UNDEFINED) {
    isa = riscv_abi == RISCV_ABI_ILP32D ? ISA_RV32GC :
          riscv_abi == RISCV_ABI_ILP32 ? ISA_RV32I : ISA_RV64IM;
  }
  const boolean rv32 = RISCV_Is_RV32();
  abi = rv32 ? ABI_N32 : ABI_64;
  const boolean has_fd = RISCV_Has_FD();
  // Keep register-file, XLEN, and ABI_FLEN validation in one place before
  // constructing the shared -TARG tuple. Do not substitute a wider ABI.
  const boolean embedded = RISCV_Embedded();
  const boolean single = RISCV_Has_Single();
  if (riscv_abi == UNDEFINED) {
    if (embedded) riscv_abi = rv32 ? RISCV_ABI_ILP32E : RISCV_ABI_LP64E;
    else if (single) riscv_abi = rv32 ? RISCV_ABI_ILP32F : RISCV_ABI_LP64F;
    else riscv_abi = rv32 ? (has_fd ? RISCV_ABI_ILP32D : RISCV_ABI_ILP32) :
                            (has_fd ? RISCV_ABI_LP64D : RISCV_ABI_LP64);
  }
  if (rv32 != (riscv_abi == RISCV_ABI_ILP32 || riscv_abi == RISCV_ABI_ILP32D ||
               riscv_abi == RISCV_ABI_ILP32E || riscv_abi == RISCV_ABI_ILP32F)) {
    error(rv32 ? "RISC-V RV32 requires ILP32 or ILP32D, ILP32E or ILP32F" :
          "RISC-V LP64 or LP64D requires RV64");
    return;
  }
  // F-capable RV32IMAF also permits ILP32 with integer argument registers.
  const boolean soft_imaf = isa == ISA_RV32IMAF && riscv_abi == RISCV_ABI_ILP32;
  if (embedded != (riscv_abi == RISCV_ABI_ILP32E || riscv_abi == RISCV_ABI_LP64E) ||
      (single && !soft_imaf) !=
          (riscv_abi == RISCV_ABI_ILP32F || riscv_abi == RISCV_ABI_LP64F)) {
    error("RISC-V E and F profiles require matching register sets and calling conventions");
    return;
  }
  if ((riscv_no_div && isa != ISA_RV32EM && isa != ISA_RV64EM) ||
      (riscv_no_fdiv && isa != ISA_RV32IF)) {
    error("unsupported RISC-V division restriction for the selected ISA");
    return;
  }
  if (!has_fd && (riscv_abi == RISCV_ABI_LP64D || riscv_abi == RISCV_ABI_ILP32D)) {
    error(rv32 ? "RISC-V ILP32D requires RV32GC with F and D" :
          "RISC-V LP64D requires RV64GC, RV64GCV, RV64IMAFDC, or RV64GZK");
    return;
  }
  if (isa == ISA_RV64GCV && riscv_abi != RISCV_ABI_LP64D) {
    error("RISC-V RV64GCV requires LP64D");
    return;
  }
  target_cpu = "generic";
  const char *profile = RISCV_Selected_ISA();
  if (profile == NULL) {
    error("RISC-V ISA has no target profile");
    return;
  }
  add_option_seen(add_string_option(O_TARG_, concat_strings(
      concat_strings(concat_strings("isa=", (char *)profile), ":abi="),
      concat_strings(RISCV_ABI_Option(), ":processor=generic"))));
  // Clang receives the feature via the usual profile loop. CG only needs
  // to know whether the assembler accepts the symbolic spelling.
  const char *feature = RISCV_Profile_Feature(0);
  if (feature && strcmp(feature, "+zihintpause") == 0)
    add_option_seen(add_string_option(O_TARG_, "zihintpause=on"));
  /* The shared phase profile still governs instruction selection. Only the
   * assembler needs the extension spelling absent from that profile.
   */
  if (riscv_arch_extensions != NULL)
    add_option_seen(add_string_option(O_CG_, concat_strings(
        "arch_extensions=", (char *)riscv_arch_extensions)));
  /* A mandatory frame pointer needs the normal inline prologue. */
  if (riscv_save_restore && fomit_fp == 1)
    add_option_seen(add_string_option(O_CG_, "save_restore=on"));
  const char *alignment = RISCV_Scalar_Alignment_Flag();
  if (alignment != NULL) {
    add_option_seen(add_string_option(O_CG_, strcmp(alignment, "-mno-strict-align") == 0
        ? "strict_align=off" : "strict_align=on"));
  }
  return;
#elif defined(TARG_PPC32)
  abi  = ABI_P32;
  isa  = ISA_PPC32;
  proc = 0;
  return;
#else
  int opt_id;
  int opt_val;

  if ( debug ) {
    fprintf ( stderr, "Check_Target ABI=%d ISA=%d Processor=%d\n",
	      abi, isa, proc );
  }

#ifdef TARG_X8664
  if (target_cpu == NULL) {
    set_cpu ("auto", M_ARCH);	// Default to auto.
  }

  // Uses ABI to determine ISA.  If ABI isn't set, it guesses and sets the ABI.
  Get_x86_ISA();
#elif TARG_UWASM
	isa = ISA_UWASM;
#endif


  if (abi == UNDEFINED) {
#ifdef TARG_IA64
	toggle(&abi, ABI_I64);
    	add_option_seen ( O_i64 );
#elif TARG_IA32
	toggle(&abi, ABI_IA32);
    	add_option_seen ( O_ia32 );
#elif defined(TARG_SL) || defined(TARG_LOONGSON)
        toggle(&abi, ABI_N32);
        add_option_seen ( O_n32 );
#elif TARG_MIPS
	toggle(&abi, ABI_64);
    	add_option_seen ( O_64 );
#elif TARG_X8664
	// User didn't specify ABI.  Use the ABI supported on host.  Bug 8488.
	if (target_supported_abi == ABI_N32) {
	  abi = ABI_N32;
	} else if (target_supported_abi == ABI_64) {
	  abi = (get_platform_abi() == ABI_N32) ?
		  ABI_N32 : target_supported_abi;
	} else if (target_supported_abi == UNDEFINED) {
	  abi = (get_platform_abi() == ABI_64) ? ABI_64 : ABI_N32;
	} else {
	  internal_error ("illegal target_supported_abi");
	}

	if (abi == ABI_64)
	  add_option_seen (O_m64);
	else
	  add_option_seen (O_m32);
#elif TARG_UWASM
	// default abi for uwasm
	abi = ABI_N32;
	add_option_seen (O_m32);
	isa = ISA_UWASM;
#elif TARG_NVISA
	abi = get_platform_abi();
	if (abi == ABI_64)
	  add_option_seen (O_m64);
	else if (abi == ABI_W64)
	  add_option_seen (O_w64);
	else
	  add_option_seen (O_m32);
#else
	warning("abi should have been specified by driverwrap");
  	/* If nothing is defined, default to -n32 */
    	toggle ( &abi, ABI_N32 );
    	add_option_seen ( O_n32 );
#endif
  }

#ifdef TARG_X8664
  // ABI must be set.
  if (!Get_x86_ISA_extensions())
    return;	// If error, quit instead of giving confusing error messages.
#endif

  /* Check ABI against ISA: */
  if ( isa != UNDEFINED ) {
    switch ( abi ) {
#if defined(TARG_MIPS) && !defined(TARG_SL)
      case ABI_N32:
	if ( isa < ISA_MIPS3 ) {
	  add_option_seen ( O_mips3 );
	  warning ( "ABI specification %s conflicts with ISA "
		    "specification %s: defaulting ISA to mips3",
		    get_toggle_name (&abi),
		    get_toggle_name (&isa) );
	  option_name = get_option_name ( O_mips3 );
	  isa = UNDEFINED;	/* To avoid another message */
	  toggle ( &isa, ISA_MIPS3 );
	}
	break;

      case ABI_64:
	if ( isa < ISA_MIPS3 ) {
	  /* Default to -mips4 if processor supports it: */
	  if ( proc == UNDEFINED || proc >= PROC_R5K ) {
	    opt_id = O_mips4;
	    opt_val = ISA_MIPS4;
	    add_option_seen ( O_mips4 );
	  } else {
	    opt_id = O_mips3;
	    opt_val = ISA_MIPS3;
	    add_option_seen ( O_mips3 );
	  }
	  warning ( "ABI specification %s conflicts with ISA "
		    "specification %s: defaulting ISA to mips%d",
		    get_toggle_name (&abi),
		    get_toggle_name (&isa),
		    opt_val );
	  option_name = get_option_name ( opt_id );
	  isa = UNDEFINED;	/* To avoid another message */
	  toggle ( &isa, opt_val );
	}
	break;
#endif
    }

  } else {
    /* ISA is undefined, so derive it from ABI and possibly processor: */

    switch ( abi ) {
#ifdef TARG_SL
      case ABI_N32:
      case ABI_64:
        opt_val = ISA_MIPS64;
        opt_id = O_mips64;
        toggle ( &isa, opt_val );
        add_option_seen ( opt_id );
        option_name = get_option_name ( opt_id );
        break;
#elif TARG_MIPS
      case ABI_N32:
      case ABI_64:
        if (default_isa == ISA_MIPS3) {
	  opt_val = ISA_MIPS3;
	  opt_id = O_mips3;
	}
	else if (default_isa == ISA_MIPS4) {
	  opt_val = ISA_MIPS4;
	  opt_id = O_mips4;
	}
	else {
	  opt_val = ISA_MIPS64;
	  opt_id = O_mips64;
	}
	toggle ( &isa, opt_val );
	add_option_seen ( opt_id );
	option_name = get_option_name ( opt_id );
	break;
#elif TARG_X8664
      case ABI_N32:
      case ABI_64:
	  opt_val = ISA_X8664;
	  toggle ( &isa, opt_val );
	break;
#elif TARG_NVISA
      case ABI_N32:
      case ABI_64:
      case ABI_W64:
	opt_val = ISA_COMPUTE_10;
	toggle ( &isa, opt_val );
	break;
#elif TARG_LOONGSON
      case ABI_N32:
      case ABI_64:
	  opt_val = ISA_LOONGSON3;
	  toggle ( &isa, opt_val );
	break;
#endif
      case ABI_I32:
      case ABI_I64:
	opt_val = ISA_IA641;
	toggle ( &isa, opt_val );
	break;
      case ABI_IA32:
	opt_val = ISA_IA32;
	toggle ( &isa, opt_val );
	break;
    }
  }
  if (isa == UNDEFINED) {
	internal_error ("isa should have been defined by now");
  }

  /* Check ABI against processor: */
  if ( proc != UNDEFINED ) {
    switch ( abi ) {
#ifdef TARG_MIPS
      case ABI_N32:
      case ABI_64:
#ifndef TARG_SL
	if ( proc < PROC_R4K ) {
	  warning ( "ABI specification %s conflicts with processor "
		    "specification %s: defaulting processor to r10000",
		    get_toggle_name (&abi),
		    get_toggle_name (&proc) );
	  option_name = get_option_name ( O_r10000 );
	  proc = UNDEFINED;	/* To avoid another message */
	  add_option_seen ( O_r10000 );
	  toggle ( &proc, PROC_R10K );
	}
#endif
	break;
#endif
    }
  }

  /* Check ISA against processor: */
  if ( proc != UNDEFINED ) {
    switch ( isa ) {
#if defined(TARG_MIPS) && !defined(TARG_SL)
      case ISA_MIPS1:
	/* Anything works: */
	break;

      case ISA_MIPS2:
      case ISA_MIPS3:
	if ( proc < PROC_R4K ) {
	  warning ( "ISA specification %s conflicts with processor "
		    "specification %s: defaulting processor to r10000",
		    get_toggle_name (&isa),
		    get_toggle_name (&proc) );
	  add_option_seen ( O_r10000 );
	  proc = UNDEFINED;	/* To avoid another message */
	  option_name = get_option_name ( O_r10000 );
	  toggle ( &proc, PROC_R10K );
	}
	break;

      case ISA_MIPS4:
	if ( proc < PROC_R5K ) {
	  warning ( "ISA specification %s conflicts with processor "
		    "specification %s: defaulting processor to r10000",
		    get_toggle_name (&isa),
		    get_toggle_name (&proc) );
	  add_option_seen ( O_r10000 );
	  proc = UNDEFINED;	/* To avoid another message */
	  option_name = get_option_name ( O_r10000 );
	  toggle ( &proc, PROC_R10K );
	}
	break;
#endif
    }
  }
  else if (default_proc != UNDEFINED) {
	/* set proc if compatible */
	opt_id = 0;
#if defined(TARG_MIPS) && !defined(TARG_SL)
	switch (default_proc) {
	case PROC_R4K:
		if (isa <= ISA_MIPS3) {
			opt_id = O_r4000;
		}
		break;
	case PROC_R5K:
		opt_id = O_r5000;
		break;
	case PROC_R8K:
		opt_id = O_r8000;
		break;
	case PROC_R10K:
		opt_id = O_r10000;
		break;
	}
#endif
	if (abi == ABI_I64 || abi == ABI_IA32) {
		opt_id = 0;	/* no proc for i64, ia32 yet */
	}
	if (opt_id != 0) {
		add_option_seen ( opt_id );
		option_name = get_option_name ( opt_id );
		toggle ( &proc, default_proc);
	}
  }

  if ( debug ) {
    fprintf ( stderr, "Check_Target done; ABI=%d ISA=%d Processor=%d\n",
	      abi, isa, proc );
  }
#endif
}

/* ====================================================================
 *
 * Routines to manage inlining choices (the -INLINE group and friends).
 *
 * ====================================================================
 */

/* toggle inline for a normal option (not "=on" or "=off") */

static void
toggle_inline_normal(void)
{
  if (inline_t == UNDEFINED)
    inline_t = TRUE;
}

/* toggle inline for "=on" */

void
toggle_inline_on(void)
{
  if (inline_t == FALSE) {
    warning ("-noinline or -INLINE:=off has been seen, %s ignored",
	     option_name);
  }
  else {

    inline_t = TRUE;
    inline_on_seen = TRUE;
  }
}

/* toggle inline for "=off" */

static void
toggle_inline_off(void)
{
  if (inline_on_seen == TRUE) {
    warning ("Earlier request for inline processing has been overridden by %s",
	     option_name);
  }
  inline_t = FALSE;
}

void
Process_Profile_Arcs( void )
{
  if (strncmp (option_name, "-fprofile-arcs", 14) == 0)
    add_string_option (O_OPT_, "profile_arcs=true");
}

void
Process_Test_Coverage( void )
{
  if (strncmp (option_name, "-ftest-coverage", 15) == 0)
    add_string_option (O_CG_, "test_coverage=true");
}

/* process -INLINE option */
void
Process_Inline ( void )
{
  int more_symbols = TRUE;
  char *args = option_name+7;

  if (strncmp (option_name, "-noinline", 9) == 0
      || strncmp (option_name, "-fno-inline", 11) == 0)
      toggle_inline_off();
  else if (*args == '\0'
           || strncmp (option_name, "-finline", 8) == 0)
    /* Treat "-INLINE" like "-INLINE:=on" for error messages */
    toggle_inline_on();
  else do {
    char *endc;
    *args = ':';
    if ((endc = strchr(++args, ':')) == NULL)
      more_symbols = FALSE;
    else
      *endc = '\0';
    if (strcasecmp(args, "=off") == 0)
      toggle_inline_off();
    else if (strcasecmp(args, "=on") == 0)
      toggle_inline_on();
    else
      toggle_inline_normal();
    args = endc;
  }
  while (more_symbols);
}

/*
 * Processing -F option: ratfor-related stuff for Fortran, but
 * (obsolete) C code generation option in C++ and unknown for C.
 */
void dash_F_option(void)
{
    if (invoked_lang == L_f77) {
	last_phase=earliest_phase(P_ratfor,last_phase);
    } else if (invoked_lang == L_CC) {
	error("-F is not supported: cannot generate intermediate C code");
    } else {
	parse_error("-F", "unknown flag");
    }
}

/* untoggle the object, so it can be re-toggled later */
void
untoggle (int *obj, int value)
/*ARGSUSED*/
{
  *obj = UNDEFINED;
}

/* change path for particular phase(s), e.g. -Yb,/usr */
static void
change_phase_path (char *arg)
{
	char *dir;
	char *s;
	for (s = arg; s != NULL && *s != NIL && *s != ','; s++)
		;
	if (s == NULL || *s == NIL) {
		parse_error(option_name, "bad syntax for -Y option");
		return;
	}
	dir = s+1;
	if (dir[0] == '~' && (dir[1] == '/' || dir[1] == '\0')) {
	    char *home = getenv("HOME");
	    if (home)
		dir = concat_strings(home, dir+1);
	}
	if (!is_directory(dir))
		parse_error(option_name, "not a directory");
	for (s = arg; *s != ','; s++) {
		/* do separate check so can give better error message */
		if (get_phase(*s) == P_NONE) {
			parse_error(option_name, "bad phase for -Y option");
		} else {
			set_phase_dir(get_phase_mask(get_phase(*s)), dir);
			// Special case wgen because it is affected by -Yf but
			// is not considered a front-end (because it does not
			// take C/C++ front-end flags in OPTIONS).
			if (get_phase(*s) == P_any_fe)
			  set_phase_dir(get_phase_mask(P_wgen), dir);
		}
	}
}

/* Reset location of sub-pieces to run compiler from build directory.
   This overrides some settings from init_phase_info.  */

static void
run_from_build (char *builddir)
{
	char new_path[MAXPATHLEN];
	char new_ld_path[MAXPATHLEN];
	char ld_env[MAXPATHLEN];
	int builddir_len;

	run_build = 1;

	if (ld_library_path)
		strcpy(new_ld_path, ld_library_path);
	else
		new_ld_path[0] = '\0';

	builddir_len = strlen(builddir);
	strcpy(new_path, builddir);
	strcat(new_path, "/osprey-gcc-4.2.0/host-unknown/gcc");
	strcat(new_ld_path, ":");
	strcat(new_ld_path, new_path);
	override_phase(P_gcpp, "P_gcpp", new_path, "xgcc");
	override_phase(P_gas, "P_gas", new_path, "xgcc");
	override_phase(P_ld, "P_ld", new_path, "xgcc");
	override_phase(P_gcpp_plus, "P_gcpp_plus", new_path, "xgcc");
	override_phase(P_ldplus, "P_ldplus", new_path, "xgcc");
	override_phase(P_spin_cc1, "P_spin_cc1", new_path, "cc1");
	override_phase(P_spin_cc1plus, "P_spin_cc1plus", new_path, "cc1plus");
	new_path[builddir_len] = '\0';
	strcat(new_path, "/osprey/targdir/crayf90/sgi");
	override_phase(P_f90_fe, "P_f90_fe", new_path, "mfef95");
	new_path[builddir_len] = '\0';
	strcat(new_path, "/osprey/targdir/jfe");
	strcat(new_ld_path, ":");
	strcat(new_ld_path, new_path);
	strcat(new_ld_path, "/libb2w/libb2w");
	override_phase(P_jfe, "P_jfe", new_path, "mapfej");
	new_path[builddir_len] = '\0';
        strcat(new_path, "/osprey/targdir/torch2whirl");
        override_phase(P_torch2whirl, "P_torch2whirl", new_path,
                       "torch2whirl");
        new_path[builddir_len] = '\0';
	strcat(new_path, "/osprey/targdir/lw_inline");
	strcat(new_ld_path, ":");
	strcat(new_ld_path, new_path);
	override_phase(P_inline, "P_inline", new_path, "lw_inline");
	new_path[builddir_len] = '\0';
        strcat(new_path, "/osprey/targdir/wgen");
	strcat(new_ld_path, ":");
	strcat(new_ld_path, new_path);
	override_phase(P_wgen, "P_wgen", new_path, "wgen42");
	new_path[builddir_len] = '\0';
	strcat(new_path, "/osprey/targdir/be");
	strcat(new_ld_path, ":");
	strcat(new_ld_path, new_path);
	override_phase(P_be, "P_be", new_path, "be");
	new_path[builddir_len] = '\0';
	strcat(new_path, "/osprey/targdir/cg");
	strcat(new_ld_path, ":");
	strcat(new_ld_path, new_path);
	new_path[builddir_len] = '\0';
	strcat(new_path, "/osprey/targdir/lno");
	strcat(new_ld_path, ":");
	strcat(new_ld_path, new_path);
	new_path[builddir_len] = '\0';
	strcat(new_path, "/osprey/targdir/wopt");
	strcat(new_ld_path, ":");
	strcat(new_ld_path, new_path);
	new_path[builddir_len] = '\0';
	strcat(new_path, "/osprey/targdir/targ_info");
	strcat(new_ld_path, ":");
	strcat(new_ld_path, new_path);
	new_path[builddir_len] = '\0';
	strcat(new_path, "/osprey/targdir/orc_ict");
	strcat(new_ld_path, ":");
	strcat(new_ld_path, new_path);
	new_path[builddir_len] = '\0';
	strcat(new_path, "/osprey/targdir/orc_intel");
	strcat(new_ld_path, ":");
	strcat(new_ld_path, new_path);
	new_path[builddir_len] = '\0';

	ld_library_path = malloc(strlen(new_ld_path) + 1);

	strcpy(ld_library_path, new_ld_path);
	strcpy(ld_env, "LD_LIBRARY_PATH=");
	strcat(ld_env, new_ld_path);
	putenv(ld_env);
}

/* halt after a particular phase, e.g. -Hb */
/* but also process -H and warn its ignored */
static void
change_last_phase (char *s)
{
	phases_t phase;
	if (s == NULL || *s == NIL) {
		warn_ignored("-H");
	} else if ( *(s+1)!=NIL) {
		parse_error(option_name, "bad syntax for -H option");
	} else if ((phase=get_phase(*s)) == P_NONE) {
			parse_error(option_name, "bad phase for -H option");
	} else {
			last_phase=earliest_phase(phase, last_phase);
	}
}

void
save_name (char **obj, char *value)
{
	*obj = string_copy(value);
}

static void
check_output_name (char *name)
{
	if (name == NULL) return;
#if defined(TARG_NVISA)
	/* final output is assembly file, so allow overwriting that */
	if (get_source_kind(name) == S_s) 
          return;
	/* final output of -multicore is C file, so allow overwriting that */
	if (option_was_seen(O_multicore) && get_source_kind(name) == S_c) 
          return;
#endif
	if (get_source_kind(name) != S_o && file_exists(name)) {
		warning("%s %s will overwrite a file that has a source-file suffix", option_name, name);
	}
}

/* Disallow illegal name following "-convert" */
void
check_convert_name(char *name)
{
	static char *legal_names[] = {
	  "big_endian",
	  "big-endian",
	  "little_endian",
	  "little-endian",
	  "native"
	  };
	int i;
	for (i = 0; i < ((sizeof legal_names) / (sizeof *legal_names));
	  i += 1) {
	  if (0 == strcmp(name, legal_names[i])) {
	    return;
	  }
	}
	parse_error(option_name, "bad conversion name");
}

void check_opt_tls_model(char* model)
{
	if ( strcmp("global-dynamic", model) == 0 ||
	     strcmp("local-dynamic", model) == 0 ||
	     strcmp("initial-exec", model) == 0 ||
	     strcmp("local-exec", model) == 0 )
		return;
	else
	   error("`-ftls-model=%s': unknown tls-model option", model);
}

void
check_dashdash (void)
{
	if(xpg_flag)
	   dashdash_flag = 1;
	else
	   error("%s not allowed in non XPG4 environment", option_name);
}

static char *
Get_Binary_Name ( char *name)
{
  char *new;
  int len, i;
  new = string_copy(name);
  len = strlen(new);
  for ( i=0; i<len; i++ ) {
    if (strncmp(&new[i], ".x.Counts", 9) == 0) {
      new[i] = 0;
      break;
    }
  }
  return new;
}
 
void
Process_fbuse ( char *fname )
{
  static boolean is_first_count_file = TRUE;
  Use_feedback = TRUE;
  add_string (count_files, fname);
  if (is_first_count_file && (prof_file == NULL))
    prof_file = Get_Binary_Name(drop_path(fname));
  is_first_count_file = FALSE;
}

void
Process_fb_type ( char*  typename )
{
  char str[10];
  int flag, tmp;
  fb_type = string_copy(typename);
  sprintf(str,"fb_type=%s",fb_type);
  flag = add_string_option (O_OPT_, str);
  add_option_seen(flag);

  sscanf (typename, "%d", &tmp);
  profile_type |= tmp; 
}


void
Process_fb_create ( char *fname )
{
   int flag;
   fb_file = string_copy(fname);

   if (instrumentation_invoked == TRUE) {
     /* instrumentation already specified */
     flag = add_string_option (O_OPT_, "instr_unique_output=on");
   }
   else {
     toggle ( &instrumentation_invoked, TRUE );
     flag = add_string_option (O_OPT_, "instr=on:instr_unique_output=on");
   }
   add_option_seen (flag);
}


void 
Process_fb_phase(char *phase)
{
  char str[10];
  int flag;
  fb_phase = string_copy(phase);
  sprintf(str,"fb_phase=%s",fb_phase);
  flag = add_string_option (O_OPT_, str);
  add_option_seen(flag);
}


void
Process_fb_opt ( char *fname )
{
  opt_file = string_copy(fname);
  toggle ( &instrumentation_invoked, FALSE);
}


void
Process_fbexe ( char *fname )
{
  prof_file = string_copy(fname);
}

void
Process_fb_xdir ( char *fname )
{
  fb_xdir = string_copy(fname);
}

void
Process_fb_cdir ( char *fname )
{
  fb_cdir =  string_copy(fname);
}

void
Process_Tenv_Group ( char *opt_args )
{
  if ( debug ) {
    fprintf ( stderr, "Process_TENV_Group: %s\n", opt_args );
  }
  
  /* Go look for -TENV:mcmodel=xxx */
  if (strncmp (opt_args, "mcmodel=", 8) == 0) {
    set_memory_model (opt_args + 8);
  }
}

static int
print_magic_path(const char *base, const char *fname)
{
  int m32 = check_for_saved_option("-m32");
  char *slash;
  char *path;

  if (m32) {
    char *sfx;

    asprintf(&path, "%s/32/%s", base, fname);

    if (file_exists(path))
      goto good;
    
    if (ends_with(base, "/lib64")) {
      asprintf(&path, "%.*s/%s", (int)strlen(base) - 2, base, fname);

      if (file_exists(path))
	goto good;
    }

    sfx = get_suffix(fname);

    if (sfx != NULL &&	// bug 9049
	(!strcmp(sfx, "a") || !strcmp(sfx, "o") || !strcmp(sfx, "so")))
      goto bad;

    if ((slash = strrchr(path, '/')) && strstr(slash, ".so."))
      goto bad;
  }

  asprintf(&path, "%s/%s", base, fname);

  if (file_exists(path))
    goto good;
  
 bad:
  return 0;

 good:
  puts(path);
  return 1;
}

static int
print_phase_path(phases_t phase, const char *fname)
{
  return print_magic_path(get_phase_dir(phase), fname);
}

static int print_relative_path(const char *s, const char *fname)
{
  char *root_prefix = directory_path(get_executable_dir());
  char *base;

  asprintf(&base, "%s/%s", root_prefix, s);
  return print_magic_path(base, fname);
}

/* Keep this in sync with set_library_paths over in phases.c. */

void
print_file_path (char *fname, int exe)
{
  /* Search for fname in usual places, and print path when found. */
  /* gcc does separate searches for libraries and programs,
   * but that seems redundant as the paths are nearly identical,
   * so try combining into one search.
   */

  #ifdef PSC_TO_OPEN64
  if (print_relative_path("lib/" OPEN64_FULL_VERSION, fname))
  #endif
    return;

  if (print_phase_path(P_be, fname))
    return;

  if (print_phase_path(P_library, fname))
    return;

  if (print_phase_path(P_gcpp, fname))
    return;

  if (print_phase_path(P_gas, fname))
    return;

  if (print_phase_path(P_alt_library, fname))
    return;

  /* not found, so ask gcc */
  int m32 = check_for_saved_option("-m32");
  char *argv[4];
  phases_t lang = (invoked_lang == L_CC) ?  P_gcpp_plus :  P_gcpp;
  if (external_gcc == TRUE)
    argv[0] = get_phase_name(lang);
  else
    argv[0] = get_full_phase_name (lang);
  argv[1] = m32 ? "-m32" : "-m64";
  asprintf(&argv[2], "-print-%s-name=%s", exe ? "prog" : "file", fname);
  argv[3] = NULL;
  /* MINGW doesn't support execvp, everyone supports execlp */
  execlp(argv[0], argv[0], argv[1], argv[2], NULL);
  fprintf(stderr, "could not execute %s: %m\n", argv[0]);
  exit(1);
}

void
print_multi_lib ()
{
  char *argv[3];
  phases_t lang = (invoked_lang == L_CC) ? P_gcpp_plus :  P_gcpp;
  if (external_gcc == TRUE)
    argv[0] = get_phase_name(lang);
  else
    argv[0] = get_full_phase_name (lang);
  asprintf(&argv[1], "-print-multi-lib");
  argv[2] = NULL;
  /* MINGW doesn't support execvp, everyone supports execlp */
  execlp(argv[0], argv[0], argv[1], NULL);
  fprintf(stderr, "could not execute %s: %m\n", argv[0]);
  exit(1);
}

mem_model_t mem_model = M_SMALL;
char *mem_model_name = NULL;

void
set_memory_model(char *model)
{
  if (strcmp(model, "small") == 0) {
    mem_model = M_SMALL;
    mem_model_name = "small";
  }
  else if (strcmp(model, "medium") == 0) {
    mem_model = M_MEDIUM;
    mem_model_name = "medium";
  }
  else if (strcmp(model, "large") == 0) {
    mem_model = M_LARGE;
    mem_model_name = "large";
  }
  else if (strcmp(model, "kernel") == 0) {
    mem_model = M_KERNEL;
    mem_model_name = "kernel";
  } else {
    error("unknown memory model \"%s\"", model);
    mem_model_name = NULL;
  }
}

static struct 
{
  char *cpu_name;
  char *target_name;
  int abi;			// CPUs supporting ABI_64 also support ABI_N32
  boolean supports_sse2;	// TRUE if support SSE2
  boolean prefers_sse3;		// TRUE if target prefers code to use SSE3
  boolean supports_sse4a;       // TRUE if support SSE4a
  boolean supports_ssse3;       // TRUE if support SSSE3
  boolean supports_sse41;       // TRUE if support SSE41
  boolean supports_sse42;       // TRUE if support SSE42
  boolean supports_aes;         // TRUE if support AES
  boolean supports_pclmul;      // TRUE if support PCLMUL
  boolean supports_avx;         // TRUE if support AVX
  boolean supports_xop;         // TRUE if support XOP
  boolean supports_fma4;        // TRUE if support FMA4
  boolean supports_fma;         // TRUE if support FMA3
} supported_cpu_types[] = {
  { "any_64bit_x86",	"anyx86",	ABI_64,		TRUE,	FALSE, FALSE, 
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "any_32bit_x86",	"anyx86",	ABI_N32,	FALSE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "i386",	"anyx86",		ABI_N32,	FALSE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "i486",	"anyx86",		ABI_N32,	FALSE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "i586",	"anyx86",		ABI_N32,	FALSE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "athlon",	"athlon",		ABI_N32,	FALSE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "athlon-mp", "athlon",		ABI_N32,	FALSE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "athlon-xp", "athlon",		ABI_N32,	FALSE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "athlon64",	"athlon64",		ABI_64,		TRUE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "athlon64fx", "opteron",		ABI_64,		TRUE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "turion",	"athlon64",		ABI_64,		TRUE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "i686",	"pentium4",		ABI_N32,	FALSE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "ia32",	"pentium4",		ABI_N32,	TRUE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "k7",	"athlon",		ABI_N32,	FALSE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "k8",	"opteron",		ABI_64,		TRUE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "opteron",	"opteron",		ABI_64,		TRUE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "pentium4",	"pentium4",		ABI_N32,	TRUE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "xeon",	"xeon",			ABI_N32,	TRUE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "em64t",	"em64t",		ABI_64,		TRUE,	TRUE,  FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "core",	"core",			ABI_64,		TRUE,	TRUE,  FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "wolfdale", "wolfdale",		ABI_64,		TRUE,	TRUE,  FALSE,
    TRUE,  FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "bdver1",   "bdver1",		ABI_64,		TRUE,	TRUE,  TRUE,
    TRUE,  TRUE,  TRUE,  TRUE,  TRUE,  TRUE,  TRUE,  TRUE, FALSE  },
  { "bdver2",   "bdver2",		ABI_64,		TRUE,	TRUE,  TRUE,
    TRUE,  TRUE,  TRUE,  TRUE,  TRUE,  TRUE,  TRUE,  TRUE, TRUE  },
  { "barcelona","barcelona",		ABI_64,		TRUE,	TRUE,  TRUE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { "uwasm",	"uwasm",	ABI_64,		TRUE,	FALSE, FALSE,
    FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE },
  { NULL,	NULL, },
};
  
char *target_cpu = NULL;

// Get the platform's default ABI.
static int
get_platform_abi()
{
#ifdef _WIN32
#ifdef WIN64
  return ABI_W64;
#endif
#endif

  struct utsname u;

  uname(&u);
  if (!strcmp(u.machine, "x86_64"))
    return ABI_64;
  return ABI_N32;
}

// Return the numeric value after ':' in a line in /proc/cpuinfo.
static int
get_num_after_colon (char *str)
{
  char *p;
  int num;

  p = strchr(str, ':');
  if (p == NULL) {
    error ("cannot parse /proc/cpuinfo: missing colon");
  }
  p++;
  if (sscanf(p, "%d", &num) == 0) {
    error ("cannot parse /proc/cpuinfo: missing number after colon");
  }
  return num;
}


// Return the CPU target name to default to as a last resort.
static char *
get_default_cpu_name (char *msg)
{
  char *cpu_name = NULL;
  char *abi_name = NULL;

  if (get_platform_abi() == ABI_64) {
    cpu_name = "anyx86";
    abi_name = "64-bit";
  } else {
    cpu_name = "anyx86";
    abi_name = "32-bit";
  }

  // NULL means not to warn.
  if (msg != NULL)
    warning("%s, defaulting to basic %s x86.", msg, abi_name);

  return cpu_name;
}


// Get CPU name from /proc/cpuinfo.
char *
get_auto_cpu_name ()
{
  FILE *f;
  char buf[256];
  char *cpu_name = NULL;
  char *cpu_name_64bit = NULL;		// cpu_name of 64-bit version of CPU
  int cpu_family = -1;			// CPU family number
  int model = -1;			// CPU model number
  boolean amd = FALSE;			// AMD CPU
  boolean intel = FALSE;		// Intel CPU

  f = fopen("/proc/cpuinfo", "r");
  if (f == NULL) {
    return get_default_cpu_name("cannot read /proc/cpuinfo");
  }

  // Parse /proc/cpuinfo.
  while (fgets(buf, 256, f) != NULL) {
    // vendor_id
    if (!strncmp("vendor_id", buf, 9)) {
      if (strstr(buf, "AuthenticAMD")) {
	amd = TRUE;
      } else if (strstr(buf, "GenuineIntel")) {
	intel = TRUE;
      } else {
	return get_default_cpu_name("unsupported vendor_id in /proc/cpuinfo");
      }

    // cpu family
    } else if (!strncmp("cpu family", buf, 10)) {
      cpu_family = get_num_after_colon(buf);

    // model
    } else if (!strncmp("model\t", buf, 6) ||
	       !strncmp("model   ", buf, 8)) {
      model = get_num_after_colon(buf);

    // model name
    } else if (!strncmp("model name", buf, 10)) {
      if (strstr(buf, "Opteron")) {		// AMD
	cpu_name = "opteron";
      } else if (strstr(buf, "Athlon")) {
	if (strstr(buf, "64"))
	  cpu_name = "athlon64";
	else if (strstr(buf, "MP"))
	  cpu_name = "athlon-mp";
	else
	  cpu_name = "athlon";
      } else if (strstr(buf, "Turion")) {
	cpu_name = "turion";
      } else if (strstr(buf, "Pentium") &&	// Intel
		 strstr(buf, "4")) {
	cpu_name = "pentium4";
      } else if (strstr(buf, "Xeon")) {
	cpu_name = "xeon";
	cpu_name_64bit = "em64t";
      } else if (strstr(buf, "i7")) {
          // TODO -- need-to-date machine model.
	cpu_name = "wolfdale";
	cpu_name_64bit = "wolfdale";
      }
    } else if (strstr(buf, "GenuineIntel")) {
      intel = TRUE;
    } else if (strstr(buf, "AuthenticAMD")) {
      amd = TRUE;
    }
  }

  fclose(f);

  // If /proc/cpuinfo doesn't have a supported model name, try to derive one
  // from the family and model numbers.  If that fails, fall back to a default.
  // Bug 5785.
  // need to differentiate Core-based Xeon's
  if (intel == TRUE && (cpu_name == NULL || !strcmp(cpu_name, "xeon"))) {
    switch (cpu_family) {
      case 4:			// most 80486s
      case 5:			// Intel P5, P54C, P55C, P24T
        return "i386";

      case 6:			// P6, Core, ...
        if (model == 7 ||	// Harpertown	bug 14685
            model == 23 ||	// Wolfdale
            model == 26)	// Nehalem
          return "wolfdale";

        if (model >= 15)
          return "core";

        // Treat the rest of the P6 family as generic x86 since we don't
        // optimize for them.
        return "i386";

      case 15:		// P4
        cpu_name = "xeon";
        cpu_name_64bit = "em64t";
        break;
    }

  } else if (amd == TRUE) {
    switch (cpu_family) {
      case 4:                   // 5x86
      case 5:                   // K5, K6
      case 6:                   // K7
        return "athlon";
      case 15:
        return "opteron";       // Family 0fh (K8)
      case 16:
        return "barcelona";     // Family 10h
      case 17:
      case 18:
      case 20:
        return "opteron";       // Generic tuning for Family 11h, 12h, 14h
      case 21:
        return "bdver1";        // Family 15h
    }
  }

  if (cpu_name == NULL) {
      return get_default_cpu_name("cannot deduce a supported CPU name"
                                  " from /proc/cpuinfo");
  }

  // If cpuinfo doesn't say if CPU is 32 or 64-bit, ask the OS.
  if (cpu_name_64bit != NULL) {
    if (get_platform_abi() == ABI_64) {
      cpu_name = cpu_name_64bit;
    }
  }

  return cpu_name;
}

// Find the target name from the CPU name.
static void
set_cpu(char *name, m_flag flag_type)
{
  // If parsing the default options, don't change the target cpu if it is
  // already set.
  if (parsing_default_options &&
      target_cpu != NULL) {
    drop_option = TRUE;
    return;
  }

  // Warn if conflicting CPU targets are specified.
  // XXX We are not compatible with gcc here, which assigns different meanings to the
  // -march, -mtune and -mcpu flags.  We treat them as synonyms, which we should not.
  if (target_cpu != NULL &&
      strcmp(target_cpu, name)) {
    warning("CPU target %s conflicts with %s; using latter (%s)",
	    get_toggle_name((int*)&target_cpu), name, name);
    // Reset target_cpu so that the driver will complain if a new value can't
    // be determined.
    target_cpu = NULL;
  }
  target_cpu = name;
  add_toggle_name((int*)&target_cpu, name);
}

#ifdef TARG_X8664
static void
Get_x86_ISA ()
{
  char *name = NULL;

  // Get a more specific cpu name.
  if (!strcmp(target_cpu, "auto")) {		// auto
    target_cpu = get_auto_cpu_name();		// may return anyx86
    if (target_cpu == NULL)
      return;
  }
  if (!strcmp(target_cpu, "anyx86")) {		// anyx86
    // Need ABI to select any_32bit_x86 or any_64bit_x86 ISA.
    if (abi == UNDEFINED) {
      if (get_platform_abi() == ABI_64) {
	abi = ABI_64;
	add_option_seen(O_m64);
      } else {
	abi = ABI_N32;
	add_option_seen(O_m32);
      }
    }
    switch (abi) {
      case ABI_N32:	name = "any_32bit_x86"; break;
      case ABI_64:	name = "any_64bit_x86"; break;
      default:		internal_error("illegal ABI");
    }
  } else
    name = target_cpu;

  for (int i = 0; supported_cpu_types[i].cpu_name; i++) {
    if (strcmp(name, supported_cpu_types[i].cpu_name) == 0) {
      target_cpu = supported_cpu_types[i].target_name;
      target_supported_abi = supported_cpu_types[i].abi;
      target_supports_sse2 = supported_cpu_types[i].supports_sse2;
      target_prefers_sse3 = supported_cpu_types[i].prefers_sse3;
      target_supports_sse4a = supported_cpu_types[i].supports_sse4a;
      target_supports_ssse3 = supported_cpu_types[i].supports_ssse3;
      target_supports_sse41 = supported_cpu_types[i].supports_sse41;
      target_supports_sse42 = supported_cpu_types[i].supports_sse42;
      target_supports_aes = supported_cpu_types[i].supports_aes;
      target_supports_pclmul = supported_cpu_types[i].supports_pclmul;
      target_supports_avx = supported_cpu_types[i].supports_avx;
      target_supports_xop = supported_cpu_types[i].supports_xop;
      target_supports_fma4 = supported_cpu_types[i].supports_fma4;
      target_supports_fma = supported_cpu_types[i].supports_fma;
      break;
    }
  }

  if (target_cpu == NULL) {
    error("unknown CPU type \"%s\"", name);
  }
}

// Return TRUE if there is no error, else return FALSE.
static boolean
Get_x86_ISA_extensions ()
{
  // Quit if the user requests an ISA extension that is not available on the
  // target processor.  Add extensions as necessary.  Bug 9692.
  if (sse2 == TRUE &&
      !target_supports_sse2) {
    error("Target processor does not support SSE2.");
    return FALSE;
  }

  if (sse4a == TRUE &&
      !target_supports_sse4a) {
    error("Target processor does not support SSE4a.");
    return FALSE;
  }

  if (ssse3 == TRUE &&
      !target_supports_ssse3) {
    error("Target processor does not support SSSE3.");
    return FALSE;
  }

  if (sse41 == TRUE &&
      !target_supports_sse41) {
    error("Target processor does not support SSE41.");
    return FALSE;
  }

  if (sse42 == TRUE &&
      !target_supports_sse42) {
    error("Target processor does not support SSE42.");
    return FALSE;
  }

  if (aes == TRUE &&
      !target_supports_aes) {
    error("Target processor does not support AES.");
    return FALSE;
  }

  if (pclmul == TRUE &&
      !target_supports_pclmul) {
    error("Target processor does not support PCLMUL.");
    return FALSE;
  }

  if (avx == TRUE &&
      !target_supports_avx) {
    error("Target processor does not support AVX.");
    return FALSE;
  }

  if (xop == TRUE &&
      !target_supports_xop) {
    error("Target processor does not support XOP.");
    return FALSE;
  }

  if (fma3 == TRUE &&
      !target_supports_fma) {
    error("Target processor does not support FMA3.");
    return FALSE;
  }

  if (fma4 == TRUE &&
      !target_supports_fma4) {
    error("Target processor does not support FMA4.");
    return FALSE;
  }

  if (abi == UNDEFINED) {
    internal_error("Get_x86_ISA_extensions: ABI undefined\n");
    return FALSE;
  }

  // For x86-64, 64-bit code always use SSE2 instructions.
  if (abi == ABI_64) {
    if (sse2 == FALSE) {
      warning("SSE2 required for 64-bit ABI; enabling SSE2.");
    }
    sse2 = TRUE;
  } else {
    // For m32, use SSE2 on systems that support it.
    if (sse2 == UNDEFINED &&
	target_supports_sse2) {
      sse2 = TRUE;
    }
  }

  // Use SSE3 on systems that prefer it.
  if (target_prefers_sse3 &&
      sse2 != FALSE &&
      sse3 != FALSE) {
    sse2 = TRUE;
    sse3 = TRUE;
  }

  if (target_supports_ssse3 &&
      sse2 != FALSE &&  
      ssse3 != FALSE){//not explicitly turned off
    sse2 = TRUE;
    ssse3 = TRUE;
  }
  if (target_supports_sse41 &&
      sse2 != FALSE &&  
      sse41 != FALSE){//not explicitly turned off
    sse2 = TRUE;
    sse41 = TRUE;
  }
  if (target_supports_sse42 &&
      sse2 != FALSE &&  
      sse42 != FALSE){//not explicitly turned off
    sse2 = TRUE;
    sse42 = TRUE;
  }
  if (target_supports_aes &&
      sse2 != FALSE &&  
      aes != FALSE){//not explicitly turned off
    sse2 = TRUE;
    aes = TRUE;
  }
  if (target_supports_pclmul &&
      sse2 != FALSE &&  
      pclmul != FALSE){//not explicitly turned off
    sse2 = TRUE;
    pclmul = TRUE;
  }
  if (target_supports_avx &&
      sse2 != FALSE &&  
      avx != FALSE){//not explicitly turned off
    sse2 = TRUE;
    avx = TRUE;
  }
  if (target_supports_xop &&
      sse2 != FALSE &&  
      xop != FALSE){//not explicitly turned off
    sse2 = TRUE;
    xop = TRUE;
  }
  if (target_supports_fma &&
      sse2 != FALSE &&  
      fma3 != FALSE){//not explicitly turned off
    sse2 = TRUE;
    fma3 = TRUE;
  }
  if (target_supports_fma4 &&
      sse2 != FALSE &&  
      fma4 != FALSE){//not explicitly turned off
    sse2 = TRUE;
    fma4 = TRUE;
  }
 
  // No error.  Don't count warnings as errors.
  return TRUE;
}
#endif

static void
accumulate_isystem(char *optargs)
{
  if (!isystem_dirs) {
    isystem_dirs = init_string_list();
  }
# define INCLUDE_EQ "-include="
  char *temp = malloc(strlen(optargs) + sizeof INCLUDE_EQ);
  add_string(isystem_dirs, strcat(strcpy(temp, INCLUDE_EQ), optargs));
}

static void add_hugepage_desc
(
    HUGEPAGE_ALLOC alloc,
    HUGEPAGE_SIZE  size,
    int            limit
)
{
    HUGEPAGE_DESC desc;

    if (((alloc == ALLOC_BDT) || (alloc == ALLOC_BSS))
        && (limit != HUGEPAGE_LIMIT_DEFAULT))
        warning("Can't set huge page limit for %s in the command line.  Use HUGETLB_ELF_LIMIT instead",
                hugepage_alloc_name[alloc]);

    /* check whether to override existing descriptors */

    for (desc = hugepage_desc; desc != NULL; desc = desc->next) {
        if (desc->alloc == alloc) {
            if ((desc->size != size) || (desc->limit != limit)) {
                warning("conflict values for huge page %s; using latter values",
                        hugepage_alloc_name[alloc]);
            }

            desc->size = size;
            desc->limit = limit;
            return;
        }
    }
    
    desc = malloc(sizeof(HUGEPAGE_DESC_TAG));
    
    desc->alloc = alloc;
    desc->size = size;
    desc->limit = limit;

    desc->next = hugepage_desc;
    hugepage_desc = desc; 
}

static void
Process_Hugepage_Default()
{
    add_hugepage_desc(HUGEPAGE_ALLOC_DEFAULT, HUGEPAGE_SIZE_DEFAULT, HUGEPAGE_LIMIT_DEFAULT);
    add_option_seen(O_HP);
}

static boolean hugepage_warn = FALSE;

static void
Process_Hugepage_Group(char * hugepage_args)
{
    char * p = hugepage_args;
    boolean has_err = FALSE;
    int process_state = 0;
    HUGEPAGE_ALLOC hugepage_alloc;
    HUGEPAGE_SIZE  hugepage_size;
    int hugepage_limit;

    /* set default values */
    hugepage_alloc = HUGEPAGE_ALLOC_DEFAULT;
    hugepage_size = HUGEPAGE_SIZE_DEFAULT;
    hugepage_limit = HUGEPAGE_LIMIT_DEFAULT;
    
    while (*p) {
        if (process_state == 1) {
            if (strncmp(p, "2m", 2) == 0) {
                hugepage_size = SIZE_2M;
                p += 2;
                process_state = 2;
            }
            else if (strncmp(p, "1g", 2) == 0) {
                hugepage_size = SIZE_1G;
                p += 2;
                process_state = 2;
            }
            else
                has_err = TRUE;
        }
        else if (process_state == 2) {
            if (strncmp(p, "limit=", 6) == 0) {
                boolean is_neg = FALSE;
                p = &p[6];

                if ((*p) && ((*p) == '-')) {
                    p++;
                    is_neg = TRUE;
                }

                if (!(*p) || !isdigit(*p))
                    has_err = TRUE;
                else {
                    sscanf(p, "%d", &hugepage_limit);

                    if (is_neg && (hugepage_limit > 0))
                        hugepage_limit = -1;
                    
                    while ((*p) && ((*p) >= '0') && ((*p) <= '9'))
                        p++;
                    
                    process_state = 3;
                }
            }
            else
                has_err = TRUE;
        }
        else if (strncmp(p, "heap=", 5) == 0) {
            p = &p[5];
            hugepage_alloc = ALLOC_HEAP;
            process_state = 1;
            if (!(*p))
                has_err = TRUE;
            else
                continue;
        }
        else if (strncmp(p, "bd=", 3) == 0) {
            p = &p[3];
            hugepage_alloc = ALLOC_BD;
            process_state = 1;
            if (!(*p))
                has_err = TRUE;
            else
                continue;
        }
        else if (strncmp(p, "bdt=", 4) == 0) {
            p = &p[4];
            hugepage_alloc = ALLOC_BDT;
            process_state = 1;
            if (!(*p))
                has_err = TRUE;
            else
                continue;
        }
        else
            has_err = TRUE;

        if (*p) {
            if ((*p) == ',') {
                if (!has_err)
                    p++;

                if ((process_state != 2) || !(*p))
                    has_err = TRUE;
            }
            else if ((*p) == ':') {
                if (!has_err) {
                    p++;
                    add_hugepage_desc(hugepage_alloc, hugepage_size, hugepage_limit);
                }
                
                hugepage_alloc = HUGEPAGE_ALLOC_DEFAULT;
                hugepage_size = HUGEPAGE_SIZE_DEFAULT;
                hugepage_limit = HUGEPAGE_LIMIT_DEFAULT;
                process_state = 0;
            }
        }
        else if (!has_err) 
            add_hugepage_desc(hugepage_alloc, hugepage_size, hugepage_limit);

        if (has_err) {
            if (!hugepage_warn) {
                hugepage_warn = TRUE;
                warning("Illegal argument: %s in -HP", p);
            }
            break;
        }
    }

    if (!has_err) 
        add_option_seen(O_HP);
}

#ifdef TARG_X8664

static void
Process_fp(char *level)
{
    if (!strcmp(level, "strict")) {
	add_option_seen(add_string_option(O_OPT_, "IEEE_arith=1"));
	add_option_seen(add_string_option(O_OPT_, "roundoff=0"));
    }
    else if (!strcmp(level, "strict-contract")) {
	/* Same as strict but allow contractions like fma (floating
	   point multiply and add) if they are available.  */
	add_option_seen(add_string_option(O_OPT_, "IEEE_arith=1"));
	add_option_seen(add_string_option(O_OPT_, "roundoff=0"));
    }
    else if (!strcmp(level, "relaxed")) {
	add_option_seen(add_string_option(O_OPT_, "IEEE_arith=2"));
	add_option_seen(add_string_option(O_OPT_, "roundoff=1"));
    }
    else if (!strcmp(level, "aggressive")) {
	add_option_seen(add_string_option(O_OPT_, "IEEE_arith=3"));
	add_option_seen(add_string_option(O_OPT_, "roundoff=2"));
	add_option_seen(add_string_option(O_TENV_, "simd_amask=off"));
	add_option_seen(add_string_option(O_TENV_, "simd_fmask=off"));
    }
    else {
	warning("Ignored illegal argument: %s in -fp-accuracy", level);
    }
}
#endif

#include "opt_action.i"
