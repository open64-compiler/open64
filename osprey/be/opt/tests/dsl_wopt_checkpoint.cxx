/* Copyright (C) 2027 Open64 Project */

/* Test-only Linux interposition at the real full-WOPT driver boundary.
 * One-PU fixtures publish child-isolated native mapped checkpoints immediately
 * around the unchanged optimizer call. No production option, foreign scope,
 * executable transformation or binary format is introduced.
 * Design: doc/AI-COMPILER-DSL-REGION-DRR3-WOPT.md. */
#include <stdio.h>
#include <stdlib.h>
#include <errno.h>
#include <unistd.h>
#include <sys/wait.h>
#include <dlfcn.h>
#include "defs.h"
#include "wn.h"
#include "pu_info.h"
#include "ir_bwrite.h"
#include "glob.h"
#include "opt_dsl.h"
#include "dsl_image_service.h"

struct ALIAS_MANAGER;
typedef WN *(*WOPT_DSL_TEST_OPTIMIZER)(WN *, WN *, ALIAS_MANAGER *);

/* Probe the actual shared admission query without changing locals or image
 * rows. Source tensors and an absent active owner must not inherit a handle's
 * constraint. The test driver restores its borrowed PU pointer on every path. */
static BOOL
WOPT_DSL_test_admission()
{
    PU_Info *saved = Current_PU_Info;
    if (saved == NULL)
        return FALSE;
    UINT32 checked = 0;
    for (UINT32 i = 1; i <= DSL_Runtime_Interface_Image_Value_Count(); ++i) {
        DSL_RUNTIME_VALUE_PROJECTION_RECORD record;
        if (!DSL_Runtime_Interface_Image_Get_Value(i, &record) ||
            record.owner_pu_st != PU_Info_proc_sym(saved))
            continue;
        if (!WOPT_DSL_preserve_runtime_handle(record.handle_st) ||
            WOPT_DSL_preserve_runtime_handle(record.source_st))
            return FALSE;
        Current_PU_Info = NULL;
        BOOL absent = WOPT_DSL_preserve_runtime_handle(record.handle_st);
        Current_PU_Info = saved;
        if (absent)
            return FALSE;
        ++checked;
    }
    fprintf(stderr, "WOPT checkpoint: %u owner/source/absent-scope admission probes\n", checked);
    return checked != 0 && (getenv("OPEN64_WOPT_ADMISSION_ONLY") != NULL || checked == 4);
}

/* Snapshot only the already resident single-PU fixture in a child. The child
 * owns writer finalization; no-replace publication protects previous evidence.
 * Parent WNs/maps/rows and compiler output-file state remain untouched. */
static BOOL
WOPT_DSL_test_checkpoint(WN *tree, const char *suffix)
{
    char path[4096], temporary[4096];
    const char *prefix = getenv("OPEN64_WOPT_CHECKPOINT_PREFIX");
    if (prefix == NULL || Current_PU_Info == NULL ||
        PU_Info_next(Current_PU_Info) != NULL || PU_Info_child(Current_PU_Info) != NULL ||
        WN_operator(tree) != OPR_FUNC_ENTRY ||
        snprintf(path, sizeof(path), "%s.%s.B", prefix, suffix) >= sizeof(path) ||
        snprintf(temporary, sizeof(temporary), "%s.tmp", path) >= sizeof(temporary) ||
        access(path, F_OK) == 0 || access(temporary, F_OK) == 0)
        return FALSE;
    fflush(NULL);
    pid_t child = fork();
    if (child < 0)
        return FALSE;
    if (child == 0) {
        PU_Info image = *Current_PU_Info;
        Set_PU_Info_tree_ptr(&image, tree);
        Irb_File_Name = temporary;
        if (Open_Output_Info(Irb_File_Name) == NULL)
            _exit(1);
        Write_PU_Info(&image);
        Write_Global_Info(&image);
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

/* Preserve the existing C driver entry spelling for ELF interposition only.
 * Resolve the real symbol from the explicitly selected loaded wopt.so handle,
 * delegate exactly once, and fail closed if either snapshot cannot publish.
 * Admission-only mode probes ordinary driver-selected PUs without snapshots;
 * it performs no traversal or foreign scope restoration.
 * This fixture never supplies an alternative optimizer or widens PU scope. */
extern "C" WN *
Perform_Global_Optimization(WN *pu, WN *region, ALIAS_MANAGER *alias_mgr)
{
    const char *library = getenv("OPEN64_WOPT_CHECKPOINT_LIBRARY");
    void *handle = library == NULL ? NULL : dlopen(library, RTLD_NOW | RTLD_NOLOAD);
    WOPT_DSL_TEST_OPTIMIZER optimizer = handle == NULL ? NULL :
        reinterpret_cast<WOPT_DSL_TEST_OPTIMIZER>(dlsym(handle,
            "Perform_Global_Optimization"));
    const BOOL admission_only = getenv("OPEN64_WOPT_ADMISSION_ONLY") != NULL;
    if (optimizer == NULL || optimizer == Perform_Global_Optimization || pu != region ||
        !WOPT_DSL_test_admission() ||
        (!admission_only && !WOPT_DSL_test_checkpoint(region, "before"))) {
        fprintf(stderr, "WOPT checkpoint: invalid fixture scope, library or before publication\n");
        exit(1);
    }
    WN *result = optimizer(pu, region, alias_mgr);
    if (result == NULL || (!admission_only && !WOPT_DSL_test_checkpoint(result, "after"))) {
        fprintf(stderr, "WOPT checkpoint: after publication failed\n");
        exit(1);
    }
    dlclose(handle);
    return result;
}
