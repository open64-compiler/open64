/* Copyright (C) 2026 Open64 Project */

/* Policy-free ownership of resident PU metadata for builder programs and
 * caller-owned cloning frames. Runtime records survive writer bookkeeping;
 * no native image layout or optimization policy is changed.
 * Design: doc/AI-COMPILER-DSL-PU-STORAGE-DESIGN-v0.1.md. */
#ifndef pu_info_storage_INCLUDED
#define pu_info_storage_INCLUDED

#include "defs.h"
#include "mempool.h"
#include "pu_info.h"

struct SCOPE;
struct PU_INFO_STORAGE_RECORD;

class PU_INFO_STORAGE {
    MEM_POOL _pool;
    const char *_name;
    PU_INFO_STORAGE_RECORD *_records;
    UINT32 _count;
    BOOL _active;

    /* Storage ownership cannot be copied or implicitly transferred. */
    PU_INFO_STORAGE(const PU_INFO_STORAGE &);
    /* A pool/frame has exactly one owner. */
    PU_INFO_STORAGE &operator=(const PU_INFO_STORAGE &);
public:
    /* Construction is allocation-free, including static construction before
     * MEM_Initialize. The diagnostic name must outlive this owner. */
    PU_INFO_STORAGE(const char *name);
    /* Retire adopted metadata before ending this owner's active frame. */
    inline ~PU_INFO_STORAGE() { Release(); }
    /* Initialize/push a fresh real pool; reject an already-active owner. */
    BOOL Begin();
    /* Borrow only an active real allocation pool, never a sentinel. */
    inline MEM_POOL *Pool() { return _active ? &_pool : NULL; }
    /* Expose the adopted metadata census without examining native images. */
    inline UINT32 Owned_PU_Count() const { return _count; }
    /* Capture an owned scope/map independently of PU_Info writer unions.
     * The caller owns all remaining borrows and keeps an optional insertion
     * link live until Release; retire may discard borrowed runtime wrappers.
     * Reject invalid/duplicate ownership before appending any record. */
    BOOL Adopt(PU_Info *pu, const SCOPE &scope, PU_Info **link = NULL,
               void (*retire)(PU_Info *) = NULL);
    /* Release in reverse adoption order, unlink owned insertions, retire
     * callbacks, clear matching active borrows, destroy tables/maps, then
     * pop/delete this pool. Does not traverse/select PUs or free WNs/global
     * tables. Callers must end all other borrows first; inactive is a no-op. */
    void Release();
};

#endif /* pu_info_storage_INCLUDED */
