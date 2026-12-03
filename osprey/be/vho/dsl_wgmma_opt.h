/* Active-PU, explicitly requested MMA4-H lowering for Hopper warpgroups.
 * Reuses the verified MMA3 SIMT source and standard extended-assembly WNs;
 * never changes default selection or binary representation.
 * Design: doc/AI-COMPILER-MMA4-H-HOPPER-LOWERING.md and
 * doc/AI-COMPILER-MMA5-H-HOPPER-PIPELINE.md. */
#ifndef dsl_wgmma_opt_INCLUDED
#define dsl_wgmma_opt_INCLUDED

#include "dsl_typed_simt_opt.h"
#include "dsl_compute_realization.h"

enum {
    VHO_DSL_WGMMA_ACCEPT_ORDER = 1,
    VHO_DSL_WGMMA_ACCEPT_ROUNDING = 2,
    VHO_DSL_WGMMA_ACCEPT_SUBNORMAL = 4,
    VHO_DSL_WGMMA_ACCEPT_NONFINITE = 8,
    VHO_DSL_WGMMA_ACCEPT_CONTRACTION = 16,
    VHO_DSL_WGMMA_ACCEPT_ISA = 31
};

enum { VHO_DSL_WGMMA_FRAGMENT_SIZE = 32, VHO_DSL_WGMMA_MAX_FRAGMENT_SIZE = 64 };

typedef struct {
    UINT32 enable;
    UINT32 profile_id;
    UINT32 arch_id;
    UINT32 ptx;
    UINT32 toolkit;
    UINT32 acceptance_flags;
    UINT32 shared_limit_bytes;
    UINT32 reserved;
    UINT32 stage_k; // Zero denotes the original K16 step.
    UINT32 tma_slots; // Zero denotes cooperative delivery.
    UINT32 tile_m, tile_n; // Zero denotes the original 64x64 output tile.
    UINT32 output_store_bits; // Zero selects scalar stores.
    UINT32 producer_threads; // Zero selects the cooperative issuer.
    UINT32 atom_n; // Zero denotes m64n64k16; 128 denotes the native wide atom.
} VHO_DSL_WGMMA_CONTROL;

typedef struct {
    VHO_DSL_TYPED_SIMT_BINDING simt;
    ST *shared_a, *shared_b, *fragment;
    ST *accumulators[VHO_DSL_WGMMA_MAX_FRAGMENT_SIZE];
    ST *tid, *copy, *base, *row, *column;
    ST *block_dim, *grid_dim, *barrier;
    ST *tma_a, *tma_b, *ready, *released;
} VHO_DSL_WGMMA_BINDING;

/* Explicit O3-only transformation in the current PU. Verify the borrowed
 * MMA3 GRID source and exact target/acceptance before allocation. Caller owns
 * all bound symbols, launch/dispatch and insertion of the detached body.
 * The fragment is either one array or, for the 1024³ BF16 register
 * recipe, distinct non-addressed F4 scalars with a null array binding.
 * The m64n64k16 and m64n128k16 atoms bind 32 and 64 scalars respectively.
 * Disabled/rejected requests preserve *body and the source; no fallback is
 * silently launched. Launch exactly 128x1x1 threads and ceil(N/64)x(M/64)x1
 * blocks on sm_90a with aligned disjoint buffers. A selected K64 panel is
 * supported only by the BF16 register recipe and needs 16384 shared bytes.
 * Its two-slot TMA alternative uses 32784 bytes before allocation padding.
 * For TMA the caller supplies two device-resident, immutable tensor maps
 * encoding the same input buffers with the documented BF16 layout. Wide
 * TMA tiles use one dynamic arena plus static ready barriers. The caller
 * launches (tile_m/64)*(tile_n/atom_n) warpgroups and opts in to dynamic storage.
 * The optional dedicated producer adds 32 threads beside the single math
 * warpgroup, with a ready barrier and a release barrier per live panel.
 * A three- or four-slot producer also requires dynamic shared storage. */
extern BOOL VHO_DSL_wgmma_materialize(const DSL_TYPED_SIMT_RECORD *record,
    const DSL_NUMERICAL_CONTRACT_RECORD *numerical, const VHO_DSL_WGMMA_CONTROL *control,
    const VHO_DSL_WGMMA_BINDING *binding, WN *simt_body, WN **body, FILE *diagnostic);

/* Revalidate exact body/target/geometry/acceptance/effects without mutating
 * caller trees, symbols or tables. Reject stale or changed executable work. */
extern BOOL VHO_DSL_wgmma_verify(const DSL_TYPED_SIMT_RECORD *record,
    const DSL_NUMERICAL_CONTRACT_RECORD *numerical, const VHO_DSL_WGMMA_CONTROL *control,
    const VHO_DSL_WGMMA_BINDING *binding, WN *body, FILE *diagnostic);

/* Report executable operations only after full structural verification.
 * Failure emits nothing; native GPU correctness/resources/timing stay unknown. */
extern BOOL VHO_DSL_wgmma_print(FILE *file, const DSL_TYPED_SIMT_RECORD *record,
    const DSL_NUMERICAL_CONTRACT_RECORD *numerical, const VHO_DSL_WGMMA_CONTROL *control,
    const VHO_DSL_WGMMA_BINDING *binding, WN *body);

#endif
