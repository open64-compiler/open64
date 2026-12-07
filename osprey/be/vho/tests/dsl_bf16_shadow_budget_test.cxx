/* Copyright (C) 2026 Open64 Project */
/* HBT3 request-owner negative tests use an object-local test clock and detached
 * POD estimates. No production timing option, native allocation or search
 * callback exists. Mixed physical/typed calls prove the shared budget boundary.
 * Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-PLAN-v0.1.md. */
#include "dsl_movement_cost.h"
#include "errors.h"
#include "dsl_gpu_profile.h"
#ifdef NDEBUG
#undef NDEBUG
#endif
#include <assert.h>
#include <string.h>
/* Linked native diagnostics remain dormant in this detached test. */
BOOL Run_vsaopt = FALSE;
INT8 Debug_Level = 0;
/* No compiler products require signal cleanup in this fixture. */
void Signal_Cleanup(INT signal) { (void)signal; }
/* No host-specific native diagnostic parameters are produced. */
const char *Host_Format_Parm(INT kind, MEM_PTR parameter) { return ""; }
static uint64_t DSL_test_now = 100;
/* Inject deterministic monotonic boundaries into a test-only H3 object. */
uint64_t DSL_h3_search_test_clock_us() { return DSL_test_now; }

/* Issue/finish one proposal in the existing owner, preserving caller payload.
 * A failure must leave all output sentinels untouched, even at a budget edge. */
static bool DSL_test_propose(DSL_H3_SEARCH &owner, const char *site, const char *key,
    bool success = true)
{
    uint64_t value = 123; bool hit = false; DSL_H3_TYPED_TICKET ticket; std::string reason;
    if (!owner.Begin_typed(site,key,sizeof(value),&value,&hit,&ticket,reason)) {
        assert(value == 123 && !hit); return false;
    }
    return hit || owner.Finish_typed(&ticket,&value,sizeof(value),success,"fixture");
}
/* Build only the minimal valid detached fact census. Missing physical service
 * evidence deliberately yields an incomplete estimate, which still costs one
 * shared unique/proposal allowance. No IR lifetime or hardware is inferred. */
static DSL_MOVEMENT_FACTS DSL_test_facts(const DSL_GPU_PLAN_SNAPSHOT &device)
{
    DSL_MOVEMENT_CAPTURE capture;
    capture.binding.family = "fixture"; capture.binding.owner = "PU1";
    capture.binding.source_key = "node1"; capture.binding.proof_key = "proof1";
    capture.binding.device = device;
    capture.work.instances = 1; capture.work.width = 32;
    capture.work.axes.push_back("output"); capture.work.extents.push_back(32);
    DSL_MOVEMENT_STORAGE storage;
    storage.id = "x"; storage.allocation = "a"; storage.version = "1";
    storage.bytes = storage.capacity = 128;
    capture.storages.push_back(storage);
    DSL_MOVEMENT_FACTS facts; std::string reason;
    assert(DSL_MOVEMENT_FACTS::Create(capture,facts,reason));
    return facts;
}
/* Exercise configure-once, proposal/unique/site/memory/deadline, exact payload,
 * failed-cache and physical/typed interleaving. No refunded work or callbacks. */
int main(int argc, char **argv)
{
    assert(argc == 3);
    std::string reason;
    DSL_H3_SEARCH owner;
    assert(owner.Configure_shadow_budget(1,2,16777216,100,reason));
    assert(!owner.Configure_shadow_budget(32,64,16777216,1000,reason));
    assert(DSL_test_propose(owner,"site1","schema1:key1"));
    const uint64_t charge = owner.Charged_bytes();
    assert(DSL_test_propose(owner,"site1","schema1:key1"));
    assert(owner.Unique() == 1 && owner.Proposals() == 2 && owner.Typed_cache_hits() == 1 && owner.Charged_bytes() == charge);
    assert(!DSL_test_propose(owner,"site1","schema1:key2"));
    assert(DSL_test_propose(owner,"site2","schema1:key1"));
    assert(!DSL_test_propose(owner,"site3","schema1:key1"));
    assert(owner.Unique() == 2 && owner.Proposals() == 5);
    DSL_H3_SEARCH sized;
    assert(sized.Configure_shadow_budget(4,4,16777216,100,reason));
    uint64_t value = 7; bool hit = false; DSL_H3_TYPED_TICKET ticket;
    assert(sized.Begin_typed("s","v1",sizeof(value),&value,&hit,&ticket,reason) && !hit);
    assert(!sized.Begin_typed("s","v2",sizeof(value),&value,&hit,&ticket,reason));
    const uint64_t attempts = owner.Proposals();
    assert(!owner.Begin_typed("foreign","v1",sizeof(value),&value,&hit,&ticket,reason));
    assert(owner.Proposals() == attempts);
    assert(!owner.Finish_typed(&ticket,&value,sizeof(value),true,"wrong_owner"));
    assert(!sized.Finish_typed(&ticket,&value,1,true,"wrong_size"));
    assert(sized.Finish_typed(&ticket,&value,sizeof(value),true,"complete"));
    assert(!sized.Finish_typed(&ticket,&value,sizeof(value),true,"twice"));
    assert(!sized.Begin_typed("s","v1",1,&value,&hit,&ticket,reason));
    assert(DSL_test_propose(sized,"s","v2",false));
    assert(!DSL_test_propose(sized,"s","v2"));
    assert(sized.Unique() == 2);
    DSL_H3_SEARCH tiny;
    assert(tiny.Configure_shadow_budget(1,1,4096,100,reason));
    assert(!DSL_test_propose(tiny,"s","k") && tiny.Unique() == 0 && tiny.Proposals() == 1);
    DSL_H3_SEARCH proposals;
    assert(proposals.Configure_shadow_budget(1,1,16777216,100,reason));
    for (UINT32 i = 0; i < 16; ++i) assert(DSL_test_propose(proposals,"s","k"));
    assert(!DSL_test_propose(proposals,"s","k") && proposals.Proposals() == 16 && proposals.Unique() == 1);
    DSL_H3_SEARCH deadline;
    assert(deadline.Configure_shadow_budget(4,4,16777216,10,reason));
    assert(deadline.Begin_typed("s","k",sizeof(value),&value,&hit,&ticket,reason));
    DSL_test_now = 110;
    assert(deadline.Finish_typed(&ticket,&value,sizeof(value),true,"at_deadline"));
    assert(deadline.Stop_reason() == "h3_request_deadline");
    assert(!DSL_test_propose(deadline,"s","k") && deadline.Unique() == 1 && deadline.Proposals() == 2);
    assert(deadline.Working_items(1) == 0);
    // Physical H3 configuration and typed estimates use the same global ledger.
    DSL_HARDWARE_TARGET_SELECTION target;
    assert(DSL_hardware_target_resolve("sm_90a","h20_96gb",&target,stderr));
    DSL_GPU_DEVICE_CONTEXT_OWNER profile;
    assert(DSL_gpu_profile_resolve(target,argv[1],argv[2],"cuda-13.0.48-ptx9.0",&profile,stderr));
    const DSL_GPU_PLAN_SNAPSHOT device = DSL_GPU_PLAN_SNAPSHOT::Capture(profile.Context());
    DSL_H3_MODEL model;
    model.id = "fixture"; model.binding = device.Cache_key(); model.provenance = "synthetic";
    model.objective = "worst"; model.key = "fixture-v1"; model.transaction_bytes = 32;
    model.queue_per_sm = 1; model.contention_ppm = 1000000;
    model.issue_per_sm = model.barrier_ns = model.shuffle_ns = model.fence_ns = model.rsqrt_ns = 1;
    model.spill_per_cta = DSL_MOVEMENT_BYTES(0);
    model.site_limit = 2; model.request_limit = 2; model.memory_limit = 16777216; model.deadline_us = 1000;
    DSL_H3_SEARCH mixed;
    assert(mixed.Configure(model,device,reason));
    const DSL_MOVEMENT_FACTS facts = DSL_test_facts(device);
    DSL_H3_PLAN plan; plan.id = "physical"; plan.live_bytes = 128;
    DSL_H3_STAGE stage; stage.ctas = 1; stage.threads = 32; stage.registers = 32;
    stage.read_requests = 128; plan.stages.push_back(stage);
    DSL_H3_ESTIMATE estimate;
    mixed.Evaluate(facts,plan,estimate,reason);
    assert(mixed.Unique() == 1 && mixed.Proposals() == 1);
    assert(DSL_test_propose(mixed,"typed","v1"));
    plan.id = "physical2";
    assert(!mixed.Evaluate(facts,plan,estimate,reason) && reason == "h3_request_unique_budget");
    assert(mixed.Unique() == 2 && mixed.Proposals() == 3);
    // Per-source allowance also spans both APIs under the same canonical key.
    DSL_H3_SEARCH site_owner;
    model.site_limit = 1; model.request_limit = 4;
    assert(site_owner.Configure(model,device,reason));
    site_owner.Evaluate(facts,plan,estimate,reason);
    assert(site_owner.Unique() == 1);
    assert(!DSL_test_propose(site_owner,facts.Key().c_str(),"typed") && site_owner.Unique() == 1);
    DSL_H3_SEARCH reverse;
    assert(reverse.Configure(model,device,reason));
    assert(DSL_test_propose(reverse,facts.Key().c_str(),"typed"));
    assert(!reverse.Evaluate(facts,plan,estimate,reason) && reason == "h3_site_unique_budget");
    // Budget-only initialization cannot fabricate an ordinary physical model.
    DSL_H3_SEARCH budget_only;
    assert(budget_only.Configure_shadow_budget(4,4,16777216,1000,reason));
    assert(!budget_only.Evaluate(facts,plan,estimate,reason) && budget_only.Proposals() == 0);
    printf("HBT3 shared_budget configure_once proposal unique site memory deadline ticket size refusal mixed_physical_typed PASS\n");
    return 0;
}
