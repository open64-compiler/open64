// Copyright (c) 2026 Open64 contributors.
/* Offline HBT0 caller-obligation executor. Reuse the production synchronous
 * target-buffer service; mock CUDA map/launch/completion APIs without a GPU.
 * This is a test adapter, not a generated host PU or driver qualification.
 * Design: doc/AI-COMPILER-H20-BF16-TILING-INTEGRATION-DESIGN-v0.1.md. */
#include <cuda.h>
#include "open64_target_buffer_service.h"
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <map>
#include <string>
#include <vector>

struct HBT0_STATE {
    std::map<void *, void *> allocations;
    std::vector<std::string> events;
    unsigned allocation_ordinal;
    bool launched;
    bool completed;
    size_t output_offset;
};
static HBT0_STATE state;
static unsigned problem_m, problem_n, problem_k, map_ordinal;
static void *expected_maps[2];
static void *expected_arguments[5];
static unsigned expected_grid_x, expected_grid_y, expected_threads, expected_dynamic;
static unsigned expected_argument_count;

/* Allocate mock device storage with the requested alignment. The third
 * allocation exercises a caller-valid two-byte-aligned BF16 output. */
static int allocate_buffer(void *, size_t bytes, size_t alignment,
                           OPEN64_TARGET_BUFFER_VIEW *view)
{
    void *base = NULL;
    if (posix_memalign(&base, 256, bytes + 256)) return 1;
    std::memset(base, 0, bytes + 256);
    unsigned ordinal = state.allocation_ordinal++;
    void *address = static_cast<char *>(base) + (ordinal == 2 ? state.output_offset : 0);
    if (reinterpret_cast<size_t>(address) % alignment) { free(base); return 1; }
    state.allocations[address] = base;
    view->address = address; view->bytes = bytes;
    view->tier = OPEN64_TARGET_BUFFER_DEVICE; view->device_id = 0;
    state.events.push_back(ordinal == 0 ? "bind_A" : ordinal == 1 ? "bind_B" : "bind_C");
    return 0;
}

/* Execute actual host copies through the production service callback.
 * Refuse output reads before the mocked completion boundary. */
static int transfer_buffer(void *, const OPEN64_TARGET_BUFFER_VIEW *destination,
                           const OPEN64_TARGET_BUFFER_VIEW *source, size_t bytes)
{
    if (destination->tier == OPEN64_TARGET_BUFFER_HOST) {
        if (!state.completed) return 1;
        state.events.push_back("download_C");
    } else state.events.push_back(state.allocation_ordinal == 1 ? "upload_A" : "upload_B");
    std::memcpy(destination->address, source->address, bytes);
    return 0;
}

/* Imported device views must be owned by this mock allocation context. */
static int validate_import(void *, const OPEN64_TARGET_BUFFER_VIEW *view, size_t, size_t)
{
    return state.allocations.count(view->address) == 1 ? 0 : 1;
}

/* Refuse in-flight release; the production service must keep its owned
 * binding intact on this documented callback failure. */
static int release_buffer(void *, const OPEN64_TARGET_BUFFER_VIEW *view)
{
    if (state.launched && !state.completed) return 1;
    std::map<void *, void *>::iterator found = state.allocations.find(view->address);
    if (found == state.allocations.end()) return 1;
    free(found->second); state.allocations.erase(found);
    return 0;
}

/* Match the real CUDA 13 declaration through a typed function pointer. Check
 * row-major BF16 map arguments; opaque driver descriptor bits remain untested. */
static CUresult CUDAAPI encode_map(CUtensorMap *map, CUtensorMapDataType dtype,
    cuuint32_t rank, void *address, const cuuint64_t *dimensions,
    const cuuint64_t *strides, const cuuint32_t *box, const cuuint32_t *element,
    CUtensorMapInterleave interleave, CUtensorMapSwizzle swizzle,
    CUtensorMapL2promotion promotion, CUtensorMapFloatOOBfill fill)
{
    const bool a = map_ordinal % 2 == 0;
    if (dtype != CU_TENSOR_MAP_DATA_TYPE_BFLOAT16 || rank != 2 ||
        !address || address != expected_maps[map_ordinal % 2] ||
        reinterpret_cast<size_t>(address) % 16 ||
        dimensions[0] != (a ? problem_k : problem_n) ||
        dimensions[1] != (a ? problem_m : problem_k) ||
        strides[0] != (a ? problem_k : problem_n) * 2 ||
        box[0] != 64 || box[1] != 64 || element[0] != 1 || element[1] != 1 ||
        interleave != CU_TENSOR_MAP_INTERLEAVE_NONE || swizzle != CU_TENSOR_MAP_SWIZZLE_128B ||
        promotion != CU_TENSOR_MAP_L2_PROMOTION_NONE || fill != CU_TENSOR_MAP_FLOAT_OOB_FILL_NONE)
        return CUDA_ERROR_INVALID_VALUE;
    std::memset(map, 0, sizeof(*map));
    state.events.push_back(a ? "encode_A" : "encode_B"); ++map_ordinal;
    return CUDA_SUCCESS;
}

/* Match the real launch declaration and validate pointer-to-argument ABI,
 * geometry, stream and dynamic shared request before publishing in-flight state.
 * Handles and device pointers are mock values; invalid input returns without mutation. */
static CUresult CUDAAPI launch_kernel(CUfunction function, unsigned grid_x,
    unsigned grid_y, unsigned grid_z, unsigned block_x, unsigned block_y,
    unsigned block_z, unsigned dynamic_bytes, CUstream stream,
    void **parameters, void **extra)
{
    if (function != reinterpret_cast<CUfunction>(1) ||
        stream != reinterpret_cast<CUstream>(1) || extra ||
        grid_x != expected_grid_x || grid_y != expected_grid_y || grid_z != 1 ||
        block_x != expected_threads || block_y != 1 || block_z != 1 ||
        dynamic_bytes != expected_dynamic || !parameters) return CUDA_ERROR_INVALID_VALUE;
    for (unsigned i = 0; i < expected_argument_count; ++i)
        if (!parameters[i] || *static_cast<void **>(parameters[i]) != expected_arguments[i])
            return CUDA_ERROR_INVALID_VALUE;
    state.events.push_back("launch"); state.launched = true;
    return CUDA_SUCCESS;
}

/* Bind actual host buffers, validate map/launch obligations, then exercise
 * completion-before-download/release and both output alignment classes.
 * Every CUDA operation is mocked; no GPU kernel or timing is executed. */
int main(int argc, char **argv)
{
    if (argc != 11) return 2;
    problem_m = std::strtoul(argv[1], NULL, 10);
    problem_n = std::strtoul(argv[2], NULL, 10);
    problem_k = std::strtoul(argv[3], NULL, 10);
    const unsigned threads = std::strtoul(argv[4], NULL, 10);
    const unsigned grid_x = std::strtoul(argv[5], NULL, 10);
    const unsigned grid_y = std::strtoul(argv[6], NULL, 10);
    const unsigned dynamic = std::strtoul(argv[7], NULL, 10);
    const unsigned optin = std::strtoul(argv[8], NULL, 10);
    const bool tma = std::strtoul(argv[9], NULL, 10) != 0;
    state.output_offset = std::strtoul(argv[10], NULL, 10);
    if (!problem_m || !problem_n || !problem_k || !threads || !grid_x || !grid_y ||
        (state.output_offset != 0 && state.output_offset != 2) || optin > dynamic) return 3;
    std::vector<unsigned short> a(problem_m * problem_k, 0x3f80),
        b(problem_k * problem_n, 0x3f80), c(problem_m * problem_n, 0);
    OPEN64_TARGET_BUFFER_SERVICE service = {OPEN64_TARGET_BUFFER_SERVICE_V1,
        OPEN64_TARGET_NVIDIA, 0, NULL, allocate_buffer, transfer_buffer,
        validate_import, release_buffer};
    OPEN64_TARGET_BUFFER_VIEW host_a = {a.data(), a.size() * 2, OPEN64_TARGET_BUFFER_HOST, 0};
    OPEN64_TARGET_BUFFER_VIEW host_b = {b.data(), b.size() * 2, OPEN64_TARGET_BUFFER_HOST, 0};
    OPEN64_TARGET_BUFFER_VIEW host_c = {c.data(), c.size() * 2, OPEN64_TARGET_BUFFER_HOST, 0};
    OPEN64_TARGET_BUFFER_BINDING device_a = {}, device_b = {}, device_c = {};
    // The existing service owns allocation, copies and rollback semantics.
    if (open64_target_buffer_bind_input(&service, &host_a, host_a.bytes, 2, &device_a) ||
        open64_target_buffer_bind_input(&service, &host_b, host_b.bytes, 2, &device_b) ||
        open64_target_buffer_bind_output(&service, &host_c, host_c.bytes, 2, &device_c)) return 4;
    alignas(CUtensorMap) unsigned char device_maps[256];
    if (tma) {
        CUtensorMap maps[2];
        decltype(&cuTensorMapEncodeTiled) encode = &encode_map;
        const cuuint64_t dimensions[2][2] = {{problem_k, problem_m}, {problem_n, problem_k}};
        const cuuint64_t strides[] = {problem_k * 2ULL, problem_n * 2ULL};
        const cuuint32_t box[] = {64, 64}, element[] = {1, 1};
        void *addresses[] = {device_a.view.address, device_b.view.address};
        expected_maps[0] = addresses[0]; expected_maps[1] = addresses[1];
        // Typed mock importer must reject stale addresses and incompatible maps.
        cuuint64_t bad_stride = strides[0] + 16;
        if (encode(&maps[0], CU_TENSOR_MAP_DATA_TYPE_BFLOAT16, 2, addresses[0],
            dimensions[0], &bad_stride, box, element, CU_TENSOR_MAP_INTERLEAVE_NONE,
            CU_TENSOR_MAP_SWIZZLE_128B, CU_TENSOR_MAP_L2_PROMOTION_NONE,
            CU_TENSOR_MAP_FLOAT_OOB_FILL_NONE) == CUDA_SUCCESS) return 11;
        if (encode(&maps[0], CU_TENSOR_MAP_DATA_TYPE_FLOAT32, 2, addresses[0],
            dimensions[0], strides, box, element, CU_TENSOR_MAP_INTERLEAVE_NONE,
            CU_TENSOR_MAP_SWIZZLE_128B, CU_TENSOR_MAP_L2_PROMOTION_NONE,
            CU_TENSOR_MAP_FLOAT_OOB_FILL_NONE) == CUDA_SUCCESS) return 12;
        if (encode(&maps[0], CU_TENSOR_MAP_DATA_TYPE_BFLOAT16, 2, addresses[1],
            dimensions[0], strides, box, element, CU_TENSOR_MAP_INTERLEAVE_NONE,
            CU_TENSOR_MAP_SWIZZLE_128B, CU_TENSOR_MAP_L2_PROMOTION_NONE,
            CU_TENSOR_MAP_FLOAT_OOB_FILL_NONE) == CUDA_SUCCESS) return 13;
        for (unsigned i = 0; i < 2; ++i) {
            if (encode(&maps[i], CU_TENSOR_MAP_DATA_TYPE_BFLOAT16, 2, addresses[i],
                dimensions[i], &strides[i], box, element, CU_TENSOR_MAP_INTERLEAVE_NONE,
                CU_TENSOR_MAP_SWIZZLE_128B, CU_TENSOR_MAP_L2_PROMOTION_NONE,
                CU_TENSOR_MAP_FLOAT_OOB_FILL_NONE) != CUDA_SUCCESS) return 5;
        }
        if (sizeof(CUtensorMap) != 128) return 6;
        std::memcpy(device_maps, maps, sizeof(maps));
        state.events.push_back("upload_maps"); state.events.push_back("setup_complete");
    }
    if (optin) state.events.push_back("set_dynamic_optin");
    // Launch parameters are addresses of host-side pointer values, as required
    // by cuLaunchKernel. Maps remain alive until the modeled completion below.
    expected_grid_x = grid_x; expected_grid_y = grid_y;
    expected_threads = threads; expected_dynamic = dynamic;
    expected_argument_count = tma ? 5 : 3;
    void *values[] = {device_a.view.address, device_b.view.address, device_c.view.address,
        device_maps, device_maps + 128};
    void *parameters[5];
    for (unsigned i = 0; i < 5; ++i) {
        expected_arguments[i] = values[i]; parameters[i] = &values[i];
    }
    decltype(&cuLaunchKernel) launch = &launch_kernel;
    // A corrupt geometry request must fail before the positive launch.
    if (launch(reinterpret_cast<CUfunction>(1), grid_x + 1, grid_y, 1,
        threads, 1, 1, dynamic, reinterpret_cast<CUstream>(1), parameters, NULL) == CUDA_SUCCESS)
        return 14;
    if (launch(reinterpret_cast<CUfunction>(1), grid_x, grid_y, 1,
        threads, 1, 1, dynamic, reinterpret_cast<CUstream>(1), parameters, NULL) != CUDA_SUCCESS)
        return 15;
    // Negative operations must fail without clearing the owned output binding.
    if (open64_target_buffer_finish_output(&service, &device_c, &host_c, host_c.bytes) == 0 ||
        open64_target_buffer_release(&service, &device_c) == 0 || !device_c.view.address) return 7;
    state.events.push_back("record_completion"); state.events.push_back("wait_completion");
    state.completed = true;
    if (open64_target_buffer_finish_output(&service, &device_c, &host_c, host_c.bytes)) return 8;
    OPEN64_TARGET_BUFFER_BINDING *bindings[] = {&device_c, &device_b, &device_a};
    const char *names[] = {"release_C", "release_B", "release_A"};
    for (unsigned i = 0; i < 3; ++i) {
        if (open64_target_buffer_release(&service, bindings[i])) return 9;
        state.events.push_back(names[i]);
    }
    if (tma) state.events.push_back("release_maps");
    if (!state.allocations.empty()) return 10;
    for (size_t i = 0; i < state.events.size(); ++i) std::printf("%s\n", state.events[i].c_str());
    return 0;
}
