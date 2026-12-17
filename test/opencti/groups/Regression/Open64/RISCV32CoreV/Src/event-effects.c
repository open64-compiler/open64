/* Exercise the RV32 event-load call through shared Open64 CG.
 * See doc/OPEN64-RISCV-XCVELW-DESIGN.md for the target contract.
 */
#if __riscv_xlen != 32 || __riscv_xcvelw != 1000000
#error Unexpected XCVelw profile
#endif

typedef __UINT32_TYPE__ u32;
#define event_load __builtin_riscv_cv_elw_elw

extern u32 event_words[];
extern void *next_event_address(void);

u32 return_word(u32 *p) { return event_load(p); }
void discard_word(u32 *p) { event_load(p); }
void twice(u32 *p) { event_load(p); event_load(p); }
void conditional(u32 *p, int enabled) { if (enabled) event_load(p); }
u32 lower_limit(u32 *p) { return event_load(p - 512); }
u32 upper_limit(u32 *p) { return event_load(p + 511); }
u32 below_limit(u32 *p) { return event_load(p - 513); }
u32 above_limit(u32 *p) { return event_load(p + 512); }
u32 indexed(unsigned char *p, int byte_offset) { return event_load(p + byte_offset); }
u32 word_indexed(u32 *p, int index) { return event_load(p + index); }
u32 global_address(void) { return event_load(event_words + 8); }
u32 address_once(void) { return event_load(next_event_address()); }

u32 ordered(u32 *p)
{
    volatile u32 *device = p;
    *device = 17;
    u32 value = event_load(p);
    *device = 19;
    return value;
}
