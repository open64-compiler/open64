/* A runtime string cannot be silently replaced with a default payload. */
_Float16 dynamic_payload(const char *payload)
{
  return __builtin_nanf16(payload);
}
