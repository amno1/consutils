/* tests/bench/shim.c -- simdutf's base64 decoder with a signature sb-alien can call:
   simdutf returns a struct by value.  Returns the number of bytes decoded, or
   (size_t) -1 if the input is not valid base64.

     cc -O2 -shared -fPIC shim.c -lsimdutf -o libb64shim.so */
#include <simdutf_c.h>

size_t shim_base64_decode(const char *in, size_t n, char *out) {
  simdutf_result r = simdutf_base64_to_binary(in, n, out, SIMDUTF_BASE64_DEFAULT,
                                              SIMDUTF_LAST_CHUNK_LOOSE);
  return r.error == 0 ? r.count : (size_t)-1;
}
