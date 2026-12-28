/*
 * This software is part of the SBCL system. See the README file for
 * more information.
 *
 * This software is derived from the CMUCL system, which was
 * written at Carnegie Mellon University and released into the
 * public domain. The software is in the public domain and is
 * provided with absolutely no warranty. See the COPYING and CREDITS
 * files for more information.
 */

#ifndef _VAR_IO_H_
#define _VAR_IO_H_

extern int read_var_integer(unsigned char *source, int *offset);
void skip_var_string(unsigned char* source, int *offset);

// For streaming varints from a specialized data buffer that is first
// delta-encoded, then varint-encoded.
struct varint_unpacker {
  char*    data;   // pointer to stream of bytes
  int      index;  // byte index from start of data
  int      limit;  // ending value for 'index'
  uword_t  word;   // scratch word used only if the input was a fixnum
};

void varint_unpacker_init(struct varint_unpacker*, lispobj);
int varint_unpack(struct varint_unpacker*, int*);
void skip_data_stream(struct varint_unpacker* unpacker);
int decompress_vector(lispobj, int offset, unsigned char* output, int outputlen);

#ifdef LISP_FEATURE_SB_CORE_COMPRESSION
#include <zstd.h>

// The libzstd functions which the runtime calls, without their ZSTD_ prefix.
#define FOR_ZSTD_FUNCTIONS(f) \
    f(compress) f(compressBound) f(compressStream) f(createCStream) \
    f(createDStream) f(CStreamOutSize) f(decompress) f(decompressStream) \
    f(DStreamInSize) f(endStream) f(freeCStream) f(freeDStream) \
    f(getErrorName) f(initCStream) f(initDStream) f(isError)

struct zstd_functions {
#define ZSTD_MEMBER(name) __typeof__(ZSTD_##name) *name;
    FOR_ZSTD_FUNCTIONS(ZSTD_MEMBER)
#undef ZSTD_MEMBER
};

// Call libzstd through this, as it might not be loaded yet.
struct zstd_functions* zstd(void);
#endif

#endif /* _VAR_IO_H_ */
