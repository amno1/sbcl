/* Foreign symbol addresses recorded in a core as offsets into the libraries. */
#ifndef SBCL_LINK_OFFSETS_H
#define SBCL_LINK_OFFSETS_H

#include <stddef.h>
#include <stdint.h>
#include "genesis/sbcl.h"
#include "genesis/vector.h"

#if defined LISP_FEATURE_X86_64 && defined LISP_FEATURE_LINUX
void link_offsets_note_objects(void);
void link_offsets_load(void *data, size_t nbytes);
void link_offsets_select(int total);
void *link_offsets_address(int index);
uint64_t *link_offsets_collect(struct vector *names, int *nwords);
#else
static inline void link_offsets_note_objects(void) {}
static inline void link_offsets_load(void *data, size_t nbytes)
{ (void)data; (void)nbytes; }
static inline void link_offsets_select(int total) { (void)total; }
static inline void *link_offsets_address(int index)
{ (void)index; return 0; }
static inline uint64_t *link_offsets_collect(struct vector *names, int *nwords)
{ (void)names; (void)nwords; return 0; }
#endif

#endif
