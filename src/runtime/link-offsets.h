/* Foreign symbol addresses recorded in a core as offsets into the libraries. */
#ifndef SBCL_LINK_OFFSETS_H
#define SBCL_LINK_OFFSETS_H

#include <stddef.h>
#include <stdint.h>
#include "genesis/sbcl.h"
#include "genesis/vector.h"

#if defined LISP_FEATURE_X86_64 && defined LISP_FEATURE_LINUX
void link_offsets_note_objects(void);
uint64_t *link_offsets_collect(struct vector *names, int *nwords);
#else
static inline void link_offsets_note_objects(void) {}
static inline uint64_t *link_offsets_collect(struct vector *names, int *nwords)
{ (void)names; (void)nwords; return 0; }
#endif

#endif
