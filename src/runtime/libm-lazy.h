/* Loading libm when it is first needed; see libm-lazy.c. */
#ifndef SBCL_LIBM_LAZY_H
#define SBCL_LIBM_LAZY_H

/* How many linkage table entries the runtime linked before Lisp started. */
extern int alien_linkage_table_n_prelinked;

/* If linkage table entry INDEX holds FROM, make it hold TO. */
void arch_redirect_linkage_table_entry(int index, void* from, void* to);

void libm_load(void);
void libm_redirect_entries(void);
void* libm_stub(char* name);
void* libm_address(char* name);

#endif
