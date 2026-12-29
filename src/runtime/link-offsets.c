/* Link a saved core's foreign symbols without looking each one up by name.
 *
 * Saving a core records each symbol as an offset into one of the objects which
 * the runtime had loaded when it started. At the next start the offsets are
 * added to wherever those objects are now. They are only used if the objects
 * and the CPU are the same as when the core was saved, because then dlsym
 * would give the same answers. Otherwise every symbol is looked up as before.
 */
#define _GNU_SOURCE /* for dl_iterate_phdr */
#include <cpuid.h>
#include <dlfcn.h>
#include <link.h>
#include <stdlib.h>
#include <string.h>
#include <sys/auxv.h>

#include "genesis/cons.h"
#include "runtime.h"
#include "link-offsets.h"
#include "libm-lazy.h"

#define MAX_OBJECTS 16
/* The entries have to fit in the core header, which is one page. */
#define MAX_ENTRIES 2000
#define LINK_OFFSETS_MAGIC 0x3153464f4b4e494cUL /* "LINKOFS1" */

struct object_id {
    uint8_t length;
    uint8_t bytes[31]; /* the GNU build ID */
};

struct loaded_object {
    uintptr_t base;
    uintptr_t start;
    uintptr_t end;
    struct object_id id;
};

/* What a core holds. One word per symbol follows it: the object's number plus
 * one in the high half and the offset in the low half, or zero if the symbol
 * has to be looked up by name. */
struct link_table {
    uint64_t magic;
    uint64_t n_entries;
    uint64_t n_objects;
    uint32_t cpu[8];
    struct object_id objects[MAX_OBJECTS];
};

/* The objects loaded when the runtime started. -1 means they can't be used. */
static struct loaded_object objects[MAX_OBJECTS];
static int n_objects = -1;
static struct link_table *saved;
static uint64_t *entries; /* set only if the saved table fits this process */

static void find_build_id(char *note, char *end, size_t align,
                          struct object_id *id)
{
    while (note + sizeof (ElfW(Nhdr)) <= end) {
        ElfW(Nhdr) *header = (void*)note;
        char *name = note + sizeof *header;
        size_t at = (sizeof *header + header->n_namesz + align-1) & ~(align-1);
        size_t size = (at + header->n_descsz + align-1) & ~(align-1);
        if (header->n_type == NT_GNU_BUILD_ID && header->n_namesz == 4
            && !memcmp(name, "GNU", 4)
            && header->n_descsz <= sizeof id->bytes) {
            id->length = header->n_descsz;
            memcpy(id->bytes, note + at, header->n_descsz);
            return;
        }
        note += size;
    }
}

static int note_object(struct dl_phdr_info *info, size_t size, void *arg)
{
    struct loaded_object object;
    int i;
    (void)size;
    (void)arg;
    memset(&object, 0, sizeof object);
    object.base = info->dlpi_addr;
    object.start = UINTPTR_MAX;
    for (i = 0; i < info->dlpi_phnum; i++) {
        const ElfW(Phdr) *segment = &info->dlpi_phdr[i];
        uintptr_t start = object.base + segment->p_vaddr;
        uintptr_t end = start + segment->p_memsz;
        if (segment->p_type == PT_LOAD) {
            if (start < object.start) object.start = start;
            if (end > object.end) object.end = end;
        } else if (segment->p_type == PT_NOTE && !object.id.length) {
            find_build_id((char*)start, (char*)end,
                          segment->p_align == 8 ? 8 : 4, &object.id);
        }
    }
    /* The vDSO changes with the kernel, and dlsym doesn't search it. */
    if (object.start == getauxval(AT_SYSINFO_EHDR)) return 0;
    if (n_objects == MAX_OBJECTS || !object.id.length) {
        n_objects = -1;
        return 1;
    }
    objects[n_objects++] = object;
    return 0;
}

/* glibc picks some functions, such as memcpy, to suit the CPU. */
static void cpu_signature(uint32_t cpu[8])
{
    unsigned int a, b, c, d;
    memset(cpu, 0, 8 * sizeof *cpu);
    if (__get_cpuid(1, &a, &b, &c, &d)) {
        cpu[0] = a;
        cpu[1] = c;
        cpu[2] = d;
    }
    if (__get_cpuid_count(7, 0, &a, &b, &c, &d)) {
        cpu[3] = b;
        cpu[4] = c;
        cpu[5] = d;
    }
    if (cpu[1] & (1u << 27)) { /* OSXSAVE */
        __asm__("xgetbv" : "=a" (a), "=d" (d) : "c" (0));
        cpu[6] = a;
    }
}

static int table_fits(struct link_table *table, int total)
{
    uint32_t cpu[8];
    int i;
    if (n_objects < 0 || table->n_objects != (uint64_t)n_objects
        || table->n_entries != (uint64_t)total)
        return 0;
    cpu_signature(cpu);
    if (memcmp(cpu, table->cpu, sizeof cpu)) return 0;
    for (i = 0; i < n_objects; i++)
        if (memcmp(&objects[i].id, &table->objects[i], sizeof objects[i].id))
            return 0;
    return 1;
}

/* Keep a copy of the table which the core header holds. */
void link_offsets_load(void *data, size_t nbytes)
{
    struct link_table *table = data;
    if (nbytes < sizeof *table || table->magic != LINK_OFFSETS_MAGIC
        || table->n_entries > MAX_ENTRIES
        || nbytes < sizeof *table + table->n_entries * sizeof *entries)
        return;
    saved = checked_malloc(nbytes);
    memcpy(saved, data, nbytes);
}

/* Note the loaded objects. This has to happen before the core is loaded,
 * which may load libzstd, and before Lisp can load more. */
void link_offsets_note_objects(void)
{
    n_objects = 0;
    if (getenv("GLIBC_TUNABLES")) /* changes which functions glibc picks */
        n_objects = -1;
    else
        dl_iterate_phdr(note_object, 0);
}

/* Decide whether the recorded offsets for TOTAL symbols can be used. */
void link_offsets_select(int total)
{
    if (saved && table_fits(saved, total))
        entries = (uint64_t*)(saved + 1);
}

/* The address of symbol INDEX, or zero if it has to be looked up. */
void *link_offsets_address(int index)
{
    uint64_t entry = entries ? entries[index] : 0;
    uint64_t number = entry >> 32;
    if (!number || number > (uint64_t)n_objects) return 0;
    return (void*)(objects[number-1].base + (uint32_t)entry);
}

static uint64_t encode_address(uintptr_t address)
{
    int i;
    for (i = 0; i < n_objects; i++)
        if (address >= objects[i].start && address < objects[i].end
            && address - objects[i].base <= UINT32_MAX)
            return (uint64_t)(i+1) << 32 | (address - objects[i].base);
    return 0;
}

/* Return a new table for the symbols in NAMES and store its length in words in
 * NWORDS. Return zero if nothing can be recorded. */
uint64_t *link_offsets_collect(struct vector *names, int *nwords)
{
    int i, total = fixnum_value(names->data[0]);
    if (n_objects < 0 || total > MAX_ENTRIES) return 0;
    size_t nbytes = sizeof (struct link_table) + total * sizeof (uint64_t);
    struct link_table *table = checked_malloc(nbytes);
    uint64_t *words = (uint64_t*)(table + 1);
    memset(table, 0, nbytes);
    table->magic = LINK_OFFSETS_MAGIC;
    table->n_entries = total;
    table->n_objects = n_objects;
    cpu_signature(table->cpu);
    for (i = 0; i < n_objects; i++)
        table->objects[i] = objects[i].id;
    for (i = 0; i < total; i++) {
        lispobj item = names->data[2+2*i];
        lispobj name = listp(item) ? CONS(item)->car : item;
        if (simple_base_string_p(name)) {
            void* address = 0;
#ifdef LOAD_LIBM_ON_DEMAND
            /* The next start won't have loaded libm. */
            address = libm_stub(vector_sap(name));
#endif
            if (!address) address = dlsym(RTLD_DEFAULT, vector_sap(name));
            words[i] = encode_address((uintptr_t)address);
        }
    }
    *nwords = nbytes / N_WORD_BYTES;
    return (uint64_t*)table;
}
