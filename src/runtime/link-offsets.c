/* Link a saved core's foreign symbols without looking each one up by name.
 *
 * Saving a core records each symbol as an offset into one of the objects which
 * the runtime had loaded when it started. At the next start the offsets are
 * added to wherever those objects are now. They are only used if the objects
 * and the CPU are the same as when the core was saved, because then dlsym
 * would give the same answers. Otherwise every symbol is looked up as before.
 */
#define _GNU_SOURCE /* for dl_iterate_phdr */
#include <link.h>
#include <stdlib.h>
#include <string.h>
#include <sys/auxv.h>

#include "link-offsets.h"

#define MAX_OBJECTS 16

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

/* The objects loaded when the runtime started. -1 means they can't be used. */
static struct loaded_object objects[MAX_OBJECTS];
static int n_objects = -1;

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
