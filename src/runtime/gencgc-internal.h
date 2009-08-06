/*
 * Generational Conservative Garbage Collector for SBCL x86
 *
 * inline functions that gc-common.c needs sight of
 */


/*
 * This software is part of the SBCL system. See the README file for
 * more information.
 *
 * This software is derived from the CMU CL system, which was
 * written at Carnegie Mellon University and released into the
 * public domain. The software is in the public domain and is
 * provided with absolutely no warranty. See the COPYING and CREDITS
 * files for more information.
 */

#ifndef _GENCGC_INTERNAL_H_
#define _GENCGC_INTERNAL_H_

#include <limits.h>
#include "gc.h"
#include "gencgc-alloc-region.h"
#include "genesis/code.h"

void gc_free_heap(void);
inline page_index_t find_page_index(void *);
inline void *page_address(page_index_t);
int gencgc_handle_wp_violation(void *);


#include "gencgc-alloc-region.h"
//extern pthread_mutex_t allocation_lock;

#ifdef LISP_FEATURE_PARALLEL_GC
// tmp
//extern __thread int gc_thread_id;
extern boolean in_parallel_gc;

struct gc_tls {
    int id;
    struct alloc_region boxed_region;
    struct alloc_region unboxed_region;
    // long bytes_copied
    // enum phase?
#if PROF_TRANS_LOCK_SPINS
    unsigned long trans_lock_spins;
#endif
};

extern __thread struct gc_tls *gc_tls;
#endif

/* Note that this structure is also used from Lisp-side in
 * src/code/room.lisp, and the Lisp-side structure layout is currently
 * not groveled from C code but hardcoded. Any changes to the
 * structure layout need to be also made there.
 *
 * FIXME: We should probably just define this structure in Lisp, and
 * output the C version in genesis. -- JES, 2006-12-30.
 */
struct page {
    /* This is the offset from the start of the page to the start of
     * the alloc_region which contains/contained it.
     */
    unsigned long region_start_offset;

    /* the number of bytes of this page that are used. This may be less
     * than the actual bytes used for pages within the current
     * allocation regions. It should be 0 for all unallocated pages (not
     * hard to achieve).
     */
#if PAGE_BYTES > USHRT_MAX
    unsigned int bytes_used;
#else
    unsigned short bytes_used;
#endif

    unsigned
        /* This is set when the page is write-protected. This should
         * always reflect the actual write_protect status of a page.
         * (If the page is written into, we catch the exception, make
         * the page writable, and clear this flag.) */
        write_protected :1,
        /* This flag is set when the above write_protected flag is
         * cleared by the SIGBUS handler (or SIGSEGV handler, for some
         * OSes). This is useful for re-scavenging pages that are
         * written during a GC. */
        write_protected_cleared :1,
        /*  000 free
         *  10? boxed data
         *  11? boxed code
         *  01? unboxed data
         *  ??1 open region
         *
         * If the page is free the following slots are invalid, except
         * for the bytes_used which must be zero. */
        allocated :3,
        /* If this page should not be moved during a GC then this flag
         * is set. It's only valid during a GC for allocated pages. */
        dont_move :1,
        /* If the page is part of a large object then this flag is
         * set. No other objects should be allocated to these pages.
         * This is only valid when the page is allocated. */
        large_object :1,
        /* True if the page is known to contain only zeroes. */
        need_to_zero :1;

    /* the generation that this page belongs to. This should be valid
     * for all pages that may have objects allocated, even current
     * allocation region pages - this allows the space of an object to
     * be easily determined. */
    generation_index_t gen;
};


/* values for the page.allocated field */


extern page_index_t page_table_pages;
extern struct page *page_table;


/* forward declarations */

void sniff_code_object(struct code *code, unsigned long displacement);
void gencgc_apply_code_fixups(struct code *old_code, struct code *new_code);

long update_dynamic_space_free_pointer(void);
void gc_alloc_update_page_tables(int page_type_flag, struct alloc_region *alloc_region);
void gc_alloc_update_all_page_tables(void);
void gc_set_region_empty(struct alloc_region *region);

/*
 * predicates
 */

static inline boolean
space_matches_p(lispobj obj, generation_index_t space)
{
    if (obj >= DYNAMIC_SPACE_START) {
        page_index_t page_index=((pointer_sized_uint_t)obj
                                 - DYNAMIC_SPACE_START) / PAGE_BYTES;
        return ((page_index < page_table_pages) &&
                (page_table[page_index].gen == space));
    } else {
        return 0;
    }
}

static inline boolean
from_space_p(lispobj obj)
{
    return space_matches_p(obj,from_space);
}

static inline boolean
new_space_p(lispobj obj)
{
    return space_matches_p(obj,new_space);
}

extern page_index_t last_free_page;
extern boolean gencgc_partial_pickup;

/* GENCGC's forwarding pointers are two words wide. The first word
 * contains the magic value defined below and the second word contains
 * the actual pointer to newspace. */
#define FORWARDING_POINTER_MAGIC 1

#ifdef LISP_FEATURE_PARALLEL_GC
static inline lispobj
xchg(lispobj *dest, lispobj value)
{
    lispobj old;
    __asm__ __volatile__
        ("xchg %0,(%1)"
         : "=r" (old)
         : "r" (dest), "0" (value)
         : "memory");
    return old;
}

#define TRANS_LOCK_MAGIC 2

#if TRANS_LOCK_MAGIC == FORWARDING_POINTER_MAGIC
#error "TRANS_LOCK_MAGIC and FORWARDING_POINTER_MAGIC mustn't coincide."
#endif

#define PROF_TRANS_LOCK_SPINS 0

#if PROF_TRANS_LOCK_SPINS
extern unsigned long trans_lock_spins;
#endif

static inline lispobj
gc_spin_lock(lispobj *ptr)
{
    lispobj header;

spin:
    header = xchg(ptr, TRANS_LOCK_MAGIC);
    if (header == TRANS_LOCK_MAGIC) {
#if PROF_TRANS_LOCK_SPINS
        trans_lock_spins++;
#endif
        goto spin;
    }
    return header;
}

static inline void
gc_spin_unlock(lispobj *ptr, lispobj header)
{
    COMPILER_BARRIER;
    *ptr = header;
}

static inline boolean
main_gc_thread_p()
{
    return gc_tls->id == 0;
}

#define pgc_barrier_wait(barrier)                                       \
    {                                                                   \
        int ret = pthread_barrier_wait(barrier);                        \
        if (ret != 0 && ret != PTHREAD_BARRIER_SERIAL_THREAD) {         \
            fprintf(stderr, "pthread_barrier_wait error: %s\n",         \
                    strerror(ret));                                     \
            gc_abort();                                                 \
        }                                                               \
    }

#define pgc_barrier_then_serially_until_barrier(tag)        \
    {                                                       \
        pgc_barrier_wait(&gc_barrier);                      \
        pgc_serially_until_barrier(tag);                    \
    }

#define pgc_serially_until_barrier(tag)        \
    {                                          \
        if (!main_gc_thread_p())               \
            goto pgc_barrier_##tag;            \
    }

#define pgc_barrier(tag)                        \
    {                                           \
    pgc_barrier_##tag:                          \
        pgc_barrier_wait(&gc_barrier);          \
    }

#define pgc_return_unless_main_thread() { if (!main_gc_thread_p()) return; }

#else
#define pgc_barrier_then_serially_until_barrier(tag)
#define pgc_serially_until_barrier(tag)
#define pgc_barrier(tag)
#define pgc_return_unless_main_thread()
#endif /* LISP_FEATURE_PARALLEL_GC */
#endif
