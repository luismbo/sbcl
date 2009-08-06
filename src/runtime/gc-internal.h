/*
 * garbage collection - shared definitions for modules "inside" the GC system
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

#ifndef _GC_INTERNAL_H_
#define _GC_INTERNAL_H_

#ifdef LISP_FEATURE_GENCGC
#include "gencgc-internal.h"
#else
#include "cheneygc-internal.h"
#endif

#ifdef LISP_FEATURE_PARALLEL_GC
#include "thread.h"

enum {
    PAGE_TABLE,
    SCAVENGE,
    ALLOCATION,
    STEAL_BLOCKS,
    LARGE_COPY_LOCK,
    NEW_AREAS,
    TRANS_LUTEX,
    WEAK_PTRS,
    WEAK_HASH_TABLES,
    EQ_HASH_TABLES,
    COPY_UNBOXED,
    N_LOCKS
};

extern pthread_mutex_t hammer_locks[N_LOCKS];

#define LOCK(x) gc_lose_unless(0 == pthread_mutex_lock(&hammer_locks[x]))
#define UNLOCK(x) gc_lose_unless(0 == pthread_mutex_unlock(&hammer_locks[x]))
#else
#define LOCK(x)
#define UNLOCK(x)
#endif

#include <genesis/simple-fun.h>

/* disabling gc assertions made no discernable difference to GC speed,
 * last I tried it - dan 2003.12.21 */
#define GC_ASSERTIONS 1
#if GC_ASSERTIONS
# define gc_assert(ex)                                                 \
do {                                                                   \
    if (!(ex)) gc_abort();                                             \
} while (0)
# define gc_assert_verbose(ex, fmt, ...)                               \
do {                                                                   \
    if (!(ex)) {                                                       \
        fprintf(stderr, fmt, ## __VA_ARGS__);                          \
        gc_abort();                                                    \
    }                                                                  \
} while (0)
#else
# define gc_assert(ex)
# define gc_assert_verbose(ex, fmt, ...)
#endif

#define gc_lose_unless(ex) do { if (!(ex)) gc_abort(); } while (0)

#define gc_abort()                                                     \
  lose("GC invariant lost, file \"%s\", line %d\n", __FILE__, __LINE__)

#define CEILING(x,y) (((x) + ((y) - 1)) & (~((y) - 1)))

#define GC_ERRORCHECK_MUTEXES 1
#if GC_ERRORCHECK_MUTEXES && defined(LISP_FEATURE_PARALLEL_GC)
#define gc_assert_mutex_is_held(mutex)                                  \
    { if (gc_active_p) gc_assert(pthread_mutex_lock(mutex) == EDEADLK); }
#else
#define gc_assert_mutex_is_held(mutex)
#endif

extern pthread_mutex_t free_pages_lock;

#if defined(LISP_FEATURE_SB_THREAD) || defined(LISP_FEATURE_PARALLEL_GC)
#define MUTEX_LOCK_AUX(lock)                                            \
    {                                                                   \
        int ret = pthread_mutex_lock(lock);                             \
        if (ret != 0) {                                                 \
            fprintf(stderr, "Error locking mutex: %s\n", strerror(ret)); \
            gc_abort();                                                 \
        }                                                               \
    }
#define MUTEX_UNLOCK_AUX(lock)                                          \
    {                                                                   \
        int ret = pthread_mutex_unlock(lock);                           \
        if (ret != 0) {                                                 \
            fprintf(stderr, "Error unlocking mutex: %s\n", strerror(ret)); \
            gc_abort();                                                 \
        }                                                               \
    }
#endif

/* pgc_mutex_lock() only locks if the parallel GC is enabled,
 * sb_thread_mutex_lock() only locks if threads are enabled and
 * gc_mutex_lock() locks only during GC if the parallel GC is enabled
 * but threads aren't. FIXME: clarify. */

#ifdef LISP_FEATURE_PARALLEL_GC
#define pgc_mutex_lock(lock) MUTEX_LOCK_AUX(lock)
#define pgc_mutex_unlock(lock) MUTEX_UNLOCK_AUX(lock)
#else
#define pgc_mutex_lock(lock)
#define pgc_mutex_unlock(lock)
#endif

#ifdef LISP_FEATURE_SB_THREAD
#define sb_thread_mutex_lock(lock) MUTEX_LOCK_AUX(lock)
#define sb_thread_mutex_unlock(lock) MUTEX_UNLOCK_AUX(lock)
#else
#define sb_thread_mutex_lock(lock)
#define sb_thread_mutex_unlock(lock)
#endif

#if defined(LISP_FEATURE_PARALLEL_GC) && !defined(LISP_FEATURE_SB_THREAD)
#define sb_thread_or_pgc_mutex_lock(lock)       \
    { if (gc_active_p) MUTEX_LOCK_AUX(lock) }
#define sb_thread_or_pgc_mutex_unlock(lock)     \
    { if (gc_active_p) MUTEX_UNLOCK_AUX(lock) }
#elif defined(LISP_FEATURE_PARALLEL_GC)
#define sb_thread_or_pgc_mutex_lock(lock) MUTEX_LOCK_AUX(lock)
#define sb_thread_or_pgc_mutex_unlock(lock) MUTEX_UNLOCK_AUX(lock)
#else
#define sb_thread_or_pgc_mutex_lock(lock) sb_thread_mutex_lock(lock)
#define sb_thread_or_pgc_mutex_unlock(lock) sb_thread_mutex_unlock(lock)
#endif

static inline unsigned long
NWORDS(unsigned long x, unsigned long n_bits)
{
    /* A good compiler should be able to constant-fold this whole thing,
       even with the conditional. */
    if(n_bits <= N_WORD_BITS) {
        unsigned long elements_per_word = N_WORD_BITS/n_bits;

        return CEILING(x, elements_per_word)/elements_per_word;
    }
    else {
        /* FIXME: should have some sort of assertion that N_WORD_BITS
           evenly divides n_bits */
        return x * (n_bits/N_WORD_BITS);
    }
}

/* FIXME: Shouldn't this be defined in sbcl.h? */

#if defined(LISP_FEATURE_SPARC)
#define FUN_RAW_ADDR_OFFSET 0
#else
#define FUN_RAW_ADDR_OFFSET (offsetof(struct simple_fun, code) - FUN_POINTER_LOWTAG)
#endif

/* values for the *_alloc_* parameters */
#define FREE_PAGE_FLAG 0
#define BOXED_PAGE_FLAG 1
#define UNBOXED_PAGE_FLAG 2
#define OPEN_REGION_PAGE_FLAG 4
#define CODE_PAGE_FLAG        (BOXED_PAGE_FLAG|UNBOXED_PAGE_FLAG)

#define ALLOC_BOXED 0
#define ALLOC_UNBOXED 1
#define ALLOC_QUICK 1

#ifdef LISP_FEATURE_GENCGC
void *gc_alloc_with_region(long nbytes, int page_type_flag,
                           struct alloc_region *my_region, int quick_p);

static inline void *
gc_general_alloc(long nbytes, int page_type_flag, int quick_p)
{
    struct alloc_region *my_region;

    if (UNBOXED_PAGE_FLAG == page_type_flag) {
#ifdef LISP_FEATURE_PARALLEL_GC
        my_region = &gc_tls->unboxed_region;
#else
        my_region = &unboxed_region;
#endif
    } else if (BOXED_PAGE_FLAG & page_type_flag) {
#ifdef LISP_FEATURE_PARALLEL_GC
        my_region = &gc_tls->boxed_region;
#else
        my_region = &boxed_region;
#endif
    } else {
        lose("bad page type flag: %d", page_type_flag);
    }

    return gc_alloc_with_region(nbytes, page_type_flag, my_region, quick_p);
}
#else
extern void *gc_general_alloc(long nbytes, int page_type_flag, int quick_p);
#endif

/*
 * A few utilities around gc_general_copy_object.
 */

lispobj gc_general_copy_object(lispobj object, lispobj header, long nwords,
                               int page_type_flag);

static inline lispobj
copy_object(lispobj object, lispobj header, long nwords)
{
    //FSHOW((stderr, "/copy_object(%lx, %ld)\n", object, nwords));
    return gc_general_copy_object(object, header, nwords, BOXED_PAGE_FLAG);
}

static inline lispobj
copy_unboxed_object(lispobj object, lispobj header, long nwords)
{
    return gc_general_copy_object(object, header, nwords, UNBOXED_PAGE_FLAG);
}

static inline lispobj
copy_code_object(lispobj object, lispobj header, long nwords)
{
    return gc_general_copy_object(object, header, nwords, CODE_PAGE_FLAG);
}

extern long (*scavtab[256])(lispobj *where, lispobj object);
extern lispobj (*transother[256])(lispobj object, lispobj header);
extern long (*sizetab[256])(lispobj *where);

extern struct weak_pointer *weak_pointers; /* in gc-common.c */
extern struct hash_table *weak_hash_tables; /* in gc-common.c */

extern void scavenge(lispobj *start, long n_words);
extern void scavenge_interrupt_contexts(void);
extern void scav_weak_hash_tables(void);
extern void scan_weak_hash_tables(void);
extern void scan_weak_pointers(void);

#ifdef LISP_FEATURE_PARALLEL_GC
extern struct hash_table *eq_hash_tables;
void scav_eq_hash_tables(void);
#endif

lispobj copy_large_object(lispobj object, lispobj header, long nwords);
lispobj copy_large_unboxed_object(lispobj object, lispobj header, long nwords);

lispobj *search_read_only_space(void *pointer);
lispobj *search_static_space(void *pointer);
lispobj *search_dynamic_space(void *pointer);

lispobj *gc_search_space(lispobj *start, size_t words, lispobj *pointer);

extern void scrub_control_stack();

#include "fixnump.h"

#if N_WORD_BITS == 32
# define SIMPLE_ARRAY_WORD_WIDETAG SIMPLE_ARRAY_UNSIGNED_BYTE_32_WIDETAG
#elif N_WORD_BITS == 64
# define SIMPLE_ARRAY_WORD_WIDETAG SIMPLE_ARRAY_UNSIGNED_BYTE_64_WIDETAG
#endif

#endif /* _GC_INTERNAL_H_ */
