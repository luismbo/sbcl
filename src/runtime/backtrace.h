#if !defined(_INCLUDE_BACKTRACE_H_)
#define _INCLUDE_BACKTRACE_H_

#include "thread.h"

static inline int
altstack_pointer_p(struct thread __attribute__((unused)) *thread,
                   void __attribute__((unused)) *p)
{
#ifndef LISP_FEATURE_WIN32
    // FIXME: shouldn't this be testing '>=' start and '<' end ?
    //        i.e. Was it only right because the calculations themselves were wrong ?
    return (p > calc_altstack_base(thread) && p <= calc_altstack_end(thread));
#else
    /* Win32 doesn't do altstack */
    return 0;
#endif
}

static inline int
thread_stack_pointer_p(struct thread *thread, void *p)
{
    /* we are using sizeof(long) here, because that is the right value on both
     * x86 and x86-64.  (But note that false positives would not cause much harm
     * given the heuristical nature of x86_call_context.) */
    uword_t stack_alignment = sizeof(void*);
    void *stack_start;

#ifdef LISP_FEATURE_WIN32
    stack_start = (void *) thread->control_stack_start;
#else
    if (altstack_pointer_p(thread, p))
        return 1;

    if (altstack_pointer_p(thread, &p)) {
        stack_start = (void *) thread->control_stack_start;
    } else {
        // FIXME: this isn't right, because `thread' is not the current thread.

        /* Use the current frame address, since there should be no
         * relevant frames below. */
        stack_start = &p;
    }
#endif
    return p >= stack_start
        && p < (void *) thread->control_stack_end
        && (((uword_t) p) & (stack_alignment-1)) == 0;
}

static inline int
thread_ra_pointer_p(struct thread *thread, void *ra)
{
    /* the check against 4096 is still a mystery to everyone interviewed about
     * it, but recent changes to sb-sprof seem to suggest that such values
     * do occur sometimes. */
    return ((uword_t) ra) > 4096 && !thread_stack_pointer_p(thread, ra);
}

#endif /* _INCLUDE_BACKTRACE_H_ */
