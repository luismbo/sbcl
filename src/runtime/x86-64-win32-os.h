#ifndef _X86_64_WIN32_OS_H
#define _X86_64_WIN32_OS_H

typedef struct os_context_t {
  CONTEXT* win32_context;
  sigset_t sigmask;
} os_context_t;

typedef intptr_t os_context_register_t;

static inline DWORD NT_GetLastError() {
    return GetLastError();
}

unsigned long os_context_fp_control(os_context_t *context);
void os_restore_fp_control(os_context_t *context);
os_context_register_t * os_context_fp_addr(os_context_t *context);

#define OS_CONTEXT_PC(context) context->win32_context->Rip

/* A frame being walked by win64_unwind(): its PC, and the values of the
 * integer registers in it, numbered as Windows numbers them, which is also
 * the order of CONTEXT's Rax to R15. Bit N of 'known' says whether regs[N]
 * is known: nonvolatile registers are known unless the code that ran since
 * they were last saved does not preserve them, as Lisp code does not. RSP
 * is always known. Lisp mirrors this in debug-int.lisp. */
struct win64_frame {
    uword_t pc;
    uword_t flags;              /* WIN64_FRAME_* */
    uword_t known;
    uword_t regs[16];
};
#define WIN64_FRAME_AFTER_LISP 1     /* reached from a Lisp frame */
#define WIN64_FRAME_AFTER_CALLBACK 2 /* returned to by callback_wrapper_trampoline() */

#define WIN64_RBX 3
#define WIN64_RSP 4
#define WIN64_RBP 5
#define WIN64_RSI 6
#define WIN64_RDI 7
#define WIN64_R12 12
#define WIN64_R13 13
#define WIN64_R14 14
#define WIN64_R15 15

/* The stack that a walk reads: a thread's stack, from 'start' to 'end',
 * or, if 'copy' is not null, a copy of its part from 'copy_start' on, in
 * a buffer of 'copy_size' bytes. The profiler walks a copy so that it need
 * not keep the thread suspended while it does: see sb_sprof_sample_thread(). */
struct win64_stack {
    uword_t start, end;
    uword_t copy_start;
    char *copy;
    uword_t copy_size;
};

struct thread;
void win64_stack_of_thread(struct thread *, struct win64_stack *);
void win64_frame_from_context(struct win64_stack *, CONTEXT *, struct win64_frame *);
int win64_unwind(struct win64_stack *, struct win64_frame *);
int win64_frame_caller(struct thread *, struct win64_frame *);

#endif /* _X86_64_WIN32_OS_H */
