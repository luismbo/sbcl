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

/* A frame being walked by win64_frame_caller(). Lisp mirrors this in
 * debug-int.lisp. */
struct win64_frame {
    uword_t pc, sp, fp, r15;
    uword_t flags;              /* WIN64_FRAME_* */
};
#define WIN64_FRAME_AFTER_LISP 1     /* reached from a Lisp frame */
#define WIN64_FRAME_AFTER_CALLBACK 2 /* returned to by callback_wrapper_trampoline() */

struct thread;
void win64_frame_from_context(struct thread *, CONTEXT *, struct win64_frame *);
int win64_frame_caller(struct thread *, struct win64_frame *);

#endif /* _X86_64_WIN32_OS_H */
