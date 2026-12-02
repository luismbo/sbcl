/*
 * The x86 Win32 incarnation of arch-dependent OS-dependent routines.
 * See also "win32-os.c".
 */

/*
 * This software is part of the SBCL system. See the README file for
 * more information.
 *
 * This software is derived from the CMUCL system, which was
 * written at Carnegie Mellon University and released into the
 * public domain. The software is in the public domain and is
 * provided with absolutely no warranty. See the COPYING and CREDITS
 * files for more information.
 */

#include <stdio.h>
#include <stddef.h>
#include <sys/param.h>
#include <sys/file.h>
#include <sys/types.h>
#include <unistd.h>
#include <errno.h>

#include "os.h"
#include "arch.h"
#include "globals.h"
#include "interrupt.h"
#include "interr.h"
#include "lispregs.h"
#include "genesis/sbcl.h"

#include <sys/types.h>
#include "runtime.h"
#include <sys/time.h>
#include <sys/stat.h>
#include <unistd.h>
#include "thread.h"             /* dynamic_values_bytes */
#include "align.h"


int arch_os_thread_init(struct thread *thread)
{
#ifndef LISP_FEATURE_OS_THREAD_STACK
    void *cur_stack_end;
    MEMORY_BASIC_INFORMATION stack_memory;

    asm volatile ("mov %%gs:8,%0": "=r" (cur_stack_end));

    /* Can't pull stack start from fs:4 or fs:8 or whatever,
     * because that's only what currently has memory behind
     * it from being used, so do a quick VirtualQuery() and
     * grab the AllocationBase. -AB 2006/11/25
     */

    /* This memset is probably not really necessary but it shuts up a warning
     * about uninitialized memory. Compiler might be confused that stack_memory
     * is both the address being queried, and the address of the result */
    memset(&stack_memory, 0, sizeof(stack_memory));
    if (!VirtualQuery(&stack_memory, &stack_memory, sizeof(stack_memory))) {
        fprintf(stderr, "VirtualQuery: 0x%lx.\n", GetLastError());
        lose("Could not query stack memory information.");
    }

    thread->control_stack_start = stack_memory.AllocationBase;
    thread->control_stack_end = cur_stack_end;
#endif

    extern void win32_set_stack_guarantee(void);
    win32_set_stack_guarantee();

    return 1;
}

/* free any arch/os-specific resources used by thread, which is now
 * defunct.  Not called on live threads
 */

int arch_os_thread_cleanup(struct thread *thread) {
    return 0;
}

sigset_t *os_context_sigmask_addr(os_context_t *context)
{
  return &context->sigmask;
}

void visit_context_registers(void (*proc)(os_context_register_t,void*),
                             os_context_t *context, void* arg)
{
    proc(context->win32_context->Rip, arg);
    proc(context->win32_context->Rax, arg);
    proc(context->win32_context->Rcx, arg);
    proc(context->win32_context->Rdx, arg);
    proc(context->win32_context->Rbx, arg);
    // don't bother with rsp or rbp
    proc(context->win32_context->Rsi, arg);
    proc(context->win32_context->Rdi, arg);
    proc(context->win32_context->R8,  arg);
    proc(context->win32_context->R9,  arg);
    proc(context->win32_context->R10, arg);
    proc(context->win32_context->R11, arg);
    proc(context->win32_context->R12, arg);
    proc(context->win32_context->R13, arg);
    proc(context->win32_context->R14, arg);
    proc(context->win32_context->R15, arg);
}

os_context_register_t *
os_context_register_addr(os_context_t *context, int offset)
{
    static const size_t offsets[16] = {
        offsetof(CONTEXT,Rax),
        offsetof(CONTEXT,Rcx),
        offsetof(CONTEXT,Rdx),
        offsetof(CONTEXT,Rbx),
        offsetof(CONTEXT,Rsp),
        offsetof(CONTEXT,Rbp),
        offsetof(CONTEXT,Rsi),
        offsetof(CONTEXT,Rdi),
        offsetof(CONTEXT,R8),
        offsetof(CONTEXT,R9),
        offsetof(CONTEXT,R10),
        offsetof(CONTEXT,R11),
        offsetof(CONTEXT,R12),
        offsetof(CONTEXT,R13),
        offsetof(CONTEXT,R14),
        offsetof(CONTEXT,R15),
    };
    return (void*)
       ((offset >= 0 && offset < 16) ?
        ((char*)(context->win32_context)) + offsets[offset] : 0);
}

os_context_register_t *
os_context_sp_addr(os_context_t *context)
{
    return (void*)&context->win32_context->Rsp; /* REG_UESP */
}

os_context_register_t *
os_context_fp_addr(os_context_t *context)
{
    return (void*)&context->win32_context->Rbp; /* REG_EBP */
}

unsigned long
os_context_fp_control(os_context_t *context)
{
    return ((((context->win32_context->FloatSave.ControlWord) & 0xffff) ^ 0x3f) |
            (((context->win32_context->FloatSave.StatusWord) & 0xffff) << 16));
}

void
os_restore_fp_control(os_context_t *context)
{
    asm ("fldcw %0" : : "m" (context->win32_context->FloatSave.ControlWord));
}

os_context_register_t *
os_context_float_register_addr(os_context_t *context, int offset)
{
    return (os_context_register_t*)&context->win32_context->FloatSave.XmmRegisters[offset];
}

void
os_flush_icache(os_vm_address_t address, os_vm_size_t length)
{
}

/* Stack walking
 *
 * Windows code is routinely compiled without frame pointers, so foreign
 * frames are walked with RtlVirtualUnwind(). Lisp frames always have frame
 * pointers, and so does call_into_lisp(). These are the transitions that
 * need care:
 *
 *  Lisp -> C: through the SEH trampoline (see set_up_win64_seh_thunk()),
 *    which keeps the Lisp return address in R15 while C runs. R15 is
 *    nonvolatile, so RtlVirtualUnwind() restores it as it walks out of C.
 *
 *  C -> Lisp: through call_into_lisp(), whose frame lies just past the
 *    outermost Lisp frame. It saves the caller's R15 just below its frame
 *    pointer.
 *
 *  C -> alien callback: the callback's wrapper (see
 *    ALIEN-CALLBACK-ASSEMBLER-WRAPPER) calls callback_wrapper_trampoline()
 *    after reserving stack space that we can only learn by finding the
 *    ADD RSP, n that ends it.
 *
 * Nothing here may take locks or allocate: the profiler walks the stacks of
 * suspended threads, which could be holding the locks. */

extern char *win64_seh_trampoline;
extern bool win32_lisp_code_p(uword_t pc);
extern lispobj callback_wrapper_trampoline(lispobj, lispobj, lispobj);

/// Whether the word at 'addr' lies in 'thread's stack.
static inline bool stack_word_p(struct thread* thread, uword_t addr)
{
    return addr >= (uword_t)thread->control_stack_start
        && addr + N_WORD_BYTES <= (uword_t)thread->control_stack_end
        && (addr & (N_WORD_BYTES-1)) == 0;
}

/// Return how many bytes the alien callback wrapper whose call to
/// callback_wrapper_trampoline() returns to 'pc' pops right before it
/// returns, or -1 if 'pc' doesn't look like such a return address.
static int callback_wrapper_frame_size(uword_t pc)
{
    unsigned char* p = (unsigned char*)pc;
    if (!win32_lisp_code_p(pc) || p[0] != 0xC9) // LEAVE
        return -1;
    // Then the result is loaded, which takes few instructions
    // unless a struct is copied.
    for (int i = 1; i < 4096; i++) {
        if (p[i] == 0x48 && p[i+1] == 0x83 && p[i+2] == 0xC4 && p[i+4] == 0xC3)
            return p[i+3];                                 // ADD RSP, imm8; RET
        if (p[i] == 0x48 && p[i+1] == 0x81 && p[i+2] == 0xC4 && p[i+7] == 0xC3)
            return (int32_t)UNALIGNED_LOAD32(p+i+3);       // ADD RSP, imm32; RET
    }
    return -1;
}

/// If 'frame' is in the SEH trampoline, make it its Lisp caller's frame
/// instead. Return false if that can't be done.
static bool skip_seh_trampoline(struct thread* thread, struct win64_frame* frame)
{
    uword_t offset = frame->pc - (uword_t)win64_seh_trampoline;
    if (!win64_seh_trampoline || offset >= 8)
        return 1;
    // At offset 0 (POP R15) and 6 (RET) the return address is on
    // the stack rather than in R15.
    if (offset == 0 || offset >= 6) {
        if (!stack_word_p(thread, frame->sp)) return 0;
        frame->pc = *(uword_t*)frame->sp;
        frame->sp += N_WORD_BYTES;
    } else {
        frame->pc = frame->r15;
    }
    frame->flags = 0;
    return 1;
}

/// Start walking the stack of a thread whose registers are in 'context'.
void win64_frame_from_context(struct thread* thread, CONTEXT* context,
                              struct win64_frame* frame)
{
    frame->pc = context->Rip;
    frame->sp = context->Rsp;
    frame->fp = context->Rbp;
    frame->r15 = context->R15;
    frame->flags = 0;
    if (!skip_seh_trampoline(thread, frame))
        frame->pc = 0;
}

/// Replace 'frame' with its caller's frame. Return false if there is
/// none, or if it can't be found.
int win64_frame_caller(struct thread* thread, struct win64_frame* frame)
{
    uword_t pc = frame->pc, sp = frame->sp;
    bool lisp = win32_lisp_code_p(pc);

    if (!pc || (pc >= (uword_t)thread->control_stack_start
                && pc < (uword_t)thread->control_stack_end))
        return 0;
    if (frame->flags & WIN64_FRAME_AFTER_CALLBACK) {
        int size = callback_wrapper_frame_size(pc);
        uword_t* fp = (uword_t*)frame->fp;
        uword_t* ra = (uword_t*)((char*)fp + N_WORD_BYTES + size);
        if (size < 0 || (uword_t)fp < sp
            || !stack_word_p(thread, (uword_t)fp)
            || !stack_word_p(thread, (uword_t)ra))
            return 0;
        frame->pc = *ra;
        frame->sp = (uword_t)(ra + 1);
        frame->fp = *fp;
        frame->flags = 0;
    } else if (lisp || (frame->flags & WIN64_FRAME_AFTER_LISP)) {
        // A Lisp frame, or the call_into_lisp() frame that called one
        uword_t* fp = (uword_t*)frame->fp;
        if ((uword_t)fp < sp
            || !stack_word_p(thread, (uword_t)(fp - 1))
            || !stack_word_p(thread, (uword_t)(fp + 1)))
            return 0;
        if (!lisp)
            frame->r15 = fp[-1]; // saved by call_into_lisp()
        frame->pc = fp[1];
        frame->sp = (uword_t)(fp + 2);
        frame->fp = fp[0];
        frame->flags = lisp ? WIN64_FRAME_AFTER_LISP : 0;
    } else {
        DWORD64 image_base;
        PRUNTIME_FUNCTION fn = RtlLookupFunctionEntry(pc, &image_base, NULL);
        if (fn) {
            CONTEXT context;
            PVOID handler_data;
            DWORD64 establisher_frame;
            memset(&context, 0, sizeof context);
            context.Rip = pc;
            context.Rsp = sp;
            context.Rbp = frame->fp;
            context.R15 = frame->r15;
            RtlVirtualUnwind(UNW_FLAG_NHANDLER, image_base, pc, fn, &context,
                             &handler_data, &establisher_frame, NULL);
            frame->pc = context.Rip;
            frame->sp = context.Rsp;
            frame->fp = context.Rbp;
            frame->r15 = context.R15;
            frame->flags = image_base + fn->BeginAddress == (uword_t)callback_wrapper_trampoline
                ? WIN64_FRAME_AFTER_CALLBACK : 0;
        } else {
            // A leaf function, which leaves RSP alone
            if (!stack_word_p(thread, sp)) return 0;
            frame->pc = *(uword_t*)sp;
            frame->sp = sp + N_WORD_BYTES;
            frame->flags = 0;
        }
    }
    // Each frame must be further up the stack than the last
    if (frame->sp <= sp || frame->sp > (uword_t)thread->control_stack_end)
        return 0;
    return frame->pc && skip_seh_trampoline(thread, frame);
}
