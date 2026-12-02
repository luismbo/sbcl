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
 *    outermost Lisp frame. Lisp code doesn't preserve C's nonvolatile
 *    registers, so call_into_lisp() saves them below its frame pointer,
 *    except RSI and RDI.
 *
 *  C -> alien callback: the callback's wrapper (see
 *    ALIEN-CALLBACK-ASSEMBLER-WRAPPER) calls callback_wrapper_trampoline()
 *    after reserving stack space that we can only learn by finding the
 *    ADD RSP, n that ends it.
 *
 * RtlVirtualUnwind() needs the value of the register that a function
 * addresses its frame with, if it has one. Once that's not known, as it
 * can't be when walking up from a Lisp frame that the debugger found, the
 * walk stops.
 *
 * RtlLookupFunctionEntry() may take a lock in ntdll, so a thread must not
 * be suspended while its stack is walked. The profiler walks a copy of it
 * instead: see sb_sprof_sample_thread(). */

extern char *win64_seh_trampoline;
extern bool win32_lisp_code_p(uword_t pc);
extern lispobj callback_wrapper_trampoline(lispobj, lispobj, lispobj);

#define REG_BIT(reg) ((uword_t)1 << (reg))
_Static_assert(offsetof(CONTEXT, R15) - offsetof(CONTEXT, Rax) == 15 * sizeof (DWORD64),
               "struct win64_frame's regs mirror CONTEXT's");

void win64_stack_of_thread(struct thread* thread, struct win64_stack* stack)
{
    stack->start = (uword_t)thread->control_stack_start;
    stack->end = (uword_t)thread->control_stack_end;
    stack->copy_start = stack->start;
    stack->copy = NULL;
    stack->copy_size = 0;
}

/// Whether the word at 'addr' lies in the part of 'stack' that can be read.
static inline bool stack_word_p(struct win64_stack* stack, uword_t addr)
{
    return addr >= stack->copy_start
        && addr + N_WORD_BYTES <= stack->end
        && (addr & (N_WORD_BYTES-1)) == 0;
}

/// Store into 'word' the word at 'addr' of 'stack'. Return false if it
/// can't be read.
static bool read_stack_word(struct win64_stack* stack, uword_t addr, uword_t* word)
{
    if (!stack_word_p(stack, addr)) return 0;
    if (stack->copy)
        addr = addr - stack->copy_start + (uword_t)stack->copy;
    *word = *(uword_t*)addr;
    return 1;
}

/// Make the registers in 'regs' that point into the copied part of 'stack'
/// point into the copy, if 'to_copy', or back again if not. Back from
/// anywhere in its buffer, since a bogus frame could take RSP past the end
/// of the stack, as the caller must then find.
static void translate_registers(struct win64_stack* stack, DWORD64* regs, bool to_copy)
{
    if (!stack->copy) return;
    uword_t size = to_copy ? stack->end - stack->copy_start : stack->copy_size;
    uword_t from = to_copy ? stack->copy_start : (uword_t)stack->copy;
    uword_t to = to_copy ? (uword_t)stack->copy : stack->copy_start;
    for (int i = 0; i < 16; i++)
        if (regs[i] >= from && regs[i] - from < size)
            regs[i] = regs[i] - from + to;
}

/// Return the register that the function described by 'fn' addresses its
/// frame with, or 0 if it has none.
static int frame_register(DWORD64 image_base, PRUNTIME_FUNCTION fn)
{
    // Follow chained unwind data, as RtlVirtualUnwind() does. Each is an
    // UNWIND_INFO: see win32-os.c.
    for (int i = 0; i < 32; i++) {
        unsigned char* info = (unsigned char*)(image_base + fn->UnwindData);
        int reg = info[3] & 0x0F;
        if (reg || !((info[0] >> 3) & UNW_FLAG_CHAININFO))
            return reg;
        // The chained RUNTIME_FUNCTION follows the unwind codes, of which
        // there are an even number.
        int n_codes = info[2];
        fn = (PRUNTIME_FUNCTION)(info + 4 + ((n_codes + 1) & ~1) * 2);
    }
    return 0;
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
static bool skip_seh_trampoline(struct win64_stack* stack, struct win64_frame* frame)
{
    uword_t offset = frame->pc - (uword_t)win64_seh_trampoline;
    if (!win64_seh_trampoline || offset >= 8)
        return 1;
    // At offset 0 (POP R15) and 6 (RET) the return address is on
    // the stack rather than in R15.
    if (offset == 0 || offset >= 6) {
        if (!read_stack_word(stack, frame->regs[WIN64_RSP], &frame->pc)) return 0;
        frame->regs[WIN64_RSP] += N_WORD_BYTES;
    } else {
        if (!(frame->known & REG_BIT(WIN64_R15))) return 0;
        frame->pc = frame->regs[WIN64_R15];
    }
    frame->flags = 0;
    return 1;
}

/// Start walking 'stack' from the registers in 'context'.
void win64_frame_from_context(struct win64_stack* stack, CONTEXT* context,
                              struct win64_frame* frame)
{
    frame->pc = context->Rip;
    memcpy(frame->regs, &context->Rax, sizeof frame->regs);
    frame->known = ~(uword_t)0;
    frame->flags = 0;
    if (!skip_seh_trampoline(stack, frame))
        frame->pc = 0;
}

/// Replace 'frame' with its caller's frame. Return false if there is
/// none, or if it can't be found.
int win64_unwind(struct win64_stack* stack, struct win64_frame* frame)
{
    uword_t pc = frame->pc, sp = frame->regs[WIN64_RSP];
    bool lisp = win32_lisp_code_p(pc);

    if (!pc || (pc >= stack->start && pc < stack->end))
        return 0;
    if (frame->flags & WIN64_FRAME_AFTER_CALLBACK) {
        // The wrapper preserves nonvolatile registers, as C code must,
        // since it's called from C.
        int size = callback_wrapper_frame_size(pc);
        uword_t fp = frame->regs[WIN64_RBP];
        uword_t ra = fp + N_WORD_BYTES + size;
        uword_t saved_fp;
        if (size < 0 || fp < sp
            || !read_stack_word(stack, fp, &saved_fp)
            || !read_stack_word(stack, ra, &frame->pc))
            return 0;
        frame->regs[WIN64_RSP] = ra + N_WORD_BYTES;
        frame->regs[WIN64_RBP] = saved_fp;
        frame->flags = 0;
    } else if (lisp || (frame->flags & WIN64_FRAME_AFTER_LISP)) {
        // A Lisp frame, or the call_into_lisp() frame that called one
        uword_t fp = frame->regs[WIN64_RBP];
        uword_t saved_fp;
        if (fp < sp
            || !read_stack_word(stack, fp, &saved_fp)
            || !read_stack_word(stack, fp + N_WORD_BYTES, &frame->pc))
            return 0;
        if (lisp) {
            frame->known = REG_BIT(WIN64_RSP) | REG_BIT(WIN64_RBP);
        } else {
            // Saved in this order by call_into_lisp(), below where RBP points
            static const int saved[] = {WIN64_R15, WIN64_RBX, WIN64_R12,
                                        WIN64_R13, WIN64_R14};
            for (int i = 0; i < 5; i++)
                if (!read_stack_word(stack, fp - (i+1)*N_WORD_BYTES,
                                     &frame->regs[saved[i]]))
                    return 0;
            frame->known = REG_BIT(WIN64_RSP) | REG_BIT(WIN64_RBP)
                | REG_BIT(WIN64_RBX) | REG_BIT(WIN64_R12) | REG_BIT(WIN64_R13)
                | REG_BIT(WIN64_R14) | REG_BIT(WIN64_R15);
        }
        frame->regs[WIN64_RSP] = fp + 2*N_WORD_BYTES;
        frame->regs[WIN64_RBP] = saved_fp;
        frame->flags = lisp ? WIN64_FRAME_AFTER_LISP : 0;
    } else {
        DWORD64 image_base;
        PRUNTIME_FUNCTION fn = RtlLookupFunctionEntry(pc, &image_base, NULL);
        if (fn) {
            int reg = frame_register(image_base, fn);
            // RtlVirtualUnwind() reads the stack from where RSP and the
            // frame register point.
            if (!stack_word_p(stack, sp)
                || (reg && (!(frame->known & REG_BIT(reg))
                            || !stack_word_p(stack, frame->regs[reg]))))
                return 0;
            CONTEXT context;
            KNONVOLATILE_CONTEXT_POINTERS restored;
            PVOID handler_data;
            DWORD64 establisher_frame;
            memset(&context, 0, sizeof context);
            memset(&restored, 0, sizeof restored);
            context.Rip = pc;
            memcpy(&context.Rax, frame->regs, sizeof frame->regs);
            translate_registers(stack, &context.Rax, 1);
            RtlVirtualUnwind(UNW_FLAG_NHANDLER, image_base, pc, fn, &context,
                             &handler_data, &establisher_frame, &restored);
            translate_registers(stack, &context.Rax, 0);
            frame->pc = context.Rip;
            memcpy(frame->regs, &context.Rax, sizeof frame->regs);
            // Registers that the function saved are known now
            for (int i = 0; i < 16; i++)
                if (restored.IntegerContext[i])
                    frame->known |= REG_BIT(i);
            frame->flags = image_base + fn->BeginAddress == (uword_t)callback_wrapper_trampoline
                ? WIN64_FRAME_AFTER_CALLBACK : 0;
        } else {
            // A leaf function, which leaves RSP alone
            if (!read_stack_word(stack, sp, &frame->pc)) return 0;
            frame->regs[WIN64_RSP] = sp + N_WORD_BYTES;
            frame->flags = 0;
        }
    }
    // Each frame must be further up the stack than the last
    if (frame->regs[WIN64_RSP] <= sp || frame->regs[WIN64_RSP] > stack->end)
        return 0;
    return frame->pc && skip_seh_trampoline(stack, frame);
}

/// Replace 'frame', in the stack of 'thread', the current thread, with its
/// caller's frame. Return false if there is none, or if it can't be found.
/// For the debugger.
int win64_frame_caller(struct thread* thread, struct win64_frame* frame)
{
    struct win64_stack stack;
    win64_stack_of_thread(thread, &stack);
    return win64_unwind(&stack, frame);
}
