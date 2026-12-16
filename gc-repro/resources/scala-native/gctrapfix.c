// Workarounds for Scala Native's trap-based GC safepoints under Cosmopolitan libc 4.0.2.
// A safepoint poll is a load from one page that the GC protects (PROT_NONE) to stop the world;
// Scala Native's handler yields when si_addr is on that page.
//  - XNU (macOS, both arches): the load raises SIGBUS, and Scala Native registers its handler
//    for SIGBUS only under __APPLE__, which a Cosmopolitan build is not. Forward it to SIGSEGV.
//  - Windows: cosmo 4.0.2 sets si_addr to the faulting instruction, not the data address
//    (fixed upstream in 5ddb5c2ad, cosmocc 5.x), so the handler never recognizes the trap.
#if defined(__COSMOPOLITAN__)
#include <signal.h>
#include <stdint.h>
#include <string.h>
#include <cosmo.h>
extern void **scalanative_GC_yieldpoint_trap;
static struct sigaction prevSegv;
static void onBus(int sig, siginfo_t *si, void *uc) {
    (void)sig;
    prevSegv.sa_sigaction(SIGSEGV, si, uc);
}
// Windows: handle the trap in a vectored exception handler ahead of Cosmopolitan's, as
// Scala Native itself does on Windows: yield, then retry the load.
extern _Thread_local void *currentMutatorThread;
void Synchronizer_yield(void);
int64_t LoadLibraryA(const char *name);
void *GetProcAddress(int64_t module, const char *name);
static __attribute__((ms_abi)) long trapVeh(void *pointers) {
    char *record = *(char **)pointers;                          // EXCEPTION_POINTERS.ExceptionRecord
    if (*(uint32_t *)record != 0xC0000005u) return 0;           // EXCEPTION_ACCESS_VIOLATION
    uintptr_t addr = *(uintptr_t *)(record + 40);               // ExceptionInformation[1]: data address
    uintptr_t trap = (uintptr_t)scalanative_GC_yieldpoint_trap;
    if (trap == 0 || addr / 4096 != trap / 4096 || currentMutatorThread == NULL) return 0;
    Synchronizer_yield();
    return -1;                                                  // EXCEPTION_CONTINUE_EXECUTION
}
int repro_gc_trap_fix(void) {
    if (IsWindows()) {
        void *(__attribute__((ms_abi)) *add)(unsigned long, void *) =
            GetProcAddress(LoadLibraryA("kernel32.dll"), "AddVectoredExceptionHandler");
        return add && add(1, (void *)trapVeh) ? 2 : -1;
    }
    if (!IsXnu()) return 0;
    if (sigaction(SIGSEGV, NULL, &prevSegv) != 0 || !(prevSegv.sa_flags & SA_SIGINFO)) return -1;
    struct sigaction sa;
    memset(&sa, 0, sizeof sa);
    sa.sa_mask = prevSegv.sa_mask;
    sa.sa_flags = prevSegv.sa_flags;
    sa.sa_sigaction = onBus;
    return sigaction(SIGBUS, &sa, NULL) == 0 ? 1 : -1;
}
#else
int repro_gc_trap_fix(void) { return 0; }
#endif
