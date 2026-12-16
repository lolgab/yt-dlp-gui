// Workarounds for Scala Native's trap-based GC safepoints under Cosmopolitan libc 4.0.2.
// A safepoint poll is a load from one page that the GC protects (PROT_NONE) to stop the world;
// Scala Native's handler yields when si_addr is on that page.
//  - XNU (macOS, both arches): the load raises SIGBUS, and Scala Native registers its handler
//    for SIGBUS only under __APPLE__, which a Cosmopolitan build is not. Forward it to SIGSEGV.
//  - Windows: cosmo 4.0.2 sets si_addr to the faulting instruction, not the data address
//    (fixed upstream in 5ddb5c2ad, cosmocc 5.x), so the handler never recognizes the trap.
//    While the world is being stopped, point si_addr at the trap page: a genuine fault faults
//    again once the threads resume, and is reported then.
#if defined(__COSMOPOLITAN__)
#include <signal.h>
#include <stdatomic.h>
#include <stdint.h>
#include <string.h>
#include <cosmo.h>
extern atomic_bool Synchronizer_stopThreads;
extern void **scalanative_GC_yieldpoint_trap;
static struct sigaction prevSegv;
static void onBus(int sig, siginfo_t *si, void *uc) {
    (void)sig;
    prevSegv.sa_sigaction(SIGSEGV, si, uc);
}
static void onSegvWindows(int sig, siginfo_t *si, void *uc) {
    if ((uint32_t)si->si_errno == 0xC0000005u && scalanative_GC_yieldpoint_trap != NULL &&
        atomic_load_explicit(&Synchronizer_stopThreads, memory_order_acquire))
        si->si_addr = (void *)scalanative_GC_yieldpoint_trap;
    prevSegv.sa_sigaction(sig, si, uc);
}
int repro_gc_trap_fix(void) {
    if (!IsXnu() && !IsWindows()) return 0;
    if (sigaction(SIGSEGV, NULL, &prevSegv) != 0 || !(prevSegv.sa_flags & SA_SIGINFO)) return -1;
    struct sigaction sa;
    memset(&sa, 0, sizeof sa);
    sa.sa_mask = prevSegv.sa_mask;
    sa.sa_flags = prevSegv.sa_flags;
    sa.sa_sigaction = IsXnu() ? onBus : onSegvWindows;
    return sigaction(IsXnu() ? SIGBUS : SIGSEGV, &sa, NULL) == 0 ? 1 : -1;
}
#else
int repro_gc_trap_fix(void) { return 0; }
#endif
