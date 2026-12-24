//! Java threads: one OS thread each, serialized by one global VM lock.
//!
//! A thread holds the lock whenever it runs Java code or touches the heap.
//! It gives the lock up only at safepoints (time slice over, see `ticker`)
//! and around blocking operations, having recorded its innermost Java frame.
//! So a thread that does not hold the lock is always at a safepoint, and the
//! holder may collect garbage at any safepoint of its own: there is no
//! separate stop-the-world handshake.
//!
//! Monitors are not in object headers: a side table maps an object to its
//! `Monitor` while that is in use; the GC re-keys it and frees idle ones.
use crate::heap::Collector;
use crate::natives::Entry;
use crate::offset;
use crate::stack;
use crate::sys::{futex_wait, futex_wake};
use crate::types::*;
use crate::vm::*;
use std::sync::atomic::{AtomicU32, Ordering::*};
use std::time::{Duration, Instant};

/// A fair ticket lock: threads get the VM in arrival order, so a thread
/// that yields really lets the others run.
pub struct Gil {
    next: AtomicU32,
    serving: AtomicU32,
}
impl Gil {
    pub fn new() -> Gil {
        Gil { next: AtomicU32::new(0), serving: AtomicU32::new(0) }
    }
    pub fn lock(&self) {
        let ticket = self.next.fetch_add(1, Relaxed);
        if self.serving.load(Acquire) != ticket {
            self.wait_for_turn(ticket);
        }
    }
    #[cold]
    #[inline(never)]
    fn wait_for_turn(&self, ticket: u32) {
        loop {
            let s = self.serving.load(Acquire);
            if s == ticket {
                return;
            }
            futex_wait(&self.serving, s, None);
        }
    }
    pub fn unlock(&self) {
        let now = self.serving.fetch_add(1, SeqCst).wrapping_add(1);
        // Wake only if a later ticket was handed out.
        if self.next.load(SeqCst) != now {
            futex_wake(&self.serving, i32::MAX);
        }
    }
    /// Is some thread queued for the lock, besides the holder?
    pub fn contended(&self) -> bool {
        self.next.load(Relaxed).wrapping_sub(self.serving.load(Relaxed)) > 1
    }
}

#[derive(Default)]
pub struct Monitor {
    pub owner: Option<T>,
    pub count: u32,
    /// Threads blocked entering, or re-entering after wait.
    pub entering: Vec<T>,
    /// Threads in Object.wait.
    pub waiting: Vec<T>,
    /// Threads notified out of `waiting` that have not resumed yet; the GC
    /// must not free the monitor under them.
    pub notified: u32,
}

/// java.lang.Thread.threadStatus (JVMTI thread state bits).
mod status {
    pub const TERMINATED: i32 = 2;
    pub const RUNNABLE: i32 = 5;
    pub const BLOCKED: i32 = 0x401;
    pub const WAITING: i32 = 0x291;
    pub const TIMED_WAITING: i32 = 0x2a1;
    pub const SLEEPING: i32 = 0xa1;
}

/// Native stack kept free below `Thread::stack_limit`: for the VM's own
/// code, the compiler, and building the StackOverflowError.
pub const NATIVE_RESERVE: usize = 768 << 10;

/// Call directly from the outermost VM function of the OS thread that runs
/// `t`, with its stack's size: walks of the stack end at that function's
/// frame, as nothing guarantees that those above keep frame pointers.
#[inline(always)]
pub fn set_native_stack(mut t: T, size: usize) {
    let here = stack::frame_pointer();
    t.stack_base = here;
    t.stack_limit = here - (size - NATIVE_RESERVE - 65536);
    map_slots(t, size / 2);
}

/// Slots by which the interpreter's stack grows while a StackOverflowError
/// is made.
pub const OVERFLOW_SLOTS: usize = 8192;

/// Gives `t` its interpreter stack; memory is only committed as it is used.
fn map_slots(mut t: T, bytes: usize) {
    let extra = 8 * (OVERFLOW_SLOTS + crate::interp::SLOT_RESERVE);
    let len = bytes.max(256 << 10) + extra;
    let base = crate::arena::map(0, len, libc::PROT_READ | libc::PROT_WRITE, 0);
    t.slot_map = (base, len);
    t.slots = base as *mut u64;
    t.slots_end = (base + len - extra) as *mut u64;
}
pub fn free_slots(mut t: T) {
    if t.slot_map.1 != 0 {
        unsafe { libc::munmap(t.slot_map.0 as *mut _, t.slot_map.1) };
        t.slot_map = (0, 0);
    }
}

/// Take the VM lock for `t`.
pub fn acquire(mut t: T) {
    vm().gil.lock();
    let h = &vm().heap;
    t.top = h.top;
    t.limit = h.limit;
    t.young_start = h.young_start;
    set_cur(t);
    t.pending.store((vm().pending.load(SeqCst) != 0) as u32, SeqCst);
}

/// Give the VM lock up; `t` must be at a safepoint.
pub fn release(mut t: T) {
    t.anchor = stack::innermost(t.stack_base);
    let h = &mut vm().heap;
    h.top = t.top;
    h.limit = t.limit;
    vm().gil.unlock();
}

/// Run `f`, which may block, without the VM lock. It must not touch the
/// heap or VM state; the GC may move objects meanwhile.
pub fn blocking<X>(f: impl FnOnce() -> X) -> X {
    let t = cur();
    release(t);
    let r = f();
    acquire(t);
    r
}

pub fn yield_vm(t: T) {
    if vm().gil.contended() {
        release(t);
        acquire(t);
    }
}

/// Ends the time slice of the running thread while others wait.
fn ticker() {
    loop {
        std::thread::sleep(Duration::from_millis(10));
        if vm().gil.contended() {
            request_safepoint(YIELD);
        }
    }
}

/// Wait outside the VM until woken or for `timeout`. The caller registered
/// `t` wherever wakers look for it and reset `t.wake` first.
pub fn block(t: T, timeout: Option<Duration>) {
    let deadline = timeout.map(|d| Instant::now() + d);
    release(t);
    while t.wake.load(Acquire) == 0 {
        let left = match deadline {
            None => None,
            Some(d) => match d.checked_duration_since(Instant::now()) {
                None | Some(Duration::ZERO) => break,
                left => left,
            },
        };
        futex_wait(&t.wake, 0, left);
    }
    acquire(t);
}
pub fn wake(t: T) {
    t.wake.store(1, Release);
    futex_wake(&t.wake, 1);
}

fn set_status(t: T, s: i32) {
    if !t.java_thread.is_null() {
        t.java_thread.set(vm().wk.thread_status, s);
    }
}

// ------------------------------------------------------------- monitors

fn monitor_for(obj: Ref) -> &'static mut Monitor {
    vm().monitors.entry(obj.0).or_default()
}
fn remove(list: &mut Vec<T>, t: T) -> bool {
    let i = list.iter().position(|&x| x == t);
    i.map(|i| list.remove(i)).is_some()
}

/// `m` is not a `&mut`: other threads change the monitor while this one
/// blocks, and the compiler must not assume otherwise.
fn acquire_monitor(t: T, m: *mut Monitor) {
    let m = || unsafe { &mut *m };
    if m().owner.is_some() {
        m().entering.push(t);
        set_status(t, status::BLOCKED);
        while m().owner.is_some() {
            t.wake.store(0, Relaxed);
            block(t, None);
        }
        set_status(t, status::RUNNABLE);
        remove(&mut m().entering, t);
    }
    m().owner = Some(t);
    m().count = 1;
}

/// monitorenter. The GC may move `obj` while this blocks.
pub fn enter(obj: Ref) -> R<()> {
    if obj.is_null() {
        return Err(npe());
    }
    let t = cur();
    let m = monitor_for(obj);
    if m.owner == Some(t) {
        m.count += 1;
        return Ok(());
    }
    acquire_monitor(t, m);
    Ok(())
}

fn owned(obj: Ref) -> R<&'static mut Monitor> {
    if obj.is_null() {
        return Err(npe());
    }
    match vm().monitors.get_mut(&obj.0) {
        Some(m) if m.owner == Some(cur()) => Ok(m),
        _ => Err(throw_new("java/lang/IllegalMonitorStateException")),
    }
}

pub fn exit(obj: Ref) -> R<()> {
    let m = owned(obj)?;
    m.count -= 1;
    if m.count == 0 {
        m.owner = None;
        if let Some(&w) = m.entering.first() {
            wake(w);
        }
    }
    Ok(())
}

fn interrupted(mut t: T) -> Throw {
    t.interrupted = false;
    throw_new("java/lang/InterruptedException")
}

fn object_wait(t: T, a: Args) -> R<u64> {
    let ms = a.l(1);
    if ms < 0 {
        return Err(throw("java/lang/IllegalArgumentException", "timeout value is negative"));
    }
    let m: *mut Monitor = owned(a.r(0))?;
    let m = || unsafe { &mut *m };
    if t.interrupted {
        return Err(interrupted(t));
    }
    let saved = m().count;
    m().owner = None;
    m().count = 0;
    if let Some(&w) = m().entering.first() {
        wake(w);
    }
    m().waiting.push(t);
    set_status(t, if ms == 0 { status::WAITING } else { status::TIMED_WAITING });
    t.wake.store(0, Relaxed);
    block(t, if ms == 0 { None } else { Some(millis(ms)) });
    // Still listed: timed out or interrupted. Otherwise a notify took this
    // thread off the list and counted it in `notified`.
    if !remove(&mut m().waiting, t) {
        m().notified -= 1;
    }
    set_status(t, status::RUNNABLE);
    acquire_monitor(t, m());
    m().count = saved;
    if t.interrupted { Err(interrupted(t)) } else { Ok(0) }
}
fn millis(ms: i64) -> Duration {
    Duration::from_millis((ms as u64).min(1 << 40))
}

fn notify(_: T, a: Args) -> R<u64> {
    let m = owned(a.r(0))?;
    if !m.waiting.is_empty() {
        m.notified += 1;
        wake(m.waiting.remove(0));
    }
    Ok(0)
}
fn notify_all_of(m: &mut Monitor) {
    m.notified += m.waiting.len() as u32;
    for w in m.waiting.drain(..) {
        wake(w);
    }
}
/// Wakes all threads that wait on `obj`, whoever has its monitor.
pub fn notify_waiting(obj: Ref) {
    if let Some(m) = vm().monitors.get_mut(&obj.0) {
        notify_all_of(m);
    }
}
fn notify_all(_: T, a: Args) -> R<u64> {
    notify_all_of(owned(a.r(0))?);
    Ok(0)
}

/// After the GC's mark phase: drop the monitors of dead objects and idle
/// ones, and re-key the rest by their objects' new addresses.
pub fn update_monitors(c: &Collector) {
    let old = std::mem::take(&mut vm().monitors);
    for (k, m) in old {
        let idle = m.owner.is_none() && m.entering.is_empty() && m.waiting.is_empty() && m.notified == 0;
        if !idle && c.is_live(k) {
            vm().monitors.insert(c.forward(k), m);
        }
    }
}

fn try_monitor_enter(t: T, a: Args) -> R<u64> {
    if a.r(1).is_null() {
        return Err(npe());
    }
    let m = monitor_for(a.r(1));
    match m.owner {
        Some(o) if o == t => m.count += 1,
        Some(_) => return Ok(0),
        None => {
            m.owner = Some(t);
            m.count = 1;
        }
    }
    Ok(1)
}
fn holds_lock(t: T, a: Args) -> R<u64> {
    if a.r(0).is_null() {
        return Err(npe());
    }
    Ok(vm().monitors.get(&a.r(0).0).is_some_and(|m| m.owner == Some(t)) as u64)
}

// ------------------------------------------------------------- threads

/// The VM thread of a java.lang.Thread (its `eetop`), if alive.
pub fn thread_of(jt: Ref) -> Option<T> {
    if jt.is_null() {
        return None;
    }
    T::from_raw(jt.get::<u64>(vm().wk.thread_eetop) as u32).opt()
}

pub fn attach(mut t: T, jt: Ref) {
    t.java_thread = jt;
    jt.set(vm().wk.thread_eetop, t.0 as u64);
    set_status(t, status::RUNNABLE);
}

fn spawn(size: usize, f: impl FnOnce() + Send + 'static) -> bool {
    std::thread::Builder::new().stack_size(size).spawn(f).is_ok()
}

fn start0(_: T, a: Args) -> R<u64> {
    if thread_of(a.r(0)).is_some() {
        return Err(throw_new("java/lang/IllegalThreadStateException"));
    }
    let mut nt = new_thread();
    nt.daemon = a.r(0).get::<u8>(offset!(b"java/lang/Thread", b"daemon", b"Z")) != 0;
    attach(nt, a.r(0));
    if !vm().ticker {
        vm().ticker = spawn(64 << 10, ticker);
    }
    // The requested stack size can only raise the default.
    let want = a.r(0).get::<i64>(offset!(b"java/lang/Thread", b"stackSize", b"J")).clamp(0, 1 << 30) as usize;
    let size = vm().thread_stack.max(want + NATIVE_RESERVE);
    let id = nt.0;
    vm().threads.push(nt);
    if !spawn(size, move || thread_main(P::from_raw(id), size)) {
        remove(&mut vm().threads, nt);
        a.r(0).set(vm().wk.thread_eetop, 0u64);
        free_thread(nt);
        return Err(throw("java/lang/OutOfMemoryError", "unable to create new native thread"));
    }
    Ok(0)
}

fn thread_main(mut t: T, size: usize) {
    set_native_stack(t, size);
    acquire(t);
    name_os_thread(&thread_name(t));
    let jt = t.java_thread;
    if call_virtual(jt, b"run", b"()V", &[jt.v()]).is_err() {
        dispatch_uncaught(t);
    }
    // join() and isAlive() see the end once eetop is cleared and waiters on
    // the Thread object are notified.
    if let Ok(m) = declared(boot_class(b"java/lang/Thread").unwrap(), b"exit", b"()V") {
        let _ = call(m, &[t.java_thread.v()]);
    }
    t.exception = Ref::NULL;
    set_status(t, status::TERMINATED);
    t.java_thread.set(vm().wk.thread_eetop, 0u64);
    if let Some(m) = vm().monitors.get_mut(&t.java_thread.0) {
        notify_all_of(m);
    }
    remove(&mut vm().threads, t);
    if let Some(w) = vm().main_waiter.opt() {
        wake(w);
    }
    let h = &mut vm().heap;
    h.top = t.top;
    h.limit = t.limit;
    free_thread(t);
    set_cur(P::NULL);
    vm().gil.unlock();
}

/// Hand the pending exception to the thread's uncaught exception handler.
pub fn dispatch_uncaught(mut t: T) {
    let e = handle(t.exception);
    t.exception = Ref::NULL;
    let jt = t.java_thread;
    let _ = call_virtual(jt, b"dispatchUncaughtException", b"(Ljava/lang/Throwable;)V", &[jt.v(), e.get().v()]);
    t.exception = Ref::NULL;
}

/// Block the main thread until every non-daemon thread has ended (what the
/// launcher's DestroyJavaVM does).
pub fn wait_for_non_daemon(t: T) {
    while vm().threads.iter().any(|&x| x != t && !x.daemon) {
        vm().main_waiter = t;
        t.wake.store(0, Relaxed);
        block(t, Some(Duration::from_millis(100)));
        vm().main_waiter = P::NULL;
    }
}

fn sleep(t: T, a: Args) -> R<u64> {
    let ms = a.l(0);
    if ms < 0 {
        return Err(throw("java/lang/IllegalArgumentException", "timeout value is negative"));
    }
    if t.interrupted {
        return Err(interrupted(t));
    }
    if ms == 0 {
        yield_vm(t);
        return Ok(0);
    }
    let end = Instant::now() + millis(ms);
    set_status(t, status::SLEEPING);
    while let Some(left) = end.checked_duration_since(Instant::now()).filter(|d| !d.is_zero()) {
        t.wake.store(0, Relaxed);
        block(t, Some(left));
        if t.interrupted {
            set_status(t, status::RUNNABLE);
            return Err(interrupted(t));
        }
    }
    set_status(t, status::RUNNABLE);
    Ok(0)
}

fn interrupt0(_: T, a: Args) -> R<u64> {
    if let Some(mut x) = thread_of(a.r(0)) {
        x.interrupted = true;
        x.park_permit = true;
        wake(x);
    }
    Ok(0)
}
fn is_interrupted(_: T, a: Args) -> R<u64> {
    let Some(mut x) = thread_of(a.r(0)) else { return Ok(0) };
    let was = x.interrupted;
    if a.z(1) {
        x.interrupted = false;
    }
    Ok(was as u64)
}

/// Unsafe.park(isAbsolute, time): ms since the epoch, or relative ns (0:
/// forever).
fn park(mut t: T, a: Args) -> R<u64> {
    if t.park_permit {
        t.park_permit = false;
        return Ok(0);
    }
    let time = a.l(2);
    if t.interrupted || time < 0 {
        return Ok(0);
    }
    let timeout = if a.z(1) {
        let left = time - crate::sys::now_ms();
        if left <= 0 {
            return Ok(0);
        }
        Some(millis(left))
    } else if time > 0 {
        Some(Duration::from_nanos(time as u64))
    } else {
        None
    };
    set_status(t, if timeout.is_none() { status::WAITING } else { status::TIMED_WAITING });
    t.wake.store(0, Relaxed);
    block(t, timeout);
    t.park_permit = false;
    set_status(t, status::RUNNABLE);
    Ok(0)
}
fn unpark(_: T, a: Args) -> R<u64> {
    if let Some(mut x) = thread_of(a.r(1)) {
        x.park_permit = true;
        wake(x);
    }
    Ok(0)
}

pub fn get_threads(_: T, _: Args) -> R<u64> {
    let arr = new_array(boot_class(b"[Ljava/lang/Thread;")?, vm().threads.len() as i32)?;
    for (i, t) in vm().threads.iter().enumerate() {
        arr.set_elem(i, t.java_thread);
    }
    Ok(arr.v())
}

/// Thread.dumpThreads(threads): the stack of each (empty if not alive).
fn dump_threads(t: T, a: Args) -> R<u64> {
    if a.r(0).is_null() {
        return Err(npe());
    }
    let n = a.r(0).len();
    let res = handle(new_array(boot_class(b"[[Ljava/lang/StackTraceElement;")?, n as i32)?);
    for i in 0..n {
        let mut frames = vec![];
        if let Some(x) = thread_of(a.r(0).elem(i)) {
            stack::trace(x, |m, pc| {
                if !m.hidden {
                    frames.push((m, pc));
                }
                true
            });
            if x == t {
                frames.remove(0); // this native
            }
        }
        let arr = crate::natives::stack_trace_elements(&frames)?;
        res.get().set_elem(i, arr);
    }
    Ok(res.get().v())
}

/// Names the calling OS thread, for debuggers and profilers.
pub fn name_os_thread(name: &str) {
    let mut b = [0u8; 16];
    let n = name.floor_char_boundary(15);
    b[..n].copy_from_slice(&name.as_bytes()[..n]);
    unsafe { libc::prctl(libc::PR_SET_NAME, b.as_ptr()) };
}

pub fn thread_name(t: T) -> String {
    if t.java_thread.is_null() {
        return "?".into();
    }
    let s = t.java_thread.get_ref(field_offset(boot_class(b"java/lang/Thread").unwrap(), b"name", b"Ljava/lang/String;"));
    if s.is_null() { "?".into() } else { text(s) }
}

/// kill -QUIT: print every Java thread's stack and the held monitors.
/// Needs only the VM lock, so it works when every Java thread is blocked.
pub fn dump_all() {
    eprintln!("\nFull thread dump jvm8 ({} threads):", vm().threads.len());
    for &t in &vm().threads {
        eprintln!("\n\"{}\"{} Java stack:", thread_name(t), if t.daemon { " daemon" } else { "" });
        stack::trace(t, |m, pc| {
            eprintln!("\tat {} (pc {pc}, line {})", *m, m.line(pc));
            true
        });
    }
    eprintln!("\nMonitors:");
    for (k, m) in &vm().monitors {
        if m.owner.is_none() && m.waiting.is_empty() && m.entering.is_empty() {
            continue;
        }
        let names = |l: &[T]| l.iter().map(|&t| thread_name(t)).collect::<Vec<_>>().join(", ");
        let owner = m.owner.map_or("-".into(), thread_name);
        eprintln!("  {}@{k:x}: owner {owner} x{}, entering [{}], waiting [{}]", Ref(*k).klass().name.show(), m.count, names(&m.entering), names(&m.waiting));
    }
}

// ------------------------------------------------------- sun.misc.Signal
//
// The C handler only records the signal and wakes a native thread. For
// SIGQUIT that takes the VM lock and prints a thread dump; the others go to
// Signal.dispatch(int) on the "Signal Dispatcher" thread, which starts the
// Java handler. This is how Ctrl+C and kill run shutdown hooks.

const SIGNALS: &str = "HUP INT QUIT ILL TRAP ABRT BUS FPE KILL USR1 SEGV USR2 PIPE ALRM TERM STKFLT CHLD CONT STOP TSTP TTIN TTOU URG XCPU XFSZ VTALRM PROF WINCH IO PWR SYS";

static QUIT: AtomicU32 = AtomicU32::new(0);

extern "C" fn on_quit(_: i32) {
    QUIT.fetch_add(1, Release);
    futex_wake(&QUIT, 1);
}
extern "C" fn on_signal(sig: i32) {
    if is_created() {
        let bits = &vm().signal_bits;
        bits.fetch_or(1 << sig, Release);
        futex_wake(bits, 1);
    }
}
fn set_handler(sig: i32, h: usize) {
    unsafe {
        let mut a: libc::sigaction = std::mem::zeroed();
        a.sa_sigaction = h;
        a.sa_flags = libc::SA_RESTART;
        libc::sigaction(sig, &a, std::ptr::null_mut());
    }
}

pub fn install_quit_handler() {
    set_handler(libc::SIGQUIT, on_quit as *const () as usize);
    spawn(256 << 10, || {
        let mut seen = 0;
        loop {
            let n = QUIT.load(Acquire);
            if n == seen {
                futex_wait(&QUIT, n, None);
                continue;
            }
            seen = n;
            vm().gil.lock();
            set_cur(P::NULL);
            dump_all();
            vm().gil.unlock();
        }
    });
}

fn signal_find(_: T, a: Args) -> R<u64> {
    let name = text(a.r(0));
    Ok(SIGNALS.split(' ').position(|s| s == name).map_or(-1, |i| i as i32 + 1).v())
}

/// handle0(sig, kind): 0 = default, 1 = ignore, 2 = Java handler. Returns
/// the previous kind, or -1 for a signal the VM keeps for itself.
fn signal_handle0(_: T, a: Args) -> R<u64> {
    let (sig, kind) = (a.i(0), a.l(1));
    if !matches!(sig, 1 | 2 | 10 | 12..=15 | 17 | 18 | 20..=31) || !(0..=2).contains(&kind) {
        return Ok((-1i64).v());
    }
    if kind == 2 {
        start_dispatcher()?;
    }
    set_handler(sig, if kind == 2 { on_signal as *const () as usize } else { kind as usize });
    let old = std::mem::replace(&mut vm().signal_kinds[sig as usize], kind as u8);
    Ok(old as u64)
}
fn signal_raise0(_: T, a: Args) -> R<u64> {
    unsafe { libc::kill(libc::getpid(), a.i(0)) };
    Ok(0)
}

fn start_dispatcher() -> R<()> {
    if !vm().signal_thread.is_null() {
        return Ok(());
    }
    let tc = boot_class(b"java/lang/Thread")?;
    let jt = handle(new_object(tc)?);
    let name = new_string(b"Signal Dispatcher")?;
    call(declared(tc, b"<init>", b"(Ljava/lang/ThreadGroup;Ljava/lang/String;)V")?, &[jt.get().v(), vm().system_group.v(), name.v()])?;
    jt.get().set(offset!(b"java/lang/Thread", b"daemon", b"Z"), 1u8);
    let mut nt = new_thread();
    nt.daemon = true;
    attach(nt, jt.get());
    vm().threads.push(nt);
    vm().signal_thread = nt;
    let id = nt.0;
    let size = vm().thread_stack;
    spawn(size, move || {
        let mut t: T = P::from_raw(id);
        set_native_stack(t, size);
        loop {
            let bits = vm().signal_bits.swap(0, Acquire);
            if bits == 0 {
                futex_wait(&vm().signal_bits, 0, None);
                continue;
            }
            acquire(t);
            for sig in (1..32).filter(|s| bits & (1 << s) != 0) {
                let _ = call_static(b"sun/misc/Signal", b"dispatch", b"(I)V", &[sig.v()]);
                t.exception = Ref::NULL;
            }
            release(t);
        }
    });
    Ok(())
}

pub const ENTRIES: &[Entry] = &[
    ("sun/misc/Signal.findSignal(Ljava/lang/String;)I", signal_find),
    ("sun/misc/Signal.handle0(IJ)J", signal_handle0),
    ("sun/misc/Signal.raise0(I)V", signal_raise0),
    ("java/lang/Object.wait(J)V", object_wait),
    ("java/lang/Object.notify()V", notify),
    ("java/lang/Object.notifyAll()V", notify_all),
    ("sun/misc/Unsafe.tryMonitorEnter(Ljava/lang/Object;)Z", try_monitor_enter),
    ("sun/misc/Unsafe.monitorEnter(Ljava/lang/Object;)V", |_, a| enter(a.r(1)).map(|_| 0)),
    ("sun/misc/Unsafe.monitorExit(Ljava/lang/Object;)V", |_, a| exit(a.r(1)).map(|_| 0)),
    ("sun/misc/Unsafe.park(ZJ)V", park),
    ("sun/misc/Unsafe.unpark(Ljava/lang/Object;)V", unpark),
    ("java/lang/Thread.dumpThreads([Ljava/lang/Thread;)[[Ljava/lang/StackTraceElement;", dump_threads),
    ("java/lang/Thread.currentThread()Ljava/lang/Thread;", |t, _| Ok(t.java_thread.v())),
    ("java/lang/Thread.start0()V", start0),
    ("java/lang/Thread.isAlive()Z", |_, a| Ok(thread_of(a.r(0)).is_some().v())),
    ("java/lang/Thread.holdsLock(Ljava/lang/Object;)Z", holds_lock),
    ("java/lang/Thread.yield()V", |t, _| {
        yield_vm(t);
        Ok(0)
    }),
    ("java/lang/Thread.sleep(J)V", sleep),
    ("java/lang/Thread.interrupt0()V", interrupt0),
    ("java/lang/Thread.isInterrupted(Z)Z", is_interrupted),
    ("java/lang/Thread.getThreads()[Ljava/lang/Thread;", get_threads),
];
