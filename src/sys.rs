//! The few operating system services the standard library does not offer.
use std::sync::atomic::AtomicU32;
use std::time::{Duration, SystemTime};

/// Sleep until `a` no longer holds `expect`, a wake-up, or the timeout;
/// may return early.
pub fn futex_wait(a: &AtomicU32, expect: u32, timeout: Option<Duration>) {
    let ts = timeout.map(|d| libc::timespec { tv_sec: d.as_secs() as i64, tv_nsec: d.subsec_nanos() as i64 });
    let tp = ts.as_ref().map_or(std::ptr::null(), |t| t as *const libc::timespec);
    unsafe { libc::syscall(libc::SYS_futex, a.as_ptr(), libc::FUTEX_WAIT | libc::FUTEX_PRIVATE_FLAG, expect, tp) };
}
pub fn futex_wake(a: &AtomicU32, n: i32) {
    unsafe { libc::syscall(libc::SYS_futex, a.as_ptr(), libc::FUTEX_WAKE | libc::FUTEX_PRIVATE_FLAG, n) };
}

/// Milliseconds since the epoch.
pub fn now_ms() -> i64 {
    SystemTime::now().duration_since(SystemTime::UNIX_EPOCH).map_or(0, |d| d.as_millis() as i64)
}
/// A monotonic clock, in nanoseconds.
pub fn nanotime() -> i64 {
    use std::sync::OnceLock;
    use std::time::Instant;
    static START: OnceLock<Instant> = OnceLock::new();
    START.get_or_init(Instant::now).elapsed().as_nanos() as i64 + 1
}

unsafe extern "C" {
    pub fn remainder(a: f64, b: f64) -> f64;
}

/// The message of an errno value, as the C library words it.
pub fn describe(errno: i32) -> String {
    let mut b = [0u8; 256];
    unsafe { libc::strerror_r(errno, b.as_mut_ptr() as *mut _, b.len()) };
    String::from_utf8_lossy(&b[..b.iter().position(|&c| c == 0).unwrap_or(0)]).into_owned()
}
pub fn errno() -> i32 {
    std::io::Error::last_os_error().raw_os_error().unwrap_or(0)
}

/// A system call's result, retried while signals interrupt it; else errno.
pub fn retry<N: Copy + PartialOrd + From<i8>>(mut f: impl FnMut() -> N) -> Result<N, i32> {
    loop {
        let r = f();
        if r >= N::from(0) {
            return Ok(r);
        }
        match errno() {
            libc::EINTR => {}
            e => return Err(e),
        }
    }
}
