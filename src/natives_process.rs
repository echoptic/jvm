//! java.lang.UNIXProcess, on std::process.
use crate::natives::{Entry, NOOP};
use crate::sys::describe;
use crate::threads::blocking;
use crate::types::*;
use crate::vm::*;
use std::ffi::OsString;
use std::os::fd::{FromRawFd, IntoRawFd, OwnedFd};
use std::os::unix::ffi::OsStringExt;
use std::os::unix::process::CommandExt;
use std::process::{Command, Stdio};

pub const ENTRIES: &[Entry] = &[
    ("java/lang/UNIXProcess.init()V", NOOP),
    ("java/lang/UNIXProcess.forkAndExec(I[B[B[BI[BI[B[IZ)I", fork_and_exec),
    ("java/lang/UNIXProcess.waitForProcessExit(I)I", wait_for_exit),
    ("java/lang/UNIXProcess.destroyProcess(IZ)V", |_, a| {
        unsafe { libc::kill(a.i(0), if a.z(1) { libc::SIGKILL } else { libc::SIGTERM }) };
        Ok(0)
    }),
];

/// NUL-terminated strings, one after the other.
fn split(r: Ref, n: i32) -> Vec<OsString> {
    if r.is_null() {
        return vec![];
    }
    r.data::<u8>().split(|&c| c == 0).take(n as usize).map(|s| OsString::from_vec(s.to_vec())).collect()
}

/// forkAndExec(this, mode, helper, prog, args, argc, env, envc, dir, fds,
/// redirectErrorStream)
fn fork_and_exec(_: T, a: Args) -> R<u64> {
    if a.r(3).is_null() || a.r(9).is_null() {
        return Err(npe());
    }
    let mut c = Command::new(split(a.r(3), 1).remove(0));
    c.args(split(a.r(4), a.i(5)));
    if !a.r(6).is_null() {
        c.env_clear();
        for kv in split(a.r(6), a.i(7)) {
            let kv = kv.into_vec();
            if let Some(eq) = kv.iter().skip(1).position(|&b| b == b'=') {
                c.env(OsString::from_vec(kv[..eq + 1].to_vec()), OsString::from_vec(kv[eq + 2..].to_vec()));
            }
        }
    }
    if !a.r(8).is_null() {
        c.current_dir(split(a.r(8), 1).remove(0));
    }
    // fds[i] is -1 for a pipe, else the descriptor to use.
    let fds = a.r(9).data::<i32>();
    let redirect = a.z(10);
    let stdio = |fd: i32| match fd {
        -1 => Stdio::piped(),
        fd => unsafe { Stdio::from(OwnedFd::from_raw_fd(libc::fcntl(fd, libc::F_DUPFD_CLOEXEC, 3))) },
    };
    c.stdin(stdio(fds[0])).stdout(stdio(fds[1]));
    if redirect {
        unsafe {
            c.stderr(Stdio::null()).pre_exec(|| if libc::dup2(1, 2) < 0 { Err(std::io::Error::last_os_error()) } else { Ok(()) });
        }
    } else {
        c.stderr(stdio(fds[2]));
    }
    // Signals the VM handles go back to their defaults in the child by exec.
    let mut child = c.spawn().map_err(|e| {
        let n = e.raw_os_error().unwrap_or(0);
        throw("java/io/IOException", &format!("error={n}, {}", describe(n)))
    })?;
    fds[0] = child.stdin.take().map_or(-1, |s| OwnedFd::from(s).into_raw_fd());
    fds[1] = child.stdout.take().map_or(-1, |s| OwnedFd::from(s).into_raw_fd());
    fds[2] = child.stderr.take().map_or(-1, |s| OwnedFd::from(s).into_raw_fd());
    Ok(child.id() as u64)
}

/// The exit code, or 0x80 + the signal that killed the process.
fn wait_for_exit(_: T, a: Args) -> R<u64> {
    let pid = a.i(1);
    let mut st = 0;
    if blocking(|| crate::sys::retry(|| unsafe { libc::waitpid(pid, &mut st, 0) })).is_err() {
        return Ok(0);
    }
    Ok(if libc::WIFEXITED(st) { libc::WEXITSTATUS(st) } else { 0x80 + libc::WTERMSIG(st) }.v())
}
