//! sun.nio.fs natives (libnio's UnixNativeDispatcher), the base of
//! java.nio.file. Paths are addresses of NUL-terminated native buffers;
//! failures throw sun.nio.fs.UnixException(errno).
use crate::natives::{Entry, NOOP, ZERO};
use crate::offset;
use crate::sys::{describe, errno, retry};
use crate::types::*;
use crate::vm::*;
use libc::c_char;
use std::ffi::CStr;

macro_rules! d {
    ($s:literal) => {
        concat!("sun/nio/fs/UnixNativeDispatcher.", $s)
    };
}

pub const ENTRIES: &[Entry] = &[
    (d!("init()I"), ZERO), // no openat, futimes, birthtime
    (d!("getcwd()[B"), |_, _| {
        let mut b = [0u8; 4096];
        if unsafe { libc::getcwd(b.as_mut_ptr() as *mut _, b.len()) }.is_null() {
            return Err(unix(errno()));
        }
        bytes(until_nul(&b))
    }),
    (d!("dup(I)I"), |_, a| sys(|| unsafe { libc::dup(a.i(0)) })),
    (d!("open0(JII)I"), |_, a| sys(|| unsafe { libc::open(p(a, 0), a.i(1), a.i(2)) })),
    (d!("close(I)V"), |_, a| {
        unsafe { libc::close(a.i(0)) };
        Ok(0)
    }),
    (d!("link0(JJ)V"), |_, a| sys(|| unsafe { libc::link(p(a, 0), p(a, 1)) })),
    (d!("unlink0(J)V"), |_, a| sys(|| unsafe { libc::unlink(p(a, 0)) })),
    (d!("rename0(JJ)V"), |_, a| sys(|| unsafe { libc::rename(p(a, 0), p(a, 1)) })),
    (d!("mkdir0(JI)V"), |_, a| sys(|| unsafe { libc::mkdir(p(a, 0), a.i(1) as u32) })),
    (d!("rmdir0(J)V"), |_, a| sys(|| unsafe { libc::rmdir(p(a, 0)) })),
    (d!("readlink0(J)[B"), |_, a| {
        let mut b = [0u8; 4096];
        let n = sys(|| unsafe { libc::readlink(p(a, 0), b.as_mut_ptr() as *mut _, b.len()) } as i32)?;
        bytes(&b[..n as usize])
    }),
    (d!("realpath0(J)[B"), |_, a| {
        let mut b = [0u8; libc::PATH_MAX as usize + 1];
        if unsafe { libc::realpath(p(a, 0), b.as_mut_ptr() as *mut _) }.is_null() {
            return Err(unix(errno()));
        }
        bytes(until_nul(&b))
    }),
    (d!("symlink0(JJ)V"), |_, a| sys(|| unsafe { libc::symlink(p(a, 0), p(a, 1)) })),
    (d!("stat0(JLsun/nio/fs/UnixFileAttributes;)V"), |_, a| stat(a.r(1), |s| unsafe { libc::stat(p(a, 0), s) })),
    (d!("lstat0(JLsun/nio/fs/UnixFileAttributes;)V"), |_, a| stat(a.r(1), |s| unsafe { libc::lstat(p(a, 0), s) })),
    (d!("fstat(ILsun/nio/fs/UnixFileAttributes;)V"), |_, a| stat(a.r(1), |s| unsafe { libc::fstat(a.i(0), s) })),
    (d!("chmod0(JI)V"), |_, a| sys(|| unsafe { libc::chmod(p(a, 0), a.i(1) as u32) })),
    (d!("fchmod(II)V"), |_, a| sys(|| unsafe { libc::fchmod(a.i(0), a.i(1) as u32) })),
    (d!("chown0(JII)V"), |_, a| sys(|| unsafe { libc::chown(p(a, 0), a.i(1) as u32, a.i(2) as u32) })),
    (d!("lchown0(JII)V"), |_, a| sys(|| unsafe { libc::lchown(p(a, 0), a.i(1) as u32, a.i(2) as u32) })),
    (d!("fchown(III)V"), |_, a| sys(|| unsafe { libc::fchown(a.i(0), a.i(1) as u32, a.i(2) as u32) })),
    // utimes0(path, access time, modification time), in µs
    (d!("utimes0(JJJ)V"), |_, a| {
        let tv = |us: i64| libc::timeval { tv_sec: us.div_euclid(1_000_000), tv_usec: us.rem_euclid(1_000_000) };
        let times = [tv(a.l(1)), tv(a.l(2))];
        sys(|| unsafe { libc::utimes(p(a, 0), times.as_ptr()) })
    }),
    (d!("opendir0(J)J"), |_, a| dir(unsafe { libc::opendir(p(a, 0)) })),
    (d!("fdopendir(I)J"), |_, a| dir(unsafe { libc::fdopendir(a.i(0)) })),
    (d!("closedir(J)V"), |_, a| sys(|| unsafe { libc::closedir(a.l(0) as *mut _) })),
    (d!("readdir(J)[B"), |_, a| unsafe {
        *libc::__errno_location() = 0;
        let e = libc::readdir(a.l(0) as *mut _);
        if e.is_null() {
            return if errno() != 0 { Err(unix(errno())) } else { Ok(0) };
        }
        bytes(CStr::from_ptr((*e).d_name.as_ptr()).to_bytes())
    }),
    (d!("read(IJI)I"), |_, a| sys(|| unsafe { libc::read(a.i(0), a.l(1) as *mut _, a.i(2) as usize) } as i32)),
    (d!("write(IJI)I"), |_, a| sys(|| unsafe { libc::write(a.i(0), a.l(1) as *const _, a.i(2) as usize) } as i32)),
    (d!("access0(JI)V"), |_, a| sys(|| unsafe { libc::access(p(a, 0), a.i(1)) })),
    // Users and groups go by their numbers: a static executable has no NSS.
    (d!("getpwuid(I)[B"), |_, a| bytes((a.i(0) as u32).to_string().as_bytes())),
    (d!("getgrgid(I)[B"), |_, a| bytes((a.i(0) as u32).to_string().as_bytes())),
    (d!("getpwnam0(J)I"), id_of),
    (d!("getgrnam0(J)I"), id_of),
    (d!("statvfs0(JLsun/nio/fs/UnixFileStoreAttributes;)V"), |_, a| {
        let mut s: libc::statvfs = unsafe { std::mem::zeroed() };
        sys(|| unsafe { libc::statvfs(p(a, 0), &mut s) })?;
        let r = a.r(1);
        r.set(offset!(b"sun/nio/fs/UnixFileStoreAttributes", b"f_frsize", b"J"), s.f_frsize as u64);
        r.set(offset!(b"sun/nio/fs/UnixFileStoreAttributes", b"f_blocks", b"J"), s.f_blocks as u64);
        r.set(offset!(b"sun/nio/fs/UnixFileStoreAttributes", b"f_bfree", b"J"), s.f_bfree as u64);
        r.set(offset!(b"sun/nio/fs/UnixFileStoreAttributes", b"f_bavail", b"J"), s.f_bavail as u64);
        Ok(0)
    }),
    (d!("pathconf0(JI)J"), |_, a| Ok(unsafe { libc::pathconf(p(a, 0), a.i(1)) } as u64)),
    (d!("fpathconf(II)J"), |_, a| Ok(unsafe { libc::fpathconf(a.i(0), a.i(1)) } as u64)),
    (d!("strerror(I)[B"), |_, a| bytes(describe(a.i(0)).as_bytes())),
    ("sun/nio/fs/UnixCopyFile.transfer(IIJ)V", transfer),
    // Extended attributes: (fd, name, value, length)
    ("sun/nio/fs/LinuxNativeDispatcher.init()V", NOOP),
    ("sun/nio/fs/LinuxNativeDispatcher.fgetxattr0(IJJI)I", |_, a| {
        sys(|| unsafe { libc::fgetxattr(a.i(0), p(a, 1), a.l(2) as *mut _, a.i(3) as usize) } as i32)
    }),
    ("sun/nio/fs/LinuxNativeDispatcher.fsetxattr0(IJJI)V", |_, a| {
        sys(|| unsafe { libc::fsetxattr(a.i(0), p(a, 1), a.l(2) as *const _, a.i(3) as usize, 0) })
    }),
    ("sun/nio/fs/LinuxNativeDispatcher.fremovexattr0(IJ)V", |_, a| sys(|| unsafe { libc::fremovexattr(a.i(0), p(a, 1)) })),
    ("sun/nio/fs/LinuxNativeDispatcher.flistxattr(IJI)I", |_, a| sys(|| unsafe { libc::flistxattr(a.i(0), a.l(1) as *mut _, a.i(2) as usize) } as i32)),
];

fn p(a: Args, i: usize) -> *const c_char {
    a.l(i) as *const c_char
}
fn until_nul(b: &[u8]) -> &[u8] {
    &b[..b.iter().position(|&c| c == 0).unwrap_or(b.len())]
}
fn bytes(b: &[u8]) -> R<u64> {
    Ok(new_byte_array(b)?.v())
}
fn unix(errno: i32) -> Throw {
    let make = || -> R<()> {
        let k = boot_class(b"sun/nio/fs/UnixException")?;
        init_class(k)?;
        let x = handle(new_object(k)?);
        call(declared(k, b"<init>", b"(I)V")?, &[x.get().v(), errno.v()])?;
        cur().exception = x.get();
        Ok(())
    };
    let _ = make();
    Throw
}
fn sys(f: impl FnMut() -> i32) -> R<u64> {
    retry(f).map(|v| v.v()).map_err(unix)
}
fn dir(d: *mut libc::DIR) -> R<u64> {
    if d.is_null() { Err(unix(errno())) } else { Ok(d as u64) }
}
fn id_of(_: T, a: Args) -> R<u64> {
    let name = unsafe { CStr::from_ptr(p(a, 0)) }.to_string_lossy();
    match name.parse::<i32>() {
        Ok(id) => Ok(id.v()),
        Err(_) if name == "root" => Ok(0),
        Err(_) => Err(unix(libc::ENOENT)),
    }
}

fn stat(r: Ref, mut f: impl FnMut(*mut libc::stat) -> i32) -> R<u64> {
    let mut s: libc::stat = unsafe { std::mem::zeroed() };
    sys(|| f(&mut s))?;
    macro_rules! put {
        ($($name:literal $desc:literal = $v:expr;)*) => { $(r.set(offset!(b"sun/nio/fs/UnixFileAttributes", $name, $desc), $v);)* };
    }
    put! {
        b"st_mode" b"I" = s.st_mode; b"st_ino" b"J" = s.st_ino; b"st_dev" b"J" = s.st_dev; b"st_rdev" b"J" = s.st_rdev;
        b"st_nlink" b"I" = s.st_nlink as u32; b"st_uid" b"I" = s.st_uid; b"st_gid" b"I" = s.st_gid; b"st_size" b"J" = s.st_size;
        b"st_atime_sec" b"J" = s.st_atime; b"st_atime_nsec" b"J" = s.st_atime_nsec;
        b"st_mtime_sec" b"J" = s.st_mtime; b"st_mtime_nsec" b"J" = s.st_mtime_nsec;
        b"st_ctime_sec" b"J" = s.st_ctime; b"st_ctime_nsec" b"J" = s.st_ctime_nsec;
        b"st_birthtime_sec" b"J" = s.st_mtime;
    }
    Ok(0)
}

/// transfer(dst, src, cancel address): copy to the end of src. A nonzero
/// int at the address, if given, aborts with ECANCELED.
fn transfer(_: T, a: Args) -> R<u64> {
    let cancel = a.l(2) as *const i32;
    let mut b = vec![0u8; 64 << 10];
    loop {
        if !cancel.is_null() && unsafe { cancel.read_volatile() } != 0 {
            return Err(unix(libc::ECANCELED));
        }
        let n = sys(|| unsafe { libc::read(a.i(1), b.as_mut_ptr() as *mut _, b.len()) } as i32)? as usize;
        if n == 0 {
            return Ok(0);
        }
        let mut done = 0;
        while done < n {
            done += sys(|| unsafe { libc::write(a.i(0), b[done..n].as_ptr() as *const _, n - done) } as i32)? as usize;
        }
    }
}
