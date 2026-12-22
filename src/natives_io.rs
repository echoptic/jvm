//! java.io natives (libjava's io_util and UnixFileSystem_md):
//! FileInputStream, FileOutputStream, RandomAccessFile, UnixFileSystem.
//!
//! The streams use raw descriptors: Java sees and shares their numbers and
//! file positions. File system operations go through std::fs.
use crate::natives::{Entry, NOOP, string_array};
use crate::offset;
use crate::sys::{describe, retry};
use crate::threads::blocking;
use crate::types::*;
use crate::vm::*;
use std::ffi::{CString, OsString};
use std::fs;
use std::os::unix::ffi::{OsStrExt, OsStringExt};
use std::os::unix::fs::{MetadataExt, PermissionsExt};
use std::path::{Path, PathBuf};
use std::time::{Duration, UNIX_EPOCH};

pub const ENTRIES: &[Entry] = &[
    // serialization
    ("java/io/ObjectStreamClass.initNative()V", NOOP),
    ("java/io/ObjectStreamClass.hasStaticInitializer(Ljava/lang/Class;)Z", |_, a| {
        if a.r(0).is_null() {
            return Err(npe());
        }
        Ok(find_declared(klass_of_mirror(a.r(0)), vm().n.clinit, vm().n.void_desc).is_some().v())
    }),
    ("java/io/ObjectInputStream.bytesToFloats([BI[FII)V", |_, a| from_bytes::<4>(a)),
    ("java/io/ObjectInputStream.bytesToDoubles([BI[DII)V", |_, a| from_bytes::<8>(a)),
    // NaNs in the canonical form, as by floatToIntBits.
    ("java/io/ObjectOutputStream.floatsToBytes([FI[BII)V", |_, a| {
        to_bytes(a, |b| {
            let v = f32::from_le_bytes(b);
            if v.is_nan() { 0x7fc00000u32.to_be_bytes() } else { v.to_be_bytes() }
        })
    }),
    ("java/io/ObjectOutputStream.doublesToBytes([DI[BII)V", |_, a| {
        to_bytes(a, |b| {
            let v = f64::from_le_bytes(b);
            if v.is_nan() { 0x7ff8000000000000u64.to_be_bytes() } else { v.to_be_bytes() }
        })
    }),
    // streams
    ("java/io/FileDescriptor.initIDs()V", NOOP),
    ("java/io/FileDescriptor.sync()V", |_, a| {
        let fd: i32 = a.r(0).get(offset!(b"java/io/FileDescriptor", b"fd", b"I"));
        blocking(|| unsafe { libc::fsync(fd) });
        Ok(0)
    }),
    ("java/io/FileInputStream.initIDs()V", NOOP),
    ("java/io/FileInputStream.open0(Ljava/lang/String;)V", |_, a| open(a, FIS, libc::O_RDONLY)),
    ("java/io/FileInputStream.read0()I", |_, a| read(a, FIS)),
    ("java/io/FileInputStream.readBytes([BII)I", |_, a| read_bytes(a, FIS)),
    ("java/io/FileInputStream.skip0(J)J", |_, a| {
        let fd = stream_fd(a, FIS)?;
        let at = seek(fd, 0, libc::SEEK_CUR)?;
        Ok((seek(fd, a.l(1), libc::SEEK_CUR)? - at).v())
    }),
    ("java/io/FileInputStream.available0()I", available),
    ("java/io/FileInputStream.close0()V", |_, a| close(a, FIS)),
    ("java/io/FileOutputStream.initIDs()V", NOOP),
    ("java/io/FileOutputStream.open0(Ljava/lang/String;Z)V", |_, a| {
        open(a, FOS, libc::O_WRONLY | libc::O_CREAT | if a.z(2) { libc::O_APPEND } else { libc::O_TRUNC })
    }),
    ("java/io/FileOutputStream.write(IZ)V", |_, a| write(a, FOS)),
    ("java/io/FileOutputStream.writeBytes([BIIZ)V", |_, a| write_bytes(a, FOS)),
    ("java/io/FileOutputStream.close0()V", |_, a| close(a, FOS)),
    ("java/io/RandomAccessFile.initIDs()V", NOOP),
    ("java/io/RandomAccessFile.open0(Ljava/lang/String;I)V", |_, a| {
        let mode = a.i(2);
        let mut f = if mode & 2 != 0 { libc::O_RDWR | libc::O_CREAT } else { libc::O_RDONLY };
        f |= if mode & 4 != 0 { libc::O_SYNC } else { 0 } | if mode & 8 != 0 { libc::O_DSYNC } else { 0 };
        open(a, RAF, f)
    }),
    ("java/io/RandomAccessFile.read0()I", |_, a| read(a, RAF)),
    ("java/io/RandomAccessFile.readBytes([BII)I", |_, a| read_bytes(a, RAF)),
    ("java/io/RandomAccessFile.write0(I)V", |_, a| write(a, RAF)),
    ("java/io/RandomAccessFile.writeBytes([BII)V", |_, a| write_bytes(a, RAF)),
    ("java/io/RandomAccessFile.getFilePointer()J", |_, a| Ok(seek(stream_fd(a, RAF)?, 0, libc::SEEK_CUR)?.v())),
    ("java/io/RandomAccessFile.seek0(J)V", |_, a| seek(stream_fd(a, RAF)?, a.l(1), libc::SEEK_SET).map(|_| 0)),
    ("java/io/RandomAccessFile.length()J", |_, a| Ok(stat(stream_fd(a, RAF)?)?.st_size.v())),
    ("java/io/RandomAccessFile.setLength(J)V", |_, a| {
        let fd = stream_fd(a, RAF)?;
        let at = seek(fd, 0, libc::SEEK_CUR)?;
        retry(|| unsafe { libc::ftruncate(fd, a.l(1)) }).map_err(io_error)?;
        if at > a.l(1) {
            seek(fd, a.l(1), libc::SEEK_SET)?;
        }
        Ok(0)
    }),
    ("java/io/RandomAccessFile.close0()V", |_, a| close(a, RAF)),
    // UnixFileSystem: (this, File, ...)
    ("java/io/UnixFileSystem.initIDs()V", NOOP),
    ("java/io/UnixFileSystem.getBooleanAttributes0(Ljava/io/File;)I", |_, a| {
        // BA_EXISTS, BA_REGULAR, BA_DIRECTORY; Java decides BA_HIDDEN.
        Ok(fs::metadata(file_path(a.r(1))?).map_or(0, |m| 1 | (m.is_file() as u64) << 1 | (m.is_dir() as u64) << 2))
    }),
    ("java/io/UnixFileSystem.checkAccess(Ljava/io/File;I)Z", |_, a| {
        // 4 read, 2 write, 1 execute, as for access(2)
        let p = CString::new(file_path(a.r(1))?.into_os_string().into_vec());
        Ok(p.is_ok_and(|p| unsafe { libc::access(p.as_ptr(), a.i(2) & 7) } == 0).v())
    }),
    ("java/io/UnixFileSystem.getLastModifiedTime(Ljava/io/File;)J", |_, a| {
        Ok(fs::metadata(file_path(a.r(1))?).map_or(0, |m| m.mtime() * 1000 + m.mtime_nsec() / 1_000_000).v())
    }),
    ("java/io/UnixFileSystem.getLength(Ljava/io/File;)J", |_, a| Ok(fs::metadata(file_path(a.r(1))?).map_or(0, |m| m.len()))),
    ("java/io/UnixFileSystem.setPermission(Ljava/io/File;IZZ)Z", |_, a| {
        let bits = (a.i(2) & 7) as u32 * if a.z(4) { 0o100 } else { 0o111 };
        chmod(&file_path(a.r(1))?, bits, a.z(3))
    }),
    ("java/io/UnixFileSystem.setReadOnly(Ljava/io/File;)Z", |_, a| chmod(&file_path(a.r(1))?, 0o222, false)),
    ("java/io/UnixFileSystem.createFileExclusively(Ljava/lang/String;)Z", |_, a| {
        match fs::File::create_new(path(a.r(1))) {
            Ok(_) => Ok(1),
            Err(e) if e.kind() == std::io::ErrorKind::AlreadyExists => Ok(0),
            Err(e) => Err(io_error(e.raw_os_error().unwrap_or(0))),
        }
    }),
    ("java/io/UnixFileSystem.delete0(Ljava/io/File;)Z", |_, a| {
        let p = file_path(a.r(1))?;
        Ok((fs::remove_file(&p).is_ok() || fs::remove_dir(&p).is_ok()).v())
    }),
    ("java/io/UnixFileSystem.list(Ljava/io/File;)[Ljava/lang/String;", |_, a| {
        let Ok(d) = fs::read_dir(file_path(a.r(1))?) else { return Ok(0) };
        let names: Vec<Vec<u8>> = d.flatten().map(|e| e.file_name().into_vec()).collect();
        Ok(string_array(&names)?.v())
    }),
    ("java/io/UnixFileSystem.createDirectory(Ljava/io/File;)Z", |_, a| Ok(fs::create_dir(file_path(a.r(1))?).is_ok().v())),
    ("java/io/UnixFileSystem.rename0(Ljava/io/File;Ljava/io/File;)Z", |_, a| Ok(fs::rename(file_path(a.r(1))?, file_path(a.r(2))?).is_ok().v())),
    ("java/io/UnixFileSystem.setLastModifiedTime(Ljava/io/File;J)Z", |_, a| {
        let t = UNIX_EPOCH + Duration::from_millis(a.l(2).max(0) as u64);
        Ok(fs::File::open(file_path(a.r(1))?).and_then(|f| f.set_modified(t)).is_ok().v())
    }),
    ("java/io/UnixFileSystem.getSpace(Ljava/io/File;I)J", |_, a| {
        let Ok(p) = CString::new(file_path(a.r(1))?.into_os_string().into_vec()) else { return Ok(0) };
        let mut s: libc::statvfs = unsafe { std::mem::zeroed() };
        if unsafe { libc::statvfs(p.as_ptr(), &mut s) } != 0 {
            return Ok(0);
        }
        Ok(s.f_frsize as u64 * [s.f_blocks, s.f_bfree, s.f_bavail][a.i(2) as usize & 3] as u64)
    }),
    ("java/io/UnixFileSystem.canonicalize0(Ljava/lang/String;)Ljava/lang/String;", canonicalize),
    // environment
    ("java/lang/ProcessEnvironment.environ()[[B", |_, _| {
        // Alternating names and values.
        let v: Vec<OsString> = std::env::vars_os().flat_map(|(k, v)| [k, v]).collect();
        let r = new_array(boot_class(b"[[B")?, v.len() as i32)?;
        for (i, s) in v.iter().enumerate() {
            r.set_elem(i, new_byte_array(s.as_bytes())?);
        }
        Ok(r.v())
    }),
    ("java/util/TimeZone.getSystemTimeZoneID(Ljava/lang/String;)Ljava/lang/String;", |_, _| Ok(new_string(time_zone().as_bytes())?.v())),
    ("java/util/TimeZone.getSystemGMTOffsetID()Ljava/lang/String;", |_, _| Ok(new_string(b"GMT")?.v())),
    // Performance counters live in plain heap buffers: nothing outside the
    // process reads them.
    ("sun/misc/Perf.createLong(Ljava/lang/String;IIJ)Ljava/nio/ByteBuffer;", |_, a| {
        let b = handle(Ref(call_static(b"java/nio/ByteBuffer", b"allocate", b"(I)Ljava/nio/ByteBuffer;", &[8])? as u32));
        call_virtual(b.get(), b"putLong", b"(IJ)Ljava/nio/ByteBuffer;", &[b.get().v(), 0, a.raw(4)])?;
        Ok(b.get().v())
    }),
];

// ------------------------------------------------------------- streams

#[derive(Clone, Copy)]
enum Stream {
    In,
    Out,
    Raf,
}
const FIS: Stream = Stream::In;
const FOS: Stream = Stream::Out;
const RAF: Stream = Stream::Raf;

fn fd_object(a: Args, s: Stream) -> R<Ref> {
    Ok(a.r(0).get_ref(match s {
        Stream::In => offset!(b"java/io/FileInputStream", b"fd", b"Ljava/io/FileDescriptor;"),
        Stream::Out => offset!(b"java/io/FileOutputStream", b"fd", b"Ljava/io/FileDescriptor;"),
        Stream::Raf => offset!(b"java/io/RandomAccessFile", b"fd", b"Ljava/io/FileDescriptor;"),
    }))
}
fn stream_fd(a: Args, s: Stream) -> R<i32> {
    let o = fd_object(a, s)?;
    let fd = if o.is_null() { -1 } else { o.get(offset!(b"java/io/FileDescriptor", b"fd", b"I")) };
    if fd < 0 { Err(throw("java/io/IOException", "Stream Closed")) } else { Ok(fd) }
}
pub fn io_error(errno: i32) -> Throw {
    throw("java/io/IOException", &describe(errno))
}

/// Paths are the string's UTF-8 bytes.
fn path(s: Ref) -> PathBuf {
    OsString::from_vec(utf8(s, false)).into()
}
fn file_path(f: Ref) -> R<PathBuf> {
    if f.is_null() {
        return Err(npe());
    }
    Ok(path(f.get_ref(offset!(b"java/io/File", b"path", b"Ljava/lang/String;"))))
}

/// open(2) with HotSpot's error messages; directories are refused.
fn open(a: Args, s: Stream, flags: i32) -> R<u64> {
    let name = utf8(a.r(1), false);
    let fail = |e: &str| throw("java/io/FileNotFoundException", &format!("{} ({e})", Show(&name)));
    let p = CString::new(name.clone()).map_err(|_| fail("Invalid file path"))?;
    let fd = retry(|| unsafe { libc::open(p.as_ptr(), flags | libc::O_CLOEXEC, 0o666) }).map_err(|e| fail(&describe(e)))?;
    if stat(fd)?.st_mode & libc::S_IFMT == libc::S_IFDIR {
        unsafe { libc::close(fd) };
        return Err(fail("Is a directory"));
    }
    let o = fd_object(a, s)?;
    if !o.is_null() {
        o.set(offset!(b"java/io/FileDescriptor", b"fd", b"I"), fd);
    }
    Ok(0)
}
fn close(a: Args, s: Stream) -> R<u64> {
    let o = fd_object(a, s)?;
    let off = offset!(b"java/io/FileDescriptor", b"fd", b"I");
    if o.is_null() || o.get::<i32>(off) < 0 {
        return Ok(0);
    }
    let fd: i32 = o.get(off);
    o.set(off, -1);
    // Closing System.in, out or err must not free the descriptor number.
    if fd > 2 {
        unsafe { libc::close(fd) };
    }
    Ok(0)
}

/// The array range (args[i], args[i+1], args[i+2]).
pub fn byte_range(a: Args, i: usize, error: &str) -> R<&'static mut [u8]> {
    let (r, off, len) = (a.r(i), a.i(i + 1), a.i(i + 2));
    if r.is_null() {
        return Err(npe());
    }
    if off < 0 || len < 0 || off as i64 + len as i64 > r.len() as i64 {
        return Err(throw_new(error));
    }
    Ok(&mut r.data::<u8>()[off as usize..][..len as usize])
}

/// Regular files are read straight into the array. Anything else can block,
/// so that is done outside the VM, through a buffer.
fn read_bytes(a: Args, s: Stream) -> R<u64> {
    let dst = byte_range(a, 1, "java/lang/IndexOutOfBoundsException")?;
    if dst.is_empty() {
        return Ok(0);
    }
    let fd = stream_fd(a, s)?;
    let n = if stat(fd)?.st_mode & libc::S_IFMT == libc::S_IFREG {
        retry(|| unsafe { libc::read(fd, dst.as_mut_ptr() as *mut _, dst.len()) }).map_err(io_error)?
    } else {
        let mut buf = vec![0u8; dst.len().min(64 << 10)];
        let n = blocking(|| retry(|| unsafe { libc::read(fd, buf.as_mut_ptr() as *mut _, buf.len()) })).map_err(io_error)?;
        a.r(1).data::<u8>()[a.i(2) as usize..][..n as usize].copy_from_slice(&buf[..n as usize]);
        n
    };
    Ok(if n == 0 { (-1).v() } else { n as u64 })
}
fn read(a: Args, s: Stream) -> R<u64> {
    let fd = stream_fd(a, s)?;
    let mut b = 0u8;
    let n = blocking(|| retry(|| unsafe { libc::read(fd, &raw mut b as *mut _, 1) })).map_err(io_error)?;
    Ok(if n == 0 { (-1).v() } else { b as u64 })
}
fn write_all(fd: i32, mut b: &[u8]) -> R<u64> {
    while !b.is_empty() {
        let n = retry(|| unsafe { libc::write(fd, b.as_ptr() as *const _, b.len()) }).map_err(io_error)?;
        b = &b[n as usize..];
    }
    Ok(0)
}
fn write_bytes(a: Args, s: Stream) -> R<u64> {
    let b = byte_range(a, 1, "java/lang/IndexOutOfBoundsException")?;
    write_all(stream_fd(a, s)?, b)
}
fn write(a: Args, s: Stream) -> R<u64> {
    write_all(stream_fd(a, s)?, &[a.raw(1) as u8])
}
fn seek(fd: i32, off: i64, whence: i32) -> R<i64> {
    retry(|| unsafe { libc::lseek(fd, off, whence) }).map_err(io_error)
}
fn stat(fd: i32) -> R<libc::stat> {
    let mut st: libc::stat = unsafe { std::mem::zeroed() };
    retry(|| unsafe { libc::fstat(fd, &mut st) }).map_err(io_error)?;
    Ok(st)
}
fn available(_: T, a: Args) -> R<u64> {
    let fd = stream_fd(a, FIS)?;
    let st = stat(fd)?;
    if st.st_mode & libc::S_IFMT == libc::S_IFREG {
        let left = st.st_size - seek(fd, 0, libc::SEEK_CUR)?;
        return Ok((left.clamp(0, i32::MAX as i64) as i32).v());
    }
    let mut n = 0i32;
    Ok(if unsafe { libc::ioctl(fd, libc::FIONREAD, &mut n) } == 0 { n.v() } else { 0 })
}

// ------------------------------------------------------------- file system

fn chmod(p: &Path, bits: u32, on: bool) -> R<u64> {
    let Ok(m) = fs::metadata(p) else { return Ok(0) };
    let old = m.mode() & 0o7777;
    let new = if on { old | bits } else { old & !bits };
    Ok(fs::set_permissions(p, fs::Permissions::from_mode(new)).is_ok().v())
}

/// Resolve the longest existing prefix and append the rest; Java collapses
/// "." and ".." in that.
fn canonicalize(_: T, a: Args) -> R<u64> {
    let p = path(a.r(1));
    let mut prefix = p.as_path();
    loop {
        if let Ok(real) = fs::canonicalize(prefix) {
            let rest = p.strip_prefix(prefix).unwrap();
            let full = if rest.as_os_str().is_empty() { real } else { real.join(rest) };
            return Ok(new_string(full.as_os_str().as_bytes())?.v());
        }
        match prefix.parent() {
            Some(q) => prefix = q,
            None => return Ok(a.raw(1)),
        }
    }
}

/// $TZ, else the zone /etc/localtime links to, else /etc/timezone, else UTC.
fn time_zone() -> String {
    if let Ok(tz) = std::env::var("TZ") {
        if !tz.is_empty() {
            return tz.trim_start_matches(':').into();
        }
    }
    if let Ok(p) = fs::read_link("/etc/localtime") {
        if let Some((_, z)) = p.to_string_lossy().split_once("zoneinfo/") {
            return z.into();
        }
    }
    match fs::read_to_string("/etc/timezone") {
        Ok(s) if !s.trim().is_empty() => s.trim().into(),
        _ => "UTC".into(),
    }
}

// ------------------------------------------------------------- serialization

/// Checks that [at, at + n) is inside the array.
fn check_range(arr: Ref, at: i32, n: i64) -> R<()> {
    if arr.is_null() {
        return Err(npe());
    }
    if at < 0 || n < 0 || at as i64 + n > arr.len() as i64 {
        return Err(throw_new("java/lang/ArrayIndexOutOfBoundsException"));
    }
    Ok(())
}
/// (byte[] src, at, X[] dst, at, n), from big-endian. The elements are
/// `[u8; N]`s here: arrays are only 4-byte aligned.
fn from_bytes<const N: usize>(a: Args) -> R<u64> {
    let n = a.i(4) as i64;
    check_range(a.r(0), a.i(1), n * N as i64)?;
    check_range(a.r(2), a.i(3), n)?;
    let dst = a.r(2).data_ptr() as *mut [u8; N];
    for (i, b) in a.r(0).data::<u8>()[a.i(1) as usize..].chunks_exact(N).take(n as usize).enumerate() {
        let mut v: [u8; N] = b.try_into().unwrap();
        v.reverse();
        unsafe { *dst.add(a.i(3) as usize + i) = v };
    }
    Ok(0)
}
/// (X[] src, at, byte[] dst, at, n), to big-endian.
fn to_bytes<const N: usize>(a: Args, f: fn([u8; N]) -> [u8; N]) -> R<u64> {
    let n = a.i(4) as i64;
    check_range(a.r(0), a.i(1), n)?;
    check_range(a.r(2), a.i(3), n * N as i64)?;
    let src = a.r(0).data_ptr() as *const [u8; N];
    for (i, b) in a.r(2).data::<u8>()[a.i(3) as usize..].chunks_exact_mut(N).take(n as usize).enumerate() {
        b.copy_from_slice(&f(unsafe { *src.add(a.i(1) as usize + i) }));
    }
    Ok(0)
}
