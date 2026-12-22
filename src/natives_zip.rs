//! java.util.zip natives: ZipFile over a mapped central directory (see
//! zipindex.rs), Inflater and Deflater (zlib-rs), CRC32 and Adler32.
//!
//! Native handles are addresses passed to Java as longs. A `jzentry` is the
//! address of the entry's record in the mapped directory, so entries cost
//! nothing until Java asks for one, and freeing one is a no-op.
use crate::natives::{Entry, NOOP, ZERO, string_array};
use crate::natives_io::byte_range;
use crate::offset;
use crate::threads;
use crate::types::*;
use crate::vm::*;
use crate::zipindex::{self, HEADER_LEN, LOCAL_HEADER_LEN, ZipIndex, le16};
use flate2::{Compress, Compression, Decompress, FlushCompress, FlushDecompress, Status};
use std::os::unix::fs::FileExt;

const AIOOBE: &str = "java/lang/ArrayIndexOutOfBoundsException";

pub const ENTRIES: &[Entry] = &[
    ("java/util/zip/ZipFile.initIDs()V", NOOP),
    ("java/util/zip/ZipFile.open(Ljava/lang/String;IJZ)J", zip_open),
    ("java/util/zip/ZipFile.getTotal(J)I", |_, a| Ok(at::<Zip>(a, 0).index.records.len() as u64)),
    ("java/util/zip/ZipFile.startsWithLOC(J)Z", |_, a| Ok(at::<Zip>(a, 0).index.starts_with_loc.v())),
    ("java/util/zip/ZipFile.getManifestNum(J)I", |_, a| Ok(at::<Zip>(a, 0).index.manifest_num.v())),
    ("java/util/zip/ZipFile.getEntry(J[B)J", |_, a| Ok(find(&at::<Zip>(a, 0).index, a.r(1).data(), false))),
    ("java/util/zip/ZipFile.getEntry(J[BZ)J", |_, a| Ok(find(&at::<Zip>(a, 0).index, a.r(1).data(), a.z(2)))),
    ("java/util/zip/ZipFile.getEntry(Ljava/lang/String;)Ljava/util/zip/ZipEntry;", get_entry),
    ("java/util/zip/ZipFile.freeEntry(JJ)V", NOOP),
    ("java/util/zip/ZipFile.getNextEntry(JI)J", |_, a| {
        let x = &at::<Zip>(a, 0).index;
        Ok(x.records.get(a.i(1) as usize).map_or(0, |&off| x.record(off).as_ptr() as u64))
    }),
    ("java/util/zip/ZipFile.close(J)V", |_, a| {
        free::<Zip>(a.l(0));
        Ok(0)
    }),
    ("java/util/zip/ZipFile.read(JJJ[BII)I", zip_read),
    ("java/util/zip/ZipFile.getEntryTime(J)J", |_, a| Ok(entry(a.l(0)).time as u64)),
    ("java/util/zip/ZipFile.getEntryCrc(J)J", |_, a| Ok(entry(a.l(0)).crc as u64)),
    ("java/util/zip/ZipFile.getEntryCSize(J)J", |_, a| Ok(stored(&entry(a.l(0))))),
    ("java/util/zip/ZipFile.getEntrySize(J)J", |_, a| Ok(entry(a.l(0)).size)),
    ("java/util/zip/ZipFile.getEntryMethod(J)I", |_, a| Ok(entry(a.l(0)).method as u64)),
    ("java/util/zip/ZipFile.getEntryFlag(J)I", |_, a| Ok(entry(a.l(0)).flag as u64)),
    ("java/util/zip/ZipFile.getCommentBytes(J)[B", |_, a| bytes_or_null(&at::<Zip>(a, 0).index.comment)),
    ("java/util/zip/ZipFile.getEntryBytes(JI)[B", |_, a| {
        let e = entry(a.l(0));
        match a.i(1) {
            0 => Ok(new_byte_array(e.name)?.v()),
            1 => bytes_or_null(e.extra),
            _ => bytes_or_null(e.comment),
        }
    }),
    ("java/util/zip/ZipFile.getZipMessage(J)Ljava/lang/String;", ZERO),
    ("java/util/jar/JarFile.getMetaInfEntryNames()[Ljava/lang/String;", |_, a| {
        let z: u64 = a.r(0).get(offset!(b"java/util/zip/ZipFile", b"jzfile", b"J"));
        let x = &unsafe { &*(z as *const Zip) }.index;
        let names = x.records.iter().map(|&r| x.entry(r).name);
        let v: Vec<&[u8]> = names.filter(|n| n.len() >= 9 && n[..9].eq_ignore_ascii_case(b"META-INF/")).collect();
        if v.is_empty() { Ok(0) } else { Ok(string_array(&v)?.v()) }
    }),
    ("java/util/zip/Inflater.initIDs()V", NOOP),
    ("java/util/zip/Inflater.init(Z)J", |_, a| Ok(leak(Inflate { z: None, done: false, nowrap: a.z(0), adler: 1 }))),
    ("java/util/zip/Inflater.setDictionary(J[BII)V", |_, a| {
        let x = at::<Inflate>(a, 0);
        x.stream().set_dictionary(byte_range(a, 1, AIOOBE)?).map_err(|_| illegal())?;
        x.adler = 1;
        Ok(0)
    }),
    ("java/util/zip/Inflater.inflateBytes(J[BII)I", inflate),
    ("java/util/zip/Inflater.getAdler(J)I", |_, a| Ok(at::<Inflate>(a, 0).adler as u64)),
    ("java/util/zip/Inflater.reset(J)V", |_, a| {
        let x = at::<Inflate>(a, 0);
        // Mostly a stream has ended, and `z` is gone already.
        if let Some(z) = &mut x.z {
            z.reset(!x.nowrap);
        }
        x.done = false;
        x.adler = 1;
        Ok(0)
    }),
    ("java/util/zip/Inflater.end(J)V", |_, a| {
        free::<Inflate>(a.l(0));
        Ok(0)
    }),
    ("java/util/zip/Deflater.initIDs()V", NOOP),
    ("java/util/zip/Deflater.init(IIZ)J", |_, a| Ok(leak(Deflate { z: Compress::new(level(a.i(0)), !a.z(2)), adler: 1 }))),
    ("java/util/zip/Deflater.setDictionary(J[BII)V", |_, a| {
        let x = at::<Deflate>(a, 0);
        x.adler = x.z.set_dictionary(byte_range(a, 1, AIOOBE)?).map_err(|_| illegal())?;
        Ok(0)
    }),
    ("java/util/zip/Deflater.deflateBytes(J[BIII)I", deflate),
    ("java/util/zip/Deflater.getAdler(J)I", |_, a| Ok(at::<Deflate>(a, 0).adler as u64)),
    ("java/util/zip/Deflater.reset(J)V", |_, a| {
        let x = at::<Deflate>(a, 0);
        x.z.reset();
        x.adler = 1;
        Ok(0)
    }),
    ("java/util/zip/Deflater.end(J)V", |_, a| {
        free::<Deflate>(a.l(0));
        Ok(0)
    }),
    ("java/util/zip/CRC32.update(II)I", |_, a| Ok(crc32(a.raw(0), &[a.raw(1) as u8]))),
    ("java/util/zip/CRC32.updateBytes(I[BII)I", |_, a| Ok(crc32(a.raw(0), byte_range(a, 1, AIOOBE)?))),
    ("java/util/zip/CRC32.updateByteBuffer(IJII)I", |_, a| Ok(crc32(a.raw(0), native_range(a)))),
    ("java/util/zip/Adler32.update(II)I", |_, a| Ok(adler32(a.raw(0) as u32, &[a.raw(1) as u8]) as u64)),
    ("java/util/zip/Adler32.updateBytes(I[BII)I", |_, a| Ok(adler32(a.raw(0) as u32, byte_range(a, 1, AIOOBE)?) as u64)),
    ("java/util/zip/Adler32.updateByteBuffer(IJII)I", |_, a| Ok(adler32(a.raw(0) as u32, native_range(a)) as u64)),
];

fn leak<X>(x: X) -> u64 {
    Box::into_raw(Box::new(x)) as u64
}
fn free<X>(p: i64) {
    drop(unsafe { Box::from_raw(p as *mut X) });
}
/// The native object whose address is argument `i`, or the one after
/// `this`: Inflater's and Deflater's natives are static but for the calls
/// below, which pass their own index.
fn at<X>(a: Args, i: usize) -> &'static mut X {
    unsafe { &mut *(a.l(i) as *mut X) }
}
fn illegal() -> Throw {
    throw_new("java/lang/IllegalArgumentException")
}
fn bytes_or_null(b: &[u8]) -> R<u64> {
    if b.is_empty() { Ok(0) } else { Ok(new_byte_array(b)?.v()) }
}
/// (address, offset, length) at argument 1.
fn native_range(a: Args) -> &'static [u8] {
    unsafe { std::slice::from_raw_parts((a.l(1) + a.i(2) as i64) as *const u8, a.i(3) as usize) }
}

// ------------------------------------------------------------- ZipFile

struct Zip {
    index: ZipIndex,
    /// Where entries' data starts takes a read of their local header: a
    /// small cache of (header offset, data offset).
    starts: [(u64, u64); 16],
}

fn entry(jzentry: i64) -> zipindex::Entry {
    let p = jzentry as *const u8;
    unsafe {
        let h = std::slice::from_raw_parts(p, HEADER_LEN);
        let n = HEADER_LEN + le16(&h[28..]) + le16(&h[30..]) + le16(&h[32..]);
        zipindex::entry_at(std::slice::from_raw_parts(p, n))
    }
}
/// Bytes the entry takes in the file.
fn stored(e: &zipindex::Entry) -> u64 {
    if e.method == 0 { e.size } else { e.csize }
}

fn zip_open(_: T, a: Args) -> R<u64> {
    let name = String::from_utf8_lossy(&utf8(a.r(0), false)).into_owned();
    match ZipIndex::open(name.as_ref(), false) {
        Ok(index) => Ok(leak(Zip { index, starts: [(u64::MAX, 0); 16] })),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Err(throw("java/io/FileNotFoundException", &format!("{name} (No such file or directory)"))),
        Err(_) => Err(throw("java/util/zip/ZipException", "error in opening zip file")),
    }
}

/// `add_slash`: also try "name/", a directory entry.
fn find(x: &ZipIndex, name: &[u8], add_slash: bool) -> u64 {
    let mut r = x.find(name);
    if r.is_none() && add_slash && name.last().is_some_and(|&c| c != b'/') {
        r = x.find(&[name, b"/"].concat());
    }
    r.map_or(0, |off| x.record(off).as_ptr() as u64)
}

/// ZipFile.getEntry(String): class loaders probe every jar on their path,
/// and nearly every probe misses. The JDK's code encodes the name in Java
/// first; here an ASCII name is looked up directly. Other names, and every
/// hit, go through the JDK's ZipCoder and getZipEntry.
fn get_entry(_: T, a: Args) -> R<u64> {
    if a.r(1).is_null() {
        return Err(throw("java/lang/NullPointerException", "name"));
    }
    threads::enter(a.r(0))?;
    let r = get_entry_locked(a);
    let e = std::mem::replace(&mut cur().exception, Ref::NULL);
    let _ = threads::exit(a.r(0));
    cur().exception = e;
    r
}
fn get_entry_locked(a: Args) -> R<u64> {
    let z: u64 = a.r(0).get(offset!(b"java/util/zip/ZipFile", b"jzfile", b"J"));
    if z == 0 {
        return Err(throw("java/lang/IllegalStateException", "zip file closed"));
    }
    let x = &unsafe { &*(z as *const Zip) }.index;
    let chars = string_chars(a.r(1));
    let e = if chars.iter().all(|&c| c < 0x80) {
        let name: Vec<u8> = chars.iter().map(|&c| c as u8).collect();
        find(x, &name, true)
    } else {
        let zc = a.r(0).get_ref(offset!(b"java/util/zip/ZipFile", b"zc", b"Ljava/util/zip/ZipCoder;"));
        let b = Ref(call_virtual(zc, b"getBytes", b"(Ljava/lang/String;)[B", &[zc.v(), a.raw(1)])? as u32);
        find(x, b.data(), true)
    };
    if e == 0 {
        return Ok(0);
    }
    // With `ensuretrailingslash` the entry keeps its stored name ("dir/").
    let keep = get_static(b"java/util/zip/ZipFile", b"ensuretrailingslash", b"Z")? & 1 != 0;
    let get = declared(boot_class(b"java/util/zip/ZipFile")?, b"getZipEntry", b"(Ljava/lang/String;J)Ljava/util/zip/ZipEntry;")?;
    call(get, &[a.raw(0), if keep { 0 } else { a.raw(1) }, e])
}

/// read(jzfile, jzentry, pos, b, off, len): raw entry bytes from `pos`.
fn zip_read(_: T, a: Args) -> R<u64> {
    let z = at::<Zip>(a, 0);
    let e = entry(a.l(1));
    let pos = a.l(2) as u64;
    let dst = byte_range(a, 3, AIOOBE)?;
    let zip_error = |m| throw("java/util/zip/ZipException", m);
    let c = &mut z.starts[(e.loc_offset >> 4) as usize % 16];
    if c.0 != e.loc_offset {
        let mut loc = [0; LOCAL_HEADER_LEN];
        z.index.file.read_exact_at(&mut loc, e.loc_offset).map_err(|_| zip_error("invalid LOC header"))?;
        let start = zipindex::data_offset(&loc, e.loc_offset).ok_or_else(|| zip_error("invalid LOC header (bad signature)"))?;
        *c = (e.loc_offset, start);
    }
    let left = stored(&e).saturating_sub(pos);
    if left == 0 {
        return Ok((-1).v());
    }
    let n = left.min(dst.len() as u64) as usize;
    Ok(z.index.file.read_at(&mut dst[..n], c.1 + pos).map_err(|_| zip_error("read error"))? as u64)
}

// ------------------------------------------------------------- Inflater, Deflater

struct Inflate {
    /// Exists only while a stream is being read: it takes 40 KB, and many
    /// programs leave their finished streams unclosed.
    z: Option<Decompress>,
    done: bool,
    nowrap: bool,
    adler: u32,
}
impl Inflate {
    fn stream(&mut self) -> &mut Decompress {
        self.z.get_or_insert_with(|| Decompress::new(!self.nowrap))
    }
}
struct Deflate {
    z: Compress,
    adler: u32,
}
fn level(l: i32) -> Compression {
    if (0..=9).contains(&l) { Compression::new(l as u32) } else { Compression::default() }
}

/// The input range in this.buf, off and len.
macro_rules! input {
    ($this:expr, $class:literal) => {{
        let (off, len) = (offset!($class, b"off", b"I"), offset!($class, b"len", b"I"));
        let buf = $this.get_ref(offset!($class, b"buf", b"[B"));
        let (o, n) = ($this.get::<i32>(off), $this.get::<i32>(len));
        if buf.is_null() {
            return Err(npe());
        }
        if o < 0 || n < 0 || o as i64 + n as i64 > buf.len() as i64 {
            return Err(throw_new(AIOOBE));
        }
        let consumed = move |this: Ref, k: usize| {
            this.set(off, o + k as i32);
            this.set(len, n - k as i32);
        };
        (&buf.data::<u8>()[o as usize..][..n as usize], consumed)
    }};
}

/// inflateBytes(addr, b, off, len)
fn inflate(_: T, a: Args) -> R<u64> {
    let this = a.r(0);
    let x = at::<Inflate>(a, 1);
    let out = byte_range(a, 2, AIOOBE)?;
    let (input, consumed) = input!(this, b"java/util/zip/Inflater");
    let finished = offset!(b"java/util/zip/Inflater", b"finished", b"Z");
    if x.done {
        this.set(finished, 1u8);
        return Ok(0);
    }
    let z = x.stream();
    let (i0, o0) = (z.total_in(), z.total_out());
    let r = z.decompress(input, out, FlushDecompress::Sync);
    let wrote = (z.total_out() - o0) as usize;
    consumed(this, (z.total_in() - i0) as usize);
    match r {
        Ok(Status::StreamEnd) => {
            this.set(finished, 1u8);
            x.done = true;
            x.z = None;
        }
        Ok(_) => {}
        Err(e) => match e.needs_dictionary() {
            Some(id) => {
                x.adler = id;
                this.set(offset!(b"java/util/zip/Inflater", b"needDict", b"Z"), 1u8);
                return Ok(0);
            }
            None => return Err(throw_opt("java/util/zip/DataFormatException", e.message())),
        },
    }
    if !x.nowrap {
        x.adler = adler32(x.adler, &out[..wrote]);
    }
    Ok(wrote as u64)
}

/// deflateBytes(addr, b, off, len, flush)
fn deflate(_: T, a: Args) -> R<u64> {
    let this = a.r(0);
    let x = at::<Deflate>(a, 1);
    let out = byte_range(a, 2, AIOOBE)?;
    let (input, consumed) = input!(this, b"java/util/zip/Deflater");
    let set = offset!(b"java/util/zip/Deflater", b"setParams", b"Z");
    if this.get::<u8>(set) != 0 {
        let l: i32 = this.get(offset!(b"java/util/zip/Deflater", b"level", b"I"));
        let _ = x.z.set_level(level(l));
        this.set(set, 0u8);
    }
    let flush = if this.get::<u8>(offset!(b"java/util/zip/Deflater", b"finish", b"Z")) != 0 {
        FlushCompress::Finish
    } else {
        match a.i(5) {
            2 => FlushCompress::Sync,
            3 => FlushCompress::Full,
            _ => FlushCompress::None,
        }
    };
    let (i0, o0) = (x.z.total_in(), x.z.total_out());
    let r = x.z.compress(input, out, flush);
    let (took, wrote) = ((x.z.total_in() - i0) as usize, x.z.total_out() - o0);
    x.adler = adler32(x.adler, &input[..took]);
    consumed(this, took);
    if let Ok(Status::StreamEnd) = r {
        this.set(offset!(b"java/util/zip/Deflater", b"finished", b"Z"), 1u8);
    }
    Ok(wrote)
}

// ------------------------------------------------------------- checksums

fn crc32(prev: u64, b: &[u8]) -> u64 {
    let mut h = crc32fast::Hasher::new_with_initial(prev as u32);
    h.update(b);
    h.finalize() as u64
}
fn adler32(prev: u32, b: &[u8]) -> u32 {
    let (mut x, mut y) = (prev & 0xffff, prev >> 16);
    // The most bytes before the sums can overflow 32 bits.
    for chunk in b.chunks(5552) {
        for &c in chunk {
            x += c as u32;
            y += x;
        }
        x %= 65521;
        y %= 65521;
    }
    y << 16 | x
}
