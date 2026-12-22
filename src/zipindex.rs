//! A zip archive's central directory, indexed by name without per-entry
//! objects: the directory stays memory-mapped and the index holds just each
//! record's u32 offset into it, once in directory order (`records`) and once
//! in a hash set that hashes the name in place.
//!
//! Used by the boot class path, which maps the whole jar, and by
//! java.util.zip.ZipFile, which maps only the directory and reads entry data
//! with pread, like the JDK's own zip_util.
use hashbrown::HashTable;
use std::fs::File;
use std::hash::Hasher;
use std::os::fd::AsRawFd;
use std::os::unix::fs::FileExt;

pub struct ZipIndex {
    pub file: File,
    map: (usize, usize),
    cen: &'static [u8],
    /// The whole file when it was mapped whole, else empty.
    pub data: &'static [u8],
    pub records: Vec<u32>,
    names: HashTable<u32>,
    pub comment: Box<[u8]>,
    pub starts_with_loc: bool,
    pub manifest_num: i32,
}

pub const HEADER_LEN: usize = 46;
pub const LOCAL_HEADER_LEN: usize = 30;
const LOC_SIG: u32 = 0x04034b50;

pub fn le16(b: &[u8]) -> usize {
    u16::from_le_bytes([b[0], b[1]]) as usize
}
pub fn le32(b: &[u8]) -> u32 {
    u32::from_le_bytes([b[0], b[1], b[2], b[3]])
}
pub fn le64(b: &[u8]) -> u64 {
    u64::from_le_bytes(b[..8].try_into().unwrap())
}
fn name_at(cen: &'static [u8], off: u32) -> &'static [u8] {
    let h = &cen[off as usize..];
    &h[HEADER_LEN..][..le16(&h[28..])]
}
fn hash(s: &[u8]) -> u64 {
    let mut h = rustc_hash::FxHasher::default();
    h.write(s);
    h.finish()
}
fn bad(what: &str) -> std::io::Error {
    std::io::Error::new(std::io::ErrorKind::InvalidData, what)
}

impl ZipIndex {
    pub fn open(path: &std::path::Path, map_all: bool) -> std::io::Result<ZipIndex> {
        let file = File::open(path)?;
        let size = file.metadata()?.len();
        if size < 22 {
            return Err(bad("error in opening zip file"));
        }
        // The end record is usually the last 22 bytes; a comment (at most
        // 64 KiB) can push it further back.
        let mut tail = vec![0; size.min(1024) as usize];
        let n = tail.len() as u64;
        file.read_exact_at(&mut tail, size - n)?;
        let mut e = find_end(&tail);
        if e.is_none() && (tail.len() as u64) < size {
            tail = vec![0; size.min(0xffff + 22) as usize];
            let n = tail.len() as u64;
        file.read_exact_at(&mut tail, size - n)?;
            e = find_end(&tail);
        }
        let e = e.ok_or_else(|| bad("error in opening zip file"))?;
        let mut total = le16(&tail[e + 10..]) as u64;
        let mut cen_size = le32(&tail[e + 12..]) as u64;
        let mut cen_off = le32(&tail[e + 16..]) as u64;
        let comment_len = le16(&tail[e + 20..]).min(tail.len() - e - 22);
        if e >= 20 && le32(&tail[e - 20..]) == 0x07064b50 {
            let mut rec = [0u8; 56];
            file.read_exact_at(&mut rec, le64(&tail[e - 12..]))?;
            if le32(&rec) == 0x06064b50 {
                total = le64(&rec[32..]);
                cen_size = le64(&rec[40..]);
                cen_off = le64(&rec[48..]);
            }
        }
        if cen_off + cen_size > size || cen_size > u32::MAX as u64 {
            return Err(bad("invalid central directory"));
        }
        let map_off = if map_all { 0 } else { cen_off & !0xffff };
        let map_len = ((if map_all { size } else { cen_off + cen_size - map_off }) as usize).max(1);
        let p = unsafe { libc::mmap(std::ptr::null_mut(), map_len, libc::PROT_READ, libc::MAP_PRIVATE, file.as_raw_fd(), map_off as i64) };
        if p == libc::MAP_FAILED {
            return Err(std::io::Error::last_os_error());
        }
        let all: &'static [u8] = unsafe { std::slice::from_raw_parts(p as *const u8, map_len) };
        let cen = &all[(cen_off - map_off) as usize..][..cen_size as usize];
        let cap = total.min(cen_size / HEADER_LEN as u64) as usize;
        let mut sig = [0u8; 4];
        let _ = file.read_exact_at(&mut sig, 0);
        let mut z = ZipIndex {
            file,
            map: (p as usize, map_len),
            cen,
            data: if map_all { all } else { &[] },
            records: Vec::with_capacity(cap),
            names: HashTable::with_capacity(cap),
            comment: tail[e + 22..][..comment_len].into(),
            starts_with_loc: le32(&sig) == LOC_SIG,
            manifest_num: 0,
        };
        let mut p = 0;
        while p + HEADER_LEN <= cen.len() && le32(&cen[p..]) == 0x02014b50 {
            let h = &cen[p..];
            let end = p + HEADER_LEN + le16(&h[28..]) + le16(&h[30..]) + le16(&h[32..]);
            if end > cen.len() {
                return Err(bad("invalid central directory"));
            }
            let off = p as u32;
            z.records.push(off);
            let name = name_at(cen, off);
            // Like zip_util, the first of duplicate names wins.
            let hv = hash(name);
            if z.names.find(hv, |&o| name_at(cen, o) == name).is_none() {
                z.names.insert_unique(hv, off, |&o| hash(name_at(cen, o)));
            }
            if name.eq_ignore_ascii_case(b"META-INF/MANIFEST.MF") {
                z.manifest_num += 1;
            }
            p = end;
        }
        Ok(z)
    }

    /// Offset of the record named `name`.
    pub fn find(&self, name: &[u8]) -> Option<u32> {
        self.names.find(hash(name), |&o| name_at(self.cen, o) == name).copied()
    }
    pub fn entry(&self, off: u32) -> Entry {
        entry_at(&self.cen[off as usize..])
    }
    pub fn record(&self, off: u32) -> &'static [u8] {
        &self.cen[off as usize..]
    }
}

impl Drop for ZipIndex {
    fn drop(&mut self) {
        unsafe { libc::munmap(self.map.0 as *mut _, self.map.1) };
    }
}

fn find_end(tail: &[u8]) -> Option<usize> {
    (0..=tail.len().checked_sub(22)?).rev().find(|&e| le32(&tail[e..]) == 0x06054b50)
}

/// The decoded fields of one central directory record.
pub struct Entry {
    pub name: &'static [u8],
    pub extra: &'static [u8],
    pub comment: &'static [u8],
    pub flag: u16,
    pub method: u16,
    pub time: u32,
    pub crc: u32,
    pub csize: u64,
    pub size: u64,
    pub loc_offset: u64,
}

/// Decodes the record that `h` starts with (ZIP64 sizes included).
pub fn entry_at(h: &'static [u8]) -> Entry {
    let (nlen, elen, clen) = (le16(&h[28..]), le16(&h[30..]), le16(&h[32..]));
    let extra = &h[HEADER_LEN + nlen..][..elen];
    let mut e = Entry {
        name: &h[HEADER_LEN..][..nlen],
        extra,
        comment: &h[HEADER_LEN + nlen + elen..][..clen],
        flag: le16(&h[8..]) as u16,
        method: le16(&h[10..]) as u16,
        time: le32(&h[12..]),
        crc: le32(&h[16..]),
        csize: le32(&h[20..]) as u64,
        size: le32(&h[24..]) as u64,
        loc_offset: le32(&h[42..]) as u64,
    };
    const BIG: u64 = 0xffff_ffff;
    if e.size == BIG || e.csize == BIG || e.loc_offset == BIG {
        let mut i = 0;
        while i + 4 <= extra.len() {
            let sz = le16(&extra[i + 2..]);
            if i + 4 + sz > extra.len() {
                break;
            }
            if le16(&extra[i..]) == 1 {
                let mut d = &extra[i + 4..][..sz];
                for f in [&mut e.size, &mut e.csize, &mut e.loc_offset] {
                    if *f == BIG && d.len() >= 8 {
                        *f = le64(d);
                        d = &d[8..];
                    }
                }
                break;
            }
            i += 4 + sz;
        }
    }
    e
}

/// Offset in the file of an entry's data, from its local header.
pub fn data_offset(loc: &[u8], loc_offset: u64) -> Option<u64> {
    if le32(loc) != LOC_SIG {
        return None;
    }
    Some(loc_offset + (LOCAL_HEADER_LEN + le16(&loc[26..]) + le16(&loc[28..])) as u64)
}
