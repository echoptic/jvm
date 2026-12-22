//! Interned names. Every name, descriptor and Utf8 constant in every loaded
//! class is stored once in the metadata arena and referred to by its 32-bit
//! address, so names compare as integers. A 2-byte length precedes each
//! string (0xffff: longer; a 4-byte length then precedes that).
use crate::arena;
use hashbrown::HashTable;
use std::hash::Hasher;

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Str(pub u32);

impl Str {
    pub const NONE: Str = Str(0);
    pub fn get(self) -> &'static [u8] {
        if self.0 == 0 {
            return b"";
        }
        unsafe {
            let p = self.0 as usize as *const u8;
            let mut n = (p.sub(2) as *const u16).read_unaligned() as usize;
            if n == 0xffff {
                n = (p.sub(6) as *const u32).read_unaligned() as usize;
            }
            std::slice::from_raw_parts(p, n)
        }
    }
    pub fn is(self, s: &[u8]) -> bool {
        self.get() == s
    }
    pub fn show(self) -> crate::types::Show<'static> {
        crate::types::Show(self.get())
    }
}

pub struct StringPool {
    table: HashTable<u32>,
    pub bytes: usize,
}

fn hash(s: &[u8]) -> u64 {
    let mut h = rustc_hash::FxHasher::default();
    h.write(s);
    h.finish()
}

impl StringPool {
    pub fn new() -> StringPool {
        StringPool { table: HashTable::with_capacity(16 * 1024), bytes: 0 }
    }
    pub fn intern(&mut self, s: &[u8]) -> Str {
        if s.is_empty() {
            return Str::NONE;
        }
        let h = hash(s);
        if let Some(&k) = self.table.find(h, |&k| Str(k).get() == s) {
            return Str(k);
        }
        let long = if s.len() >= 0xffff { 4 } else { 0 };
        let p = arena::alloc_bytes(s.len() + 2 + long, 1);
        self.bytes += s.len() + 2 + long;
        unsafe {
            if long != 0 {
                (p as *mut u32).write_unaligned(s.len() as u32);
            }
            ((p + long) as *mut u16).write_unaligned(s.len().min(0xffff) as u16);
            std::ptr::copy_nonoverlapping(s.as_ptr(), (p + long + 2) as *mut u8, s.len());
        }
        let k = (p + long + 2) as u32;
        self.table.insert_unique(h, k, |&k| hash(Str(k).get()));
        Str(k)
    }
    pub fn find(&self, s: &[u8]) -> Option<Str> {
        self.table.find(hash(s), |&k| Str(k).get() == s).map(|&k| Str(k))
    }
}
