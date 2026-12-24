//! Which calls compiled code replaces with the callee's code.
//!
//! The callee's frame is then missing on the native stack, but stack traces
//! still show it: see `stack::Scope`.
use crate::interp::Tier;
use crate::rt::special_target;
use crate::translate::Outline;
use crate::types::P;
use crate::vm::*;
use rustc_hash::FxHashMap;

// More does not make the GTNH server any faster, and its own compiling
// takes the time away again.

/// Longest code, in bytes, of a method that is worth it if it runs often,
/// and of one that must be hot itself.
const SMALL: usize = 35;
const MEDIUM: usize = 120;
/// Methods this small do not make the caller any bigger.
const TINY: usize = 8;
/// Bytes that one method takes in altogether.
const TOTAL: usize = 300;
const MAX_DEPTH: usize = 4;

/// Should a call of `m` be replaced, at `depth` calls into a method that
/// has taken in `sofar` bytes?
pub fn is_worth(m: M, depth: usize, sofar: usize) -> bool {
    let j = &vm().jit;
    let f = m.flags;
    let len = m.code.len();
    // `native` alone: the VM has its own version of a Java method.
    let special = m.native.is_some() || f.is_native() || f.is_abstract() || m.poly != Poly::None;
    if !j.inlining || special || len == 0 || len > MEDIUM || f.is_synchronized() {
        return false;
    }
    if m.is_static() && m.klass.state != State::Initialized {
        return false;
    }
    if len > TINY {
        if depth > MAX_DEPTH || sofar + len > TOTAL {
            return false;
        }
        let hot = matches!(m.tier, Tier::Queued | Tier::Compiled) || m.heat >= j.call_limit;
        if !hot && (len > SMALL || m.heat < j.call_limit / 4) {
            return false;
        }
    }
    let code = &m.get().code;
    // Methods that only throw are not in the way of anything.
    if code[len - 1] == 0xbf && !Outline::of(m).branches {
        return false;
    }
    !crate::flow::has_subroutines(code)
}

/// The receiver classes that the interpreter met at a call site.
#[derive(Clone, Copy)]
struct Receiver {
    /// The instruction's address.
    site: usize,
    /// The usual class, and how often it was that or another one.
    klass: K,
    hits: u16,
    misses: u16,
}
const SITES: usize = 1 << 14;

/// Sites share entries, but a method gets compiled right after it has been
/// busy. What its calls look like then is kept, for the methods that take
/// its code in later.
pub struct Receivers {
    recent: Box<[Receiver]>,
    kept: FxHashMap<usize, K>,
}
impl Default for Receivers {
    fn default() -> Self {
        let none = Receiver { site: 0, klass: P::NULL, hits: 0, misses: 0 };
        Receivers { recent: vec![none; SITES].into(), kept: FxHashMap::default() }
    }
}
fn slot(site: usize) -> usize {
    (site ^ site >> 14) % SITES
}

/// The virtual or interface call at `site` has a receiver of class `klass`.
#[inline]
pub fn record(site: *const u8, klass: K) {
    let site = site as usize;
    let r = &mut vm().receivers.recent[slot(site)];
    if r.site == site && r.klass == klass {
        r.hits = r.hits.saturating_add(1);
    } else if r.site == site && r.misses < r.hits {
        r.misses += 1;
    } else {
        *r = Receiver { site, klass, hits: 1, misses: 0 };
    }
}

/// The class of nearly all receivers at `site`, a call of `m`.
fn usual_receiver(site: *const u8, m: M) -> Option<K> {
    let site = site as usize;
    let v = &mut vm().receivers;
    if let Some(&k) = v.kept.get(&site) {
        return Some(k);
    }
    let r = v.recent[slot(site)];
    if r.site != site || r.hits < 2 || r.misses > r.hits / 8 || !is_assignable(r.klass, m.klass) {
        return None;
    }
    v.kept.insert(site, r.klass);
    Some(r.klass)
}

/// Notes that compiled code looks at to see whether a method is still not
/// overridden, a byte for each. They are next to each other because looking
/// at the receiver's class instead means waiting for memory, again and again.
#[derive(Default)]
pub struct Notes {
    by_method: FxHashMap<M, u32>,
    free: std::ops::Range<u32>,
}

/// The address of the byte that tells, when it is not zero, that a class
/// overrides `m`.
fn note(m: M) -> u32 {
    let n = &mut vm().notes;
    *n.by_method.entry(m).or_insert_with(|| {
        if n.free.is_empty() {
            let a = crate::arena::alloc_bytes(NOTES, 64) as u32;
            n.free = a..a + NOTES as u32;
        }
        n.free.next().unwrap()
    })
}
const NOTES: usize = 1024;

/// A class overrides `m`; it has no instances yet.
pub fn set_overridden(mut m: M) {
    m.overridden = true;
    if let Some(&a) = vm().notes.by_method.get(&m) {
        unsafe { *(a as usize as *mut u8) = 1 };
    }
}
/// See `note`; None: a class does so already.
pub fn unless_overridden(m: M) -> Option<u32> {
    if m.overridden { None } else { Some(note(m)) }
}

/// What must hold for a call to run the expected method.
pub enum Guard {
    Nothing,
    /// The byte at this address is zero, see `note`.
    Note(u32),
    /// The receiver's vtable has the method at this index.
    Vtable(u16),
    Class(K),
}

/// The method that the call of `m` at `site` in class `k` runs, as far as
/// one can tell. `op` is its opcode.
pub fn target(op: u8, m: M, k: K, site: *const u8) -> Option<(M, Guard)> {
    match op {
        0xb7 => Some((special_target(k, m), Guard::Nothing)),
        0xb8 => Some((m, Guard::Nothing)),
        0xb6 if is_final(m) => Some((m, Guard::Nothing)),
        _ if m.vtable_index != NO_VTABLE => {
            let i = m.vtable_index;
            match unless_overridden(m) {
                Some(a) => Some((m, Guard::Note(a))),
                None => Some((usual_receiver(site, m)?.vtable()[i as usize], Guard::Vtable(i))),
            }
        }
        _ => {
            let k = usual_receiver(site, m)?;
            Some((select(k, m), Guard::Class(k)))
        }
    }
}

/// Can no class override `m`?
pub fn is_final(m: M) -> bool {
    m.flags.is_final() || m.flags.is_private() || m.klass.flags.is_final() || m.poly != Poly::None
}
