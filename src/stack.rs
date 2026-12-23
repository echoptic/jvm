//! Walking Java frames on the native stack.
//!
//! Compiled methods and the VM's own code both keep frame pointers, so the
//! stack is a linked list of frames. A frame whose return address points
//! into compiled code was called by a compiled method; that call site's
//! record says which method and bytecode it is, and where in the caller's
//! frame its live references are. If the compiler put the code of other
//! methods there, one frame stands for several Java frames (`Scope`).
//!
//! The interpreter links its own frames. They too live on the native stack,
//! so comparing addresses tells how the two kinds interleave.
use crate::arena::is_code;
use crate::interp::{self, Holds};
use crate::vm::{M, T, cur, vm};

/// One call instruction in compiled code.
pub struct Site {
    /// Return address, relative to the code's start.
    pub ret: u32,
    /// Its `position`.
    pub at: u32,
    /// Its live references: a range of `Blob::slots`.
    pub first: u32,
    pub count: u32,
}

/// A place in a compiled method's bytecode or in that of a method inlined
/// there, which has its number in `Blob::scopes`, plus one, as its scope.
pub fn position(scope: u32, pc: u32) -> u32 {
    scope << 16 | pc
}
/// The position is in `Thread::throw_pc`.
pub const PC_IN_THREAD: u32 = 0x7fff_0000;

/// A method whose code replaced a call at position `call`.
pub struct Scope {
    pub method: M,
    pub call: u32,
}

pub struct Blob {
    pub start: usize,
    pub len: u32,
    /// Distance from the frame pointer down to the stack pointer at calls.
    pub frame: u32,
    pub method: Option<M>,
    pub scopes: Box<[Scope]>,
    pub sites: Box<[Site]>,
    /// Offsets of references from the stack pointer.
    pub slots: Box<[u32]>,
}

pub enum Frame {
    Compiled { blob: &'static Blob, site: &'static Site, fp: usize },
    Interpreted(&'static interp::Frame),
}

fn find_blob(a: usize) -> Option<&'static Blob> {
    let blobs = &vm().jit.blobs;
    let i = blobs.partition_point(|b| b.start <= a);
    let b = blobs.get(i.checked_sub(1)?)?;
    if a - b.start <= b.len as usize { Some(b) } else { None }
}

/// The frame pointer of the calling function.
#[inline(always)]
pub fn frame_pointer() -> usize {
    let fp: usize;
    #[cfg(target_arch = "x86_64")]
    unsafe {
        std::arch::asm!("mov {}, rbp", out(reg) fp, options(nomem, nostack))
    };
    #[cfg(target_arch = "aarch64")]
    unsafe {
        std::arch::asm!("mov {}, x29", out(reg) fp, options(nomem, nostack))
    };
    fp
}

unsafe fn word(a: usize) -> usize {
    unsafe { *(a as *const usize) }
}

/// The running thread's innermost Java frame: (its frame pointer, return
/// address into it).
#[inline(never)]
pub fn innermost(base: usize) -> (usize, usize) {
    let mut fp = frame_pointer();
    while fp != 0 && fp < base {
        let (next, ret) = unsafe { (word(fp), word(fp + 8)) };
        if is_code(ret) {
            return (next, ret);
        }
        fp = next;
    }
    (0, 0)
}

/// Calls `f` on every Java frame of `t`, innermost first, until it returns
/// false. `t` is the current thread or off the VM lock.
pub fn walk(t: T, mut f: impl FnMut(&Frame) -> bool) {
    let (mut fp, mut ret) = if t == cur() { innermost(t.stack_base) } else { t.anchor };
    let mut next = t.frames;
    // The interpreted frames below address `limit`.
    let mut interpreted = |limit: usize, f: &mut dyn FnMut(&Frame) -> bool| {
        while !next.is_null() && (next as usize) < limit {
            let fr = unsafe { &*next };
            if !f(&Frame::Interpreted(fr)) {
                return false;
            }
            next = fr.prev;
        }
        true
    };
    while fp != 0 {
        if is_code(ret) {
            if let Some(blob) = find_blob(ret) {
                if blob.method.is_some() {
                    let off = (ret - blob.start) as u32;
                    let i = blob.sites.binary_search_by_key(&off, |s| s.ret).unwrap_or_else(|_| panic!("no call site at {ret:#x}"));
                    if !interpreted(fp, &mut f) || !f(&Frame::Compiled { blob, site: &blob.sites[i], fp }) {
                        return;
                    }
                }
            }
        }
        if fp >= t.stack_base {
            break;
        }
        (fp, ret) = unsafe { (word(fp), word(fp + 8)) };
    }
    interpreted(usize::MAX, &mut f);
}

/// Every live reference in the frames of `t`.
pub fn visit(t: T, f: &mut dyn FnMut(*mut u32)) {
    walk(t, |fr| {
        match fr {
            Frame::Interpreted(i) => i.visit(f),
            Frame::Compiled { blob, site, fp } => {
                let sp = fp - blob.frame as usize;
                for &off in &blob.slots[site.first as usize..(site.first + site.count) as usize] {
                    f((sp + off as usize) as *mut u32);
                }
            }
        }
        true
    });
}

/// (method, bytecode index) of every Java frame, hidden ones included.
pub fn trace(t: T, mut f: impl FnMut(M, u32) -> bool) {
    walk(t, |fr| match fr {
        Frame::Interpreted(i) => i.holds == Holds::Nothing || f(i.m, i.pc()),
        Frame::Compiled { blob, site, .. } => {
            let mut at = if site.at == PC_IN_THREAD { t.throw_pc } else { site.at };
            while at >> 16 != 0 {
                let s = &blob.scopes[(at >> 16) as usize - 1];
                if !f(s.method, at & 0xffff) {
                    return false;
                }
                at = s.call;
            }
            f(blob.method.unwrap(), at)
        }
    });
}
