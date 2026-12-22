//! Walking Java frames on the native stack.
//!
//! Compiled methods and the VM's own code both keep frame pointers, so the
//! stack is a linked list of frames. A frame whose return address points
//! into compiled code was called by a compiled method; that call site's
//! record says which method and bytecode it is, and where in the caller's
//! frame its live references are.
use crate::arena::is_code;
use crate::vm::{M, T, cur, vm};

/// One call instruction in compiled code.
pub struct Site {
    /// Return address, relative to the code's start.
    pub ret: u32,
    pub pc: u32,
    /// Its live references: a range of `Blob::slots`.
    pub first: u32,
    pub count: u32,
}

/// The bytecode index is in `Thread::throw_pc`.
pub const PC_IN_THREAD: u32 = 0x10000;

pub struct Blob {
    pub start: usize,
    pub len: u32,
    /// Distance from the frame pointer down to the stack pointer at calls.
    pub frame: u32,
    pub method: Option<M>,
    pub sites: Box<[Site]>,
    /// Offsets of references from the stack pointer.
    pub slots: Box<[u32]>,
}

pub struct Frame {
    pub blob: &'static Blob,
    pub site: &'static Site,
    pub fp: usize,
}
impl Frame {
    pub fn method(&self) -> M {
        self.blob.method.unwrap()
    }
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
    while fp != 0 {
        if is_code(ret) {
            if let Some(blob) = find_blob(ret) {
                if blob.method.is_some() {
                    let off = (ret - blob.start) as u32;
                    let i = blob.sites.binary_search_by_key(&off, |s| s.ret).unwrap_or_else(|_| panic!("no call site at {ret:#x}"));
                    if !f(&Frame { blob, site: &blob.sites[i], fp }) {
                        return;
                    }
                }
            }
        }
        if fp >= t.stack_base {
            return;
        }
        (fp, ret) = unsafe { (word(fp), word(fp + 8)) };
    }
}

/// Every live reference in the frames of `t`.
pub fn visit(t: T, f: &mut dyn FnMut(*mut u32)) {
    walk(t, |fr| {
        let sp = fr.fp - fr.blob.frame as usize;
        let s = fr.site;
        for &off in &fr.blob.slots[s.first as usize..(s.first + s.count) as usize] {
            f((sp + off as usize) as *mut u32);
        }
        true
    });
}

/// (method, bytecode index) of every Java frame, hidden ones included.
pub fn trace(t: T, mut f: impl FnMut(M, u32) -> bool) {
    walk(t, |fr| {
        let pc = if fr.site.pc == PC_IN_THREAD { t.throw_pc } else { fr.site.pc };
        f(fr.method(), pc)
    });
}

/// The `n`th caller, skipping hidden frames (0: the innermost frame, which
/// is the running native method itself).
pub fn caller(n: usize) -> Option<M> {
    let mut left = n;
    let mut found = None;
    trace(cur(), |m, _| {
        if m.hidden {
            return true;
        }
        if left == 0 {
            found = Some(m);
            return false;
        }
        left -= 1;
        true
    });
    found
}
