//! Memory regions at fixed low addresses, so that every pointer to VM
//! metadata and every Java reference fits 32 bits and compiled code can use
//! it as an address without a base register:
//!
//!   META  classes, methods, fields, vtables, statics, names
//!   HEAP  Java objects
//!
//! Compiled code gets its own region anywhere in the address space.
//! Regions are reserved whole; the OS commits pages as they are touched.
use crate::types::P;
use std::alloc::{AllocError, Allocator, Layout};
use std::ptr::NonNull;

pub const META_START: usize = 0x0800_0000;
pub const META_END: usize = 0x3000_0000;
pub const HEAP_START: usize = META_END;
pub const HEAP_END: usize = 0xffff_0000;
const CODE_SIZE: usize = 1 << 30;

struct Bump {
    top: usize,
    end: usize,
}

static mut META: Bump = Bump { top: 0, end: 0 };
static mut CODE: Bump = Bump { top: 0, end: 0 };
static mut CODE_BASE: usize = 0;

pub fn map(addr: usize, len: usize, prot: i32, extra: i32) -> usize {
    let flags = libc::MAP_PRIVATE | libc::MAP_ANONYMOUS | libc::MAP_NORESERVE | extra;
    let p = unsafe { libc::mmap(addr as *mut _, len, prot, flags, -1, 0) };
    if p == libc::MAP_FAILED || (addr != 0 && p as usize != addr) {
        eprintln!("jvm8: cannot reserve {} MB of address space at {:#x}: {}", len >> 20, addr, std::io::Error::last_os_error());
        std::process::exit(1);
    }
    p as usize
}

pub fn init() {
    let rw = libc::PROT_READ | libc::PROT_WRITE;
    unsafe {
        META = Bump { top: map(META_START, META_END - META_START, rw, libc::MAP_FIXED_NOREPLACE), end: META_END };
        let c = map(0, CODE_SIZE, rw | libc::PROT_EXEC, 0);
        CODE = Bump { top: c, end: c + CODE_SIZE };
        CODE_BASE = c;
        huge_pages(META_START + SMALL, META_END);
        huge_pages(c + SMALL / 8, c + CODE_SIZE);
    }
}

pub fn map_heap(bytes: usize) -> usize {
    let p = map(HEAP_START, bytes, libc::PROT_READ | libc::PROT_WRITE, libc::MAP_FIXED_NOREPLACE);
    huge_pages(p + SMALL, p + bytes);
    p
}
/// What a region holds in small pages before large ones begin: they would
/// only cost small programs memory.
const SMALL: usize = 32 << 20;
/// Big programs jump around so much that looking up addresses takes a good
/// part of their time, which large pages save.
pub fn huge_pages(from: usize, to: usize) {
    let from = from.next_multiple_of(2 << 20);
    if from < to {
        unsafe { libc::madvise(from as *mut _, to - from, libc::MADV_HUGEPAGE) };
    }
}

/// Zeroed, permanent metadata memory.
pub fn alloc_bytes(n: usize, align: usize) -> usize {
    unsafe {
        let m = &mut *(&raw mut META);
        let p = (m.top + align - 1) & !(align - 1);
        if p + n > m.end {
            eprintln!("jvm8: out of class metadata space");
            std::process::exit(1);
        }
        m.top = p + n;
        p
    }
}
pub fn alloc<T>(v: T) -> P<T> {
    let p = alloc_bytes(size_of::<T>(), align_of::<T>()) as *mut T;
    unsafe { p.write(v) };
    P::from_ptr(p)
}
/// The metadata arena as an allocator, for collections that live as long as
/// the VM: nothing is freed, so there is no per-allocation overhead. Give a
/// `Vec` its final capacity up front; what it outgrows is lost.
#[derive(Clone, Copy)]
pub struct Meta;

pub type MetaVec<T> = Vec<T, Meta>;
pub type MetaBox<T> = Box<T, Meta>;

unsafe impl Allocator for Meta {
    fn allocate(&self, l: Layout) -> Result<NonNull<[u8]>, AllocError> {
        let p = if l.size() == 0 { l.align() } else { alloc_bytes(l.size(), l.align()) };
        Ok(NonNull::slice_from_raw_parts(NonNull::new(p as *mut u8).unwrap(), l.size()))
    }
    unsafe fn deallocate(&self, _: NonNull<u8>, _: Layout) {}
    unsafe fn shrink(&self, p: NonNull<u8>, _: Layout, new: Layout) -> Result<NonNull<[u8]>, AllocError> {
        Ok(NonNull::slice_from_raw_parts(p, new.size()))
    }
}

/// An empty collection for exactly `n` items.
pub fn vec<T>(n: usize) -> MetaVec<T> {
    Vec::with_capacity_in(n, Meta)
}
pub fn copy<T: Clone>(s: &[T]) -> MetaBox<[T]> {
    let mut v = vec(s.len());
    v.extend_from_slice(s);
    v.into_boxed_slice()
}

pub fn alloc_slice<T>(v: Vec<T>) -> &'static mut [T] {
    let n = v.len();
    if n == 0 {
        return &mut [];
    }
    let p = alloc_bytes(size_of::<T>() * n, align_of::<T>()) as *mut T;
    for (i, x) in v.into_iter().enumerate() {
        unsafe { p.add(i).write(x) };
    }
    unsafe { std::slice::from_raw_parts_mut(p, n) }
}
pub fn meta_used() -> usize {
    unsafe { (*(&raw const META)).top - META_START }
}

/// Memory for `n` bytes of machine code.
pub fn alloc_code(n: usize) -> usize {
    unsafe {
        let m = &mut *(&raw mut CODE);
        let p = (m.top + 15) & !15;
        if p + n > m.end {
            eprintln!("jvm8: out of code space");
            std::process::exit(1);
        }
        m.top = p + n;
        p
    }
}
#[inline(always)]
pub fn is_code(a: usize) -> bool {
    unsafe { a.wrapping_sub(CODE_BASE) < CODE_SIZE }
}
/// A place in the code region as a distance from its start.
pub fn code_offset(a: usize) -> u32 {
    debug_assert!(is_code(a));
    unsafe { (a - CODE_BASE) as u32 }
}
pub fn code_at(offset: u32) -> usize {
    unsafe { CODE_BASE + offset as usize }
}
pub fn code_used() -> usize {
    unsafe { (*(&raw const CODE)).top - CODE_BASE }
}
