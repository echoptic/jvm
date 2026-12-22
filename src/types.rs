//! Basic types: compressed pointers, references, field kinds, access flags.
use std::marker::PhantomData;
use std::ops::{Deref, DerefMut};

/// A 32-bit pointer to VM metadata (classes, methods, fields, ...), which
/// lives in a low-memory arena and is never freed or moved.
#[repr(transparent)]
pub struct P<T>(pub u32, PhantomData<*mut T>);

impl<T> Clone for P<T> {
    fn clone(&self) -> Self {
        *self
    }
}
impl<T> Copy for P<T> {}
impl<T> PartialEq for P<T> {
    fn eq(&self, o: &Self) -> bool {
        self.0 == o.0
    }
}
impl<T> Eq for P<T> {}
impl<T> std::hash::Hash for P<T> {
    fn hash<H: std::hash::Hasher>(&self, h: &mut H) {
        self.0.hash(h)
    }
}
impl<T> P<T> {
    pub const NULL: P<T> = P(0, PhantomData);
    pub const fn from_raw(v: u32) -> P<T> {
        P(v, PhantomData)
    }
    pub fn from_ptr(p: *const T) -> P<T> {
        debug_assert!((p as usize) < 1 << 32);
        P(p as usize as u32, PhantomData)
    }
    #[inline(always)]
    pub fn is_null(self) -> bool {
        self.0 == 0
    }
    #[inline(always)]
    pub fn ptr(self) -> *mut T {
        self.0 as usize as *mut T
    }
    pub fn opt(self) -> Option<P<T>> {
        if self.0 == 0 { None } else { Some(self) }
    }
    /// The pointee, for as long as the VM lives.
    #[inline(always)]
    pub fn get(self) -> &'static T {
        debug_assert!(self.0 != 0);
        unsafe { &*self.ptr() }
    }
}
impl<T> Deref for P<T> {
    type Target = T;
    #[inline(always)]
    fn deref(&self) -> &T {
        debug_assert!(self.0 != 0);
        unsafe { &*self.ptr() }
    }
}
impl<T> DerefMut for P<T> {
    #[inline(always)]
    fn deref_mut(&mut self) -> &mut T {
        debug_assert!(self.0 != 0);
        unsafe { &mut *self.ptr() }
    }
}

/// A Java reference: the object's address, which fits 32 bits. 0 is null.
#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Ref(pub u32);

impl Ref {
    pub const NULL: Ref = Ref(0);
    #[inline(always)]
    pub fn is_null(self) -> bool {
        self.0 == 0
    }
}

/// Basic (JVMS) types.
#[repr(u8)]
#[derive(Clone, Copy, PartialEq, Eq, Debug, Hash)]
pub enum Kind {
    Boolean,
    Byte,
    Char,
    Short,
    Int,
    Float,
    Long,
    Double,
    Ref,
    Void,
}

impl Kind {
    pub fn from_desc(c: u8) -> Kind {
        match c {
            b'Z' => Kind::Boolean,
            b'B' => Kind::Byte,
            b'C' => Kind::Char,
            b'S' => Kind::Short,
            b'I' => Kind::Int,
            b'F' => Kind::Float,
            b'J' => Kind::Long,
            b'D' => Kind::Double,
            b'V' => Kind::Void,
            _ => Kind::Ref,
        }
    }
    /// Bytes used in an object field or array element.
    pub fn bytes(self) -> u32 {
        match self {
            Kind::Boolean | Kind::Byte => 1,
            Kind::Char | Kind::Short => 2,
            Kind::Int | Kind::Float | Kind::Ref => 4,
            Kind::Long | Kind::Double => 8,
            Kind::Void => 0,
        }
    }
    pub fn desc_char(self) -> u8 {
        b"ZBCSIFJDLV"[self as usize]
    }
    /// newarray's atype operand.
    pub fn from_atype(t: u8) -> Kind {
        match t {
            4 => Kind::Boolean,
            5 => Kind::Char,
            6 => Kind::Float,
            7 => Kind::Double,
            8 => Kind::Byte,
            9 => Kind::Short,
            10 => Kind::Int,
            _ => Kind::Long,
        }
    }
    pub fn primitive_name(self) -> &'static [u8] {
        match self {
            Kind::Boolean => b"boolean",
            Kind::Byte => b"byte",
            Kind::Char => b"char",
            Kind::Short => b"short",
            Kind::Int => b"int",
            Kind::Float => b"float",
            Kind::Long => b"long",
            Kind::Double => b"double",
            Kind::Void => b"void",
            Kind::Ref => unreachable!(),
        }
    }
    pub fn array_name(self) -> &'static [u8] {
        match self {
            Kind::Boolean => b"[Z",
            Kind::Byte => b"[B",
            Kind::Char => b"[C",
            Kind::Short => b"[S",
            Kind::Int => b"[I",
            Kind::Float => b"[F",
            Kind::Long => b"[J",
            Kind::Double => b"[D",
            _ => unreachable!(),
        }
    }
}

#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Default)]
pub struct Flags(pub u16);

macro_rules! flags {
    ($($name:ident = $v:expr;)*) => { impl Flags { $(#[inline(always)] pub fn $name(self) -> bool { self.0 & $v != 0 })* } };
}
flags! {
    is_public = 1; is_private = 2; is_static = 8; is_final = 0x10; is_synchronized = 0x20;
    is_varargs = 0x80; is_native = 0x100; is_interface = 0x200; is_abstract = 0x400;
    is_synthetic = 0x1000;
}

/// Index just past the field descriptor starting at `i`.
pub fn skip_type(desc: &[u8], mut i: usize) -> usize {
    while desc[i] == b'[' {
        i += 1;
    }
    if desc[i] == b'L' {
        while desc[i] != b';' {
            i += 1;
        }
    }
    i + 1
}

/// The parameter types and then the return type of a method descriptor.
pub struct Params<'a> {
    pub desc: &'a [u8],
    pub i: usize,
}
impl<'a> Iterator for Params<'a> {
    type Item = &'a [u8];
    fn next(&mut self) -> Option<&'a [u8]> {
        if self.desc[self.i] == b')' {
            return None;
        }
        let s = self.i;
        self.i = skip_type(self.desc, s);
        Some(&self.desc[s..self.i])
    }
}
pub fn params(desc: &[u8]) -> Params<'_> {
    Params { desc, i: 1 }
}
pub fn param_kinds(desc: &[u8]) -> impl Iterator<Item = Kind> + '_ {
    params(desc).map(|p| Kind::from_desc(p[0]))
}
pub fn ret_desc(desc: &[u8]) -> &[u8] {
    let p = desc.iter().position(|&c| c == b')').unwrap();
    &desc[p + 1..]
}
pub fn ret_kind(desc: &[u8]) -> Kind {
    Kind::from_desc(ret_desc(desc)[0])
}

/// Bytes shown as text (names are modified UTF-8).
pub struct Show<'a>(pub &'a [u8]);
impl std::fmt::Display for Show<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&String::from_utf8_lossy(self.0))
    }
}
