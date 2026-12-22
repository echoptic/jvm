//! Java 8 class file parser (JVMS SE 8 §4, major version 45..52).
//!
//! The constant pool is two parallel arrays, a tag byte and a u32 payload
//! per entry. Utf8 payloads are interned names, class/string/method type
//! entries point at their name directly, two-index entries pack both
//! indexes, long/double use two entries (high and low half). Once resolved,
//! an entry's tag becomes a `*_R` variant and its payload a metadata pointer.
use crate::arena::{self, Meta, MetaBox, MetaVec};
use crate::strings::{Str, StringPool};
use crate::types::Flags;

pub mod tag {
    pub const UTF8: u8 = 1;
    pub const INTEGER: u8 = 3;
    pub const FLOAT: u8 = 4;
    pub const LONG: u8 = 5;
    pub const DOUBLE: u8 = 6;
    pub const CLASS: u8 = 7;
    pub const STRING: u8 = 8;
    pub const FIELD: u8 = 9;
    pub const METHOD: u8 = 10;
    pub const IMETHOD: u8 = 11;
    pub const NAME_TYPE: u8 = 12;
    pub const METHOD_HANDLE: u8 = 15;
    pub const METHOD_TYPE: u8 = 16;
    pub const INDY: u8 = 18;
    pub const CLASS_R: u8 = 32;
    /// Payload: address of a root cell holding the object.
    pub const OBJECT_R: u8 = 33;
    pub const FIELD_R: u8 = 34;
    pub const METHOD_R: u8 = 35;
    pub const IMETHOD_R: u8 = 36;
    pub const INDY_R: u8 = 37;
}

#[derive(Clone, Copy)]
pub struct ConstantPool {
    pub tags: *mut u8,
    pub data: *mut u32,
    pub len: u16,
}

pub struct MemberRef {
    pub class_index: u16,
    pub name: Str,
    pub desc: Str,
}

impl ConstantPool {
    pub const EMPTY: ConstantPool = ConstantPool { tags: std::ptr::null_mut(), data: std::ptr::null_mut(), len: 0 };
    pub fn new(tags: Vec<u8>, data: Vec<u32>) -> ConstantPool {
        let len = tags.len() as u16;
        ConstantPool { tags: arena::alloc_slice(tags).as_mut_ptr(), data: arena::alloc_slice(data).as_mut_ptr(), len }
    }
    #[inline(always)]
    pub fn tag(&self, i: u16) -> u8 {
        debug_assert!(i < self.len);
        unsafe { *self.tags.add(i as usize) }
    }
    #[inline(always)]
    pub fn data(&self, i: u16) -> u32 {
        debug_assert!(i < self.len);
        unsafe { *self.data.add(i as usize) }
    }
    pub fn set(&self, i: u16, t: u8, d: u32) {
        unsafe {
            *self.data.add(i as usize) = d;
            *self.tags.add(i as usize) = t;
        }
    }
    pub fn utf8(&self, i: u16) -> Str {
        Str(self.data(i))
    }
    pub fn hi16(&self, i: u16) -> u16 {
        (self.data(i) >> 16) as u16
    }
    pub fn lo16(&self, i: u16) -> u16 {
        self.data(i) as u16
    }
    pub fn long(&self, i: u16) -> u64 {
        ((self.data(i) as u64) << 32) | self.data(i + 1) as u64
    }
    pub fn member(&self, i: u16) -> MemberRef {
        let nat = self.lo16(i);
        MemberRef { class_index: self.hi16(i), name: self.utf8(self.hi16(nat)), desc: self.utf8(self.lo16(nat)) }
    }
    pub fn copy(&self) -> ConstantPool {
        let n = self.len as usize;
        unsafe {
            ConstantPool::new(std::slice::from_raw_parts(self.tags, n).to_vec(), std::slice::from_raw_parts(self.data, n).to_vec())
        }
    }
}

#[derive(Clone, Copy)]
pub struct Handler {
    pub start: u16,
    pub end: u16,
    pub handler: u16,
    /// Constant pool index of the caught class; 0 = everything.
    pub catch_type: u16,
}

pub struct Code {
    pub max_stack: u16,
    pub max_locals: u16,
    pub bytecode: MetaBox<[u8]>,
    pub handlers: MetaBox<[Handler]>,
    /// (pc, line)
    pub lines: MetaBox<[(u16, u16)]>,
}

pub struct FieldInfo {
    pub flags: Flags,
    pub name: Str,
    pub desc: Str,
    pub constant_value: u16,
    pub extra: Option<MetaBox<Extra>>,
}

pub struct MethodInfo {
    pub flags: Flags,
    pub name: Str,
    pub desc: Str,
    pub code: Option<Code>,
    pub extra: Option<MetaBox<Extra>>,
}

/// Attributes that only reflection reads. Annotation data is the raw
/// attribute body, as java.lang.reflect parses it.
pub struct Extra {
    pub signature: Option<Str>,
    pub annotations: MetaBox<[u8]>,
    pub param_annotations: MetaBox<[u8]>,
    pub annotation_default: MetaBox<[u8]>,
    pub type_annotations: MetaBox<[u8]>,
    pub exceptions: MetaBox<[u16]>,
}

impl Default for Extra {
    fn default() -> Self {
        let e = || arena::copy(&[]);
        Extra { signature: None, annotations: e(), param_annotations: e(), annotation_default: e(), type_annotations: e(), exceptions: arena::copy(&[]) }
    }
}
fn new_box<T: Default>(o: &mut Option<MetaBox<T>>) -> &mut T {
    o.get_or_insert_with(|| Box::new_in(T::default(), Meta))
}

pub struct BootstrapMethod {
    pub method_ref: u16,
    pub args: MetaBox<[u16]>,
}

/// InnerClasses/EnclosingMethod information of nested classes.
pub struct Nesting {
    pub outer: Str,
    pub inner_name: Str,
    pub inner_flags: u16,
    pub enclosing_class: Str,
    pub enclosing_method_name: Str,
    pub enclosing_method_desc: Str,
    pub members: Vec<Str>,
}
impl Default for Nesting {
    fn default() -> Self {
        let n = Str::NONE;
        Nesting { outer: n, inner_name: n, inner_flags: 0, enclosing_class: n, enclosing_method_name: n, enclosing_method_desc: n, members: vec![] }
    }
}

pub struct ClassFile {
    pub major: u16,
    pub cp: ConstantPool,
    pub flags: Flags,
    pub this_class: u16,
    pub super_class: u16,
    pub interfaces: Vec<u16>,
    pub fields: Vec<FieldInfo>,
    pub methods: Vec<MethodInfo>,
    pub source_file: Str,
    pub bootstrap_methods: Vec<BootstrapMethod>,
    pub nesting: Option<MetaBox<Nesting>>,
    pub extra: Option<MetaBox<Extra>>,
}

#[derive(Debug, PartialEq)]
pub enum ParseError {
    BadMagic,
    UnsupportedVersion,
    BadConstantPool,
    Truncated,
}
use ParseError::*;

struct Reader<'a> {
    b: &'a [u8],
}
type Res<T> = Result<T, ParseError>;
impl<'a> Reader<'a> {
    fn take(&mut self, n: usize) -> Res<&'a [u8]> {
        if n > self.b.len() {
            return Err(Truncated);
        }
        let (a, b) = self.b.split_at(n);
        self.b = b;
        Ok(a)
    }
    fn u1(&mut self) -> Res<u8> {
        Ok(self.take(1)?[0])
    }
    fn u2(&mut self) -> Res<u16> {
        let b = self.take(2)?;
        Ok(u16::from_be_bytes([b[0], b[1]]))
    }
    fn u4(&mut self) -> Res<u32> {
        let b = self.take(4)?;
        Ok(u32::from_be_bytes([b[0], b[1], b[2], b[3]]))
    }
    fn u2s(&mut self, n: usize) -> Res<Vec<u16>> {
        Ok(self.take(n * 2)?.chunks_exact(2).map(|b| u16::from_be_bytes([b[0], b[1]])).collect())
    }
}

struct P<'a> {
    r: Reader<'a>,
    tags: Vec<u8>,
    data: Vec<u32>,
}

impl P<'_> {
    fn utf8_at(&self, i: u16) -> Res<Str> {
        match self.tags.get(i as usize) {
            Some(&tag::UTF8) => Ok(Str(self.data[i as usize])),
            _ => Err(BadConstantPool),
        }
    }
    fn utf8(&mut self) -> Res<Str> {
        let i = self.r.u2()?;
        self.utf8_at(i)
    }
    /// Name of a class entry.
    fn class_at(&self, i: u16) -> Res<Str> {
        match self.tags.get(i as usize) {
            Some(&tag::CLASS) => Ok(Str(self.data[i as usize])),
            _ => Err(BadConstantPool),
        }
    }
    /// Reads attribute `name` into `extra` if it is one of those, or skips it.
    fn extra(&mut self, name: &[u8], len: u32, extra: &mut Option<MetaBox<Extra>>) -> Res<()> {
        let body = self.r.take(len as usize)?;
        let mut r = Reader { b: body };
        match name {
            b"Signature" => {
                let s = self.utf8_at(r.u2()?)?;
                new_box(extra).signature = Some(s);
            }
            b"RuntimeVisibleAnnotations" => new_box(extra).annotations = arena::copy(body),
            b"RuntimeVisibleParameterAnnotations" => new_box(extra).param_annotations = arena::copy(body),
            b"AnnotationDefault" => new_box(extra).annotation_default = arena::copy(body),
            b"RuntimeVisibleTypeAnnotations" => new_box(extra).type_annotations = arena::copy(body),
            b"Exceptions" => {
                let n = r.u2()? as usize;
                new_box(extra).exceptions = arena::copy(&r.u2s(n)?);
            }
            _ => {}
        }
        Ok(())
    }
}

pub fn parse(strings: &mut StringPool, bytes: &[u8]) -> Res<ClassFile> {
    let mut r = Reader { b: bytes };
    if r.u4()? != 0xCAFEBABE {
        return Err(BadMagic);
    }
    let _minor = r.u2()?;
    let major = r.u2()?;
    if !(45..=52).contains(&major) {
        return Err(UnsupportedVersion);
    }
    let count = r.u2()? as usize;
    let mut tags = Vec::with_capacity(count);
    let mut data = Vec::with_capacity(count);
    tags.push(0);
    data.push(0);
    while tags.len() < count {
        let t = r.u1()?;
        let d = match t {
            tag::UTF8 => {
                let n = r.u2()? as usize;
                strings.intern(r.take(n)?).0
            }
            tag::INTEGER | tag::FLOAT => r.u4()?,
            tag::LONG | tag::DOUBLE => {
                let hi = r.u4()?;
                let lo = r.u4()?;
                tags.push(t);
                data.push(hi);
                tags.push(0);
                data.push(lo);
                continue;
            }
            tag::CLASS | tag::STRING | tag::METHOD_TYPE => r.u2()? as u32,
            tag::FIELD | tag::METHOD | tag::IMETHOD | tag::NAME_TYPE | tag::INDY => r.u4()?,
            tag::METHOD_HANDLE => {
                let kind = r.u1()? as u32;
                (kind << 16) | r.u2()? as u32
            }
            _ => return Err(BadConstantPool),
        };
        tags.push(t);
        data.push(d);
    }
    for i in 0..tags.len() {
        if matches!(tags[i], tag::CLASS | tag::STRING | tag::METHOD_TYPE) {
            let u = data[i] as usize;
            if u >= tags.len() || tags[u] != tag::UTF8 {
                return Err(BadConstantPool);
            }
            data[i] = data[u];
        }
    }
    let mut p = P { r, tags, data };
    let flags = Flags(p.r.u2()?);
    let this_class = p.r.u2()?;
    let this_name = p.class_at(this_class)?;
    let super_class = p.r.u2()?;
    let n = p.r.u2()? as usize;
    let interfaces = p.r.u2s(n)?;

    let n = p.r.u2()?;
    let mut fields = Vec::with_capacity(n as usize);
    for _ in 0..n {
        let mut f = FieldInfo { flags: Flags(p.r.u2()?), name: p.utf8()?, desc: p.utf8()?, constant_value: 0, extra: None };
        for _ in 0..p.r.u2()? {
            let name = p.utf8()?.get();
            let len = p.r.u4()?;
            if name == b"ConstantValue" && len == 2 {
                f.constant_value = p.r.u2()?;
            } else {
                p.extra(name, len, &mut f.extra)?;
            }
        }
        fields.push(f);
    }

    let n = p.r.u2()?;
    let mut methods = Vec::with_capacity(n as usize);
    for _ in 0..n {
        let mut m = MethodInfo { flags: Flags(p.r.u2()?), name: p.utf8()?, desc: p.utf8()?, code: None, extra: None };
        for _ in 0..p.r.u2()? {
            let name = p.utf8()?.get();
            let len = p.r.u4()?;
            if name != b"Code" {
                p.extra(name, len, &mut m.extra)?;
                continue;
            }
            let max_stack = p.r.u2()?;
            let max_locals = p.r.u2()?;
            let clen = p.r.u4()? as usize;
            let bytecode = arena::copy(p.r.take(clen)?);
            let nh = p.r.u2()?;
            let mut handlers = arena::vec(nh as usize);
            for _ in 0..nh {
                handlers.push(Handler { start: p.r.u2()?, end: p.r.u2()?, handler: p.r.u2()?, catch_type: p.r.u2()? });
            }
            let mut lines: MetaVec<(u16, u16)> = arena::vec(0);
            for _ in 0..p.r.u2()? {
                let an = p.utf8()?.get();
                let al = p.r.u4()?;
                if an == b"LineNumberTable" {
                    let k = p.r.u2()?;
                    lines.reserve_exact(k as usize);
                    for _ in 0..k {
                        lines.push((p.r.u2()?, p.r.u2()?));
                    }
                } else {
                    p.r.take(al as usize)?;
                }
            }
            m.code = Some(Code { max_stack, max_locals, bytecode, handlers: handlers.into_boxed_slice(), lines: lines.into_boxed_slice() });
        }
        methods.push(m);
    }

    let mut source_file = Str::NONE;
    let mut bootstrap_methods = vec![];
    let mut nesting: Option<MetaBox<Nesting>> = None;
    let mut extra = None;
    for _ in 0..p.r.u2()? {
        let name = p.utf8()?.get();
        let len = p.r.u4()?;
        match name {
            b"SourceFile" if len == 2 => source_file = p.utf8()?,
            b"BootstrapMethods" => {
                for _ in 0..p.r.u2()? {
                    let method_ref = p.r.u2()?;
                    let n = p.r.u2()? as usize;
                    bootstrap_methods.push(BootstrapMethod { method_ref, args: arena::copy(&p.r.u2s(n)?) });
                }
            }
            b"InnerClasses" => {
                for _ in 0..p.r.u2()? {
                    let (inner, outer, inner_name, inner_flags) = (p.r.u2()?, p.r.u2()?, p.r.u2()?, p.r.u2()?);
                    let is_this = inner != 0 && p.class_at(inner)? == this_name;
                    if outer != 0 && inner != 0 && !is_this && p.class_at(outer)? == this_name {
                        let m = p.class_at(inner)?;
                        new_box(&mut nesting).members.push(m);
                    }
                    if is_this {
                        let n = new_box(&mut nesting);
                        if outer != 0 {
                            n.outer = p.class_at(outer)?;
                        }
                        if inner_name != 0 {
                            n.inner_name = p.utf8_at(inner_name)?;
                        }
                        n.inner_flags = inner_flags;
                    }
                }
            }
            b"EnclosingMethod" if len == 4 => {
                let (c, m) = (p.r.u2()?, p.r.u2()?);
                let cn = p.class_at(c)?;
                let n = new_box(&mut nesting);
                n.enclosing_class = cn;
                if m != 0 {
                    let d = *p.data.get(m as usize).ok_or(BadConstantPool)?;
                    n.enclosing_method_name = p.utf8_at((d >> 16) as u16)?;
                    n.enclosing_method_desc = p.utf8_at(d as u16)?;
                }
            }
            _ => p.extra(name, len, &mut extra)?,
        }
    }
    Ok(ClassFile {
        major,
        cp: ConstantPool::new(p.tags, p.data),
        flags,
        this_class,
        super_class,
        interfaces,
        fields,
        methods,
        source_file,
        bootstrap_methods,
        nesting,
        extra,
    })
}
