//! java.lang.invoke (JSR 292): the VM half of the JDK 8 method handle
//! implementation, as HotSpot provides it.
//!
//! The JDK's own java.lang.invoke code runs unmodified on top of:
//! - MemberName with two hidden fields, `vmtarget` (its Method or Field) and
//!   `vmindex`, filled by MethodHandleNatives.init/resolve;
//! - the signature-polymorphic methods of MethodHandle. A call site such as
//!   `invokevirtual MethodHandle.invokeExact:(I)V` resolves to a synthetic
//!   Method with the call site's descriptor, whose compiled code finds the
//!   real target (`jit::poly_body`): invokeBasic jumps to the receiver's
//!   LambdaForm entry point, linkTo* call the trailing MemberName's method,
//!   and invokeExact/invoke call the invoker that
//!   MethodHandleNatives.linkMethod returned, with its "appendix" added;
//! - Unsafe.defineAnonymousClass with constant pool patches, which loads
//!   the classes LambdaForms compile to;
//! - ldc of CONSTANT_MethodType and CONSTANT_MethodHandle.
use crate::classfile::{self, ConstantPool, tag};
use crate::natives::{Entry, STATIC_OFFSET};
use crate::offset;
use crate::strings::Str;
use crate::types::*;
use crate::vm::*;
use rustc_hash::FxHashMap;

const IS_METHOD: i32 = 0x10000;
const IS_CONSTRUCTOR: i32 = 0x20000;
const IS_FIELD: i32 = 0x40000;
const CALLER_SENSITIVE: i32 = 0x100000;
const KIND_SHIFT: i32 = 24;
const SEARCH_SUPERCLASSES: i32 = 0x100000;

const GET_FIELD: i32 = 1;
const GET_STATIC: i32 = 2;
const PUT_STATIC: i32 = 4;
const INVOKE_VIRTUAL: i32 = 5;
const INVOKE_STATIC: i32 = 6;
const INVOKE_SPECIAL: i32 = 7;
const NEW_INVOKE_SPECIAL: i32 = 8;
const INVOKE_INTERFACE: i32 = 9;

const MN: &[u8] = b"java/lang/invoke/MemberName";

#[derive(Default)]
pub struct Jli {
    pub mh_form: u32,
    pub lf_vmentry: u32,
    methods: FxHashMap<(u32, Str, Str), M>,
    links: FxHashMap<M, Link>,
}

/// What an invokeExact/invoke call site calls.
#[derive(Clone, Copy)]
pub struct Link {
    pub target: M,
    pub appendix: Option<P<Ref>>,
}
pub fn poly_link(m: M) -> Link {
    vm().jli.links[&m]
}

// ------------------------------------------------------------- annotations

struct Annotations<'a>(&'a [u8]);
impl Annotations<'_> {
    fn u1(&mut self) -> Option<u8> {
        let (&a, r) = self.0.split_first()?;
        self.0 = r;
        Some(a)
    }
    fn u2(&mut self) -> Option<u16> {
        Some((self.u1()? as u16) << 8 | self.u1()? as u16)
    }
    fn skip_pairs(&mut self) -> Option<()> {
        for _ in 0..self.u2()? {
            self.u2()?;
            self.skip_value()?;
        }
        Some(())
    }
    fn skip_value(&mut self) -> Option<()> {
        match self.u1()? {
            b'e' => {
                self.u2()?;
                self.u2()?;
            }
            b'@' => {
                self.u2()?;
                self.skip_pairs()?;
            }
            b'[' => {
                for _ in 0..self.u2()? {
                    self.skip_value()?;
                }
            }
            _ => {
                self.u2()?;
            }
        }
        Some(())
    }
}
/// Does the RuntimeVisibleAnnotations attribute `bytes`, whose indexes
/// refer to `cp`, contain an annotation of type `want`?
pub fn has_annotation(cp: &ConstantPool, bytes: &[u8], want: Str) -> bool {
    let mut r = Annotations(bytes);
    let mut find = || {
        for _ in 0..r.u2()? {
            let t = r.u2()?;
            if t < cp.len && cp.tag(t) == tag::UTF8 && cp.utf8(t) == want {
                return Some(());
            }
            r.skip_pairs()?;
        }
        None
    };
    find().is_some()
}
fn caller_sensitive(m: M) -> bool {
    let Some(e) = &m.get().extra else { return false };
    vm().strings.find(b"Lsun/reflect/CallerSensitive;").is_some_and(|s| has_annotation(&m.klass.cp, &e.annotations, s))
}

// ------------------------------------------------------------- MemberName

fn mn_target(mn: Ref) -> u32 {
    mn.get(vm().wk.mn_vmtarget)
}
fn mn_flags(mn: Ref) -> R<i32> {
    Ok(mn.get(offset!(MN, b"flags", b"I")))
}
fn member_method(mn: Ref) -> R<M> {
    if mn.is_null() {
        return Err(npe());
    }
    if mn_target(mn) == 0 || mn_flags(mn)? & IS_FIELD != 0 {
        return Err(throw("java/lang/InternalError", "not a resolved method MemberName"));
    }
    Ok(P::from_raw(mn_target(mn)))
}
fn member_field(mn: Ref) -> R<F> {
    if mn.is_null() {
        return Err(npe());
    }
    if mn_target(mn) == 0 || mn_flags(mn)? & IS_FIELD == 0 {
        return Err(throw("java/lang/InternalError", "not a resolved field MemberName"));
    }
    Ok(P::from_raw(mn_target(mn)))
}

/// Fill in `mn`; `holder` is the declaring class's mirror.
fn set_member(mn: Ref, holder: Ref, flags: i32, target: u32, index: u32) -> R<()> {
    mn.set_ref(offset!(MN, b"clazz", b"Ljava/lang/Class;"), holder);
    mn.set(offset!(MN, b"flags", b"I"), flags);
    mn.set(vm().wk.mn_vmtarget, target);
    mn.set(vm().wk.mn_vmindex, index);
    Ok(())
}
fn set_method(mn: Ref, m: M, kind: i32) -> R<()> {
    let mut f = m.flags.0 as i32 | kind << KIND_SHIFT;
    f |= if m.name == vm().n.init { IS_CONSTRUCTOR } else { IS_METHOD };
    if caller_sensitive(m) {
        f |= CALLER_SENSITIVE;
    }
    let index = if m.vtable_index == NO_VTABLE { -2i32 as u32 } else { m.vtable_index as u32 };
    set_member(mn, mirror(m.klass)?, f, m.0, index)
}
fn set_field(mn: Ref, f: F, kind: i32) -> R<()> {
    set_member(mn, mirror(f.klass)?, f.flags.0 as i32 | IS_FIELD | kind << KIND_SHIFT, f.0, f.offset)
}
fn default_kind(m: M) -> i32 {
    if m.is_static() {
        INVOKE_STATIC
    } else if m.name == vm().n.init {
        NEW_INVOKE_SPECIAL
    } else if m.klass.is_interface() {
        INVOKE_INTERFACE
    } else if m.flags.is_private() {
        INVOKE_SPECIAL
    } else {
        INVOKE_VIRTUAL
    }
}

/// init(MemberName self, Object ref): from a reflected member.
fn init(_: T, a: Args) -> R<u64> {
    if a.r(0).is_null() || a.r(1).is_null() {
        return Err(npe());
    }
    match a.r(1).klass().name.get() {
        b"java/lang/reflect/Method" | b"java/lang/reflect/Constructor" => {
            let m = crate::natives::reflected_method(a.r(1))?;
            set_method(a.r(0), m, default_kind(m))?;
        }
        b"java/lang/reflect/Field" => {
            let f = crate::natives::reflected_field(a.r(1))?;
            set_field(a.r(0), f, if f.is_static() { GET_STATIC } else { GET_FIELD })?;
        }
        _ => return Err(throw("java/lang/InternalError", "MemberName.init: unexpected reference")),
    }
    Ok(0)
}

/// expand(MemberName): fill in name and type.
fn expand(_: T, a: Args) -> R<u64> {
    let mn = a.r(0);
    if mn.is_null() {
        return Err(npe());
    }
    if mn_target(mn) == 0 {
        return Err(throw("java/lang/IllegalArgumentException", "MemberName not resolved"));
    }
    let (owner, name, desc) = if mn_flags(mn)? & IS_FIELD != 0 {
        let f = member_field(mn)?;
        (f.klass, f.name, f.desc)
    } else {
        let m = member_method(mn)?;
        (m.klass, m.name, m.desc)
    };
    let set = |off, v: R<Ref>| -> R<()> {
        if mn.get_ref(off).is_null() {
            mn.set_ref(off, v?);
        }
        Ok(())
    };
    set(offset!(MN, b"clazz", b"Ljava/lang/Class;"), mirror(owner))?;
    set(offset!(MN, b"name", b"Ljava/lang/String;"), interned(name.get()))?;
    set(offset!(MN, b"type", b"Ljava/lang/Object;"), interned(desc.get()))?;
    Ok(0)
}

pub fn class_desc(k: K) -> Vec<u8> {
    match k.shape {
        Shape::Primitive => vec![k.elem.desc_char()],
        Shape::Array => k.name.get().to_vec(),
        Shape::Instance => [b"L", k.name.get(), b";"].concat(),
    }
}
fn method_desc(ptypes: Ref, rtype: Ref) -> Vec<u8> {
    let mut d = vec![b'('];
    for &p in ptypes.data::<Ref>().iter() {
        d.extend(class_desc(klass_of_mirror(p)));
    }
    d.push(b')');
    d.extend(class_desc(klass_of_mirror(rtype)));
    d
}

/// The descriptor a MemberName's `type` denotes: a MethodType, a Class, a
/// descriptor String, or {rtype, ptypes[]}.
fn type_descriptor(ty: Ref) -> R<Str> {
    if ty.is_null() {
        return Err(throw("java/lang/IllegalArgumentException", "MemberName has no type"));
    }
    let d = match ty.klass().name.get() {
        b"java/lang/String" => utf8(ty, true),
        b"java/lang/Class" => class_desc(klass_of_mirror(ty)),
        b"java/lang/invoke/MethodType" => method_desc(
            ty.get_ref(offset!(b"java/lang/invoke/MethodType", b"ptypes", b"[Ljava/lang/Class;")),
            ty.get_ref(offset!(b"java/lang/invoke/MethodType", b"rtype", b"Ljava/lang/Class;")),
        ),
        b"[Ljava/lang/Object;" if ty.len() == 2 => method_desc(ty.elem(1), ty.elem(0)),
        n => return Err(throw("java/lang/InternalError", &format!("bad MemberName type {}", Show(n)))),
    };
    Ok(intern(&d))
}

/// resolve(MemberName self, Class caller): link the symbolic reference, or
/// throw the LinkageError bytecode would.
fn resolve(_: T, a: Args) -> R<u64> {
    let mn = a.r(0);
    if mn.is_null() {
        return Err(npe());
    }
    if mn_target(mn) != 0 {
        return Ok(mn.v());
    }
    let clazz = mn.get_ref(offset!(MN, b"clazz", b"Ljava/lang/Class;"));
    let jname = mn.get_ref(offset!(MN, b"name", b"Ljava/lang/String;"));
    if clazz.is_null() || jname.is_null() {
        return Err(throw("java/lang/IllegalArgumentException", "nothing to resolve"));
    }
    let owner = klass_of_mirror(clazz);
    let name = intern(&utf8(jname, true));
    let desc = type_descriptor(mn.get_ref(offset!(MN, b"type", b"Ljava/lang/Object;")))?;
    let flags = mn_flags(mn)?;
    let mut kind = flags >> KIND_SHIFT & 0xf;
    let icce = || throw("java/lang/IncompatibleClassChangeError", &format!("{}.{}", owner.name.show(), name.show()));
    if flags & IS_FIELD != 0 {
        let f = find_field(owner, name, desc).ok_or_else(|| throw("java/lang/NoSuchFieldError", &name.show().to_string()))?;
        if f.is_static() != (kind == GET_STATIC || kind == PUT_STATIC) {
            return Err(icce());
        }
        set_field(mn, f, kind)?;
        return Ok(mn.v());
    }
    let Some(m) = find_method(owner, name, desc) else {
        // Signature-polymorphic methods resolve for any descriptor.
        if let Some(m) = poly_method(P::NULL, owner, name, desc)? {
            set_method(a.r(0), m, if m.is_static() { INVOKE_STATIC } else { INVOKE_VIRTUAL })?;
            return Ok(a.raw(0));
        }
        return Err(throw("java/lang/NoSuchMethodError", &format!("{}.{}{}", owner.name.show(), name.show(), desc.show())));
    };
    if m.is_static() != (kind == INVOKE_STATIC) {
        return Err(icce());
    }
    // Object methods called through an interface are virtual calls.
    if kind == INVOKE_INTERFACE && !m.klass.is_interface() {
        kind = INVOKE_VIRTUAL;
    }
    set_method(mn, m, kind)?;
    Ok(mn.v())
}

/// getMembers(defc, matchName, matchSig, matchFlags, caller, skip, results[])
fn get_members(_: T, a: Args) -> R<u64> {
    if a.r(0).is_null() || a.r(6).is_null() {
        return Err(npe());
    }
    let flags = a.i(3);
    let mut skip = a.i(5);
    let filter = |r: Ref| if r.is_null() { None } else { Some(intern(&utf8(r, true))) };
    let (name, sig) = (filter(a.r(1)), filter(a.r(2)));
    let ok = |n: Str, d: Str| name.is_none_or(|x| x == n) && sig.is_none_or(|x| x == d);
    let out = a.r(6);
    let mut count = 0;
    let mut slot = || {
        if skip > 0 {
            skip -= 1;
            return None;
        }
        count += 1;
        if count <= out.len() { Some(out.elem(count - 1)).filter(|r| !r.is_null()) } else { None }
    };
    let mut c = klass_of_mirror(a.r(0));
    while !c.is_null() {
        if flags & IS_FIELD != 0 {
            for f in c.get().fields.iter().filter(|f| ok(f.name, f.desc)) {
                if let Some(mn) = slot() {
                    set_field(mn, P::from_ptr(f), if f.is_static() { GET_STATIC } else { GET_FIELD })?;
                }
            }
        }
        for m in c.get().methods.iter().filter(|m| ok(m.name, m.desc) && m.name != vm().n.clinit) {
            if flags & if m.name == vm().n.init { IS_CONSTRUCTOR } else { IS_METHOD } != 0 {
                if let Some(mn) = slot() {
                    set_method(mn, P::from_ptr(m), default_kind(P::from_ptr(m)))?;
                }
            }
        }
        if flags & SEARCH_SUPERCLASSES == 0 {
            break;
        }
        c = c.super_;
    }
    Ok((count as i32).v())
}

fn set_call_site_target(_: T, a: Args) -> R<u64> {
    if a.r(0).is_null() {
        return Err(npe());
    }
    a.r(0).set_ref(offset!(b"java/lang/invoke/CallSite", b"target", b"Ljava/lang/invoke/MethodHandle;"), a.r(1));
    Ok(0)
}

// ------------------------------------------------------------- polymorphic calls

/// The synthetic method for a signature-polymorphic call of `owner.name`
/// with descriptor `desc`, if it is one. `caller` is the call site's class
/// (null when resolving reflectively).
pub fn poly_method(caller: K, owner: K, name: Str, desc: Str) -> R<Option<M>> {
    if !owner.name.is(b"java/lang/invoke/MethodHandle") || owner.loader != 0 {
        return Ok(None);
    }
    let kind = match name.get() {
        b"invokeBasic" => Poly::InvokeBasic,
        b"linkToStatic" => Poly::LinkStatic,
        b"linkToSpecial" => Poly::LinkSpecial,
        b"linkToVirtual" => Poly::LinkVirtual,
        b"linkToInterface" => Poly::LinkInterface,
        b"invokeExact" | b"invoke" => Poly::Linked,
        _ => return Ok(None),
    };
    let j = &mut vm().jli;
    if j.mh_form == 0 {
        j.mh_form = field_offset(owner, b"form", b"Ljava/lang/invoke/LambdaForm;");
        j.lf_vmentry = field_offset(boot_class(b"java/lang/invoke/LambdaForm")?, b"vmentry", b"Ljava/lang/invoke/MemberName;");
    }
    let linked = kind == Poly::Linked;
    let key = (if linked && !caller.is_null() { caller.loader } else { 0 }, name, desc);
    if let Some(&m) = vm().jli.methods.get(&key) {
        return Ok(Some(m));
    }
    // public final native varargs, and static for linkTo*
    let is_static = !linked && kind != Poly::InvokeBasic;
    let mut m = blank_method(name, desc, Flags(0x191 | if is_static { 8 } else { 0 }));
    m.klass = owner;
    m.poly = kind;
    m.hidden = true;
    let m: M = P::from_ptr(&place_methods(vec![m])[0]);
    if linked {
        // Ask the library for the invoker, a LambdaForm method taking the
        // handle, the arguments and an appendix.
        let caller = handle(if caller.is_null() { Ref::NULL } else { mirror(caller)? });
        let (n, d) = (handle(interned(name.get())?), handle(interned(desc.get())?));
        let appendix = handle(new_array(boot_class(b"[Ljava/lang/Object;")?, 1)?);
        let r = call_static(
            b"java/lang/invoke/MethodHandleNatives",
            b"linkMethod",
            b"(Ljava/lang/Class;ILjava/lang/Class;Ljava/lang/String;Ljava/lang/Object;[Ljava/lang/Object;)Ljava/lang/invoke/MemberName;",
            &[caller.get().v(), INVOKE_VIRTUAL.v(), mirror(owner)?.v(), n.get().v(), d.get().v(), appendix.get().v()],
        )?;
        let target = member_method(Ref(r as u32))?;
        if target.argc != m.argc + 1 || !target.is_static() {
            return Err(throw("java/lang/InternalError", "bad invoker signature"));
        }
        vm().jli.links.insert(m, Link { target, appendix: Some(new_cell(appendix.get().elem(0))) });
    }
    vm().jli.methods.insert(key, m);
    Ok(Some(m))
}

// ------------------------------------------------------------- constants

fn method_type(k: K, desc: Str) -> R<Ref> {
    let d = interned(desc.get())?;
    let r = call_static(
        b"java/lang/invoke/MethodType",
        b"fromMethodDescriptorString",
        b"(Ljava/lang/String;Ljava/lang/ClassLoader;)Ljava/lang/invoke/MethodType;",
        &[d.v(), vm().loaders[k.loader as usize].v()],
    )?;
    Ok(Ref(r as u32))
}
fn method_handle(k: K, i: u16) -> R<Ref> {
    let kind = (k.cp.data(i) >> 16) as i32;
    let (owner, name, desc) = member_info(k, k.cp.data(i) as u16);
    let defc = load_class_from(k.loader, owner, true)?;
    let ty = if kind <= PUT_STATIC { mirror(class_for_desc(k.loader, desc.get())?)? } else { method_type(k, desc)? };
    let r = call_static(
        b"java/lang/invoke/MethodHandleNatives",
        b"linkMethodHandleConstant",
        b"(Ljava/lang/Class;ILjava/lang/Class;Ljava/lang/String;Ljava/lang/Object;)Ljava/lang/invoke/MethodHandle;",
        &[mirror(k)?.v(), kind.v(), mirror(defc)?.v(), interned(name.get())?.v(), ty.v()],
    )?;
    Ok(Ref(r as u32))
}
/// The root cell of a MethodType or MethodHandle constant.
pub fn resolve_constant(k: K, i: u16) -> R<P<Ref>> {
    if k.cp.tag(i) != tag::OBJECT_R {
        let r = if k.cp.tag(i) == tag::METHOD_TYPE { method_type(k, k.cp.utf8(i))? } else { method_handle(k, i)? };
        k.cp.set(i, tag::OBJECT_R, new_cell(r).0);
    }
    Ok(P::from_raw(k.cp.data(i)))
}

// ------------------------------------------------------------- anonymous classes

/// Unsafe.defineAnonymousClass(Class host, byte[] data, Object[] cpPatches)
fn define_anonymous_class(_: T, a: Args) -> R<u64> {
    if a.r(1).is_null() || a.r(2).is_null() {
        return Err(npe());
    }
    let host = klass_of_mirror(a.r(1));
    let cf = classfile::parse(&mut vm().strings, a.r(2).data::<u8>()).map_err(|_| throw("java/lang/ClassFormatError", "anonymous class"))?;
    if !a.r(3).is_null() {
        for i in 1..a.r(3).len().min(cf.cp.len as usize) {
            let p = a.r(3).elem(i);
            if p.is_null() {
                continue;
            }
            let i = i as u16;
            match cf.cp.tag(i) {
                tag::UTF8 => cf.cp.set(i, tag::UTF8, intern(&utf8(p, true)).0),
                tag::CLASS => cf.cp.set(i, tag::CLASS_R, klass_of_mirror(p).0),
                // A "pseudo-string": ldc pushes the patch object itself.
                tag::STRING => cf.cp.set(i, tag::OBJECT_R, new_cell(p).0),
                _ => return Err(throw("java/lang/IllegalArgumentException", "unsupported constant pool patch")),
            }
        }
    }
    // A unique name, as HotSpot gives anonymous classes: Name/N.
    vm().anon_counter += 1;
    let name = format!("{}/{}", cf.cp.utf8(cf.this_class).show(), vm().anon_counter);
    cf.cp.set(cf.this_class, tag::CLASS, intern(name.as_bytes()).0);
    let mut k = define_parsed(cf, host.loader, host.protection_domain)?;
    k.host = host;
    Ok(mirror(k)?.v())
}

pub const ENTRIES: &[Entry] = &[
    // GC_LAMBDA_SUPPORT
    ("java/lang/invoke/MethodHandleNatives.getConstant(I)I", |_, a| Ok((a.i(0) == 5) as u64)),
    ("java/lang/invoke/MethodHandleNatives.getNamedCon(I[Ljava/lang/Object;)I", |_, _| Ok(0)),
    ("java/lang/invoke/MethodHandleNatives.init(Ljava/lang/invoke/MemberName;Ljava/lang/Object;)V", init),
    ("java/lang/invoke/MethodHandleNatives.expand(Ljava/lang/invoke/MemberName;)V", expand),
    ("java/lang/invoke/MethodHandleNatives.resolve(Ljava/lang/invoke/MemberName;Ljava/lang/Class;)Ljava/lang/invoke/MemberName;", resolve),
    ("java/lang/invoke/MethodHandleNatives.getMembers(Ljava/lang/Class;Ljava/lang/String;Ljava/lang/String;ILjava/lang/Class;I[Ljava/lang/invoke/MemberName;)I", get_members),
    ("java/lang/invoke/MethodHandleNatives.objectFieldOffset(Ljava/lang/invoke/MemberName;)J", |_, a| Ok(member_field(a.r(0))?.offset as u64)),
    ("java/lang/invoke/MethodHandleNatives.staticFieldOffset(Ljava/lang/invoke/MemberName;)J", |_, a| Ok(STATIC_OFFSET | member_field(a.r(0))?.offset as u64)),
    ("java/lang/invoke/MethodHandleNatives.staticFieldBase(Ljava/lang/invoke/MemberName;)Ljava/lang/Object;", |_, a| Ok(mirror(member_field(a.r(0))?.klass)?.v())),
    ("java/lang/invoke/MethodHandleNatives.getMemberVMInfo(Ljava/lang/invoke/MemberName;)Ljava/lang/Object;", |_, _| Ok(0)),
    ("java/lang/invoke/MethodHandleNatives.setCallSiteTargetNormal(Ljava/lang/invoke/CallSite;Ljava/lang/invoke/MethodHandle;)V", set_call_site_target),
    ("java/lang/invoke/MethodHandleNatives.setCallSiteTargetVolatile(Ljava/lang/invoke/CallSite;Ljava/lang/invoke/MethodHandle;)V", set_call_site_target),
    ("sun/misc/Unsafe.defineAnonymousClass(Ljava/lang/Class;[B[Ljava/lang/Object;)Ljava/lang/Class;", define_anonymous_class),
];
