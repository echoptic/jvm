//! invokedynamic as Java 8's javac uses it: lambdas and method references,
//! bootstrapped through java.lang.invoke.LambdaMetafactory.
//!
//! Instead of running the real metafactory (which spins classes with ASM
//! through the method handle machinery), the VM builds the same kind of
//! class itself: it implements the functional interface, holds the captured
//! values in its fields, and its method, in ordinary bytecode, converts the
//! arguments and calls the implementation.
use crate::arena;
use crate::classfile::{ConstantPool, tag};
use crate::strings::Str;
use crate::types::*;
use crate::vm::*;

const NEW_INVOKE_SPECIAL: u32 = 8;

/// The types of the values that the call site at `cp` captures.
pub fn captures(k: K, cp: u16) -> Vec<Kind> {
    if k.cp.tag(cp) == tag::INDY_R {
        return K::from_raw(k.cp.data(cp)).fields.iter().map(|f| f.kind).collect();
    }
    param_kinds(name_and_type(k, cp).1.get()).collect()
}
/// Name and descriptor of the call site at `cp`, before it is linked.
fn name_and_type(k: K, cp: u16) -> (Str, Str) {
    let nat = k.cp.lo16(cp);
    (k.cp.utf8(k.cp.hi16(nat)), k.cp.utf8(k.cp.lo16(nat)))
}

/// Offsets of the captured values in the function object, and its size.
pub fn layout(kinds: &[Kind]) -> (Vec<u32>, u32) {
    let mut at = 4;
    let offs = kinds
        .iter()
        .map(|k| {
            let align = k.bytes().min(4);
            at = (at + align - 1) & !(align - 1);
            at += k.bytes();
            at - k.bytes()
        })
        .collect();
    (offs, (at + 3) & !3)
}

/// A constant pool under construction, and code that refers to it.
#[derive(Default)]
struct Asm {
    tags: Vec<u8>,
    data: Vec<u32>,
    code: Vec<u8>,
}
impl Asm {
    fn entry(&mut self, t: u8, d: u32) -> u16 {
        if let Some(i) = (0..self.tags.len()).find(|&i| self.tags[i] == t && self.data[i] == d) {
            return i as u16;
        }
        self.tags.push(t);
        self.data.push(d);
        self.tags.len() as u16 - 1
    }
    fn op(&mut self, op: u8, t: u8, d: u32) {
        let i = self.entry(t, d);
        self.code.push(op);
        self.code.extend_from_slice(&i.to_be_bytes());
    }
    fn load(&mut self, k: Kind, local: u16) {
        let op = match k {
            Kind::Long => 0x16,
            Kind::Float => 0x17,
            Kind::Double => 0x18,
            Kind::Ref => 0x19,
            _ => 0x15,
        };
        self.code.extend_from_slice(&[0xc4, op, (local >> 8) as u8, local as u8]);
    }
    fn cast(&mut self, desc: &[u8]) {
        if desc != b"Ljava/lang/Object;" {
            let name = if desc[0] == b'L' { &desc[1..desc.len() - 1] } else { desc };
            self.op(0xc0, tag::CLASS, intern(name).0);
        }
    }

    /// Converts the value on the stack from type `from` to type `to`;
    /// `boxed` names the reference's actual type where that is a wrapper.
    fn convert(&mut self, from: &[u8], to: &[u8], boxed: &[u8]) -> R<()> {
        let (f, t) = (Kind::from_desc(from[0]), Kind::from_desc(to[0]));
        match (f, t) {
            (Kind::Void, _) => {}
            (Kind::Long | Kind::Double, Kind::Void) => self.code.push(0x58),
            (_, Kind::Void) => self.code.push(0x57),
            (Kind::Ref, Kind::Ref) => {
                if from != to {
                    self.cast(to);
                }
            }
            (_, Kind::Ref) => {
                let w = wrapper(f);
                let desc = format!("({})L{w};", f.desc_char() as char);
                let m = declared(boot_class(w.as_bytes())?, b"valueOf", desc.as_bytes())?;
                self.op(0xb8, tag::METHOD_R, m.0);
            }
            (Kind::Ref, _) => {
                // Unbox by the wrapper's own kind, then widen.
                let kinds = [Kind::Boolean, Kind::Byte, Kind::Char, Kind::Short, Kind::Int, Kind::Float, Kind::Long, Kind::Double];
                let is = |k: &Kind| boxed.len() > 2 && &boxed[1..boxed.len() - 1] == wrapper(*k).as_bytes();
                let k = kinds.into_iter().find(is).unwrap_or(t);
                let w = wrapper(k);
                self.op(0xc0, tag::CLASS, intern(w.as_bytes()).0);
                let prim = Show(k.primitive_name()).to_string();
                let m = declared(boot_class(w.as_bytes())?, format!("{prim}Value").as_bytes(), format!("(){}", k.desc_char() as char).as_bytes())?;
                self.op(0xb6, tag::METHOD_R, m.0);
                self.widen(k, t);
            }
            _ => self.widen(f, t),
        }
        Ok(())
    }
    fn widen(&mut self, f: Kind, t: Kind) {
        let op = match (f, t) {
            _ if f == t => return,
            (Kind::Long, Kind::Float) => 0x89,
            (Kind::Long, Kind::Double) => 0x8a,
            (Kind::Float, Kind::Double) => 0x8d,
            (_, Kind::Long) => 0x85,
            (_, Kind::Float) => 0x86,
            (_, Kind::Double) => 0x87,
            _ => return,
        };
        self.code.push(op);
    }
}

fn wrapper(k: Kind) -> &'static str {
    match k {
        Kind::Boolean => "java/lang/Boolean",
        Kind::Byte => "java/lang/Byte",
        Kind::Char => "java/lang/Character",
        Kind::Short => "java/lang/Short",
        Kind::Int => "java/lang/Integer",
        Kind::Float => "java/lang/Float",
        Kind::Long => "java/lang/Long",
        _ => "java/lang/Double",
    }
}

/// The class of the function objects that the call site at `cp` makes.
pub fn link(k: K, cp: u16) -> R<K> {
    if k.cp.tag(cp) == tag::INDY_R {
        return Ok(P::from_raw(k.cp.data(cp)));
    }
    let c = k.cp;
    let (sam_name, factory) = name_and_type(k, cp);
    let factory = factory.get();
    let bsm = &k.get().bootstrap_methods[c.hi16(cp) as usize];
    let (owner, bsm_name, _) = member_info(k, c.lo16(bsm.method_ref));
    if !owner.is(b"java/lang/invoke/LambdaMetafactory") || bsm.args.len() < 3 {
        return Err(throw("java/lang/BootstrapMethodError", &format!("unsupported bootstrap method {}.{}", owner.show(), bsm_name.show())));
    }
    let sam_desc = c.utf8(bsm.args[0]);
    let handle = c.data(bsm.args[1]);
    let kind = handle >> 16;
    let impl_ = resolve_method(k, handle as u16)?;
    let inst_desc = c.utf8(bsm.args[2]);

    // Resolving the call site's MethodType and MethodHandle constants loads
    // every class their descriptors name, in this order. Programs depend
    // on it: a class can be loaded here before a class file transformer
    // that needs it runs.
    for d in [factory, sam_desc.get(), impl_.desc.get(), inst_desc.get()] {
        for p in params(d).chain([ret_desc(d)]) {
            if p[p.iter().position(|&x| x != b'[').unwrap()] == b'L' {
                class_for_desc(k.loader, p)?;
            }
        }
    }
    let iface = class_for_desc(k.loader, ret_desc(factory))?;

    // altMetafactory(..., int flags, [int n, Class... markers], [int n, MethodType... bridges])
    let mut ifaces = vec![iface];
    let mut descs = vec![sam_desc];
    if bsm_name.is(b"altMetafactory") && bsm.args.len() > 3 {
        let flags = c.data(bsm.args[3]);
        let mut rest = &bsm.args[4..];
        if flags & 1 != 0 {
            ifaces.push(load_or_throw(vm().n.serializable)?);
        }
        if flags & 2 != 0 {
            let n = c.data(rest[0]) as usize;
            for &i in &rest[1..=n] {
                let m = resolve_class(k, i)?;
                if !ifaces.contains(&m) {
                    ifaces.push(m);
                }
            }
            rest = &rest[n + 1..];
        }
        if flags & 4 != 0 {
            let n = c.data(rest[0]) as usize;
            for &i in &rest[1..=n] {
                let d = c.utf8(i);
                if !descs.contains(&d) {
                    descs.push(d);
                }
            }
        }
    }

    // Fields for the captured values.
    let captured: Vec<&[u8]> = params(factory).collect();
    let kinds: Vec<Kind> = param_kinds(factory).collect();
    let (offsets, size) = layout(&kinds);
    let fields: Vec<Field> = (0..kinds.len())
        .map(|i| Field {
            name: intern(format!("arg${}", i + 1).as_bytes()),
            desc: intern(captured[i]),
            klass: P::NULL,
            offset: offsets[i],
            flags: Flags(0x12),
            kind: kinds[i],
            constant_value: 0,
            extra: None,
        })
        .collect();
    let refs: Vec<u16> = (0..kinds.len()).filter(|&i| kinds[i] == Kind::Ref).map(|i| offsets[i] as u16).collect();
    let fields = arena::alloc_slice(fields);

    // What the implementation takes: the receiver, if any, and parameters.
    let mut targets: Vec<Vec<u8>> = vec![];
    if !impl_.is_static() && kind != NEW_INVOKE_SPECIAL {
        let n = impl_.klass.name.get();
        targets.push(if n[0] == b'[' { n.to_vec() } else { [b"L", n, b";"].concat() });
    }
    targets.extend(params(impl_.desc.get()).map(|p| p.to_vec()));
    let inst: Vec<&[u8]> = params(inst_desc.get()).collect();

    let mut a = Asm::default();
    a.entry(0, 0);
    let mut methods = vec![];
    for d in descs {
        a.code.clear();
        if kind == NEW_INVOKE_SPECIAL {
            a.op(0xbb, tag::CLASS_R, impl_.klass.0);
            a.code.push(0x59);
        }
        let sam: Vec<&[u8]> = params(d.get()).collect();
        if captured.len() + sam.len() != targets.len() {
            return Err(throw("java/lang/IncompatibleClassChangeError", "lambda arity mismatch"));
        }
        for (i, f) in fields.iter().enumerate() {
            a.code.push(0x2a);
            a.op(0xb4, tag::FIELD_R, f as *const Field as usize as u32);
            // The factory's types were checked where the values came from.
            let to: &[u8] = if kinds[i] == Kind::Ref && targets[i][0] >= b'L' && matches!(targets[i][0], b'L' | b'[') { captured[i] } else { &targets[i] };
            a.convert(captured[i], to, captured[i])?;
        }
        let mut local = 1;
        for (i, p) in sam.iter().enumerate() {
            let pk = Kind::from_desc(p[0]);
            a.load(pk, local);
            local += 1 + matches!(pk, Kind::Long | Kind::Double) as u16;
            a.convert(p, &targets[captured.len() + i], inst.get(i).unwrap_or(p))?;
        }
        let t = if impl_.klass.is_interface() { tag::IMETHOD_R } else { tag::METHOD_R };
        a.op(
            match kind {
                6 => 0xb8,
                7 | 8 => 0xb7,
                _ => 0xb6,
            },
            t,
            impl_.0,
        );
        let ret = ret_desc(d.get());
        if kind == NEW_INVOKE_SPECIAL {
            if ret == b"V" {
                a.code.push(0x57);
            }
        } else {
            let from = ret_desc(impl_.desc.get());
            let to: &[u8] = if from[0] == b'L' && matches!(ret[0], b'L' | b'[') { from } else { ret };
            a.convert(from, to, from)?;
        }
        a.code.push(match Kind::from_desc(ret[0]) {
            Kind::Void => 0xb1,
            Kind::Long => 0xad,
            Kind::Float => 0xae,
            Kind::Double => 0xaf,
            Kind::Ref => 0xb0,
            _ => 0xac,
        });
        let mut m = blank_method(sam_name, d, Flags(1));
        m.max_locals = local;
        m.max_stack = 2 * local + 8;
        m.code = arena::copy(&a.code);
        methods.push(m);
    }

    vm().lambda_counter += 1;
    let name = intern(format!("{}$$Lambda${}", k.name.show(), vm().lambda_counter).as_bytes());
    let l = make_class(name, k, ifaces, fields, refs, size, place_methods(methods), ConstantPool::new(a.tags, a.data));
    k.cp.set(cp, tag::INDY_R, l.0);
    Ok(l)
}
