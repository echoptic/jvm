//! Native methods of the JDK 8 class library: java.lang, reflection and
//! sun.misc.Unsafe. The other packages are in natives_*.rs.
//!
//! A native gets its arguments as one 8-byte slot each, `this` first. The
//! slots of references are GC roots: after calling back into Java, a native
//! reads references from `args` (or `Handle`s) again, never reusing a `Ref`
//! loaded before the call. Allocating alone never moves anything.
//!
//! The table also overrides some Java methods with faster or simpler
//! equivalents.
use crate::classfile::{Extra, tag};
use crate::heap::{self, DATA};
use crate::offset;
use crate::stack;
use crate::strings::Str;
use crate::types::*;
use crate::vm::*;
use rustc_hash::{FxHashMap, FxHashSet};
use std::sync::OnceLock;

/// "class.name(params)ret" and its implementation.
pub type Entry = (&'static str, NativeFn);

const MODULES: &[&[Entry]] = &[
    ENTRIES,
    UNSAFE,
    MATH,
    crate::threads::ENTRIES,
    crate::invoke::ENTRIES,
    crate::natives_io::ENTRIES,
    crate::natives_zip::ENTRIES,
    crate::natives_nio::ENTRIES,
    crate::natives_mgmt::ENTRIES,
    crate::natives_net::ENTRIES,
    crate::natives_process::ENTRIES,
    crate::natives_ec::ENTRIES,
];

struct Table {
    methods: FxHashMap<&'static [u8], NativeFn>,
    classes: FxHashSet<&'static [u8]>,
}
fn table() -> &'static Table {
    static TABLE: OnceLock<Table> = OnceLock::new();
    TABLE.get_or_init(|| {
        let mut t = Table { methods: FxHashMap::default(), classes: FxHashSet::default() };
        t.methods.reserve(800);
        for &(name, f) in MODULES.iter().copied().flatten() {
            t.methods.insert(name.as_bytes(), f);
            t.classes.insert(&name.as_bytes()[..name.find('.').unwrap()]);
        }
        t
    })
}

/// Methods of other classes need no lookup when they are defined.
pub fn class_has_natives(class: &[u8]) -> bool {
    table().classes.contains(class)
}

pub fn lookup(class: &[u8], name: &[u8], desc: &[u8]) -> Option<NativeFn> {
    let key = [class, b".", name, desc].concat();
    if let Some(&f) = table().methods.get(&key[..]) {
        return Some(f);
    }
    if class == b"sun/misc/Unsafe" { unsafe_accessor(name, desc) } else { None }
}

pub const NOOP: NativeFn = |_, _| Ok(0);
/// null, 0 and false
pub const ZERO: NativeFn = |_, _| Ok(0);
pub const ONE: NativeFn = |_, _| Ok(1);
const FIRST: NativeFn = |_, a| Ok(a.raw(0));

macro_rules! math {
    ($($name:literal = $f:expr;)*) => { &[$((concat!("java/lang/StrictMath.", $name, "(D)D"), |_, a| Ok(($f as fn(f64) -> f64)(a.d(0)).v())),)*] };
}
#[rustfmt::skip]
const MATH: &[Entry] = math! {
    "sin" = f64::sin; "cos" = f64::cos; "tan" = f64::tan; "asin" = f64::asin; "acos" = f64::acos; "atan" = f64::atan;
    "exp" = f64::exp; "log" = f64::ln; "log10" = f64::log10; "sqrt" = f64::sqrt; "cbrt" = f64::cbrt; "sinh" = f64::sinh;
    "cosh" = f64::cosh; "tanh" = f64::tanh; "expm1" = f64::exp_m1; "log1p" = f64::ln_1p;
};

const ENTRIES: &[Entry] = &[
    // java.lang.Object
    ("java/lang/Object.getClass()Ljava/lang/Class;", |_, a| Ok(mirror(a.r(0).klass())?.v())),
    ("java/lang/Object.hashCode()I", |_, a| Ok(heap::identity_hash(a.r(0)).v())),
    ("java/lang/Object.clone()Ljava/lang/Object;", object_clone),
    // java.lang.System
    ("java/lang/System.arraycopy(Ljava/lang/Object;ILjava/lang/Object;II)V", arraycopy),
    ("java/lang/System.currentTimeMillis()J", |_, _| Ok(crate::sys::now_ms().v())),
    ("java/lang/System.nanoTime()J", |_, _| Ok(crate::sys::nanotime().v())),
    ("java/lang/System.identityHashCode(Ljava/lang/Object;)I", |_, a| Ok(if a.r(0).is_null() { 0 } else { heap::identity_hash(a.r(0)).v() })),
    ("java/lang/System.initProperties(Ljava/util/Properties;)Ljava/util/Properties;", init_properties),
    ("java/lang/System.setIn0(Ljava/io/InputStream;)V", |_, a| set_system(b"in", b"Ljava/io/InputStream;", a)),
    ("java/lang/System.setOut0(Ljava/io/PrintStream;)V", |_, a| set_system(b"out", b"Ljava/io/PrintStream;", a)),
    ("java/lang/System.setErr0(Ljava/io/PrintStream;)V", |_, a| set_system(b"err", b"Ljava/io/PrintStream;", a)),
    ("java/lang/System.mapLibraryName(Ljava/lang/String;)Ljava/lang/String;", FIRST),
    // Overrides a Java method: there are no native libraries to load.
    ("java/lang/System.loadLibrary(Ljava/lang/String;)V", NOOP),
    // java.lang.ClassLoader
    ("java/lang/ClassLoader.findBootstrapClass(Ljava/lang/String;)Ljava/lang/Class;", find_bootstrap_class),
    ("java/lang/ClassLoader.findLoadedClass0(Ljava/lang/String;)Ljava/lang/Class;", find_loaded_class),
    ("java/lang/ClassLoader.defineClass0(Ljava/lang/String;[BIILjava/security/ProtectionDomain;)Ljava/lang/Class;", |_, a| define_class(a.r(0), a.r(1), a.r(2), a.i(3), a.i(4), a.r(5))),
    ("java/lang/ClassLoader.defineClass1(Ljava/lang/String;[BIILjava/security/ProtectionDomain;Ljava/lang/String;)Ljava/lang/Class;", |_, a| define_class(a.r(0), a.r(1), a.r(2), a.i(3), a.i(4), a.r(5))),
    ("java/lang/ClassLoader.defineClass2(Ljava/lang/String;Ljava/nio/ByteBuffer;IILjava/security/ProtectionDomain;Ljava/lang/String;)Ljava/lang/Class;", define_class2),
    ("java/lang/ClassLoader.resolveClass0(Ljava/lang/Class;)V", NOOP),
    ("java/lang/ClassLoader.findBuiltinLib(Ljava/lang/String;)Ljava/lang/String;", ZERO),
    ("java/lang/ClassLoader.retrieveDirectives()Ljava/lang/AssertionStatusDirectives;", retrieve_directives),
    // The class loading lookup cache (a HotSpot CDS feature) is off.
    ("sun/misc/URLClassPath.getLookupCacheURLs(Ljava/lang/ClassLoader;)[Ljava/net/URL;", ZERO),
    ("sun/misc/URLClassPath.getLookupCacheForClassLoader(Ljava/lang/ClassLoader;Ljava/lang/String;)[I", ZERO),
    ("sun/misc/URLClassPath.knownToNotExist0(Ljava/lang/ClassLoader;Ljava/lang/String;)Z", ZERO),
    ("java/lang/Package.getSystemPackage0(Ljava/lang/String;)Ljava/lang/String;", system_package),
    ("java/lang/Package.getSystemPackages0()[Ljava/lang/String;", system_packages),
    // java.lang.Class
    ("java/lang/Class.registerNatives()V", NOOP),
    ("java/lang/Class.getPrimitiveClass(Ljava/lang/String;)Ljava/lang/Class;", primitive_mirror),
    ("java/lang/Class.desiredAssertionStatus0(Ljava/lang/Class;)Z", ZERO),
    ("java/lang/Class.getName0()Ljava/lang/String;", |_, a| Ok(new_string(dotted(this_class(a)).as_bytes())?.v())),
    ("java/lang/Class.isInterface()Z", |_, a| Ok(this_class(a).is_interface().v())),
    ("java/lang/Class.isArray()Z", |_, a| Ok((this_class(a).shape == Shape::Array).v())),
    ("java/lang/Class.isPrimitive()Z", |_, a| Ok((this_class(a).shape == Shape::Primitive).v())),
    ("java/lang/Class.getSuperclass()Ljava/lang/Class;", |_, a| {
        let k = this_class(a);
        if k.super_.is_null() || k.is_interface() { Ok(0) } else { Ok(mirror(k.super_)?.v()) }
    }),
    ("java/lang/Class.getInterfaces0()[Ljava/lang/Class;", |_, a| Ok(class_array(this_class(a).get().interfaces)?.v())),
    ("java/lang/Class.getComponentType()Ljava/lang/Class;", |_, a| {
        let k = this_class(a);
        if k.shape == Shape::Array { Ok(mirror(k.component)?.v()) } else { Ok(0) }
    }),
    ("java/lang/Class.getModifiers()I", class_modifiers),
    ("java/lang/Class.isInstance(Ljava/lang/Object;)Z", |_, a| Ok((!a.r(1).is_null() && is_assignable(a.r(1).klass(), this_class(a))).v())),
    ("java/lang/Class.isAssignableFrom(Ljava/lang/Class;)Z", |_, a| {
        if a.r(1).is_null() { Err(npe()) } else { Ok(is_assignable(klass_of_mirror(a.r(1)), this_class(a)).v()) }
    }),
    ("java/lang/Class.forName0(Ljava/lang/String;ZLjava/lang/ClassLoader;Ljava/lang/Class;)Ljava/lang/Class;", for_name),
    ("java/lang/Class.getDeclaredFields0(Z)[Ljava/lang/reflect/Field;", declared_fields),
    ("java/lang/Class.getDeclaredMethods0(Z)[Ljava/lang/reflect/Method;", |_, a| declared_methods(a, false)),
    ("java/lang/Class.getDeclaredConstructors0(Z)[Ljava/lang/reflect/Constructor;", |_, a| declared_methods(a, true)),
    ("java/lang/Class.getDeclaredClasses0()[Ljava/lang/Class;", declared_classes),
    ("java/lang/Class.getEnclosingMethod0()[Ljava/lang/Object;", enclosing_method),
    ("java/lang/Class.getDeclaringClass0()Ljava/lang/Class;", |_, a| {
        let k = this_class(a);
        match &k.nesting {
            Some(n) if n.outer != Str::NONE => Ok(mirror(load_class_from(k.loader, n.outer, true)?)?.v()),
            _ => Ok(0),
        }
    }),
    ("java/lang/Class.getGenericSignature0()Ljava/lang/String;", |_, a| Ok(signature(&this_class(a).extra)?.v())),
    ("java/lang/Class.getProtectionDomain0()Ljava/security/ProtectionDomain;", |_, a| Ok(this_class(a).protection_domain.v())),
    ("java/lang/Class.getRawAnnotations()[B", |_, a| Ok(attribute(&this_class(a).extra, |e| &e.annotations)?.v())),
    ("java/lang/Class.getRawTypeAnnotations()[B", |_, a| Ok(attribute(&this_class(a).extra, |e| &e.type_annotations)?.v())),
    ("java/lang/Class.getConstantPool()Lsun/reflect/ConstantPool;", |_, a| {
        let k = boot_class(b"sun/reflect/ConstantPool")?;
        init_class(k)?;
        let r = new_object(k)?;
        r.set_ref(offset!(b"sun/reflect/ConstantPool", b"constantPoolOop", b"Ljava/lang/Object;"), a.r(0));
        Ok(r.v())
    }),
    ("java/lang/Class.getSigners()[Ljava/lang/Object;", ZERO),
    ("java/lang/Class.setSigners([Ljava/lang/Object;)V", NOOP),
    // sun.reflect.ConstantPool: (this, constantPoolOop (the class), index)
    ("sun/reflect/ConstantPool.getSize0(Ljava/lang/Object;)I", |_, a| Ok(klass_of_mirror(a.r(1)).cp.len as u64)),
    ("sun/reflect/ConstantPool.getUTF8At0(Ljava/lang/Object;I)Ljava/lang/String;", |_, a| {
        let (k, i) = pool_entry(a, &[tag::UTF8])?;
        Ok(interned(k.cp.utf8(i).get())?.v())
    }),
    ("sun/reflect/ConstantPool.getIntAt0(Ljava/lang/Object;I)I", |_, a| pool_entry(a, &[tag::INTEGER]).map(|(k, i)| k.cp.data(i) as u64)),
    ("sun/reflect/ConstantPool.getFloatAt0(Ljava/lang/Object;I)F", |_, a| pool_entry(a, &[tag::FLOAT]).map(|(k, i)| k.cp.data(i) as u64)),
    ("sun/reflect/ConstantPool.getLongAt0(Ljava/lang/Object;I)J", |_, a| pool_entry(a, &[tag::LONG]).map(|(k, i)| k.cp.long(i))),
    ("sun/reflect/ConstantPool.getDoubleAt0(Ljava/lang/Object;I)D", |_, a| pool_entry(a, &[tag::DOUBLE]).map(|(k, i)| k.cp.long(i))),
    ("sun/reflect/ConstantPool.getStringAt0(Ljava/lang/Object;I)Ljava/lang/String;", |_, a| {
        let (k, i) = pool_entry(a, &[tag::STRING, tag::OBJECT_R])?;
        Ok(resolve_string(k, i)?.v())
    }),
    ("sun/reflect/ConstantPool.getClassAt0(Ljava/lang/Object;I)Ljava/lang/Class;", |_, a| {
        let (k, i) = pool_entry(a, &[tag::CLASS, tag::CLASS_R])?;
        Ok(mirror(resolve_class(k, i)?)?.v())
    }),
    ("sun/reflect/ConstantPool.getMemberRefInfoAt0(Ljava/lang/Object;I)[Ljava/lang/String;", |_, a| {
        let (k, i) = pool_entry(a, &[tag::FIELD, tag::METHOD, tag::IMETHOD, tag::FIELD_R, tag::METHOD_R, tag::IMETHOD_R])?;
        let (owner, name, desc) = member_info(k, i);
        let r = new_array(boot_class(b"[Ljava/lang/String;")?, 3)?;
        r.set_elem(0, new_string(owner.show().to_string().replace('/', ".").as_bytes())?);
        r.set_elem(1, new_string(name.get())?);
        r.set_elem(2, new_string(desc.get())?);
        Ok(r.v())
    }),
    // java.lang.String, boxes
    ("java/lang/String.intern()Ljava/lang/String;", |_, a| Ok(intern_string(a.r(0)).v())),
    ("java/lang/String.hashCode()I", string_hash),
    ("java/lang/String.equals(Ljava/lang/Object;)Z", string_equals),
    ("java/util/Arrays.copyOf([CI)[C", |_, a| copy_of(a.r(0), Kind::Char, 0, a.i(1))),
    ("java/util/Arrays.copyOf([BI)[B", |_, a| copy_of(a.r(0), Kind::Byte, 0, a.i(1))),
    ("java/util/Arrays.copyOf([II)[I", |_, a| copy_of(a.r(0), Kind::Int, 0, a.i(1))),
    ("java/util/Arrays.copyOfRange([CII)[C", |_, a| copy_of_range(a, Kind::Char)),
    ("java/util/Arrays.copyOfRange([BII)[B", |_, a| copy_of_range(a, Kind::Byte)),
    ("java/util/Arrays.copyOfRange([III)[I", |_, a| copy_of_range(a, Kind::Int)),
    ("java/lang/Float.floatToRawIntBits(F)I", FIRST),
    ("java/lang/Float.intBitsToFloat(I)F", FIRST),
    ("java/lang/Double.doubleToRawLongBits(D)J", FIRST),
    ("java/lang/Double.longBitsToDouble(J)D", FIRST),
    ("java/lang/StrictMath.IEEEremainder(DD)D", |_, a| Ok(unsafe { crate::sys::remainder(a.d(0), a.d(1)) }.v())),
    ("java/lang/StrictMath.atan2(DD)D", |_, a| Ok(a.d(0).atan2(a.d(1)).v())),
    ("java/lang/StrictMath.pow(DD)D", |_, a| Ok(pow(a.d(0), a.d(1)).v())),
    ("java/lang/StrictMath.hypot(DD)D", |_, a| Ok(a.d(0).hypot(a.d(1)).v())),
    // java.lang.Thread
    ("java/lang/Thread.setPriority0(I)V", NOOP),
    ("java/lang/Thread.setNativeName(Ljava/lang/String;)V", |t, a| {
        if t.java_thread == a.r(0) {
            crate::threads::name_os_thread(&text(a.r(1)));
        }
        Ok(0)
    }),
    // java.lang.Throwable
    ("java/lang/Throwable.fillInStackTrace(I)Ljava/lang/Throwable;", fill_in_stack_trace),
    ("java/lang/Throwable.getStackTraceDepth()I", |_, a| {
        let bt = a.r(0).get_ref(vm().wk.throwable_backtrace);
        Ok(if bt.is_null() { 0 } else { bt.len() as u64 / 2 })
    }),
    ("java/lang/Throwable.getStackTraceElement(I)Ljava/lang/StackTraceElement;", |_, a| {
        let bt = a.r(0).get_ref(vm().wk.throwable_backtrace);
        let i = a.i(1) as u32 as usize;
        if bt.is_null() || 2 * i >= bt.len() {
            return Err(throw_new("java/lang/IndexOutOfBoundsException"));
        }
        let d = bt.data::<u32>();
        Ok(stack_trace_element(P::from_raw(d[2 * i]), d[2 * i + 1])?.v())
    }),
    // java.lang.Runtime, Shutdown
    ("java/lang/Runtime.availableProcessors()I", ONE),
    ("java/lang/Runtime.freeMemory()J", |_, _| Ok(vm().heap.committed() as u64 - vm().heap.used() as u64)),
    ("java/lang/Runtime.totalMemory()J", |_, _| Ok(vm().heap.committed() as u64)),
    ("java/lang/Runtime.maxMemory()J", |_, _| Ok(vm().heap.max_bytes() as u64)),
    ("java/lang/Runtime.gc()V", |_, _| {
        // Natives are not safepoints: collect at the next one.
        vm().heap.full_requested = true;
        request_safepoint(0);
        Ok(0)
    }),
    ("java/lang/Runtime.runFinalization0()V", NOOP),
    ("java/lang/Shutdown.beforeHalt()V", NOOP),
    ("java/lang/Shutdown.halt0(I)V", |_, a| {
        crate::launch::report();
        std::process::exit(a.i(0) & 0xff)
    }),
    // java.lang.reflect.Array
    ("java/lang/reflect/Array.newArray(Ljava/lang/Class;I)Ljava/lang/Object;", |_, a| {
        if a.r(0).is_null() {
            return Err(npe());
        }
        let c = klass_of_mirror(a.r(0));
        if c.shape == Shape::Primitive && c.elem == Kind::Void {
            return Err(illegal(None));
        }
        Ok(new_array(array_class_of(c), a.i(1))?.v())
    }),
    ("java/lang/reflect/Array.getLength(Ljava/lang/Object;)I", |_, a| {
        if a.r(0).is_null() {
            return Err(npe());
        }
        if a.r(0).klass().shape != Shape::Array {
            return Err(illegal(Some("Argument is not an array")));
        }
        Ok(a.r(0).len() as u64)
    }),
    ("java/lang/reflect/Array.get(Ljava/lang/Object;I)Ljava/lang/Object;", |_, a| {
        let (r, i, k) = array_access(a)?;
        Ok(box_value(k, load_elem(r, i, k))?.v())
    }),
    ("java/lang/reflect/Array.getBoolean(Ljava/lang/Object;I)Z", |_, a| array_get(a, Kind::Boolean)),
    ("java/lang/reflect/Array.getByte(Ljava/lang/Object;I)B", |_, a| array_get(a, Kind::Byte)),
    ("java/lang/reflect/Array.getChar(Ljava/lang/Object;I)C", |_, a| array_get(a, Kind::Char)),
    ("java/lang/reflect/Array.getShort(Ljava/lang/Object;I)S", |_, a| array_get(a, Kind::Short)),
    ("java/lang/reflect/Array.getInt(Ljava/lang/Object;I)I", |_, a| array_get(a, Kind::Int)),
    ("java/lang/reflect/Array.getLong(Ljava/lang/Object;I)J", |_, a| array_get(a, Kind::Long)),
    ("java/lang/reflect/Array.getFloat(Ljava/lang/Object;I)F", |_, a| array_get(a, Kind::Float)),
    ("java/lang/reflect/Array.getDouble(Ljava/lang/Object;I)D", |_, a| array_get(a, Kind::Double)),
    ("java/lang/reflect/Array.set(Ljava/lang/Object;ILjava/lang/Object;)V", |_, a| {
        let (r, i, k) = array_access(a)?;
        let v = a.r(2);
        if k == Kind::Ref {
            if !v.is_null() && !is_assignable(v.klass(), r.klass().component) {
                return Err(illegal(Some("array element type mismatch")));
            }
            r.set_elem(i, v);
            return Ok(0);
        }
        if v.is_null() {
            return Err(illegal(None));
        }
        let (from, bits) = unbox_any(v)?;
        store_prim(r, i, k, from, bits)
    }),
    ("java/lang/reflect/Array.setBoolean(Ljava/lang/Object;IZ)V", |_, a| array_set(a, Kind::Boolean)),
    ("java/lang/reflect/Array.setByte(Ljava/lang/Object;IB)V", |_, a| array_set(a, Kind::Byte)),
    ("java/lang/reflect/Array.setChar(Ljava/lang/Object;IC)V", |_, a| array_set(a, Kind::Char)),
    ("java/lang/reflect/Array.setShort(Ljava/lang/Object;IS)V", |_, a| array_set(a, Kind::Short)),
    ("java/lang/reflect/Array.setInt(Ljava/lang/Object;II)V", |_, a| array_set(a, Kind::Int)),
    ("java/lang/reflect/Array.setLong(Ljava/lang/Object;IJ)V", |_, a| array_set(a, Kind::Long)),
    ("java/lang/reflect/Array.setFloat(Ljava/lang/Object;IF)V", |_, a| array_set(a, Kind::Float)),
    ("java/lang/reflect/Array.setDouble(Ljava/lang/Object;ID)V", |_, a| array_set(a, Kind::Double)),
    ("java/lang/reflect/Array.multiNewArray(Ljava/lang/Class;[I)Ljava/lang/Object;", |_, a| {
        if a.r(0).is_null() || a.r(1).is_null() {
            return Err(npe());
        }
        let dims = a.r(1).data::<i32>().to_vec();
        if dims.is_empty() || dims.len() > 255 {
            return Err(illegal(None));
        }
        if dims.iter().any(|&d| d < 0) {
            return Err(throw_new("java/lang/NegativeArraySizeException"));
        }
        let k = dims.iter().fold(klass_of_mirror(a.r(0)), |k, _| array_class_of(k));
        Ok(crate::rt::multi_array(k, &dims)?.v())
    }),
    // reflection
    ("sun/reflect/Reflection.getCallerClass()Ljava/lang/Class;", |_, _| nth_caller(2, 1)),
    // The deprecated getCallerClass(depth): 0 is Reflection itself.
    ("sun/reflect/Reflection.getCallerClass(I)Ljava/lang/Class;", |_, a| if a.i(0) < 0 { Ok(0) } else { nth_caller(a.i(0) as usize, 1) }),
    ("sun/reflect/Reflection.getClassAccessFlags(Ljava/lang/Class;)I", |_, a| Ok(this_class(a).flags.0 as u64)),
    ("java/lang/SecurityManager.getClassContext()[Ljava/lang/Class;", |t, _| {
        let mut v = vec![];
        let mut first = true;
        stack::trace(t, |m, _| {
            if !first && !security_ignores(m) {
                v.push(m.klass);
            }
            first = false;
            true
        });
        Ok(class_array(&v)?.v())
    }),
    ("sun/reflect/NativeConstructorAccessorImpl.newInstance0(Ljava/lang/reflect/Constructor;[Ljava/lang/Object;)Ljava/lang/Object;", constructor_new_instance),
    ("sun/reflect/NativeMethodAccessorImpl.invoke0(Ljava/lang/reflect/Method;Ljava/lang/Object;[Ljava/lang/Object;)Ljava/lang/Object;", method_invoke),
    // No MethodParameters or type annotations are kept: Java falls back to
    // made-up parameter names and no annotations.
    ("java/lang/reflect/Executable.getParameters0()[Ljava/lang/reflect/Parameter;", ZERO),
    ("java/lang/reflect/Executable.getTypeAnnotationBytes0()[B", ZERO),
    ("java/lang/reflect/Field.getTypeAnnotationBytes0()[B", ZERO),
    ("java/lang/reflect/Proxy.defineClass0(Ljava/lang/ClassLoader;Ljava/lang/String;[BII)Ljava/lang/Class;", |_, a| define_class(a.r(0), a.r(1), a.r(2), a.i(3), a.i(4), Ref::NULL)),
    // security: nothing is restricted
    ("java/security/AccessController.doPrivileged(Ljava/security/PrivilegedAction;)Ljava/lang/Object;", do_privileged),
    ("java/security/AccessController.doPrivileged(Ljava/security/PrivilegedAction;Ljava/security/AccessControlContext;)Ljava/lang/Object;", do_privileged),
    ("java/security/AccessController.doPrivileged(Ljava/security/PrivilegedExceptionAction;)Ljava/lang/Object;", do_privileged),
    ("java/security/AccessController.doPrivileged(Ljava/security/PrivilegedExceptionAction;Ljava/security/AccessControlContext;)Ljava/lang/Object;", do_privileged),
    ("java/security/AccessController.getStackAccessControlContext()Ljava/security/AccessControlContext;", ZERO),
    ("java/security/AccessController.getInheritedAccessControlContext()Ljava/security/AccessControlContext;", ZERO),
    // sun.misc and others
    ("sun/misc/VM.initialize()V", NOOP),
    ("sun/misc/VM.latestUserDefinedLoader0()Ljava/lang/ClassLoader;", |t, _| {
        let mut id = 0;
        stack::trace(t, |m, _| {
            id = m.klass.loader;
            id == 0
        });
        Ok(vm().loaders[id as usize].v())
    }),
    ("java/util/concurrent/atomic/AtomicLong.VMSupportsCS8()Z", ONE),
    ("sun/misc/GC.maxObjectInspectionAge()J", ZERO),
    ("java/nio/Bits.copySwapMemory0(Ljava/lang/Object;JLjava/lang/Object;JJJ)V", |_, a| {
        let (src, dst) = (unsafe_addr(a.r(0), a.l(1)), unsafe_addr(a.r(2), a.l(3)));
        let (bytes, size) = (a.l(4) as usize, a.l(5) as usize);
        for i in (0..bytes / size.max(1)).map(|i| i * size) {
            unsafe {
                let mut tmp = [0u8; 8];
                std::ptr::copy(src.add(i), tmp.as_mut_ptr(), size);
                tmp[..size].reverse();
                std::ptr::copy(tmp.as_ptr(), dst.add(i), size);
            }
        }
        Ok(0)
    }),
    ("java/io/Console.istty()Z", |_, _| {
        use std::io::IsTerminal;
        Ok((std::io::stdin().is_terminal() && std::io::stdout().is_terminal()).v())
    }),
    ("java/io/Console.encoding()Ljava/lang/String;", ZERO),
    ("java/io/Console.echo(Z)Z", |_, a| unsafe {
        let mut tio: libc::termios = std::mem::zeroed();
        if libc::tcgetattr(0, &mut tio) != 0 {
            return Ok(1);
        }
        let was = tio.c_lflag & libc::ECHO != 0;
        if a.z(0) { tio.c_lflag |= libc::ECHO } else { tio.c_lflag &= !libc::ECHO }
        libc::tcsetattr(0, libc::TCSANOW, &tio);
        Ok(was.v())
    }),
];

// ------------------------------------------------------------- helpers

fn this_class(a: Args) -> K {
    klass_of_mirror(a.r(0))
}
fn illegal(msg: Option<&str>) -> Throw {
    throw_opt("java/lang/IllegalArgumentException", msg)
}
fn class_array(ks: &[K]) -> R<Ref> {
    let r = new_array(boot_class(b"[Ljava/lang/Class;")?, ks.len() as i32)?;
    for (i, &k) in ks.iter().enumerate() {
        r.set_elem(i, mirror(k)?);
    }
    Ok(r)
}
pub fn string_array<S: AsRef<[u8]>>(v: &[S]) -> R<Ref> {
    let r = new_array(boot_class(b"[Ljava/lang/String;")?, v.len() as i32)?;
    for (i, s) in v.iter().enumerate() {
        r.set_elem(i, new_string(s.as_ref())?);
    }
    Ok(r)
}
/// pow with Java's (C's older) treatment of NaN exponents.
fn pow(a: f64, b: f64) -> f64 {
    if b.is_nan() || (a.abs() == 1.0 && b.is_infinite()) { f64::NAN } else { a.powf(b) }
}

// ------------------------------------------------------------- Object, System

fn object_clone(_: T, a: Args) -> R<u64> {
    let k = a.r(0).klass();
    if k.shape != Shape::Array && !is_assignable(k, load_or_throw(vm().n.cloneable)?) {
        return Err(throw("java/lang/CloneNotSupportedException", &dotted(k)));
    }
    Ok(clone_object(a.r(0))?.v())
}

pub fn arraycopy(_: T, a: Args) -> R<u64> {
    let (src, sp, dst, dp, n) = (a.r(0), a.i(1), a.r(2), a.i(3), a.i(4));
    if src.is_null() || dst.is_null() {
        return Err(npe());
    }
    let (sk, dk) = (src.klass(), dst.klass());
    if sk.shape != Shape::Array || dk.shape != Shape::Array {
        return Err(throw("java/lang/ArrayStoreException", "arraycopy: not an array"));
    }
    if sk.elem != dk.elem {
        return Err(throw("java/lang/ArrayStoreException", "arraycopy: type mismatch"));
    }
    if sp < 0 || dp < 0 || n < 0 || sp as i64 + n as i64 > src.len() as i64 || dp as i64 + n as i64 > dst.len() as i64 {
        return Err(throw("java/lang/ArrayIndexOutOfBoundsException", "arraycopy: last source index out of bounds"));
    }
    let (sp, dp, n) = (sp as usize, dp as usize, n as usize);
    if sk != dk && sk.elem == Kind::Ref && !is_assignable(sk, dk) {
        for i in 0..n {
            let v = src.elem(sp + i);
            if !v.is_null() && !is_assignable(v.klass(), dk.component) {
                return Err(throw("java/lang/ArrayStoreException", "arraycopy: element type mismatch"));
            }
            dst.set_elem(dp + i, v);
        }
        return Ok(0);
    }
    let size = sk.elem.bytes() as usize;
    unsafe { std::ptr::copy(src.data_ptr().add(sp * size), dst.data_ptr().add(dp * size), n * size) };
    if sk.elem == Kind::Ref && n > 0 {
        heap::barrier_all(dst);
    }
    Ok(0)
}

fn init_properties(_: T, a: Args) -> R<u64> {
    let cwd = std::env::current_dir().map_or("/".into(), |d| d.to_string_lossy().into_owned());
    let v = vm();
    let own: &[(&str, &str)] = &[
        ("java.version", "1.8.0"),
        ("java.vendor", "jvm8"),
        ("java.vendor.url", "https://github.com/echoptic/jvm"),
        ("java.home", &v.java_home),
        ("java.class.version", "52.0"),
        ("java.class.path", &v.main_class_path),
        ("sun.boot.class.path", &v.boot_class_path),
        ("java.ext.dirs", &v.ext_dirs),
        ("java.library.path", ""),
        ("java.vm.name", "jvm8"),
        ("java.vm.version", env!("CARGO_PKG_VERSION")),
        ("java.vm.vendor", "jvm8"),
        ("java.vm.specification.version", "1.8"),
        ("java.specification.version", "1.8"),
        ("java.runtime.version", "1.8.0"),
        ("java.runtime.name", "jvm8"),
        ("java.io.tmpdir", "/tmp"),
        ("os.name", "Linux"),
        ("os.arch", if cfg!(target_arch = "aarch64") { "aarch64" } else { "amd64" }),
        ("os.version", ""),
        ("file.separator", "/"),
        ("path.separator", ":"),
        ("line.separator", "\n"),
        ("file.encoding", "UTF-8"),
        ("sun.jnu.encoding", "UTF-8"),
        ("sun.stdout.encoding", "UTF-8"),
        ("sun.stderr.encoding", "UTF-8"),
        ("user.dir", &cwd),
        ("user.home", "/"),
        ("user.name", "java"),
        ("user.language", "en"),
        ("sun.arch.data.model", "64"),
        ("sun.cpu.endian", "little"),
        // No libunpack: Pack200 uses its pure Java unpacker.
        ("com.sun.java.util.jar.pack.disable.native", "true"),
    ];
    let user = v.user_props.iter().map(|(k, v)| (k.as_str(), v.as_str()));
    for (k, v) in own.iter().copied().chain(user) {
        let (k, v) = (new_string(k.as_bytes())?, new_string(v.as_bytes())?);
        call_virtual(a.r(0), b"setProperty", b"(Ljava/lang/String;Ljava/lang/String;)Ljava/lang/Object;", &[a.raw(0), k.v(), v.v()])?;
    }
    Ok(a.raw(0))
}

fn set_system(name: &[u8], desc: &[u8], a: Args) -> R<u64> {
    let k = boot_class(b"java/lang/System")?;
    let f = find_field(k, intern(name), intern(desc)).unwrap();
    unsafe { *f.slot() = a.raw(0) };
    Ok(0)
}

// ------------------------------------------------------------- class loading

fn internal_name(s: Ref) -> Vec<u8> {
    let mut n = utf8(s, true);
    for c in n.iter_mut().filter(|c| **c == b'.') {
        *c = b'/';
    }
    n
}
fn find_bootstrap_class(_: T, a: Args) -> R<u64> {
    match load_class(intern(&internal_name(a.r(1)))) {
        Ok(k) => Ok(mirror(k)?.v()),
        Err(LoadErr::Throw) => Err(Throw),
        Err(_) => Ok(0),
    }
}
fn find_loaded_class(_: T, a: Args) -> R<u64> {
    match find_loaded(loader_id(a.r(0)), intern(&internal_name(a.r(1)))) {
        Some(k) => Ok(mirror(k)?.v()),
        None => Ok(0),
    }
}
fn define_class(loader: Ref, name: Ref, b: Ref, off: i32, len: i32, pd: Ref) -> R<u64> {
    if b.is_null() {
        return Err(npe());
    }
    if off < 0 || len < 0 || off as i64 + len as i64 > b.len() as i64 {
        return Err(throw_new("java/lang/ArrayIndexOutOfBoundsException"));
    }
    define_from(loader, name, &b.data::<u8>()[off as usize..][..len as usize], pd)
}
/// The bytes are parsed before anything can move them.
fn define_from(loader: Ref, name: Ref, bytes: &[u8], pd: Ref) -> R<u64> {
    let name = if name.is_null() { None } else { Some(internal_name(name)) };
    Ok(mirror(define_class_from(loader_id(loader), bytes, name.as_deref(), pd)?)?.v())
}
/// From a direct buffer.
fn define_class2(_: T, a: Args) -> R<u64> {
    if a.r(2).is_null() {
        return Err(npe());
    }
    let addr: u64 = a.r(2).get(offset!(b"java/nio/Buffer", b"address", b"J"));
    if addr == 0 {
        return Err(throw("java/lang/UnsupportedOperationException", "defineClass from a heap ByteBuffer"));
    }
    let bytes = unsafe { std::slice::from_raw_parts((addr as usize + a.i(3) as usize) as *const u8, a.i(4) as usize) };
    define_from(a.r(0), a.r(1), bytes, a.r(5))
}

/// No -ea or -da: every directive list is empty.
fn retrieve_directives(_: T, _: Args) -> R<u64> {
    let k = boot_class(b"java/lang/AssertionStatusDirectives")?;
    init_class(k)?;
    let r = new_object(k)?;
    for f in [b"classes" as &[u8], b"packages"] {
        r.set_ref(field_offset(k, f, b"[Ljava/lang/String;"), string_array::<&str>(&[])?);
    }
    for f in [b"classEnabled" as &[u8], b"packageEnabled"] {
        r.set_ref(field_offset(k, f, b"[Z"), new_prim_array(Kind::Boolean, 0)?);
    }
    Ok(r.v())
}

/// The boot class path entry a package's classes came from, or null if none
/// was loaded.
fn system_package(_: T, a: Args) -> R<u64> {
    let pkg = utf8(a.r(0), true);
    let name = pkg.strip_suffix(b"/").unwrap_or(&pkg);
    match vm().strings.find(name) {
        Some(s) if vm().boot_packages.contains(&s) => Ok(new_string(vm().boot_class_path.split(':').next().unwrap().as_bytes())?.v()),
        _ => Ok(0),
    }
}
fn system_packages(_: T, _: Args) -> R<u64> {
    let v: Vec<Vec<u8>> = vm().boot_packages.iter().map(|p| [p.get(), b"/"].concat()).collect();
    Ok(string_array(&v)?.v())
}

// ------------------------------------------------------------- Class

fn primitive_mirror(_: T, a: Args) -> R<u64> {
    let name = utf8(a.r(0), false);
    let all = [Kind::Boolean, Kind::Byte, Kind::Char, Kind::Short, Kind::Int, Kind::Float, Kind::Long, Kind::Double, Kind::Void];
    match all.into_iter().find(|k| k.primitive_name() == name) {
        Some(k) => Ok(mirror(primitive_class(k))?.v()),
        None => Err(illegal(Some(&Show(&name).to_string()))),
    }
}
fn class_modifiers(_: T, a: Args) -> R<u64> {
    let k = this_class(a);
    // Nested classes have theirs in the InnerClasses attribute.
    let f = match &k.nesting {
        Some(n) if n.inner_flags != 0 => n.inner_flags,
        _ => k.flags.0,
    };
    Ok(f as u64 & !0x20)
}
/// forName0(name, initialize, loader, caller)
fn for_name(_: T, a: Args) -> R<u64> {
    if a.r(0).is_null() {
        return Err(npe());
    }
    let name = internal_name(a.r(0));
    let not_found = |n: &[u8]| throw("java/lang/ClassNotFoundException", &Show(n).to_string().replace('/', "."));
    if name.is_empty() || (name[0] != b'[' && name.contains(&b';')) {
        return Err(not_found(&utf8(a.r(0), true)));
    }
    let loader = loader_id(a.r(2));
    let k = if loader == 0 {
        load_class(intern(&name)).map_err(|e| match e {
            LoadErr::Throw => Throw,
            LoadErr::Format => throw("java/lang/ClassFormatError", &Show(&name).to_string()),
            _ => not_found(&name),
        })?
    } else {
        load_class_from(loader, intern(&name), false)?
    };
    if a.z(1) {
        init_class(k)?;
    }
    Ok(mirror(k)?.v())
}
/// [enclosing class, method name, method descriptor] or null.
fn enclosing_method(_: T, a: Args) -> R<u64> {
    let k = this_class(a);
    let Some(n) = &k.get().nesting else { return Ok(0) };
    if n.enclosing_class == Str::NONE {
        return Ok(0);
    }
    let c = load_class_from(k.loader, n.enclosing_class, true)?;
    let r = new_array(boot_class(b"[Ljava/lang/Object;")?, 3)?;
    r.set_elem(0, mirror(c)?);
    if n.enclosing_method_name != Str::NONE {
        r.set_elem(1, interned(n.enclosing_method_name.get())?);
        r.set_elem(2, interned(n.enclosing_method_desc.get())?);
    }
    Ok(r.v())
}
fn declared_classes(_: T, a: Args) -> R<u64> {
    let k = this_class(a);
    let mut v = vec![];
    if let Some(n) = &k.get().nesting {
        for &m in &n.members {
            v.push(load_class_from(k.loader, m, true)?);
        }
    }
    Ok(class_array(&v)?.v())
}

type ExtraBox = Option<crate::arena::MetaBox<Extra>>;

/// A byte[] copy of an attribute's body, or null.
fn attribute(e: &ExtraBox, f: impl Fn(&Extra) -> &[u8]) -> R<Ref> {
    match e.as_ref().map(|e| f(e)) {
        Some(b) if !b.is_empty() => new_byte_array(b),
        _ => Ok(Ref::NULL),
    }
}
fn signature(e: &ExtraBox) -> R<Ref> {
    match e.as_ref().and_then(|e| e.signature) {
        Some(s) => interned(s.get()),
        None => Ok(Ref::NULL),
    }
}
fn pool_entry(a: Args, want: &[u8]) -> R<(K, u16)> {
    let (k, i) = (klass_of_mirror(a.r(1)), a.i(2));
    if i <= 0 || i >= k.cp.len as i32 {
        return Err(illegal(Some("Constant pool index out of bounds")));
    }
    if !want.contains(&k.cp.tag(i as u16)) {
        return Err(illegal(Some("Wrong type at constant pool index")));
    }
    Ok((k, i as u16))
}

/// The `slot` of a java.lang.reflect object is its Field's or Method's
/// address.
fn declared_fields(_: T, a: Args) -> R<u64> {
    let k = this_class(a);
    let c = boot_class(b"java/lang/reflect/Field")?;
    init_class(c)?;
    let ctor = declared(c, b"<init>", b"(Ljava/lang/Class;Ljava/lang/String;Ljava/lang/Class;IILjava/lang/String;[B)V")?;
    let fields: Vec<&Field> = k.get().fields.iter().filter(|f| !a.z(1) || f.flags.is_public()).collect();
    let out = handle(new_array(array_class_of(c), fields.len() as i32)?);
    for (i, f) in fields.into_iter().enumerate() {
        let ty = class_for_desc(k.loader, f.desc.get())?;
        let x = handle(new_object(c)?);
        out.get().set_elem(i, x.get());
        let args = [
            x.get().v(),
            mirror(k)?.v(),
            interned(f.name.get())?.v(),
            mirror(ty)?.v(),
            (f.flags.0 as i32).v(),
            f as *const Field as u64,
            signature(&f.extra)?.v(),
            attribute(&f.extra, |e| &e.annotations)?.v(),
        ];
        call(ctor, &args)?;
    }
    Ok(out.get().v())
}

fn declared_methods(a: Args, ctors: bool) -> R<u64> {
    let k = this_class(a);
    let c = boot_class(if ctors { b"java/lang/reflect/Constructor" } else { b"java/lang/reflect/Method" })?;
    init_class(c)?;
    let ctor = declared(
        c,
        b"<init>",
        if ctors {
            b"(Ljava/lang/Class;[Ljava/lang/Class;[Ljava/lang/Class;IILjava/lang/String;[B[B)V"
        } else {
            b"(Ljava/lang/Class;Ljava/lang/String;[Ljava/lang/Class;Ljava/lang/Class;[Ljava/lang/Class;IILjava/lang/String;[B[B[B)V"
        },
    )?;
    let n = &vm().n;
    let methods: Vec<&Method> = k.get().methods.iter().filter(|m| (m.name == n.init) == ctors && m.name != n.clinit && (!a.z(1) || m.flags.is_public())).collect();
    let out = handle(new_array(array_class_of(c), methods.len() as i32)?);
    for (i, m) in methods.into_iter().enumerate() {
        // Everything that can run class loaders first.
        let desc = m.desc.get();
        let types = params(desc).map(|p| class_for_desc(k.loader, p)).collect::<R<Vec<K>>>()?;
        let ret = class_for_desc(k.loader, ret_desc(desc))?;
        let mut thrown = vec![];
        for &e in m.extra.iter().flat_map(|e| e.exceptions.iter()) {
            thrown.push(resolve_class(k, e)?);
        }
        let x = new_object(c)?;
        out.get().set_elem(i, x);
        let mut args = vec![x.v(), mirror(k)?.v()];
        if !ctors {
            args.push(interned(m.name.get())?.v());
        }
        args.push(class_array(&types)?.v());
        if !ctors {
            args.push(mirror(ret)?.v());
        }
        args.extend([class_array(&thrown)?.v(), (m.flags.0 as i32).v(), m as *const Method as u64, signature(&m.extra)?.v()]);
        args.push(attribute(&m.extra, |e| &e.annotations)?.v());
        args.push(attribute(&m.extra, |e| &e.param_annotations)?.v());
        if !ctors {
            args.push(attribute(&m.extra, |e| &e.annotation_default)?.v());
        }
        call(ctor, &args)?;
    }
    Ok(out.get().v())
}

/// The Method of a java.lang.reflect.Method or Constructor.
pub fn reflected_method(r: Ref) -> R<M> {
    let off = if r.klass().name.is(b"java/lang/reflect/Constructor") {
        offset!(b"java/lang/reflect/Constructor", b"slot", b"I")
    } else {
        offset!(b"java/lang/reflect/Method", b"slot", b"I")
    };
    Ok(P::from_raw(r.get(off)))
}
pub fn reflected_field(r: Ref) -> R<F> {
    Ok(P::from_raw(r.get(offset!(b"java/lang/reflect/Field", b"slot", b"I"))))
}

// ------------------------------------------------------------- reflective calls

/// The primitive `kind` in wrapper `v`, as an argument slot.
fn unbox_value(kind: Kind, v: Ref) -> R<u64> {
    if kind == Kind::Ref {
        return Ok(v.v());
    }
    if v.is_null() {
        return Err(npe());
    }
    let Some(f) = find_field(v.klass(), vm().n.value, intern(&[kind.desc_char()])) else {
        return Err(illegal(Some("argument type mismatch")));
    };
    Ok(match kind {
        Kind::Boolean | Kind::Byte => (v.get::<i8>(f.offset) as i32).v(),
        Kind::Char => v.get::<u16>(f.offset) as u64,
        Kind::Short => (v.get::<i16>(f.offset) as i32).v(),
        Kind::Int | Kind::Float => v.get::<u32>(f.offset) as u64,
        _ => v.get::<u64>(f.offset),
    })
}
/// Unbox by the wrapper's own type.
fn unbox_any(v: Ref) -> R<(Kind, u64)> {
    let k = match v.klass().name.get() {
        b"java/lang/Boolean" => Kind::Boolean,
        b"java/lang/Byte" => Kind::Byte,
        b"java/lang/Character" => Kind::Char,
        b"java/lang/Short" => Kind::Short,
        b"java/lang/Integer" => Kind::Int,
        b"java/lang/Long" => Kind::Long,
        b"java/lang/Float" => Kind::Float,
        b"java/lang/Double" => Kind::Double,
        _ => return Err(illegal(Some("argument type mismatch"))),
    };
    Ok((k, unbox_value(k, v)?))
}
pub fn box_value(kind: Kind, bits: u64) -> R<Ref> {
    let (class, desc): (&[u8], &[u8]) = match kind {
        Kind::Ref => return Ok(Ref(bits as u32)),
        Kind::Void => return Ok(Ref::NULL),
        Kind::Boolean => (b"java/lang/Boolean", b"(Z)Ljava/lang/Boolean;"),
        Kind::Byte => (b"java/lang/Byte", b"(B)Ljava/lang/Byte;"),
        Kind::Char => (b"java/lang/Character", b"(C)Ljava/lang/Character;"),
        Kind::Short => (b"java/lang/Short", b"(S)Ljava/lang/Short;"),
        Kind::Int => (b"java/lang/Integer", b"(I)Ljava/lang/Integer;"),
        Kind::Float => (b"java/lang/Float", b"(F)Ljava/lang/Float;"),
        Kind::Long => (b"java/lang/Long", b"(J)Ljava/lang/Long;"),
        Kind::Double => (b"java/lang/Double", b"(D)Ljava/lang/Double;"),
    };
    Ok(Ref(call_static(class, b"valueOf", desc, &[bits])? as u32))
}
/// Object[] arguments as slots, primitives unboxed.
fn unbox_args(m: M, boxed: Ref, out: &mut Vec<u64>) -> R<()> {
    for (i, k) in param_kinds(m.desc.get()).enumerate() {
        out.push(unbox_value(k, if boxed.is_null() { Ref::NULL } else { boxed.elem(i) })?);
    }
    Ok(())
}
/// Replace the pending exception by an InvocationTargetException for it.
fn wrap_thrown() -> Throw {
    let wrap = || -> R<()> {
        let e = handle(cur().exception);
        cur().exception = Ref::NULL;
        let k = boot_class(b"java/lang/reflect/InvocationTargetException")?;
        init_class(k)?;
        let x = handle(new_object(k)?);
        call(declared(k, b"<init>", b"(Ljava/lang/Throwable;)V")?, &[x.get().v(), e.get().v()])?;
        cur().exception = x.get();
        Ok(())
    };
    let _ = wrap();
    Throw
}
fn constructor_new_instance(_: T, a: Args) -> R<u64> {
    let m = reflected_method(a.r(0))?;
    init_class(m.klass)?;
    let x = handle(new_object(m.klass)?);
    let mut args = vec![x.get().v()];
    unbox_args(m, a.r(1), &mut args)?;
    call(m, &args).map_err(|_| wrap_thrown())?;
    Ok(x.get().v())
}
fn method_invoke(_: T, a: Args) -> R<u64> {
    let mut m = reflected_method(a.r(0))?;
    let mut args = vec![];
    if m.is_static() {
        init_class(m.klass)?;
    } else {
        if a.r(1).is_null() {
            return Err(npe());
        }
        m = select(a.r(1).klass(), m);
        args.push(a.raw(1));
    }
    unbox_args(m, a.r(2), &mut args)?;
    let r = call(m, &args).map_err(|_| wrap_thrown())?;
    Ok(box_value(m.ret, r)?.v())
}
fn do_privileged(_: T, a: Args) -> R<u64> {
    call_virtual(a.r(0), b"run", b"()Ljava/lang/Object;", &[a.raw(0)])
}

/// Frames that caller-sensitive lookups look through (HotSpot's
/// `is_ignored_by_security_stack_walk`): Method.invoke, reflection
/// accessors and method handle internals.
fn security_ignores(m: M) -> bool {
    if m.hidden {
        return true;
    }
    let c = m.klass.name.get();
    if c == b"java/lang/reflect/Method" {
        return m.name.is(b"invoke");
    }
    c.starts_with(b"sun/reflect/") && find_loaded(0, intern(b"sun/reflect/MethodAccessorImpl")).is_some_and(|k| is_subclass(m.klass, k))
}
/// The class of the frame `n` out from the innermost, not counting ignored
/// frames past the first `keep`.
fn nth_caller(n: usize, keep: usize) -> R<u64> {
    let mut depth = 0;
    let mut found = None;
    stack::trace(cur(), |m, _| {
        if depth >= keep && security_ignores(m) {
            return true;
        }
        if depth == n {
            found = Some(m.klass);
            return false;
        }
        depth += 1;
        true
    });
    match found {
        Some(k) => Ok(mirror(k)?.v()),
        None => Ok(0),
    }
}

// ------------------------------------------------------------- Throwable

/// The innermost frames only, as HotSpot's MaxJavaStackTraceDepth.
const MAX_TRACE: usize = 1024;

/// The trace is an int[] of (Method, bytecode index) pairs.
fn fill_in_stack_trace(t: T, a: Args) -> R<u64> {
    let class = a.r(0).klass();
    let mut v: Vec<u32> = vec![];
    let mut skipping = true;
    stack::trace(t, |m, pc| {
        // Not this native, nor the exception's constructors.
        if skipping && (m.name.is(b"fillInStackTrace") || m.name == vm().n.init && is_subclass(class, m.klass)) {
            return true;
        }
        skipping = false;
        if !m.hidden {
            v.extend([m.0, pc]);
        }
        v.len() < 2 * MAX_TRACE
    });
    let r = new_prim_array(Kind::Int, v.len())?;
    r.data::<u32>().copy_from_slice(&v);
    a.r(0).set_ref(vm().wk.throwable_backtrace, r);
    Ok(a.raw(0))
}
fn stack_trace_element(m: M, pc: u32) -> R<Ref> {
    let c = boot_class(b"java/lang/StackTraceElement")?;
    init_class(c)?;
    let x = handle(new_object(c)?);
    let file = m.klass.source_file;
    let file = if file == Str::NONE { Ref::NULL } else { interned(file.get())? };
    let line = if m.flags.is_native() { -2 } else { m.line(pc) };
    let class = new_string(dotted(m.klass).as_bytes())?;
    let ctor = declared(c, b"<init>", b"(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;I)V")?;
    call(ctor, &[x.get().v(), class.v(), interned(m.name.get())?.v(), file.v(), line.v()])?;
    Ok(x.get())
}
pub fn stack_trace_elements(frames: &[(M, u32)]) -> R<Ref> {
    let r = handle(new_array(boot_class(b"[Ljava/lang/StackTraceElement;")?, frames.len() as i32)?);
    for (i, &(m, pc)) in frames.iter().enumerate() {
        let e = stack_trace_element(m, pc)?;
        r.get().set_elem(i, e);
    }
    Ok(r.get())
}

// ------------------------------------------------------------- reflect.Array

fn array_access(a: Args) -> R<(Ref, usize, Kind)> {
    let r = a.r(0);
    if r.is_null() {
        return Err(npe());
    }
    let k = r.klass();
    if k.shape != Shape::Array {
        return Err(illegal(Some("Argument is not an array")));
    }
    let i = a.i(1);
    if i < 0 || i as usize >= r.len() {
        return Err(throw("java/lang/ArrayIndexOutOfBoundsException", &i.to_string()));
    }
    Ok((r, i as usize, k.elem))
}
fn load_elem(r: Ref, i: usize, k: Kind) -> u64 {
    match k {
        Kind::Boolean => r.data::<u8>()[i] as u64,
        Kind::Byte => (r.data::<i8>()[i] as i32).v(),
        Kind::Char => r.data::<u16>()[i] as u64,
        Kind::Short => (r.data::<i16>()[i] as i32).v(),
        Kind::Long | Kind::Double => r.wide(i),
        _ => r.data::<u32>()[i] as u64,
    }
}
/// Java's widening primitive conversions (JLS 5.1.2), identity included.
fn widen(from: Kind, to: Kind, v: u64) -> Option<u64> {
    use Kind::*;
    let int = v as i32;
    let long = if from == Long { v as i64 } else { int as i64 };
    Some(match (from, to) {
        _ if from == to => v,
        (Byte, Short) | (Byte | Short | Char, Int) => v,
        (Byte | Short | Char | Int, Long) => long as u64,
        (Byte | Short | Char | Int | Long, Float) => (long as f32).v(),
        (Byte | Short | Char | Int | Long, Double) => (long as f64).v(),
        (Float, Double) => (f32::from_bits(v as u32) as f64).v(),
        _ => return None,
    })
}
fn array_get(a: Args, to: Kind) -> R<u64> {
    let (r, i, k) = array_access(a)?;
    if k == Kind::Ref {
        return Err(illegal(Some("Argument is not an array of primitive type")));
    }
    widen(k, to, load_elem(r, i, k)).ok_or_else(|| illegal(Some("argument type mismatch")))
}
fn store_prim(r: Ref, i: usize, k: Kind, from: Kind, v: u64) -> R<u64> {
    let v = if k == Kind::Ref { None } else { widen(from, k, v) };
    let v = v.ok_or_else(|| illegal(Some("argument type mismatch")))?;
    match k.bytes() {
        1 => r.data::<u8>()[i] = v as u8,
        2 => r.data::<u16>()[i] = v as u16,
        4 => r.data::<u32>()[i] = v as u32,
        _ => r.set_wide(i, v),
    }
    Ok(0)
}
fn array_set(a: Args, from: Kind) -> R<u64> {
    let (r, i, k) = array_access(a)?;
    store_prim(r, i, k, from, a.raw(2))
}

// ------------------------------------------------------------- String, Arrays

fn string_hash(_: T, a: Args) -> R<u64> {
    let s = a.r(0);
    let mut h: i32 = s.get(vm().wk.string_hash);
    if h == 0 {
        h = string_chars(s).iter().fold(0i32, |h, &c| h.wrapping_mul(31).wrapping_add(c as i32));
        s.set(vm().wk.string_hash, h);
    }
    Ok(h.v())
}
fn string_equals(_: T, a: Args) -> R<u64> {
    let (x, y) = (a.r(0), a.r(1));
    // String is final: an equal object is exactly a String.
    Ok((x == y || !y.is_null() && Some(y.klass()) == vm().wk.string && string_chars(x) == string_chars(y)).v())
}
/// One allocation and one copy, with the exceptions of the Java code.
fn copy_of(src: Ref, kind: Kind, from: i32, len: i32) -> R<u64> {
    let out = new_array(prim_array_class(kind), len)?;
    if src.is_null() {
        return Err(npe());
    }
    let have = src.len() as i32;
    let n = have.wrapping_sub(from).min(len);
    if from < 0 || from > have || n < 0 {
        return Err(throw("java/lang/ArrayIndexOutOfBoundsException", "arraycopy: last source index out of bounds"));
    }
    let size = kind.bytes() as usize;
    unsafe { std::ptr::copy_nonoverlapping(src.data_ptr().add(from as usize * size), out.data_ptr(), n as usize * size) };
    Ok(out.v())
}
fn copy_of_range(a: Args, kind: Kind) -> R<u64> {
    let (from, to) = (a.i(1), a.i(2));
    let n = to.wrapping_sub(from);
    if n < 0 {
        return Err(illegal(Some(&format!("{from} > {to}"))));
    }
    copy_of(a.r(0), kind, from, n)
}

// ------------------------------------------------------------- Unsafe

/// In the offset of a static field: the rest is its slot's address.
pub const STATIC_OFFSET: u64 = 1 << 40;

const UNSAFE: &[Entry] = &[
    ("sun/misc/Unsafe.registerNatives()V", NOOP),
    ("sun/misc/Unsafe.arrayBaseOffset(Ljava/lang/Class;)I", |_, _| Ok(DATA as u64)),
    ("sun/misc/Unsafe.arrayIndexScale(Ljava/lang/Class;)I", |_, a| Ok(klass_of_mirror(a.r(1)).elem.bytes() as u64)),
    ("sun/misc/Unsafe.addressSize()I", |_, _| Ok(8)),
    ("sun/misc/Unsafe.pageSize()I", |_, _| Ok(unsafe { libc::sysconf(libc::_SC_PAGESIZE) } as u64)),
    ("sun/misc/Unsafe.objectFieldOffset(Ljava/lang/reflect/Field;)J", |_, a| Ok(reflected_field(a.r(1))?.offset as u64)),
    ("sun/misc/Unsafe.staticFieldOffset(Ljava/lang/reflect/Field;)J", |_, a| Ok(STATIC_OFFSET | reflected_field(a.r(1))?.offset as u64)),
    ("sun/misc/Unsafe.staticFieldBase(Ljava/lang/reflect/Field;)Ljava/lang/Object;", |_, a| Ok(mirror(reflected_field(a.r(1))?.klass)?.v())),
    ("sun/misc/Unsafe.compareAndSwapInt(Ljava/lang/Object;JII)Z", |_, a| Ok(cas(unsafe_addr(a.r(1), a.l(2)) as *mut u32, a.raw(3) as u32, a.raw(4) as u32))),
    ("sun/misc/Unsafe.compareAndSwapLong(Ljava/lang/Object;JJJ)Z", |_, a| Ok(cas(unsafe_addr(a.r(1), a.l(2)) as *mut u64, a.raw(3), a.raw(4)))),
    ("sun/misc/Unsafe.compareAndSwapObject(Ljava/lang/Object;JLjava/lang/Object;Ljava/lang/Object;)Z", |_, a| {
        let r = cas(unsafe_addr(a.r(1), a.l(2)) as *mut u32, a.raw(3) as u32, a.raw(4) as u32);
        if r != 0 {
            unsafe_barrier(a.r(1), a.l(2), a.r(4));
        }
        Ok(r)
    }),
    ("sun/misc/Unsafe.ensureClassInitialized(Ljava/lang/Class;)V", |_, a| init_class(klass_of_mirror(a.r(1))).map(|_| 0)),
    ("sun/misc/Unsafe.shouldBeInitialized(Ljava/lang/Class;)Z", |_, a| Ok((klass_of_mirror(a.r(1)).state != State::Initialized).v())),
    ("sun/misc/Unsafe.allocateInstance(Ljava/lang/Class;)Ljava/lang/Object;", |_, a| {
        let k = klass_of_mirror(a.r(1));
        init_class(k)?;
        Ok(new_object(k)?.v())
    }),
    ("sun/misc/Unsafe.allocateMemory(J)J", |_, a| match a.l(1) {
        0 => Ok(0),
        n => allocated(n, unsafe { libc::malloc(n as usize) }),
    }),
    ("sun/misc/Unsafe.reallocateMemory(JJ)J", |_, a| match a.l(2) {
        0 => {
            unsafe { libc::free(a.l(1) as *mut _) };
            Ok(0)
        }
        n => allocated(n, unsafe { libc::realloc(a.l(1) as *mut _, n as usize) }),
    }),
    ("sun/misc/Unsafe.freeMemory(J)V", |_, a| {
        unsafe { libc::free(a.l(1) as *mut _) };
        Ok(0)
    }),
    ("sun/misc/Unsafe.setMemory(Ljava/lang/Object;JJB)V", |_, a| {
        unsafe { std::ptr::write_bytes(unsafe_addr(a.r(1), a.l(2)), a.raw(4) as u8, a.l(3) as usize) };
        Ok(0)
    }),
    ("sun/misc/Unsafe.copyMemory(Ljava/lang/Object;JLjava/lang/Object;JJ)V", |_, a| {
        unsafe { std::ptr::copy(unsafe_addr(a.r(1), a.l(2)), unsafe_addr(a.r(3), a.l(4)), a.l(5) as usize) };
        Ok(0)
    }),
    ("sun/misc/Unsafe.defineClass(Ljava/lang/String;[BIILjava/lang/ClassLoader;Ljava/security/ProtectionDomain;)Ljava/lang/Class;", |_, a| {
        define_class(a.r(5), a.r(1), a.r(2), a.i(3), a.i(4), a.r(6))
    }),
    ("sun/misc/Unsafe.throwException(Ljava/lang/Throwable;)V", |mut t, a| {
        t.exception = a.r(1);
        Err(Throw)
    }),
    ("sun/misc/Unsafe.getLoadAverage([DI)I", |_, _| Ok((-1).v())),
    ("sun/misc/Unsafe.loadFence()V", NOOP),
    ("sun/misc/Unsafe.storeFence()V", NOOP),
    ("sun/misc/Unsafe.fullFence()V", NOOP),
];

fn allocated(n: i64, p: *mut libc::c_void) -> R<u64> {
    if n < 0 {
        return Err(illegal(None));
    }
    if p.is_null() { Err(throw_new("java/lang/OutOfMemoryError")) } else { Ok(p as u64) }
}

/// The memory (base, offset) denotes: an object's, a static field, or raw.
fn unsafe_addr(base: Ref, off: i64) -> *mut u8 {
    let off = off as u64;
    if off & STATIC_OFFSET != 0 && !base.is_null() { (off & !STATIC_OFFSET) as *mut u8 } else { (base.0 as u64).wrapping_add(off) as *mut u8 }
}
/// Only heap objects need one.
fn unsafe_barrier(base: Ref, off: i64, v: Ref) {
    if !base.is_null() && off as u64 & STATIC_OFFSET == 0 {
        heap::barrier(base, v);
    }
}
fn cas<X: PartialEq + Copy>(p: *mut X, old: X, new: X) -> u64 {
    unsafe {
        if p.read_unaligned() != old {
            return 0;
        }
        p.write_unaligned(new);
    }
    1
}

trait Cell: Copy {
    fn slot(self) -> u64;
    fn from_slot(v: u64) -> Self;
}
macro_rules! cell {
    ($($t:ty: $w:ty),*) => { $(impl Cell for $t {
        fn slot(self) -> u64 { self as $w as u64 }
        fn from_slot(v: u64) -> $t { v as $t }
    })* };
}
cell!(u8: u32, i8: i32, u16: u32, i16: i32, u32: u32, u64: u64);

/// get/put{Int,Long,Object,...}{,Volatile} and putOrdered*, with (Object,
/// long) or (long) addresses.
fn unsafe_accessor(name: &[u8], desc: &[u8]) -> Option<NativeFn> {
    let with_obj = desc.starts_with(b"(Ljava/lang/Object;J");
    if !with_obj && !desc.starts_with(b"(J") {
        return None;
    }
    let (get, rest) = match name.split_at_checked(3)? {
        (b"get", r) => (true, r),
        (b"put", r) => (false, r.strip_prefix(b"Ordered").unwrap_or(r)),
        _ => return None,
    };
    let rest = rest.strip_suffix(b"Volatile").unwrap_or(rest);
    fn pick<X: Cell>(get: bool, obj: bool) -> NativeFn {
        match (get, obj) {
            (true, true) => |_, a| Ok(unsafe { (unsafe_addr(a.r(1), a.l(2)) as *mut X).read_unaligned() }.slot()),
            (true, false) => |_, a| Ok(unsafe { (a.l(1) as *mut X).read_unaligned() }.slot()),
            (false, true) => |_, a| {
                unsafe { (unsafe_addr(a.r(1), a.l(2)) as *mut X).write_unaligned(X::from_slot(a.raw(3))) };
                Ok(0)
            },
            (false, false) => |_, a| {
                unsafe { (a.l(1) as *mut X).write_unaligned(X::from_slot(a.raw(2))) };
                Ok(0)
            },
        }
    }
    Some(match rest {
        b"Boolean" => pick::<u8>(get, with_obj),
        b"Byte" => pick::<i8>(get, with_obj),
        b"Char" => pick::<u16>(get, with_obj),
        b"Short" => pick::<i16>(get, with_obj),
        b"Int" | b"Float" => pick::<u32>(get, with_obj),
        b"Long" | b"Double" | b"Address" => pick::<u64>(get, with_obj),
        b"Object" if get => pick::<u32>(true, true),
        b"Object" => |_, a| {
            unsafe { *(unsafe_addr(a.r(1), a.l(2)) as *mut Ref) = a.r(3) };
            unsafe_barrier(a.r(1), a.l(2), a.r(3));
            Ok(0)
        },
        _ => return None,
    })
}
