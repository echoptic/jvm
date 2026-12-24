//! Starting the VM: the boot sequence, running `main`, and shutdown.
use crate::threads;
use crate::types::*;
use crate::vm::*;
use std::path::{Path, PathBuf};

pub struct Config {
    pub vm: Options,
    pub class_path: String,
    /// `class_path` is the jar whose manifest names the main class.
    pub jar: bool,
    pub rt: Option<String>,
    pub verbose_gc: bool,
    pub verify_gc: bool,
    pub gc_threads: Option<usize>,
    pub verbose_class: bool,
    pub verbose_jit: bool,
    /// See `Jit::call_limit` and `loop_limit`.
    pub thresholds: Option<(u32, u32)>,
    pub inlining: bool,
    /// Compile on another thread, if there is a second processor.
    pub background: bool,
    pub props: Vec<(String, String)>,
}
impl Default for Config {
    fn default() -> Config {
        Config {
            vm: Options { max_heap: 256 << 20, initial_heap: 8 << 20, nursery: None, thread_stack: 8 << 20 },
            class_path: ".".into(),
            jar: false,
            rt: None,
            verbose_gc: false,
            verify_gc: false,
            gc_threads: None,
            verbose_class: false,
            verbose_jit: false,
            thresholds: None,
            inlining: true,
            background: true,
            props: vec![],
        }
    }
}

/// "64m", "1g"
fn size(s: &str) -> Option<usize> {
    let shift = match s.as_bytes().last()?.to_ascii_lowercase() {
        b'k' => 10,
        b'm' => 20,
        b'g' => 30,
        _ => 0,
    };
    let digits = if shift == 0 { s } else { &s[..s.len() - 1] };
    digits.parse::<usize>().ok()?.checked_shl(shift)
}

impl Config {
    /// Handle one JVM option. Err: what is wrong with it.
    pub fn apply(&mut self, opt: &str) -> Result<(), String> {
        let bad = || format!("bad option value: {opt}");
        if let Some(s) = opt.strip_prefix("-Xmx") {
            self.vm.max_heap = size(s).ok_or_else(bad)?;
        } else if let Some(s) = opt.strip_prefix("-Xms") {
            self.vm.initial_heap = size(s).ok_or_else(bad)?;
        } else if let Some(s) = opt.strip_prefix("-Xss") {
            self.vm.thread_stack = size(s).ok_or_else(bad)?.max(128 << 10) + threads::NATIVE_RESERVE;
        } else if let Some(s) = opt.strip_prefix("-Xmn") {
            self.vm.nursery = Some(size(s).ok_or_else(bad)?);
        } else if let Some(s) = opt.strip_prefix("-Xbootclasspath:") {
            self.rt = Some(s.into());
        } else if let Some(s) = opt.strip_prefix("-XX:ParallelGCThreads=") {
            self.gc_threads = Some(s.parse().ok().filter(|&n| n > 0).ok_or_else(bad)?);
        } else if let Some(s) = opt.strip_prefix("-XX:CompileThreshold=") {
            let n: u32 = s.parse().map_err(|_| bad())?;
            self.thresholds = Some((n, n.saturating_mul(10)));
        } else if let Some(kv) = opt.strip_prefix("-D") {
            let (k, v) = kv.split_once('=').unwrap_or((kv, ""));
            match k {
                "java.class.path" => self.class_path = v.into(),
                "sun.boot.class.path" => self.rt = Some(v.into()),
                _ => self.props.push((k.into(), v.into())),
            }
        } else {
            match opt {
                "-XX:-UseGenerationalGC" => self.vm.nursery = Some(0),
                "-XX:+UseGenerationalGC" => self.vm.nursery = None,
                "-XX:+VerifyBeforeGC" => self.verify_gc = true,
                "-verbose:gc" => self.verbose_gc = true,
                "-verbose:class" => self.verbose_class = true,
                "-verbose:jit" => self.verbose_jit = true,
                "-XX:+Inline" => self.inlining = true,
                "-XX:-Inline" => self.inlining = false,
                // HotSpot has both names.
                "-Xbatch" | "-XX:-BackgroundCompilation" => self.background = false,
                "-XX:+BackgroundCompilation" => self.background = true,
                "-Xint" => self.thresholds = Some((u32::MAX, u32::MAX)),
                "-Xcomp" => self.thresholds = Some((0, 0)),
                _ => return Err(format!("unknown option {opt}")),
            }
        }
        Ok(())
    }
}

/// A lone `.../lib/rt.jar` stands for the whole boot class path of its JRE.
fn boot_class_path(rt: &str) -> String {
    let p = Path::new(rt);
    if rt.contains(':') || p.file_name().is_none_or(|n| n != "rt.jar") {
        return rt.into();
    }
    let jars = ["resources.jar", "rt.jar", "sunrsasign.jar", "jsse.jar", "jce.jar", "charsets.jar", "jfr.jar"];
    let all = jars.iter().map(|n| p.with_file_name(n)).filter(|q| q == p || q.exists());
    all.map(|q| q.to_string_lossy().into_owned()).collect::<Vec<_>>().join(":")
}

/// Run the program: the process's exit status.
pub fn run(cfg: Config, main_class: &str, args: &[String], stack: usize) -> i32 {
    let rt = cfg.rt.clone().unwrap_or_else(|| {
        let exe = std::env::current_exe().unwrap_or_default();
        exe.ancestors().map(|d| d.join("jre/lib/rt.jar")).find(|p| p.exists()).unwrap_or_else(|| "jre/lib/rt.jar".into()).to_string_lossy().into_owned()
    });
    let rt = boot_class_path(&rt);
    create(&Options { thread_stack: stack, ..cfg.vm });
    threads::set_native_stack(cur(), stack);
    let v = vm();
    v.thread_stack = cfg.vm.thread_stack;
    v.heap.verbose = cfg.verbose_gc;
    v.heap.verify = cfg.verify_gc;
    if let Some(n) = cfg.gc_threads {
        (v.heap.threads, v.heap.parallel) = (n, 0);
    }
    v.verbose_class = cfg.verbose_class;
    v.jit.verbose = cfg.verbose_jit;
    v.jit.inlining = cfg.inlining;
    v.jit.background &= cfg.background;
    if let Some(t) = cfg.thresholds {
        (v.jit.call_limit, v.jit.loop_limit) = t;
    }
    v.main_class_path = cfg.class_path;
    v.user_props = cfg.props;
    v.start_ms = crate::sys::now_ms();
    // A JRE keeps rt.jar in <java.home>/lib.
    let first = rt.split(':').next().unwrap();
    let home: PathBuf = Path::new(first).parent().and_then(|l| l.parent()).unwrap_or(Path::new("")).into();
    let home = if home.as_os_str().is_empty() { ".".into() } else { home };
    v.ext_dirs = home.join("lib/ext").to_string_lossy().into_owned();
    v.java_home = home.to_string_lossy().into_owned();
    if let Err(e) = v.class_path.add_path(&rt) {
        eprintln!("Error: cannot open Java 8 runtime '{rt}': {e}");
        return 1;
    }
    v.boot_class_path = rt;
    threads::install_quit_handler();
    if boot().is_err() {
        report_fatal("VM initialization failed");
        return 1;
    }
    let status = match run_main(main_class, cfg.jar, args) {
        Ok(()) => 0,
        Err(_) => {
            threads::dispatch_uncaught(cur());
            1
        }
    };
    threads::wait_for_non_daemon(cur());
    shutdown();
    report();
    vm().exit_status.unwrap_or(status)
}

/// The steps HotSpot takes before handing control to the launcher.
fn boot() -> R<()> {
    let t = cur();
    for c in [b"java/lang/Object" as &[u8], b"java/lang/String", b"java/lang/Class", b"[C", b"java/lang/Throwable"] {
        boot_class(c)?;
    }
    for c in [b"java/lang/Object" as &[u8], b"java/lang/String", b"java/lang/System", b"java/lang/Class"] {
        init_class(boot_class(c)?)?;
    }
    let group = boot_class(b"java/lang/ThreadGroup")?;
    let thread = boot_class(b"java/lang/Thread")?;
    init_class(group)?;
    init_class(thread)?;
    vm().system_group = new_object(group)?;
    call(declared(group, b"<init>", b"()V")?, &[vm().system_group.v()])?;

    // The main Thread object must exist before any Java code asks for
    // Thread.currentThread(), its own constructor included.
    threads::attach(t, new_object(thread)?);
    t.java_thread.set(field_offset(thread, b"priority", b"I"), 5);
    t.java_thread.set_ref(field_offset(thread, b"group", b"Ljava/lang/ThreadGroup;"), vm().system_group);
    vm().main_group = new_object(group)?;
    let ctor = b"(Ljava/lang/ThreadGroup;Ljava/lang/String;)V";
    call(declared(group, b"<init>", ctor)?, &[vm().main_group.v(), vm().system_group.v(), new_string(b"main")?.v()])?;
    call(declared(thread, b"<init>", ctor)?, &[t.java_thread.v(), vm().main_group.v(), new_string(b"main")?.v()])?;
    call_static(b"java/lang/System", b"initializeSystemClass", b"()V", &[])?;

    // The error thrown when the heap is full.
    let oom = boot_class(b"java/lang/OutOfMemoryError")?;
    init_class(oom)?;
    let x = handle(new_object(oom)?);
    call(declared(oom, b"<init>", b"(Ljava/lang/String;)V")?, &[x.get().v(), new_string(b"Java heap space")?.v()])?;
    vm().oom_error = x.get();
    Ok(())
}

/// As the java launcher does: LauncherHelper loads the class through the
/// system class loader, and reports it missing or without a `main`.
fn run_main(main_class: &str, jar: bool, args: &[String]) -> R<()> {
    let what = new_string(main_class.as_bytes())?;
    let c = call_static(b"sun/launcher/LauncherHelper", b"checkAndLoadMain", b"(ZILjava/lang/String;)Ljava/lang/Class;", &[1, 1 + jar as u64, what.v()])?;
    let k = klass_of_mirror(Ref(c as u32));
    let main = declared(k, b"main", b"([Ljava/lang/String;)V")?;
    init_class(k)?;
    call(main, &[crate::natives::string_array(args)?.v()])?;
    Ok(())
}

/// Shutdown hooks, and flushing System.out and err.
fn shutdown() {
    let mut t = cur();
    t.exception = Ref::NULL;
    let _ = call_static(b"java/lang/Shutdown", b"shutdown", b"()V", &[]);
    for s in [b"out" as &[u8], b"err"] {
        t.exception = Ref::NULL;
        if let Ok(p) = get_static(b"java/lang/System", s, b"Ljava/io/PrintStream;") {
            if p != 0 {
                let _ = call_virtual(Ref(p as u32), b"flush", b"()V", &[p]);
            }
        }
    }
    t.exception = Ref::NULL;
}

/// Print an exception without running Java code.
fn report_fatal(what: &str) {
    let e = cur().exception;
    if e.is_null() {
        eprintln!("{what}");
        return;
    }
    let msg = find_field(e.klass(), intern(b"detailMessage"), intern(b"Ljava/lang/String;")).map_or(Ref::NULL, |f| e.get_ref(f.offset));
    let msg = if msg.is_null() { String::new() } else { format!(": {}", text(msg)) };
    eprintln!("{what}: uncaught {}{msg}", dotted(e.klass()));
    let bt = e.get_ref(vm().wk.throwable_backtrace);
    if !bt.is_null() {
        for f in bt.data::<u32>().chunks(2) {
            let m: M = P::from_raw(f[0]);
            eprintln!("\tat {} (line {})", *m, m.line(f[1]));
        }
    }
}

/// What -verbose:gc and -verbose:jit print at exit.
pub fn report() {
    let v = vm();
    if v.heap.verbose {
        let h = &v.heap;
        eprintln!(
            "[memory: heap {}K live+garbage after {} minor + {} full GCs | {} classes, {} methods, metadata {}K, code {}K]",
            h.used() / 1024,
            h.minor_count,
            h.full_count,
            v.classes.len(),
            v.method_count,
            crate::arena::meta_used() / 1024,
            crate::arena::code_used() / 1024
        );
        eprintln!("[GC time: minor {} ms, full {} ms]", h.minor_ns / 1_000_000, h.full_ns / 1_000_000);
    }
    if v.jit.verbose {
        let s = &v.jit.stats;
        eprintln!(
            "[jit: {} of {} methods, {}K bytecode -> {}K code; {:.1} ms building IR, {:.1} ms compiling it; {} calls inlined, {} with a check]",
            s.methods,
            v.method_count,
            s.bytecodes / 1024,
            s.code_bytes / 1024,
            s.build_ns as f64 / 1e6,
            s.compile_ns as f64 / 1e6,
            s.inlined,
            s.guarded
        );
    }
}
