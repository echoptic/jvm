//! The `jvm8` command.
mod arena;
mod classfile;
mod classpath;
mod flow;
mod heap;
mod indy;
mod inline;
mod interp;
mod invoke;
mod jit;
mod launch;
mod natives;
mod natives_ec;
mod natives_io;
mod natives_mgmt;
mod natives_net;
mod natives_nio;
mod natives_process;
mod natives_zip;
mod outline;
mod rt;
mod spill;
mod stack;
mod strings;
mod sys;
mod threads;
mod translate;
mod types;
mod vm;
mod zipindex;

const USAGE: &str = "\
Usage: jvm8 [options] <main-class> [args...]
       jvm8 [options] -jar <jarfile> [args...]

Options:
  -cp, -classpath <path>  ':'-separated directories and jars (default: .)
  -rt <path>              rt.jar of a Java 8 runtime (default: jre/lib/rt.jar
                          in a directory above the executable)
  -D<name>=<value>        set a system property
  -Xmx<size>              maximum heap, e.g. 64m, 1g (default 256m)
  -Xms<size>              old generation size of the first full GC (default 8m)
  -Xmn<size>              maximum young generation size
  -Xss<size>              stack size of new threads
  -Xint                   only interpret
  -Xcomp                  compile every method when it is first called
  -XX:CompileThreshold=<n>  calls after which a method is compiled
  -Xbatch                 do not compile in the background
  -XX:-Inline             call even the smallest methods
  -verbose:gc             report every collection and a final memory summary
  -verbose:class          report every loaded class
  -verbose:jit            report compilation at exit
";

/// Address space for the main thread's stack; only what is used is
/// committed.
const MAIN_STACK: usize = 1 << 30;

fn fail(msg: &str) -> ! {
    eprintln!("{msg}");
    std::process::exit(1)
}

fn main() {
    let mut cfg = launch::Config::default();
    let mut args = std::env::args_os().skip(1).map(|a| a.to_string_lossy().into_owned());
    let main_class = loop {
        let Some(a) = args.next() else { fail(USAGE) };
        let mut value = || args.next().unwrap_or_else(|| fail(USAGE));
        match a.as_str() {
            "-cp" | "-classpath" => cfg.class_path = value(),
            "-rt" => cfg.rt = Some(value()),
            // The jar is the whole class path, and options end here.
            "-jar" => {
                cfg.jar = true;
                cfg.class_path = value();
                break cfg.class_path.clone();
            }
            "-h" | "-help" | "--help" => {
                print!("{USAGE}");
                return;
            }
            o if o.starts_with('-') => {
                if let Err(e) = cfg.apply(o) {
                    fail(&format!("{e}\n{USAGE}"));
                }
            }
            _ => break a,
        }
    };
    let rest: Vec<String> = args.collect();
    // The process's own stack is limited by `ulimit -s`.
    let run = move || launch::run(cfg, &main_class, &rest, MAIN_STACK);
    let t = std::thread::Builder::new().stack_size(MAIN_STACK).spawn(run).unwrap_or_else(|_| fail("cannot create the main thread"));
    // Daemon threads may still run: exit without tearing the VM down.
    std::process::exit(t.join().unwrap_or(1));
}
