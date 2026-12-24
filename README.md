# jvm8: a small, quick-starting Java 8 VM in Rust

A JVM SE 8 for machines with little memory: it starts in about 10 ms, keeps
its own overhead small, and compiles hot code to machine code with
[Cranelift](https://cranelift.dev). It boots the real JDK 8 class library
(`rt.jar`) through `System.initializeSystemClass`, as HotSpot does, so
collections, `String.format`, streams, lambdas, reflection, NIO and so on all
run the JDK's own bytecode. It runs modded Minecraft servers, including the
GT New Horizons 2.9 pack.

This is a rewrite of the Zig interpreter on `main`, with a JIT compiler.

```
cargo build --release                             # needs Rust 1.100
target/release/jvm8 -cp tests/out Hello           # rt.jar from jre/lib in a directory above
target/release/jvm8 -rt /path/to/jre/lib/rt.jar -Xmx64m -verbose:gc -cp . Main args...
target/release/jvm8 -jar app.jar args...          # Main-Class and Class-Path from the manifest
tests/run.sh                                      # compile the tests with javac --release 8 and diff
```

Run cargo in this directory and leave `RUSTFLAGS` unset, or add
`-C force-frame-pointers=yes` to it: the VM finds references by walking the
stack along its frame pointers, and `.cargo/config.toml` turns them on. A
build without them stops with an error.

`rt.jar` comes from any Java 8 runtime, e.g. Ubuntu's `openjdk-8-jre-headless`.
Only x86-64 Linux is supported.

## How code runs

Every method starts in an **interpreter** (`src/interp.rs`). Calls and loop
iterations are counted, and a method that has been called 1000 times is
**compiled** (`src/translate.rs` turns bytecode into Cranelift IR). A loop
that gets hot inside one long call moves to compiled code in the middle of it
(on-stack replacement).

The mix matters. Most methods run a few times only: the GTNH server loads
400,000 methods, of which 18,000 are hot after some time in game.
See the measurements below for compiling everything or nothing instead.

Compiling happens **in the background**. The thread that finds a method hot
turns it into Cranelift IR, because that reads the VM's data, and hands it to
a compiler thread, which does the larger part of the work, seven eighths of
it on the GTNH server. The method stays interpreted until its code is ready.
At most 8 methods wait at a time, to save memory; others ask again a little
later. With only one processor, and for `-Xcomp`, the calling thread does it
all.

Options: `-Xint` only interprets, `-Xcomp` compiles every method on its first
call, `-XX:CompileThreshold=<n>` changes the 1000, `-Xbatch` turns off
compiling in the background, and `-verbose:jit` reports what was compiled. There is one compiler tier, and code checks its
guesses where it relies on them, so nothing ever has to be deoptimized.

- **Values** are 64-bit slots in the interpreter and machine registers in
  compiled code. References are 32-bit addresses in both.
- **Calls** go through `Method::entry`, which is compiled code or a stub that
  enters the interpreter; compiled callers do not have to know. When the
  callee is known, compiled code calls it directly, and the call is patched
  once the callee is compiled. Virtual calls that nearly always meet the same
  class compare the receiver's class and call that method directly; other
  interface calls have an inline cache. A callee's first interpreter slots
  are the caller's operands, so arguments are not copied.
- **Checks** happen once: that a value is not null, that an index is within
  an array, or that an object is of a class is remembered in the code that
  follows, and in loops that do not change the value (`src/outline.rs`,
  `src/translate.rs`).
- **Exceptions** are a pending exception in the thread, checked after calls.
- **Precise stacks**: Cranelift records where references are in the frame at
  each call. A collection moves objects, so compiled code loads a reference
  again after a call, before its next use, and then keeps it in a register
  (`src/spill.rs`). Calls on cold paths, such as an allocation that has to
  collect, load it again on their own path, so common paths do not notice.
  For interpreted frames, a data flow analysis of the bytecode (`src/flow.rs`)
  finds out when a collection happens, so interpreting costs nothing extra.
  The same analysis tells compiled code what it finds when it takes over a
  loop.
- **Inlining** (`src/inline.rs`): the code of small methods, and of medium
  ones that are hot, replaces calls of them, up to four calls deep. The
  interpreter notes which class each virtual or interface call meets, and the
  compiled code compares the receiver with that; if it differs, it makes the
  call. One machine frame then stands for several Java methods, and a table
  per compiled method lets stack traces show them all.
- Many small methods of the class library compile to a few instructions:
  much of `Math`, bit operations, `Unsafe` accesses, `Object.getClass`,
  `Thread.currentThread`. `String.equals` and `hashCode` are native.

## Memory

| Thing | Representation | Size |
|---|---|---|
| Reference | the object's address, below 4 GB | 4 B |
| Object header | class pointer, GC mark/remembered bit, identity hash state | 4 B |
| `java.lang.Object` | header only | 4 B |
| Array | header, length, packed elements | 8 B + data |
| Instance fields | packed largest first | |
| Identity hash | from the address; an object that moves after being hashed gains one word | 0 or 4 B |
| Constant pool entry | tag and 32-bit payload, resolved in place | 5 B |
| Pointer to a class, method, field or name | address in a low-memory arena | 4 B |

Regions are reserved at fixed low addresses and committed as they are
touched: metadata from 128 MB, the heap (at most 3.25 GB) from 768 MB.

The **garbage collector** (`src/heap.rs`) is a generational, sliding
mark-compact collector. Allocation bumps a pointer. A minor collection marks
young objects reachable from the roots and from remembered old objects, then
slides the survivors down onto the old generation; nothing is copied twice,
and forwarding addresses live in a side table of 12 bytes for each 256 bytes
collected. Objects allocated just before a minor collection stay young until
the next one, because most of them are about to die. Full collections run
when the old generation has doubled. Larger collections share their work
between up to 4 threads (`-XX:ParallelGCThreads=<n>`); the program is stopped
meanwhile. Unused memory goes back to the OS after each collection.

Weak and phantom references are cleared and enqueued as soon as a collection
finds their objects dead. Soft references also need to have been unused for a
second per free megabyte, and are all cleared before an `OutOfMemoryError`.

`-Xmn` sets the young generation (default: half of the old one, from 2 MB to
32 MB), `-XX:-UseGenerationalGC` turns generations off, and
`-XX:+VerifyBeforeGC` checks the write barriers.

## Measurements

GT New Horizons 2.9.2 server (295 mods), a new world from a fixed seed, each
VM on two dedicated cores with `-Xmx4g`. *Exploring* teleports one player to
four places without terrain, and waits for 280 new chunks at each. *Tick* is
the server's own mean tick time over the minute after that; above 50 ms it
cannot keep up. HotSpot is 8u with default options.

| | startup | CPU used by then | exploring | tick | peak RSS |
|---|---|---|---|---|---|
| **now** | **56 s** | 65 s | 40 s | 5.6 ms | 2.2 GB |
| before the last round of work on speed | 68 s | 74 s | 49 s | 7.2 ms | 2.3 GB |
| HotSpot | 104 s | 183 s | 33 s | 4.9 ms | 3.5 GB |

These are means of four, two and three runs. The gains are from compiled code
that does less for calls, field accesses and checks, and from a collector
that shares its work between threads.

Pauses for the collector once the server is up, while exploring and after it:

| | minor collections | mean | longest | all of them | full collections |
|---|---|---|---|---|---|
| **now** | 274 | 4.6 ms | 28 ms | 1.3 s | one, 0.9 s |
| before | 270 | 11 ms | 43 ms | 3.0 s | none |
| HotSpot | 17 | 109 ms | 216 ms | 1.9 s | none |

A full collection comes when the old generation has doubled, so whether one
falls into these minutes depends on how the last one during startup went.
During startup, the longest full collection takes 0.6 to 0.8 s now, and took 1.4 s
before; HotSpot's took 2.4 s.

Two choices were measured on their own before that, in the same way. Compiling
in the background brought startup from 92 s (`-Xbatch`) to 88 s, and keeping
references in registers between calls, instead of loading them before every
use, from 77 s to 73 s.

These are earlier measurements, without any of that. The machine's speed varies by
10 to 15% from day to day, so compare them only with each other:

| | startup | CPU used by then | exploring | tick | peak RSS |
|---|---|---|---|---|---|
| interpret, then compile (now `-Xbatch`) | **78 s** | 78 s | 51 s | 6.8 ms | 2.3 GB |
| the same with only getters and the like inlined | 82 s | 81 s | 58 s | 7.4 ms | 2.4 GB |
| the same without inlining (`-XX:-Inline`) | 87 s | 87 s | 62 s | 8.5 ms | 2.4 GB |
| compile everything (`-Xcomp`) | 167 s | 167 s | 65 s | 8.7 ms | 3.0 GB |
| only interpret (`-Xint`) | 668 s | 668 s | 519 s | 219 ms | 2.3 GB |
| the Zig interpreter (`main`) | 457 s | 458 s | 383 s | 125 ms | 2.4 GB |
| HotSpot | 109 s | 191 s | 32 s | 3.9 ms | 3.5 GB |

The first two rows are means of four runs, made side by side, and the third of
four earlier ones; HotSpot's is of two, and the others are single runs without
inlining. Ticks of the same build vary by 1 to 2 ms between runs, so small
differences there mean little. Exploring mostly waits: the pack's Hodgepodge
mod generates terrain for 20 ms of each 50 ms tick only (`chunkGenBudgetMs`),
so a faster VM needs fewer ticks for it.
Thresholds of 300, 1000 and 3000 calls make no difference beyond noise (82 to
90 s). Cranelift's single-pass register
allocator compiles faster but costs 30 s of startup and half the speed in
game; its `speed` optimization level gains nothing measurable.

Small programs, wall time and peak RSS, 4 cores. The Zig column and the ASM
rows are from an earlier day:

| | jvm8 | Zig interpreter | HotSpot |
|---|---|---|---|
| Hello | 9 ms, 16 MB | 12 ms, 13 MB | 32 ms, 26 MB |
| `tests/Bench.java` | 85 ms, 34 MB | 331 ms, 26 MB | 211 ms, 67 MB |
| ASM transforming 1500 classes | 0.39 s, 70 MB | 1.96 s, 68 MB | 0.50 s, 235 MB |
| the same four times | 1.01 s, 90 MB | 7.51 s, 68 MB | 1.02 s, 367 MB |
| allocation (GcBench, 114 MB live) | 0.87 s, 175 MB | 6.39 s, 157 MB | 1.12 s, 420 MB |

## Limits

- Threads are OS threads, but only one runs Java code at a time: they hand
  over a VM lock at safepoints and around blocking system calls.
- `-Xmx` is at most 3.25 GB, because references are plain 32-bit addresses.
- `invokedynamic` supports `LambdaMetafactory` and `altMetafactory`, which is
  every call site javac 8 emits. Method handles work fully.
- Finalizers never run.
- Classes are never unloaded, and there is no bytecode verifier.
- Elliptic curves are secp256r1, secp384r1, secp521r1 and secp256k1. HotSpot
  knows more, which its default security settings turn off for TLS.
- No JNI: Java `native` methods in C libraries cannot be bound. The Zig
  version's `libjvm.so`, for the stock `java` launcher, is not ported.

## Source map

| File | |
|---|---|
| `src/main.rs`, `launch.rs` | command line, boot sequence, `main`, shutdown |
| `src/interp.rs` | the interpreter, and calls between it and compiled code |
| `src/translate.rs` | bytecode to Cranelift IR |
| `src/outline.rs` | a method's blocks and loops, and what loops leave unchanged |
| `src/inline.rs` | which methods can replace their calls, or are built in |
| `src/spill.rs` | where references are during calls: in the frame, for the collector |
| `src/jit.rs` | running Cranelift, in the background or not, installing code, entry stubs, native method wrappers |
| `src/rt.rs` | runtime functions compiled code calls |
| `src/flow.rs` | types of an interpreted frame's slots |
| `src/stack.rs` | walking both kinds of frames, for the GC and stack traces |
| `src/heap.rs`, `arena.rs` | heap and collector; memory regions |
| `src/vm.rs` | classes, linking, field layout, resolution, strings, exceptions, roots |
| `src/classfile.rs`, `classpath.rs`, `zipindex.rs`, `strings.rs` | class files, class path, mapped jars, name interner |
| `src/invoke.rs`, `indy.rs` | `java.lang.invoke` (JSR 292) and lambdas |
| `src/threads.rs` | threads, monitors, wait/notify, park, signals |
| `src/natives*.rs` | native methods of `rt.jar` by area |
| `src/natives_ec.rs` | elliptic curve cryptography of `sunec.jar`, by the RustCrypto crates |
