# jvm8: a memory-frugal Java 8 interpreter in Zig

A JVM SE 8 bytecode interpreter written against **Zig master**
(tested with the official `0.18.0-dev.1708+99ab0934a` build), using only the
standard library. It boots the real JDK 8
class library (`rt.jar`) through `System.initializeSystemClass`, as HotSpot
does, so `System.out`, collections, `String.format`, streams, lambdas,
exceptions with stack traces, and so on all run the JDK's own bytecode.

```
zig build -Doptimize=ReleaseFast
./zig-out/bin/jvm8 -cp tests/out Hello           # rt.jar from <exe>/../../jre/lib/rt.jar
./zig-out/bin/jvm8 -rt /path/to/jre/lib/rt.jar -Xmx16m -verbose:gc -cp . Main args...
./zig-out/bin/jvm8 -jar app.jar args...           # Main-Class and Class-Path from the manifest
tests/run.sh                                      # compile tests with javac --release 8 and diff
```

`jre/lib/rt.jar` (plus `tzdb.dat` and `currency.data`) comes from Ubuntu's
`openjdk-8-jre-headless` package. Any Java 8 `rt.jar` works.

Both build outputs use no libc and no other dependencies: `zig-out/bin/jvm8`
is a fully static executable.

## Using it from the OpenJDK 8 `java` launcher (libjvm.so)

`zig build` also produces `zig-out/lib/libjvm.so`, which implements the JNI
invocation API (`JNI_CreateJavaVM`, `JNI_GetDefaultJavaVMInitArgs`,
`JNI_GetCreatedJavaVMs`), the full JNI 1.8 function table and
`JVM_FindClassFromBootLoader`. A stock OpenJDK 8 launcher can then run this VM
in place of HotSpot. The launcher's flag is spelled **`-XXaltjvm=<dir>`**
(there is no `-Xaltjvm`), and it takes the directory containing `libjvm.so`:

```
/usr/lib/jvm/java-8-openjdk-amd64/jre/bin/java -XXaltjvm=$PWD/zig-out/lib -cp tests/out Hello
JAVA8=/usr/lib/jvm/java-8-openjdk-amd64/jre/bin/java tests/run.sh   # the test suite via the launcher
```

How it fits together:

- The launcher passes `-Djava.class.path`, `-D...`, `-Xmx/-Xms/-Xss` and
  `-verbose:gc|class` as JavaVM options. Other options (`-XX:...` and the
  `exit`/`abort`/`vfprintf` hooks) are ignored.
- `rt.jar` comes from the launcher's own JRE (`<java.home>/lib` or
  `<java.home>/jre/lib`), from `-Dsun.boot.class.path` /
  `-Xbootclasspath:`, or else from `<libjvm dir>/../../jre/lib`.
- Main-class loading, `-version`, error messages, uncaught exceptions
  (dispatched in `DetachCurrentThread`, as HotSpot does) and
  `System.exit` codes all go through the JDK's own `LauncherHelper`.
- JNI references are indices into GC-rooted local and global tables, never
  heap addresses, because the collector moves objects. `jmethodID` and
  `jfieldID` are metadata pointers. `Get<T>ArrayElements` and the
  `*Critical` functions return copies.
- Not supported: `RegisterNatives` (Java `native` methods in C libraries
  cannot be bound), direct byte buffers, and JNI calls from other threads.

## Memory layout

| Thing | Representation | Size |
|---|---|---|
| Operand stack / local slot | `u32`; `long`/`double` use two slots (low word first), as the JVMS describes | 4 B + 1 bit |
| Reference (everywhere: stack, fields, arrays, statics) | compressed pointer: word index into the heap (`Ref = enum(u32)`), 0 = null, addresses 16 GiB | 4 B |
| Object header | `bitpack struct(u32)`: 29-bit compressed class pointer, **1 GC mark bit**, 2-bit identity-hash state | 4 B |
| `java.lang.Object` instance | header only | 4 B |
| Array | header + length + packed elements (`byte[]`/`boolean[]` 1 B, `char[]`/`short[]` 2 B) | 8 B + data |
| Instance fields | packed largest-first at byte granularity after the superclass's fields, so only the object's tail is padded | |
| Identity hash | derived from the address until the GC moves a hashed object, which then gains one trailing word | 0 or 4 B |
| Constant pool slot | `MultiArrayList(struct { tag: Tag(u8), data: u32 })` | 5 B |
| Any name/descriptor/Utf8 | `Str`: u32 offset into one global interner (`std.hash_map.StringIndexContext`/`StringIndexAdapter`) | 4 B |
| Class / method / field id | `u32` index (field ids pack class:20 + index:12) | 4 B |

Resolved constant pool entries are rewritten in place: the tag flips to a
`*_resolved` variant and the payload becomes the class id, method id, field
id, or interned-string slot. Class metadata lives in an arena, so it has no
per-allocation overhead. The `.class` bytes are freed right after parsing;
only the bytecode, handler tables and line tables are kept.

### Precise stacks with u32 slots

Slots are untyped u32s, but a moving collector cannot accept ambiguous
roots. A parallel tag array (one byte per slot, so that tagging is a plain
store rather than a read-modify-write of a bit) records which slots hold
references. It comes from `std.heap.page_allocator`, whose pages arrive
zeroed and are committed only as deep as the stack is used. `astore`,
`dup*` and `swap` copy the tag along with the value.
A callee's locals overlap the caller's outgoing arguments, so calls copy
nothing.

### Garbage collector

Stop-the-world, non-generational sliding **mark-compact**
(`src/Heap.zig`). Allocation is a bump pointer into one lazily committed
reservation (`-Xmx`), and the order of objects is preserved.

1. **Mark**: the header mark bit, with an explicit gray stack.
2. **Compute forwarding** without storing anything in objects. A side table
   built only during the collection keeps, per 64-word block, the new address
   of the block start and a 64-bit live-word bitmap (Compressor style):
   `forward(a) = base[a/64] + popcount(live & below(a)) + popcount(grew & below(a))`.
   That's 20 bytes per 256 bytes of heap, freed after the collection.
3. **Update** roots and fields.
4. **Slide** objects down. A hashed object that moves gets its old hash
   appended (`hash = moved`). Space for it is reserved only when the object
   moves strictly downward, which guarantees no overwrite.

Afterwards the unused tail is returned to the OS with `madvise(DONTNEED)`,
so RSS follows the live set. GC runs only at **safepoints** (allocation and
invoke bytecodes). Zig code may therefore hold raw `Ref`s freely between
them. Only natives that call back into Java keep refs in handles or re-read
their GC-updated argument slots.

## Zig master features used

`std.process.Init` ("juicy main") with `std.Io`, `std.Io.Reader`
(`takeInt`, `takeStruct`, `fixed`) for class files, `std.Io.Writer.Allocating`,
`std.zip.Iterator` and `Entry.extractTo` for `rt.jar`, `bitpack struct` with
`@backingInt`/`@fromBackingInt` (object header, access flags), labeled
`switch`/`continue` threaded dispatch in the interpreter, the new
`@typeInfo` layout (`field_names`), `std.HashMapUnmanaged`,
`std.Io.Dir`/`std.Io.File`, `std.Io.Timestamp`, and `{f}` format methods.

## Source map

| File | |
|---|---|
| `src/main.zig` | the `jvm8` CLI |
| `src/launch.zig` | shared by the CLI and libjvm: options, boot sequence (system/main ThreadGroup, main Thread, `System.initializeSystemClass`), `main`, uncaught exception dispatch, shutdown |
| `src/libjvm.zig` | `libjvm.so`: JNI invocation API and the JNI 1.8 function table, generated from comptime name lists |
| `src/StringPool.zig` | global string interner |
| `src/classfile.zig` | Java 8 class file parser (major ≤ 52; post-8 constant kinds rejected) |
| `src/ClassPath.zig` | boot class path: jars (read from the mapping) and directories |
| `src/ZipIndex.zig` | memory-mapped zip central directory with an in-place name index (boot jars and `java.util.zip.ZipFile`) |
| `src/Vm.zig` | classes, linking, field layout, vtables, resolution, strings, exceptions, roots, Zig→Java calls |
| `src/interp.zig` | the interpreter (all Java 8 opcodes) |
| `src/indy.zig` | `invokedynamic` via native LambdaMetafactory/altMetafactory: synthetic class per call site, captures packed as fields |
| `src/invoke.zig` | JSR 292 as HotSpot implements it: MemberName resolution, signature-polymorphic `invokeBasic`/`linkTo*`/`invokeExact`/`invoke`, `ldc` of MethodType/MethodHandle, `Unsafe.defineAnonymousClass` |
| `src/prof.zig` | `-Xprof`: sampling profiler of Java methods |
| `src/natives.zig` | natives for rt.jar (Object, Class, ClassLoader, System, Thread, Throwable, Unsafe, reflection, ...) |
| `src/natives_io.zig` | java.io files (FileInputStream/FileOutputStream/RandomAccessFile/UnixFileSystem), environment, time zone, raw Linux syscalls |
| `src/natives_nio.zig` | `sun.nio.fs` (java.nio.file): UnixNativeDispatcher, file copy, extended attributes |
| `src/natives_zip.zig` | `ZipFile`/`JarFile` (own central directory reader, ZIP64), `Inflater`, `Deflater`, CRC32, Adler32 |
| `src/inflate.zig` | resumable raw/zlib inflater for `java.util.zip.Inflater`, with a zlib-style fast loop |
| `src/threads.zig` | Java threads (one OS thread each, under a fair VM lock), monitors, wait/notify, park, sleep, interrupt |
| `src/natives_net.zig` | `sun.nio.ch` (channels, selectors via epoll, file channels) and classic `java.net` sockets, IPv4 |
| `src/natives_mgmt.zig` | `java.lang.management` / `sun.management` |
| `src/natives_process.zig` | `java.lang.UNIXProcess` (fork/exec, waitpid) |
| `src/Heap.zig` | heap, object access, mark-compact GC |
| `src/types.zig` | `Ref`, `ClassId`, `Header`, `Kind` |

## Running Forge / modded Minecraft servers

Forge 1.7.10 servers run unmodified, including the GT New Horizons 2.9
modpack (295 mods: Mixin, coremods, ASM transformers, method handles,
reflection-heavy event buses):

```
cd server && jvm8 -rt /path/to/rt.jar -Xmx6g -jar forge-1.7.10-...-universal.jar nogui
```

Measured on 4 cores: GTNH reaches "Done" after about 8.3 minutes (mod
loading is pure interpretation; about 20% of it is class loading, most of
that in the mods' ASM transformers, and 8% is GC), creates and reloads
worlds, accepts FML clients (handshake, registry sync, chunks, keep-alives),
and stops cleanly saving every dimension. Peak RSS is about 2.2-2.4 GB. The server falls behind
("Can't keep up") mainly while generating chunks: 3 warnings in a 60 s
session with one player on an existing world.

## Current limits

- **Threads** are real OS threads (`std.Thread`), but only one runs Java
  code at a time: they hand over a fair VM lock at safepoints (backward
  branches, calls, allocation) and around blocking system calls. `kill -QUIT`
  prints every thread's Java stack and the held monitors, even when every
  thread is blocked.
- **Native stack**: the CLI runs the Java main thread on its own thread
  with 1 GB of reserved stack (committed only as used), and other Java
  threads get 64 MB, so no `ulimit -s` is needed. Re-entering the
  interpreter from Zig (class initializers, Java class loaders,
  `doPrivileged`) checks the native stack too and throws
  `StackOverflowError` instead of crashing.
- **Signals** follow HotSpot: `sun.misc.Signal` handlers run via a "Signal
  Dispatcher" thread, so Ctrl+C / `kill` (the JDK's Terminator handlers for
  INT, TERM, HUP) run shutdown hooks and exit with 128 + signal. QUIT is
  reserved for thread dumps.
- **Class loaders** are the JDK's own: `sun.misc.Launcher`'s ext and app
  `URLClassLoader`s load the class path and `-jar` (manifest `Main-Class`
  and `Class-Path` handled by `LauncherHelper`), and user loaders can
  `defineClass`. Each class is keyed by (defining loader, name); the boot
  loader reads `rt.jar` directly. Classes are never unloaded.
- `invokedynamic` supports `LambdaMetafactory` and `altMetafactory`
  (serializable lambdas, marker interfaces, bridges): every call site javac
  8 emits. Other bootstrap methods are not linked yet. Method handles
  (`java.lang.invoke`) work fully, as on HotSpot.
- Weak/soft references behave as strong references, and finalizers never run.
- No bytecode verifier (a class file that itself contains the internal
  quickened opcodes 0xcb..0xd4 would be misinterpreted).
- Build with an LLVM-enabled Zig (the official builds are): the self-hosted
  backend does not inline, and the same code runs about 10x slower.

## Performance

`tests/Bench.java` (micro-benchmarks) and the vanilla Minecraft 1.7.10
server's startup up to its EULA check (log4j plugin scanning, JMX, Netty
init), on x86_64 Linux, ReleaseFast with the official Zig build:

| | jvm8 | HotSpot 8 `-Xint` | HotSpot 8 (JIT) |
|---|---|---|---|
| Bench total | 0.49 s, 22 MB RSS | 0.70 s, 62 MB | 0.19 s, 69 MB |
| server startup | 2.25 s, 36 MB RSS | 2.57 s, 107 MB | 1.54 s, 124 MB |

Startup of small programs (wall time, best of 10; `Lam` is a streams +
lambdas + `String.format` hello):

| | jvm8 | HotSpot 8 `-Xint` | HotSpot 8 (JIT, CDS) |
|---|---|---|---|
| Hello | 8-10 ms, 12 MB RSS | 36 ms, 23 MB | 34 ms, 25 MB |
| Lam | 13 ms, 16 MB RSS | 71 ms, 26 MB | 67 ms, 32 MB |

Startup does little work up front: jars are memory-mapped and indexed in
place (`ZipIndex.zig`: one u32 per entry, no names copied), boot classes are
inflated straight from the mapping, natives are bound only for classes that
have any, and lambdas are spun natively instead of through LambdaForms.

What made the difference, found with `perf`:

- **Quickening**: a resolved `getfield`/`putfield` is rewritten in place to a
  type-specific opcode whose operand is the field's byte offset.
- **Byte tags** for reference slots instead of a bit set.
- Calls and returns switch frames inside the dispatch loop.
- Resolution, class-init and vtable fast paths are inline; the slow
  paths are separate functions.
- Bounds and null checks persist pc/sp only when they throw.
- **Inflate**: log4j's plugin scan reads the server jar through
  `JarInputStream` several times (158 MB inflated). The inflater decodes
  whole length/distance pairs per 64-bit refill, resolves long codes from
  per-length first codes, and updates its window once per call. It runs
  about 25% faster than `std.compress.flate` one-shot, while still
  suspending at any byte as `java.util.zip.Inflater` requires.
- **CRC-32**: slicing-by-8 (std's `Crc32` is byte-at-a-time), about 5x faster.
