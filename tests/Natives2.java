import java.lang.reflect.*;
import java.nio.*;
import java.nio.file.*;
import java.util.*;

/** Natives added for modded servers: file copy, reflection inflation,
 *  thread dumps, swapped bulk buffer copies, deep native re-entry. */
public class Natives2 {
    public static int f(int x) { return x + 1; }
    static int depth;
    static void priv() {
        depth++;
        java.security.AccessController.doPrivileged((java.security.PrivilegedAction<Void>) () -> { priv(); return null; });
    }

    public static void main(String[] args) throws Exception {
        // Files.copy -> UnixCopyFile.transfer
        Path dir = Files.createTempDirectory("n2");
        Path a = dir.resolve("a.bin"), b = dir.resolve("b.bin");
        byte[] data = new byte[200_000];
        for (int i = 0; i < data.length; i++) data[i] = (byte) (i * 31);
        Files.write(a, data);
        Files.copy(a, b, StandardCopyOption.REPLACE_EXISTING);
        System.out.println("copy equal: " + Arrays.equals(data, Files.readAllBytes(b)));
        Files.copy(a, b, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.COPY_ATTRIBUTES);
        System.out.println("copy attrs: " + Files.getLastModifiedTime(a).equals(Files.getLastModifiedTime(b)));
        // ZipFile.getEntry: hits, misses, directories found without '/', non-ASCII.
        Path zp = dir.resolve("t.zip");
        try (java.util.zip.ZipOutputStream zo = new java.util.zip.ZipOutputStream(Files.newOutputStream(zp))) {
            zo.putNextEntry(new java.util.zip.ZipEntry("dir/"));
            zo.putNextEntry(new java.util.zip.ZipEntry("dir/a.txt")); zo.write("hello".getBytes());
            zo.putNextEntry(new java.util.zip.ZipEntry("caf\u00e9/\u00fc.txt")); zo.write(1);
        }
        try (java.util.zip.ZipFile zf = new java.util.zip.ZipFile(zp.toFile())) {
            java.util.zip.ZipEntry e = zf.getEntry("dir/a.txt");
            System.out.println("zip hit: " + e.getName() + " " + e.getSize() + " " + e.isDirectory());
            System.out.println("zip miss: " + zf.getEntry("dir/b.txt"));
            System.out.println("zip dir: " + zf.getEntry("dir").getName() + " " + zf.getEntry("dir").isDirectory());
            System.out.println("zip utf8: " + zf.getEntry("caf\u00e9/\u00fc.txt").getSize());
            try { zf.getEntry(null); } catch (NullPointerException ex) { System.out.println("zip null: " + ex.getMessage()); }
            zf.close();
            try { zf.getEntry("x"); } catch (IllegalStateException ex) { System.out.println("zip closed: " + ex.getMessage()); }
        }
        Files.delete(zp);
        Files.delete(a); Files.delete(b); Files.delete(dir);

        // Reflection past the inflation threshold (generated accessors).
        Method m = Natives2.class.getMethod("f", int.class);
        int sum = 0;
        for (int i = 0; i < 50; i++) sum += (Integer) m.invoke(null, i);
        System.out.println("inflated invoke sum: " + sum);
        Constructor<StringBuilder> c = StringBuilder.class.getConstructor(String.class);
        for (int i = 0; i < 30; i++) c.newInstance("x");
        System.out.println("inflated ctor: " + c.newInstance("ok"));

        // Intrinsified String / Arrays methods, including their exceptions.
        String s1 = new String(new char[] {'a', 'b', 'c'}), s2 = "abc";
        System.out.println("str: " + s1.equals(s2) + " " + s1.equals("abd") + " " + s1.equals(null) + " " + s1.equals((Object) new StringBuilder("abc"))
            + " " + (s1.hashCode() == s2.hashCode()) + " " + "".hashCode() + " " + "\u0000".hashCode() + " " + "polygenelubricants".hashCode());
        char[] cs = "hello".toCharArray();
        System.out.println("copy: " + new String(Arrays.copyOf(cs, 3)) + " " + new String(Arrays.copyOf(cs, 7)).replace('\0', '_')
            + " " + new String(Arrays.copyOfRange(cs, 1, 4)) + " " + Arrays.copyOfRange(cs, 5, 5).length + " " + Arrays.toString(Arrays.copyOf(new int[] {1, 2}, 3))
            + " " + Arrays.toString(Arrays.copyOfRange(new byte[] {1, 2, 3}, 2, 4)));
        String[] bad = new String[0];
        Runnable[] cases = {
            () -> Arrays.copyOf(cs, -1), () -> Arrays.copyOf((char[]) null, 1), () -> Arrays.copyOfRange(cs, 3, 1),
            () -> Arrays.copyOfRange(cs, 6, 8), () -> Arrays.copyOfRange(cs, -1, 2), () -> Arrays.copyOf((char[]) null, -1),
        };
        for (Runnable r : cases) {
            try { r.run(); System.out.println("no exception"); }
            catch (RuntimeException e) { System.out.println("copy exc: " + e.getClass().getSimpleName() + (e instanceof IllegalArgumentException ? " " + e.getMessage() : "")); }
        }

        // System packages and instanceof through superclass + superinterface chains.
        System.out.println("pkg: " + (Package.getPackage("java.util") != null) + " " + (Package.getPackage("no.such.pkg") == null)
            + " " + String.class.getPackage().getName() + " " + (Package.getPackages().length > 10));
        Object d = new IfD(), arr = new IfD[0];
        System.out.println("iface: " + (d instanceof IfA) + " " + (d instanceof IfB) + " " + (d instanceof Runnable) + " " + (d instanceof IfE)
            + " " + (arr instanceof Cloneable) + " " + (arr instanceof IfA[]) + " " + (arr instanceof java.io.Serializable) + " " + IfA.class.isAssignableFrom(IfD.class)
            + " " + IfE.class.isInstance(new IfC()) + " " + IfA.class.isAssignableFrom(IfB.class) + " " + IfB.class.isAssignableFrom(IfA.class));

        // Frameless call shapes and the fused aload_0 + getfield.
        Shapes sh = new Shapes();
        for (int round = 0; round < 3; round++) { // first calls classify, later ones take the shapes
            System.out.println("shapes: " + sh.m1() + " " + sh.five() + " " + sh.b() + " " + sh.sh() + " " + sh.nul() + " " + (sh.self() == sh)
                + " " + sh.yes() + " " + sh.ch() + " " + Shapes.acc(sh) + " " + sh.sum() + " " + Shapes.fused(sh, round) + " " + sh.l());
            try { Shapes.acc(null); System.out.println("no NPE"); } catch (NullPointerException e) { System.out.println("acc NPE"); }
            try { Shapes.fused(null, round); System.out.println("no NPE"); }
            catch (NullPointerException e) { System.out.println("fused NPE line " + e.getStackTrace()[0].getLineNumber()); }
            try { Shapes.set(null, 1); System.out.println("no NPE"); } catch (NullPointerException e) { System.out.println("set NPE"); }
            Shapes.set(sh, 40 + round);
        }

        // Parameters without MethodParameters attribute.
        Parameter[] ps = m.getParameters();
        System.out.println("params: " + ps.length + " " + ps[0].getType());
        System.out.println("annotated return type: " + m.getAnnotatedReturnType().getType());

        // Thread.getAllStackTraces
        Map<Thread, StackTraceElement[]> all = Thread.getAllStackTraces();
        StackTraceElement[] mine = all.get(Thread.currentThread());
        boolean found = false;
        for (StackTraceElement e : mine) if (e.getMethodName().equals("main") && e.getClassName().equals("Natives2")) found = true;
        System.out.println("own stack has main: " + found);
        System.out.println("other thread stack: " + Thread.currentThread().getStackTrace()[1].getMethodName());

        // Non-native-order bulk buffer transfers use Bits.copySwapMemory0.
        ByteBuffer bb = ByteBuffer.allocateDirect(64).order(ByteOrder.nativeOrder() == ByteOrder.BIG_ENDIAN ? ByteOrder.LITTLE_ENDIAN : ByteOrder.BIG_ENDIAN);
        int[] ints = {1, 0x01020304, -2, 123456789};
        bb.asIntBuffer().put(ints);
        int[] back = new int[4];
        bb.asIntBuffer().get(back);
        System.out.println("swapped ints: " + Arrays.toString(back) + " first byte " + bb.get(4));
        long[] longs = {0x0102030405060708L, -1L};
        LongBuffer lb = bb.asLongBuffer();
        lb.put(longs);
        long[] lback = new long[2];
        bb.asLongBuffer().get(lback);
        System.out.println("swapped longs: " + Long.toHexString(lback[0]) + " " + lback[1]);

        // Deep re-entry through a native (doPrivileged) ends in StackOverflowError.
        try { priv(); } catch (StackOverflowError e) {
            System.out.println("deep: StackOverflowError " + (depth > 100));
        }
        System.out.println("trace capped: " + (new Throwable().getStackTrace().length < 1025));
    }
}

interface IfA {}
interface IfB extends IfA {}
interface IfE {}
class IfC implements IfB, Runnable { public void run() {} }
class IfD extends IfC implements IfE, IfA {}

class Shapes {
    int v = 7; long w = 1L << 40; char c = 'z';
    int m1() { return -1; }
    int five() { return 5; }
    int b() { return -100; }
    int sh() { return 30000; }
    Object nul() { return null; }
    Shapes self() { return this; }
    boolean yes() { return true; }
    char ch() { return c; }
    long l() { return w; }
    static int acc(Shapes s) { return s.v; }
    static void set(Shapes s, int x) { s.v = x; }
    int sum() { return v + v + (int) (w >> 40); }
    static int fused(Shapes s, int k) {
        int r = k;
        if (k > 0) r += 2;
        return
            s.v + r;
    }
}
