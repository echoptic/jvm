import java.util.*;

/**
 * Methods that the compiler puts into their callers although they branch,
 * loop, throw and catch: stack traces must still show every frame.
 */
public class Nested {
    static final int N = 6000;
    static StringBuilder out = new StringBuilder();
    static int[] arr = {1, 2, 3, 4};
    static Object lock = new Object();

    static String trace(Throwable t) {
        StringBuilder b = new StringBuilder(t.getClass().getSimpleName()).append('(').append(t.getMessage() == null || t instanceof NullPointerException || t instanceof ClassCastException || t instanceof IndexOutOfBoundsException || t instanceof NegativeArraySizeException ? "" : t.getMessage()).append(')');
        for (StackTraceElement e : t.getStackTrace())
            if (e.getClassName().startsWith("Nested")) b.append(' ').append(e.getMethodName()).append(':').append(e.getLineNumber());
        return b.toString();
    }

    // Implicit exceptions, three calls deep.
    static int at(int[] a, int i) { return a[i]; }
    static int at2(int[] a, int i) { int x = i + 1; return at(a, x - 1) + x - x; }
    static int div(int a, int b) { return a / b; }
    static long ldiv(long a, long b) { return a % b; }
    static String cast(Object o) { return (String) o; }
    static int len(Object o) { return cast(o).length(); }
    static int[] make(int n) { return new int[n]; }
    static void put(Object[] a, Object v) { a[0] = v; }
    static void raise(int i) {
        if (i < 0) throw new IllegalStateException("neg " + i);
    }
    static int mix(int k, int i, Object o) {
        raise(i);
        switch (k) {
            case 0: return at2(arr, i);
            case 1: return div(100, i);
            case 2: return (int) ldiv(100, i);
            case 3: return len(o);
            case 4: return make(3 - i).length;
            case 5: put(new Integer[1], o); return 1;
            default: return k;
        }
    }

    // Handlers in the callee, in the caller, and around both.
    static int inner(int k, int i, Object o) {
        try {
            return mix(k, i, o);
        } catch (ArithmeticException e) {
            return -1000 - e.getStackTrace().length + e.getStackTrace().length;
        }
    }
    static int middle(int k, int i, Object o) {
        int before = k * 3;
        long wide = i * 5L;
        try {
            return inner(k, i, o) + 1;
        } catch (ClassCastException | ArrayStoreException e) {
            last = e;
            return -2000 + before + (int) wide;
        } finally {
            finals++;
        }
    }
    static Throwable last;
    static int finals;
    static int outer(int k, int i, Object o) {
        double d = i * 0.5;
        String s = "s" + (k & 1);
        try {
            return middle(k, i, o) + s.length();
        } catch (IndexOutOfBoundsException e) {
            last = e;
            return -3000 + (int) (d * 2);
        } catch (NegativeArraySizeException e) {
            last = e;
            return -4000;
        }
    }
    static Throwable run(int k, int i, Object o) {
        try {
            last = null;
            int r = outer(k, i, o);
            out.append(r).append(' ');
            return last;
        } catch (RuntimeException e) {
            out.append("! ");
            return e;
        }
    }

    // Loops and allocation.
    static int count(int n) { int s = 0; for (int i = 0; i < n; i++) s += i & 3; return s; }
    static int find(int[] a, int v) { for (int i = 0; i < a.length; i++) if (a[i] == v) return i; return -1; }
    static Integer box(int i) { return i < 0 ? null : new Integer(i); }
    static List<Integer> list(int n) {
        List<Integer> l = new ArrayList<>();
        for (int i = 0; i < n; i++) l.add(box(i));
        return l;
    }
    static long loops(int n) {
        long r = 0;
        for (int i = 0; i < n; i++) {
            r += count(i & 15) * 3L + find(arr, i % 6) + list(i & 7).size();
            Integer b = box(i & 1023);
            r += b + (b.intValue() == (i & 1023) ? 1 : 100000);
        }
        return r;
    }

    // Overridable and overridden later.
    static class A {
        int v = 1;
        int f(int x) { if (x > 5) return v + x; return v - x; }
        int g(int[] a) { return a[v]; }
        int fact(int n) { return n < 2 ? 1 : n * fact(n - 1); }
    }
    static class B extends A {
        int f(int x) { if (x == 77) throw new UnsupportedOperationException("B"); return x * 2; }
        int g(int[] a) { return a[0] + super.g(a); }
    }
    static int virt(A a, int x) { return a.f(x) + a.g(arr) + a.fact(5); }

    // Monitors: released however the method is left.
    static int locked(int i) {
        synchronized (lock) {
            if (i == 13) throw new IllegalArgumentException("13");
            return i + 1;
        }
    }
    static int tryLocked(int i) {
        try { return locked(i); } catch (IllegalArgumentException e) { return Thread.holdsLock(lock) ? -1 : -2; }
    }

    // Who is on the stack?
    static StackTraceElement[] here(boolean b) { return b ? Thread.currentThread().getStackTrace() : null; }
    static StackTraceElement[] hereToo(boolean b) { StackTraceElement[] s = here(b); return s; }
    static StackTraceElement[] where(boolean b) {
        hereToo(false);
        return hereToo(b);
    }
    static double wide(long a, double b, int c, float d) { if (c > 3) return a * b; return a - b + c * d; }

    /** Never returns normally. */
    static int always(int i) { while (true) { if (i++ > 3) throw new RuntimeException("always " + i); } }
    static int caught(int i) { try { return always(i); } catch (RuntimeException e) { last = e; return e.getMessage().length(); } }

    static int deep(int n) { return n == 0 ? 0 : 1 + deeper(n - 1); }
    static int deeper(int n) { return n == 0 ? 0 : 1 + deep(n - 1); }
    static int overflow(int n) { return 1 + overflow2(n); }
    static int overflow2(int n) { return overflow(n) + 1; }

    public static void main(String[] args) {
        Object[] os = {"abc", 5, null};
        A a = new A();
        long sum = 0;
        // Warm up without a word, then with everything going wrong.
        for (int i = 0; i < N; i++) {
            out.setLength(0);
            for (int k = 0; k < 7; k++) run(k, 1 + i % 3, k == 5 ? (Object) 1 : "abc");
            sum += out.length() + virt(a, i & 7) + tryLocked(i & 7) + caught(i & 7) + deep(6) + (long) wide(i, 0.5, i & 7, 2f);
            where(false);
        }
        System.out.println(sum + " " + finals);
        System.out.println(loops(20000));
        for (int round = 0; round < 3; round++) {
            for (int k = 0; k < 7; k++)
                for (int i = -1; i < 6; i++)
                    for (Object o : os) {
                        out.setLength(0);
                        Throwable t = run(k, i, o);
                        if (round != 1) System.out.println(k + " " + i + " " + o + ": " + out + (t == null ? "" : trace(t)));
                    }
        }
        for (int i = 0; i < N; i++) { run(0, 9, null); run(1, 0, null); run(3, 1, 7); run(6, -1, null); }
        System.out.println(trace(run(0, 9, null)) + trace(run(3, 1, 7)) + trace(run(6, -1, null)) + finals);
        A b = new B();
        System.out.println(virt(b, 3) + " " + virt(a, 9) + " " + virt(b, 9));
        try { virt(b, 77); } catch (UnsupportedOperationException e) { System.out.println(trace(e)); }
        a.v = 9;
        try { virt(a, 1); } catch (IndexOutOfBoundsException e) { System.out.println(trace(e)); }
        b.v = -1;
        try { virt(b, 1); } catch (IndexOutOfBoundsException e) { System.out.println(trace(e)); }
        try { virt(null, 1); } catch (NullPointerException e) { System.out.println(trace(e)); }
        System.out.println(tryLocked(13) + " " + Thread.holdsLock(lock));
        try { locked(13); } catch (IllegalArgumentException e) { System.out.println(trace(e)); }
        for (StackTraceElement e : where(true)) if (e.getClassName().equals("Nested")) System.out.println(e);
        System.out.println(caught(1) + trace(last));
        System.out.println(wide(7, 2.5, 4, 1f) + " " + wide(7, 2.5, 3, 1.5f));
        try { overflow(1); } catch (StackOverflowError e) { System.out.println("overflow " + e.getStackTrace()[3].getMethodName().startsWith("overflow")); }
        System.out.println(deep(50));
    }
}
