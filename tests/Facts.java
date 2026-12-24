import java.util.*;

/** What the compiler concludes about values must stop being true when it stops being true. */
public class Facts {
    static class Node { int v; Node next; Node(int v, Node next) { this.v = v; this.next = next; } int get() { return v; } }
    static class Loud extends Node { Loud(int v, Node n) { super(v, n); } int get() { return v * 100; } }
    static class Quiet extends Node { Quiet(int v, Node n) { super(v, n); } }
    interface Shape { double area(); default String name() { return "shape"; } }
    static class Sq implements Shape { double s; Sq(double s) { this.s = s; } public double area() { return s * s; } }
    static class Ci implements Shape { double r; Ci(double r) { this.r = r; } public double area() { if (r < 0) throw new IllegalStateException("r " + r); return 3 * r * r; } public String name() { return "circle"; } }

    static Node list(int n) { Node l = null; for (int i = n; i > 0; i--) l = i % 7 == 0 ? new Loud(i, l) : i % 5 == 0 ? new Quiet(i, l) : new Node(i, l); return l; }

    // Not null before the loop and in its first rounds, but null in the end.
    static int walk(Node n) { int s = n.v; while (true) { try { n = n.next; s += n.v; } catch (NullPointerException e) { return s; } } }
    static int walkOut(Node n) { int s = n.v; for (;;) { s += n.v; n = n.next; } }
    static int branches(Node a, Node b, int k) {
        int s = a.v;
        if (k % 3 == 0) a = b; else if (k % 3 == 1) a = a.next;
        if (k % 2 == 0) s += 1000;
        try { s += a.v; } catch (NullPointerException e) { s = -s; }
        return s;
    }
    static int swapped(int[] a, int[] b, int i, int n) {
        int s = 0;
        for (int k = 0; k < n; k++) { s += a[i]; a[i] += k; int[] t = a; a = b; b = t; if (k == n - 1) i = 7; }
        try { return s + a[i] + b[i]; } catch (ArrayIndexOutOfBoundsException e) { return s + Integer.parseInt(e.getMessage().trim()); }
    }
    static String casts(Object o, Object p, int k) {
        String s = "";
        if (o instanceof String) { s += ((String) o).length(); if (k == 2) o = p; s += ((String) o).length(); }
        if (!(p instanceof Integer)) { if (k == 1) p = 5; }
        else s += (Integer) p + 1;
        for (int i = 0; i < 3; i++) { try { Integer q = (Integer) p; s += q; } catch (ClassCastException e) { s += "!"; } if (i == k) p = "x" + i; else if (i == k + 1) p = null; }
        return s;
    }
    // On-stack replacement happens in the inner loop; the outer one changes what the inner one keeps.
    static long nested(int n, int m) {
        long s = 0; int[] a = new int[16]; Node x = new Node(1, null); int c = 0; double f = .5; long g = 1;
        for (int i = 0; i < n; i++) {
            int[] z = a;
            for (int j = 0; j < m; j++) { s += z[j & 15] + x.v + c + (long) f + g; z[j & 7]++; if ((j & 1023) == 5) s ^= j; }
            if (i % 3 == 1) { a = new int[16 + i]; c++; f *= 1.5; g += i; }
            x = i % 4 == 2 ? new Loud(i, x) : x;
        }
        return s;
    }
    static int condAtEnd(int n) { int i = 0, s = 0; Integer last = null; do { if (i % 5 == 4) last = i; if (last != null) s += last; i++; } while (i < n); return s; }
    static int labels(int[][] g) {
        int s = 0;
        outer: for (int[] row : g) { if (row == null) { s += 7; continue; } for (int v : row) { if (v < 0) continue outer; if (v > 90) break outer; s += v; } s++; }
        return s;
    }
    static int switches(int k, Node n) {
        int s = 0;
        switch (k) { case 0: s = n.v; case 1: n = n == null ? null : n.next; case 2: s += 3; break; case 3: n = null; break; default: s = n.v * 2; }
        try { return s + n.v; } catch (NullPointerException e) { return s - 1; }
    }
    static int inHandler(int[] a, int n) {
        int i = 0, s = 0;
        while (i < n) { int at = i; try { at = i * 2; s += a[at]; if (i % 3 == 0) throw new Error("" + at); i++; } catch (Error e) { s += Integer.parseInt(e.getMessage()) + at; i += 2; } catch (RuntimeException e) { s -= at; i++; } finally { s ^= 1; } }
        return s;
    }
    static int calls(Node n) { int s = 0; for (; n != null; n = n.next) s += n.get(); return s; }
    static String areas(Shape[] l) { double s = 0; String e = ""; for (Shape x : l) { try { s += x.area(); if (s < 0) e += x.name(); } catch (RuntimeException t) { e += t.getMessage() + ";"; } } return s + e; }
    static int hashes(Object[] l, Object k) { int h = 0; for (Object o : l) { h = h * 31 + (o == null ? 0 : o.hashCode()); if (k.equals(o)) h++; if (o != null && o.equals(k)) h++; } return h; }
    static int even(int n) { return n == 0 ? 1 : odd(n - 1); }
    static int odd(int n) { return n == 0 ? 0 : even(n - 1); }
    static int fib(int n) { return n < 2 ? n : fib(n - 1) + fib(n - 2); }
    static int deep(int n) { return deep(n + 1) + 1; }
    static final int K = 12; static final long L = 1L << 40; static final boolean ON = K > 5; static final double D = 1.25; static final byte B = -3;
    static long constants(int x) { long r = 0; if (ON) r += K; if (K == 13) r += 1000; if (L > 5) r += L >> 38; r += (long) (D * x) + B; for (int i = 0; i < (ON ? 2 : 9); i++) r++; return r; }

    interface Test { Object run(int i); }
    static void check(String name, int n, Test t) {
        int h = 0; String last = "";
        for (int i = 0; i < n; i++) { Object r; try { r = t.run(i); } catch (Throwable e) { r = e.getClass().getName(); } last = String.valueOf(r); h = h * 31 + last.hashCode(); }
        System.out.println(name + " " + h + " " + last);
    }
    public static void main(String[] args) {
        Node l = list(40);
        check("walk", 3000, i -> walk(l));
        check("walkOut", 3000, i -> walkOut(l));
        check("branches", 6000, i -> branches(l, i % 5 == 0 ? null : l.next, i));
        check("swapped", 3000, i -> swapped(new int[8], new int[i % 4 + 4], i % 4, i % 6));
        check("casts", 6000, i -> casts(i % 2 == 0 ? "abc" : (Object) 7, i % 3 == 0 ? (Object) "de" : i % 3 == 1 ? (Object) i : null, i % 4));
        check("nested", 3, i -> nested(12, 5000 + i));
        check("condAtEnd", 2000, i -> condAtEnd(i % 40 + 1));
        int[][] g = {{1, 2, 3}, null, {4, -1, 5}, {}, {6, 7}, {8, 99, 1}, {5}};
        check("labels", 3000, i -> labels(i % 2 == 0 ? g : Arrays.copyOf(g, 5)));
        check("switches", 5000, i -> switches(i % 5, i % 7 == 0 ? null : i % 7 == 1 ? new Node(4, null) : l));
        check("inHandler", 3000, i -> inHandler(new int[]{5, 6, 7, 8, 9}, i % 9));
        Node plain = null; for (int i = 0; i < 30; i++) plain = new Node(i, plain); Node p = plain;
        check("calls", 3000, i -> calls(p));
        check("calls of others", 3000, i -> calls(l));
        class Late extends Node { Late(int v, Node n) { super(v, n); } int get() { return -v; } }
        check("calls of a new class", 100, i -> calls(new Late(3, p)));
        Shape[] sq = {new Sq(1), new Sq(2), new Sq(3)}, mixed = {new Sq(1), new Ci(2), null, new Ci(-1), new Sq(4), new Shape() { public double area() { return -100; } }};
        check("areas", 3000, i -> areas(sq));
        check("areas, mixed", 3000, i -> areas(mixed));
        Object[] keys = {"a", "bc", 5, 6L, null, new String("bc"), "", 'c', 1.5, Arrays.asList(1, 2), "a longer string than the others"};
        check("hashes", 5000, i -> hashes(keys, i % 3 == 0 ? "bc" : i % 3 == 1 ? (Object) 5 : new String("a longer string than the others")));
        check("recursion", 300, i -> even(i) + fib(i % 15));
        check("overflow", 3, i -> deep(0));
        check("constants", 3000, i -> constants(i));
        check("null receiver", 3000, i -> i % 2 == 0 ? (Object) ((Node) (i % 4 == 0 ? null : l)).get() : ((Shape) (i % 4 == 1 ? null : sq[0])).area());
    }
}
