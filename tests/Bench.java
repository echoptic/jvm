import java.util.*;
import java.util.function.*;

/** Micro-benchmarks of the operations a game server spends its time on.
 *  Not part of tests/run.sh (timings vary); run directly. */
public class Bench {
    interface Shape { double area(); }
    static final class Sq implements Shape { final double s; Sq(double s) { this.s = s; } public double area() { return s * s; } }
    static final class Circ implements Shape { final double r; Circ(double r) { this.r = r; } public double area() { return 3.14159 * r * r; } }
    static abstract class Node { abstract int eval(); }
    static final class Lit extends Node { final int v; Lit(int v) { this.v = v; } int eval() { return v; } }
    static final class Add extends Node { final Node a, b; Add(Node a, Node b) { this.a = a; this.b = b; } int eval() { return a.eval() + b.eval(); } }
    static final class Vec { double x, y, z; Vec(double x, double y, double z) { this.x = x; this.y = y; this.z = z; }
        Vec add(Vec o) { return new Vec(x + o.x, y + o.y, z + o.z); } double dot(Vec o) { return x * o.x + y * o.y + z * o.z; } }

    static int fib(int n) { return n < 2 ? n : fib(n - 1) + fib(n - 2); }

    static long sink;

    static void time(String name, Runnable r) {
        long t0 = System.nanoTime();
        r.run();
        long ms = (System.nanoTime() - t0) / 1_000_000;
        System.out.printf("%-14s %6d ms%n", name, ms);
    }

    public static void main(String[] args) {
        long all = System.nanoTime();
        time("calls", () -> sink += fib(25));
        time("loops", () -> {
            int[] arr = new int[100_000];
            long sum = 0;
            for (int k = 0; k < 20; k++) for (int i = 0; i < arr.length; i++) { arr[i] += i ^ k; sum += arr[i]; }
            sink += sum;
        });
        time("virtual", () -> {
            Node n = new Lit(1);
            for (int i = 0; i < 12; i++) n = new Add(n, new Lit(i));
            long s = 0;
            for (int i = 0; i < 20_000; i++) s += n.eval();
            sink += s;
        });
        time("interface", () -> {
            Shape[] sh = new Shape[64];
            for (int i = 0; i < sh.length; i++) sh[i] = (i & 1) == 0 ? new Sq(i) : new Circ(i);
            double s = 0;
            for (int k = 0; k < 5_000; k++) for (Shape x : sh) s += x.area();
            sink += (long) s;
        });
        time("alloc", () -> {
            Vec acc = new Vec(0, 0, 0);
            Vec d = new Vec(1, 2, 3);
            for (int i = 0; i < 300_000; i++) acc = acc.add(d);
            sink += (long) acc.dot(d);
        });
        time("hashmap", () -> {
            HashMap<Integer, Integer> m = new HashMap<>();
            for (int i = 0; i < 100_000; i++) m.put(i, i * 2);
            long s = 0;
            for (int k = 0; k < 2; k++) for (int i = 0; i < 100_000; i++) s += m.get(i);
            sink += s;
        });
        time("strings", () -> {
            StringBuilder sb = new StringBuilder();
            for (int i = 0; i < 30_000; i++) { sb.append("item").append(i).append(','); }
            String s = sb.toString();
            sink += s.split(",").length + s.hashCode() + s.indexOf("item29999");
        });
        time("arraylist", () -> {
            ArrayList<String> l = new ArrayList<>();
            for (int i = 0; i < 50_000; i++) l.add(Integer.toString(i));
            Collections.sort(l);
            sink += l.get(1234).length();
        });
        time("math", () -> {
            double s = 0;
            for (int i = 1; i < 300_000; i++) s += Math.sqrt(i) * Math.sin(i) / (1.0 + Math.abs(Math.cos(i)));
            sink += (long) s;
        });
        time("longs", () -> {
            long x = 0x9E3779B97F4A7C15L, s = 0;
            for (int i = 0; i < 500_000; i++) { x ^= x << 13; x ^= x >>> 7; x ^= x << 17; s += x % 1000; }
            sink += s;
        });
        time("exceptions", () -> {
            int c = 0;
            for (int i = 0; i < 5_000; i++) { try { throw new IllegalStateException("x"); } catch (IllegalStateException e) { c++; } }
            sink += c;
        });
        time("synchronized", () -> {
            Object lock = new Object();
            long s = 0;
            for (int i = 0; i < 300_000; i++) synchronized (lock) { s += i; }
            sink += s;
        });
        time("lambdas", () -> {
            IntBinaryOperator op = (a, b) -> a * 31 + b;
            int h = 0;
            for (int i = 0; i < 300_000; i++) h = op.applyAsInt(h, i);
            sink += h;
        });
        time("streams", () -> {
            List<Integer> l = new ArrayList<>();
            for (int i = 0; i < 20_000; i++) l.add(i);
            sink += l.stream().filter(x -> x % 3 == 0).mapToLong(x -> x * 2L).sum();
        });
        System.out.printf("%-14s %6d ms%n", "TOTAL", (System.nanoTime() - all) / 1_000_000);
        if (sink == 42) System.out.println();
    }
}
