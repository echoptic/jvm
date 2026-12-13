import java.util.*;
import java.util.function.*;

public class Tests {
    interface Shape { double area(); default String describe() { return getClass().getSimpleName() + " area=" + area(); } }
    static abstract class Base implements Shape { abstract String name(); public String toString() { return "Base(" + name() + ")"; } }
    static class Circle extends Base { final double r; Circle(double r) { this.r = r; } public double area() { return Math.PI * r * r; } String name() { return "circle"; } }
    static class Rect extends Base { final int w, h; Rect(int w, int h) { this.w = w; this.h = h; } public double area() { return w * h; } String name() { return "rect"; } }
    enum Color { RED, GREEN, BLUE; Color next() { return values()[(ordinal() + 1) % values().length]; } }

    static int counter;
    static { counter = 42; }

    static class MyException extends RuntimeException { MyException(String m, Throwable c) { super(m, c); } }

    static long fib(int n) { return n < 2 ? n : fib(n - 1) + fib(n - 2); }

    static int depth(int n) { return depth(n + 1) + 1; }

    public static void main(String[] args) throws Exception {
        // arithmetic edge cases
        System.out.println("int ops: " + (Integer.MAX_VALUE + 1) + " " + (Integer.MIN_VALUE / -1) + " " + (Integer.MIN_VALUE % -1) + " " + (-7 / 2) + " " + (-7 % 2) + " " + (-7 >> 1) + " " + (-7 >>> 28) + " " + (1 << 33));
        System.out.println("long ops: " + (Long.MAX_VALUE + 1) + " " + (Long.MIN_VALUE / -1) + " " + (-7L / 2) + " " + (1L << 65) + " " + (-1L >>> 60) + " " + (123456789L * 987654321L));
        System.out.println("float: " + (0.1f + 0.2f) + " " + (1.0f / 0) + " " + (0.0f / 0) + " " + (float) 1e40 + " " + (int) Float.NaN + " " + (int) 1e20f + " " + (long) -1e30 + " " + 5.5f % 2);
        System.out.println("double: " + (0.1 + 0.2) + " " + Math.sqrt(2) + " " + Math.pow(2, 0.5) + " " + Math.sin(1) + " " + (double) Long.MAX_VALUE + " " + 1e-5 + " " + 100.0 + " " + 1234567890123.0);
        System.out.println("casts: " + (byte) 200 + " " + (short) 70000 + " " + (char) 65 + " " + (int) 'z' + " " + (byte) -129 + " " + (int) 3.99 + " " + (int) -3.99 + " " + Math.round(2.5) + " " + Math.round(-2.5));
        System.out.println("compare: " + Double.compare(0.0, -0.0) + " " + (0.0 == -0.0) + " " + (Double.NaN == Double.NaN) + " " + Long.compare(5, 3) + " " + Integer.toBinaryString(-8 >>> 28) + " " + Integer.toHexString(255) + " " + Long.toString(-255L, 16));
        System.out.println("parse: " + Integer.parseInt("-1234") + " " + Long.parseLong("9876543210") + " " + Double.parseDouble("3.25") + " " + Integer.valueOf(127) + " " + Boolean.parseBoolean("TRUE"));

        // strings
        String s = "Hello, Wörld! ☃";
        System.out.println(s + " len=" + s.length() + " upper=" + s.toUpperCase() + " idx=" + s.indexOf("Wö") + " sub=" + s.substring(7, 12) + " hash=" + s.hashCode());
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < 10; i++) sb.append(i).append(',');
        sb.setLength(sb.length() - 1);
        System.out.println(sb.reverse() + " " + String.join("-", "a", "b", "c") + " " + "a,b,,c".split(",").length + " " + "  trim  ".trim() + "|" + " x ".isEmpty());
        String a1 = "intern", a2 = new String("intern");
        System.out.println("intern: " + (a1 == a2) + " " + (a1 == a2.intern()) + " " + a1.equals(a2) + " " + "abc".compareTo("abd") + " " + "😀".length() + " " + "😀".codePointAt(0));
        switch (args.length > 99 ? "x" : "beta") { case "alpha": System.out.println("alpha"); break; case "beta": System.out.println("switch on string: beta"); break; default: System.out.println("default"); }

        // objects, interfaces, default methods, virtual dispatch
        List<Shape> shapes = new ArrayList<>();
        shapes.add(new Circle(1)); shapes.add(new Rect(3, 4)); shapes.add(new Circle(0.5));
        double total = 0;
        for (Shape sh : shapes) { total += sh.area(); System.out.println(sh.describe() + " " + sh); }
        System.out.println("total area " + total + " instanceof " + (shapes.get(1) instanceof Rect) + " " + (shapes.get(1) instanceof Circle));

        // enums
        Color c = Color.RED;
        for (int i = 0; i < 4; i++) { System.out.print(c + ":" + c.ordinal() + " "); c = c.next(); }
        System.out.println(Color.valueOf("BLUE").name() + " " + Arrays.toString(Color.values()));
        EnumMap<Color, Integer> em = new EnumMap<>(Color.class);
        em.put(Color.GREEN, 2); em.put(Color.RED, 1);
        System.out.println("enummap " + em);

        // arrays
        int[][] grid = new int[3][4];
        for (int i = 0; i < 3; i++) for (int j = 0; j < 4; j++) grid[i][j] = i * j;
        System.out.println("grid " + Arrays.deepToString(grid));
        long[] longs = {5, 3, 9, 1, -2};
        Arrays.sort(longs);
        String[] names = {"pear", "apple", "fig", "banana"};
        Arrays.sort(names);
        System.out.println(Arrays.toString(longs) + " " + Arrays.toString(names) + " " + Arrays.toString(Arrays.copyOf(names, 6)));
        char[] chars = "zyx".toCharArray(); Arrays.sort(chars);
        boolean[] flags = new boolean[3]; flags[1] = true;
        double[] ds = {1.5, -2.25};
        System.out.println(new String(chars) + " " + Arrays.toString(flags) + " " + Arrays.toString(ds) + " " + grid.getClass().getName() + " " + names.getClass().getSimpleName() + " " + int.class);
        Object[] objs = new Integer[1];
        try { objs[0] = "str"; } catch (ArrayStoreException e) { System.out.println("ArrayStoreException " + e.getMessage()); }

        // collections
        Map<String, Integer> freq = new HashMap<>();
        for (String w : "the quick brown fox jumps over the lazy dog the end".split(" ")) freq.merge(w, 1, Integer::sum);
        System.out.println("freq " + new TreeMap<>(freq));
        Deque<Integer> dq = new ArrayDeque<>();
        for (int i = 0; i < 5; i++) { dq.addFirst(i); dq.addLast(i * 10); }
        System.out.println("deque " + dq + " " + new LinkedList<>(Arrays.asList(3, 1, 2)) + " " + new HashSet<>(Arrays.asList(1, 2, 3, 2, 1)));
        PriorityQueue<Integer> pq = new PriorityQueue<>(Collections.reverseOrder());
        pq.addAll(Arrays.asList(5, 1, 8, 3)); StringBuilder ps = new StringBuilder();
        while (!pq.isEmpty()) ps.append(pq.poll()).append(' ');
        System.out.println("pq " + ps);

        // lambdas, method references, streams
        Function<Integer, Integer> sq = x -> x * x;
        BiFunction<Integer, Integer, Integer> add = Integer::sum;
        Supplier<List<String>> sup = ArrayList::new;
        int base = 100;
        IntBinaryOperator capt = (x, y) -> x * y + base;
        List<String> made = sup.get(); made.add("made");
        System.out.println("lambda " + sq.apply(7) + " " + add.apply(2, 3) + " " + made + " " + capt.applyAsInt(3, 4) + " " + sq.andThen(x -> x + 1).apply(3));
        List<Integer> nums = new ArrayList<>();
        for (int i = 1; i <= 10; i++) nums.add(i);
        nums.removeIf(x -> x % 3 == 0);
        nums.sort((x, y) -> y - x);
        System.out.println("sorted " + nums);
        Runnable r = () -> System.out.println("runnable ran, counter=" + counter);
        r.run();
        System.out.println("stream " + nums.stream().filter(x -> x % 2 == 0).map(x -> x * 10).reduce(0, Integer::sum) + " " + java.util.stream.IntStream.rangeClosed(1, 5).sum());

        // exceptions
        try { int z = 0; System.out.println(10 / z); } catch (ArithmeticException e) { System.out.println("caught " + e); }
        try { Object o = "x"; Integer i = (Integer) o; } catch (ClassCastException e) { System.out.println("caught " + e); }
        try { int[] arr = new int[2]; arr[5] = 1; } catch (ArrayIndexOutOfBoundsException e) { System.out.println("caught " + e); }
        try { String n = null; n.length(); } catch (NullPointerException e) { System.out.println("caught NPE"); }
        try { new int[-1].clone(); } catch (NegativeArraySizeException e) { System.out.println("caught " + e); }
        try { depth(0); } catch (StackOverflowError e) { System.out.println("caught StackOverflowError"); }
        try {
            try { throw new IllegalStateException("inner"); }
            finally { System.out.println("finally ran"); }
        } catch (IllegalStateException e) {
            MyException me = new MyException("wrapped", e);
            StackTraceElement top = me.getStackTrace()[0];
            System.out.println("chained: " + me.getMessage() + " cause=" + me.getCause().getMessage() + " at " + top.getMethodName() + ":" + top.getLineNumber());
        }
        try { Class.forName("does.not.Exist"); } catch (ClassNotFoundException e) { System.out.println("caught " + e); }

        // misc
        System.out.println("fib(20)=" + fib(20) + " counter=" + counter);
        Object lock = new Object();
        synchronized (lock) { counter++; }
        Integer boxed = 1000, boxed2 = 1000;
        System.out.println("boxing " + boxed.equals(boxed2) + " " + (Integer.valueOf(100) == Integer.valueOf(100)) + " " + Character.isDigit('7') + " " + Character.toUpperCase('q'));
        Thread th = new Thread(() -> System.out.println("thread body ran"));
        th.start(); th.join();
        System.out.println("String.format " + String.format("%5d|%-6s|%.3f|%x", 42, "ab", Math.E, 255));
        StringBuilder big = new StringBuilder();
        for (int i = 0; i < 1000; i++) big.append((char) ('a' + i % 26));
        System.out.println("big " + big.length() + " " + big.substring(990));
        System.out.println("hashCode stable: " + (lock.hashCode() == lock.hashCode()) + " " + Objects.hash(1, 2, 3) + " " + Arrays.hashCode(new int[]{1, 2}) + " " + Long.hashCode(1L << 40) + " " + Double.hashCode(1.5));
        System.out.println("done");
    }
}
