import java.io.*;
import java.util.*;
import java.util.function.*;

public class Serial {
    static class Base { int b = 1; Base() { b = 5; } }
    static class Point extends Base implements Serializable {
        private static final long serialVersionUID = 1L;
        int x; double d; float f; long l; String s; int[] arr; double[] da; float[] fa;
        transient int skip = 9;
        List<String> list = new ArrayList<>();
        Map<String, Integer> map = new HashMap<>();
        Point next;
    }
    static class Custom implements Serializable {
        String v;
        private void writeObject(ObjectOutputStream o) throws IOException { o.defaultWriteObject(); o.writeInt(42); }
        private void readObject(ObjectInputStream i) throws IOException, ClassNotFoundException { i.defaultReadObject(); v = v + i.readInt(); }
    }
    enum Color { RED, GREEN }

    public static void main(String[] args) throws Exception {
        Point p = new Point();
        p.x = 3; p.d = 2.5; p.f = Float.NaN; p.l = 1L << 50; p.s = "hi"; p.arr = new int[]{1, 2, 3};
        p.da = new double[]{1.5, -0.0, Double.NaN, Double.MAX_VALUE}; p.fa = new float[]{3.25f, Float.MIN_VALUE};
        p.list.add("a"); p.map.put("k", 7); p.next = p; p.b = 77;
        Custom c = new Custom(); c.v = "v";
        ByteArrayOutputStream bos = new ByteArrayOutputStream();
        ObjectOutputStream out = new ObjectOutputStream(bos);
        out.writeObject(p); out.writeObject(c); out.writeObject(Color.GREEN); out.writeObject(new Date(0));
        out.writeObject(new double[]{0.1, 0.2}); out.writeObject(new TreeMap<>(Collections.singletonMap("z", 1L)));
        out.close();
        byte[] bytes = bos.toByteArray();
        System.out.println("bytes " + bytes.length);
        ObjectInputStream in = new ObjectInputStream(new ByteArrayInputStream(bytes));
        Point q = (Point) in.readObject();
        System.out.println(q.x + " " + q.d + " " + q.f + " " + q.l + " " + q.s + " " + Arrays.toString(q.arr) + " " + Arrays.toString(q.da) + " " + Arrays.toString(q.fa));
        System.out.println(q.skip + " " + q.list + " " + q.map + " " + (q.next == q) + " base " + q.b);
        System.out.println(((Custom) in.readObject()).v + " " + in.readObject() + " " + ((Date) in.readObject()).getTime());
        System.out.println(Arrays.toString((double[]) in.readObject()) + " " + in.readObject());
        // Lambda target taking a primitive that a boxed argument widens to.
        Function<Integer, Double> cbrt = Math::cbrt;
        System.out.println(cbrt.apply(27));
        Function<Integer, Long> widen = Long::valueOf;
        System.out.println(widen.apply(5));
        ToLongFunction<Integer> tl = Integer::intValue;
        System.out.println(tl.applyAsLong(6));
    }
}
