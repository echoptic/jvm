import java.lang.ref.*;
import java.util.*;

/** Weak, soft and phantom references, and what the JDK builds on them. */
public class Refs {
    static final class Big { final byte[] b = new byte[1000]; final int id; Big(int id) { this.id = id; } }
    static class Named extends WeakReference<Big> { final String name; Named(String n, Big b, ReferenceQueue<Big> q) { super(b, q); name = n; } }
    static Object keep;

    static List<Named> make(int n, ReferenceQueue<Big> q, List<Big> strong) {
        List<Named> l = new ArrayList<>();
        for (int i = 0; i < n; i++) { Big b = new Big(i); if (i % 10 == 0) strong.add(b); l.add(new Named("r" + i, b, q)); }
        return l;
    }
    static void churn(int mb) { for (int i = 0; i < mb * 10; i++) keep = new byte[100 << 10]; keep = null; }

    static void queues() throws Exception {
        ReferenceQueue<Big> q = new ReferenceQueue<>(); List<Big> strong = new ArrayList<>();
        List<Named> l = make(1000, q, strong);
        System.gc();
        Set<String> names = new TreeSet<>();
        for (Reference<?> r; (r = q.remove(2000)) != null; ) { if (r.get() != null) System.out.println("not cleared"); names.add(((Named) r).name); if (names.size() == 900) break; }
        int alive = 0; for (Named r : l) if (r.get() != null) { alive++; if (r.get().id % 10 != 0 || r.isEnqueued()) System.out.println("wrong one"); }
        System.out.println("enqueued " + names.size() + ", alive " + alive + ", strong " + strong.size() + ", more " + q.poll());
    }
    static void maps() throws Exception {
        Map<Object, String> m = new WeakHashMap<>(); Object[] keys = new Object[100];
        for (int i = 0; i < 5000; i++) { Object k = new Big(i); if (i < 100) keys[i] = k; m.put(k, "v" + i); }
        System.gc(); for (int i = 0; i < 100 && m.size() > 100; i++) Thread.sleep(10);
        int ok = 0; for (int i = 0; i < 100; i++) if (("v" + i).equals(m.get(keys[i]))) ok++;
        System.out.println("map " + m.size() + ", found " + ok);
    }
    static void soft() {
        List<SoftReference<Big>> l = new ArrayList<>(); for (int i = 0; i < 100; i++) l.add(new SoftReference<>(new Big(i)));
        System.gc(); int n = 0; for (SoftReference<Big> r : l) if (r.get() != null) n++;
        System.out.println("soft, with room: " + n);
        List<byte[]> fill = new ArrayList<>();
        try { while (true) fill.add(new byte[1 << 20]); } catch (OutOfMemoryError e) { fill = null; }
        n = 0; for (SoftReference<Big> r : l) if (r.get() != null) n++;
        System.out.println("soft, after running out: " + n);
    }
    static void phantom() throws Exception {
        ReferenceQueue<Object> q = new ReferenceQueue<>(); Object o = new Object();
        PhantomReference<Object> dead = new PhantomReference<>(new Object(), q), alive = new PhantomReference<>(o, q);
        System.gc(); Reference<?> r = q.remove(2000);
        System.out.println("phantom " + (r == dead) + " " + dead.get() + " " + alive.isEnqueued() + " " + (o != null));
    }
    /** References that get old, to objects that do not. */
    static void old() throws Exception {
        ReferenceQueue<Big> q = new ReferenceQueue<>(); WeakReference<?>[] refs = new WeakReference<?>[2000]; Big[] live = new Big[2000]; int seen = 0;
        Random rnd = new Random(1);
        for (int round = 0; round < 60; round++) {
            for (int i = 0; i < 300; i++) { int at = rnd.nextInt(2000); Big b = new Big(at); refs[at] = new WeakReference<>(b, q); live[at] = rnd.nextInt(3) == 0 ? b : null; }
            churn(2);
            for (int i = 0; i < 2000; i++) if (live[i] != null && (refs[i].get() != live[i] || live[i].id != i)) System.out.println("lost " + i);
            while (q.poll() != null) seen++;
        }
        System.gc(); Thread.sleep(50); while (q.poll() != null) seen++;
        int wrong = 0; for (int i = 0; i < 2000; i++) if (refs[i] != null && (refs[i].get() != null) != (live[i] != null)) wrong++;
        System.out.println("old " + (seen > 1000) + " " + wrong);
    }
    static void cleared() throws Exception {
        ReferenceQueue<Object> q = new ReferenceQueue<>(); WeakReference<Object> a = new WeakReference<>(new Object(), q), b = new WeakReference<>(new Object(), q);
        a.clear(); System.out.println("enqueue " + b.enqueue() + " " + b.enqueue() + " " + (q.poll() == b));
        System.gc(); Thread.sleep(50); System.out.println("cleared " + a.get() + " " + q.poll());
        Reference<Object> self = new WeakReference<>(null); System.gc(); System.out.println(self.get());
        ThreadLocal<String> t = ThreadLocal.withInitial(() -> "local"); t.get(); t = null; System.gc();
        ThreadLocal<String> u = ThreadLocal.withInitial(() -> "local"); System.out.println(u.get());
    }
    /** Far more than may exist at a time: their memory is freed by a phantom reference. */
    static void direct() {
        long sum = 0;
        for (int i = 0; i < 100; i++) { java.nio.ByteBuffer b = java.nio.ByteBuffer.allocateDirect(4 << 20); b.putInt(i * 4, i); sum += b.getInt(i * 4) + b.get((4 << 20) - 1); }
        System.out.println("direct " + sum);
    }
    public static void main(String[] args) throws Exception { queues(); maps(); phantom(); old(); cleared(); direct(); queues(); soft(); maps(); }
}
