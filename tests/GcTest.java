import java.util.*;

public class GcTest {
    static final class Node { long id; double weight; Node next; String tag; byte flag; Node(long id, Node next) { this.id = id; this.next = next; this.weight = id * 0.5; this.tag = "n" + id; this.flag = (byte) id; } }

    public static void main(String[] args) {
        // Long-lived objects whose identity hashes must survive compaction.
        Object[] keep = new Object[1000];
        int[] hashes = new int[keep.length];
        for (int i = 0; i < keep.length; i++) {
            keep[i] = (i % 3 == 0) ? new int[i % 17] : (i % 3 == 1 ? new Object() : "s" + i);
            hashes[i] = System.identityHashCode(keep[i]);
        }
        IdentityHashMap<Object, Integer> ihm = new IdentityHashMap<>();
        for (int i = 0; i < keep.length; i += 7) ihm.put(keep[i], i);

        Node survivor = null;
        long checksum = 0;
        Map<Integer, String> live = new HashMap<>();
        for (int round = 0; round < 200; round++) {
            // Lots of garbage per round.
            Node head = null;
            for (int i = 0; i < 2000; i++) head = new Node(i, head);
            long sum = 0;
            for (Node n = head; n != null; n = n.next) sum += n.id + n.flag + n.tag.length() + (long) n.weight;
            checksum += sum;
            StringBuilder sb = new StringBuilder();
            for (int i = 0; i < 200; i++) sb.append(i);
            checksum += sb.toString().hashCode();
            double[] ds = new double[500];
            for (int i = 0; i < ds.length; i++) ds[i] = i * 1.25;
            checksum += (long) ds[499];
            // A slowly growing live set.
            survivor = new Node(round, survivor);
            live.put(round, "value-" + round);
            if (round % 50 == 0) live.keySet().removeIf(k -> k % 2 == 1);
            if (round % 20 == 0) System.gc();
        }
        int bad = 0;
        for (int i = 0; i < keep.length; i++) if (System.identityHashCode(keep[i]) != hashes[i]) bad++;
        for (Map.Entry<Object, Integer> e : ihm.entrySet()) if (keep[e.getValue()] != e.getKey()) bad++;
        for (int i = 0; i < keep.length; i += 3) if (((int[]) keep[i]).length != i % 17) bad++;
        for (int i = 2; i < keep.length; i += 3) if (!keep[i].equals("s" + i)) bad++;
        int count = 0; long ids = 0;
        for (Node n = survivor; n != null; n = n.next) { count++; ids += n.id; if (!n.tag.equals("n" + n.id) || n.weight != n.id * 0.5) bad++; }
        System.out.println("checksum=" + checksum + " survivors=" + count + " ids=" + ids + " live=" + live.size() + " " + live.get(199) + " bad=" + bad + " ihm=" + ihm.size());
    }
}
