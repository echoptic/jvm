import java.util.*;
import java.util.concurrent.*;
import java.util.stream.*;

/** Threads that really compete for monitors: no wakeup may get lost. */
public class Contend {
    static int shared;
    static final Object lock = new Object();

    static synchronized void bump(int spin) {
        int x = shared;
        for (int i = 0; i < spin; i++) x += i ^ x;
        shared++;
        sink = x;
    }
    static volatile int sink;

    public static void main(String[] a) throws Exception {
        Thread[] ts = new Thread[6];
        for (int i = 0; i < ts.length; i++) {
            ts[i] = new Thread(() -> {
                for (int j = 0; j < 300; j++) {
                    bump(20000);
                    if (j % 50 == 0) synchronized (lock) {
                        try { Thread.sleep(1); } catch (InterruptedException e) { throw new Error(e); }
                    }
                }
            });
            ts[i].start();
        }
        for (Thread t : ts) t.join();
        System.out.println("bumps " + shared);

        List<Integer> in = IntStream.range(0, 20000).boxed().collect(Collectors.toList());
        for (int r = 0; r < 20; r++) {
            Map<Integer, Integer> m = Collections.synchronizedMap(new HashMap<>());
            in.parallelStream().forEach(x -> m.merge(x % 100, 1, Integer::sum));
            if (m.size() != 100 || m.get(7) != 200) throw new Error("round " + r + ": " + m.get(7));
        }
        System.out.println("parallel ok");

        BlockingQueue<Integer> q = new ArrayBlockingQueue<>(4);
        Thread p = new Thread(() -> {
            try { for (int i = 1; i <= 5000; i++) q.put(i); } catch (InterruptedException e) { throw new Error(e); }
        });
        p.start();
        long sum = 0;
        for (int i = 0; i < 5000; i++) sum += q.take();
        System.out.println("queue " + sum);
    }
}
