import java.io.*;
import java.net.*;
import java.nio.ByteBuffer;
import java.nio.channels.*;
import java.util.*;
import java.util.concurrent.*;
import java.util.concurrent.atomic.*;

public class Threads {
    static int counter;
    static final Object lock = new Object();

    static synchronized void bump() { counter++; }

    public static void main(String[] args) throws Exception {
        // start/join with synchronized blocks and methods
        Thread[] ts = new Thread[4];
        for (int i = 0; i < ts.length; i++) {
            ts[i] = new Thread(() -> {
                for (int k = 0; k < 20000; k++) {
                    synchronized (Threads.class) { counter++; }
                    bump();
                }
            }, "worker-" + i);
            ts[i].start();
        }
        for (Thread t : ts) t.join();
        System.out.println("counter " + counter);
        System.out.println("alive after join " + ts[0].isAlive() + " state " + ts[0].getState());

        // wait/notify producer-consumer
        final LinkedList<Integer> q = new LinkedList<>();
        Thread producer = new Thread(() -> {
            for (int i = 1; i <= 100; i++) {
                synchronized (q) {
                    while (q.size() >= 5) { try { q.wait(); } catch (InterruptedException e) { return; } }
                    q.add(i);
                    q.notifyAll();
                }
            }
        });
        producer.start();
        long sum = 0;
        for (int n = 0; n < 100; n++) {
            synchronized (q) {
                while (q.isEmpty()) q.wait();
                sum += q.removeFirst();
                q.notifyAll();
            }
        }
        producer.join();
        System.out.println("sum " + sum);

        // executor + futures + latch + atomics
        ExecutorService ex = Executors.newFixedThreadPool(3);
        List<Future<Integer>> fs = new ArrayList<>();
        for (int i = 0; i < 10; i++) {
            final int n = i;
            fs.add(ex.submit(() -> n * n));
        }
        int total = 0;
        for (Future<Integer> f : fs) total += f.get();
        System.out.println("futures " + total);
        CountDownLatch latch = new CountDownLatch(5);
        AtomicInteger ai = new AtomicInteger();
        for (int i = 0; i < 5; i++) ex.execute(() -> { ai.incrementAndGet(); latch.countDown(); });
        System.out.println("latch " + latch.await(10, TimeUnit.SECONDS) + " " + ai.get());
        ConcurrentHashMap<Integer, Integer> chm = new ConcurrentHashMap<>();
        List<Callable<Void>> jobs = new ArrayList<>();
        for (int i = 0; i < 3; i++) {
            final int base = i * 1000;
            jobs.add(() -> { for (int k = 0; k < 1000; k++) chm.merge(k % 100, 1, Integer::sum); return null; });
        }
        ex.invokeAll(jobs);
        System.out.println("chm " + chm.size() + " " + chm.get(7));
        ex.shutdown();
        System.out.println("terminated " + ex.awaitTermination(10, TimeUnit.SECONDS));

        // sleep + interrupt
        Thread sleeper = new Thread(() -> {
            try { Thread.sleep(60000); System.out.println("not interrupted"); }
            catch (InterruptedException e) { System.out.println("sleep interrupted"); }
        });
        sleeper.start();
        Thread.sleep(50);
        sleeper.interrupt();
        sleeper.join();
        long t0 = System.nanoTime();
        Thread.sleep(100);
        System.out.println("slept " + ((System.nanoTime() - t0) >= 90_000_000L));

        // park/unpark via SynchronousQueue
        SynchronousQueue<String> sq = new SynchronousQueue<>();
        new Thread(() -> { try { sq.put("handoff"); } catch (InterruptedException e) {} }).start();
        System.out.println(sq.take());

        // uncaught exception in a thread
        Thread bad = new Thread(() -> { throw new IllegalStateException("boom"); });
        bad.setUncaughtExceptionHandler((th, e) -> System.out.println("handler got " + e.getMessage()));
        bad.start();
        bad.join();

        // processes
        Process p = new ProcessBuilder("sh", "-c", "echo out; echo err 1>&2; exit 3").start();
        BufferedReader r = new BufferedReader(new InputStreamReader(p.getInputStream()));
        BufferedReader e = new BufferedReader(new InputStreamReader(p.getErrorStream()));
        System.out.println("proc " + r.readLine() + " " + e.readLine() + " exit " + p.waitFor());
        try {
            new ProcessBuilder("/nonexistent/program").start();
        } catch (IOException ioe) {
            System.out.println("exec failed: " + (ioe.getMessage().contains("No such file") ? "ENOENT" : ioe.getMessage()));
        }

        // NIO: a selector-driven echo server on loopback
        ServerSocketChannel server = ServerSocketChannel.open();
        server.bind(new InetSocketAddress(InetAddress.getLoopbackAddress(), 0));
        int port = ((InetSocketAddress) server.getLocalAddress()).getPort();
        server.configureBlocking(false);
        Selector sel = Selector.open();
        server.register(sel, SelectionKey.OP_ACCEPT);
        Thread client = new Thread(() -> {
            try (SocketChannel c = SocketChannel.open(new InetSocketAddress("127.0.0.1", port))) {
                c.write(ByteBuffer.wrap("ping".getBytes("UTF-8")));
                ByteBuffer in = ByteBuffer.allocate(16);
                while (in.position() < 4) if (c.read(in) < 0) break;
                System.out.println("client got " + new String(in.array(), 0, in.position(), "UTF-8"));
            } catch (IOException ioe) { ioe.printStackTrace(); }
        });
        client.start();
        boolean done = false;
        while (!done) {
            sel.select(5000);
            Iterator<SelectionKey> it = sel.selectedKeys().iterator();
            while (it.hasNext()) {
                SelectionKey k = it.next();
                it.remove();
                if (k.isAcceptable()) {
                    SocketChannel c = server.accept();
                    c.configureBlocking(false);
                    c.register(sel, SelectionKey.OP_READ);
                } else if (k.isReadable()) {
                    SocketChannel c = (SocketChannel) k.channel();
                    ByteBuffer b = ByteBuffer.allocate(16);
                    int n = c.read(b);
                    if (n > 0) {
                        b.flip();
                        String s = new String(b.array(), 0, b.limit(), "UTF-8");
                        c.write(ByteBuffer.wrap(s.toUpperCase().getBytes("UTF-8")));
                    } else {
                        c.close();
                        done = true;
                    }
                }
            }
        }
        client.join();
        sel.close();
        server.close();

        // classic sockets via channels' adaptors
        try (ServerSocket ss = new ServerSocket(0, 50, InetAddress.getLoopbackAddress())) {
            Thread cl = new Thread(() -> {
                try (Socket s = new Socket(InetAddress.getLoopbackAddress(), ss.getLocalPort())) {
                    s.getOutputStream().write(42);
                } catch (IOException ioe) { ioe.printStackTrace(); }
            });
            cl.start();
            try (Socket s = ss.accept()) { System.out.println("socket read " + s.getInputStream().read()); }
            cl.join();
        } catch (Throwable t) {
            System.out.println("classic sockets: " + t);
        }

        // a non-daemon thread outlives main
        new Thread(() -> {
            try { Thread.sleep(100); } catch (InterruptedException ie) {}
            System.out.println("last words");
        }).start();
        System.out.println("main done");
    }
}
