import java.io.*;
import java.util.*;
import java.util.jar.*;
import java.util.zip.*;

public class ZipIo {
    static File dir = new File("out/zipio-tmp");

    public static void main(String[] args) throws Exception {
        deleteTree(dir);
        System.out.println("mkdirs " + dir.mkdirs() + " " + dir.isDirectory());

        // FileOutputStream / FileInputStream / append
        File f = new File(dir, "a.txt");
        try (FileOutputStream o = new FileOutputStream(f)) { o.write("hello\n".getBytes("UTF-8")); }
        try (FileOutputStream o = new FileOutputStream(f, true)) { o.write('x'); }
        System.out.println("len " + f.length() + " exists " + f.exists() + " file " + f.isFile());
        try (BufferedReader r = new BufferedReader(new FileReader(f))) {
            System.out.println("read [" + r.readLine() + "] [" + r.readLine() + "]");
        }
        try (FileInputStream in = new FileInputStream(f)) {
            System.out.println("available " + in.available() + " skip " + in.skip(2) + " next " + (char) in.read());
        }

        // RandomAccessFile
        File rf = new File(dir, "r.bin");
        try (RandomAccessFile raf = new RandomAccessFile(rf, "rw")) {
            raf.writeInt(0xCAFEBABE);
            raf.writeLong(1234567890123L);
            raf.seek(100);
            raf.writeUTF("tail");
            System.out.println("raf len " + raf.length() + " ptr " + raf.getFilePointer());
            raf.seek(4);
            System.out.println("raf long " + raf.readLong());
            raf.setLength(50);
            System.out.println("raf len2 " + raf.length());
        }
        try (RandomAccessFile raf = new RandomAccessFile(rf, "r")) {
            System.out.println("raf int " + Integer.toHexString(raf.readInt()));
        }
        try { new FileInputStream(new File(dir, "missing")); } catch (FileNotFoundException e) { System.out.println("FNF " + e.getMessage().endsWith("(No such file or directory)")); }

        // Directory operations
        File sub = new File(dir, "sub");
        System.out.println("mkdir " + sub.mkdir() + " again " + sub.mkdir());
        File renamed = new File(dir, "b.txt");
        System.out.println("rename " + f.renameTo(renamed) + " old " + f.exists() + " new " + renamed.exists());
        System.out.println("createNew " + new File(dir, "c").createNewFile() + " again " + new File(dir, "c").createNewFile());
        String[] names = dir.list();
        Arrays.sort(names);
        System.out.println("list " + Arrays.toString(names));
        System.out.println("setLastModified " + renamed.setLastModified(1000000000000L) + " " + renamed.lastModified());
        System.out.println("canonical " + new File(dir, "sub/../b.txt").getCanonicalPath().endsWith("zipio-tmp/b.txt"));
        System.out.println("space " + (dir.getTotalSpace() > 0) + " " + (dir.getUsableSpace() > 0));

        // Checksums
        byte[] data = new byte[100000];
        Random rnd = new Random(42);
        for (int i = 0; i < data.length; i++) data[i] = (byte) (rnd.nextInt(16) + 'a');
        CRC32 crc = new CRC32(); crc.update(data); crc.update(7);
        Adler32 ad = new Adler32(); ad.update(data); ad.update(7);
        System.out.println("crc " + crc.getValue() + " adler " + ad.getValue());

        // Deflater / Inflater round trips, small output buffers
        for (int level : new int[] { 0, 1, 6, 9 }) {
            for (boolean nowrap : new boolean[] { false, true }) {
                Deflater d = new Deflater(level, nowrap);
                d.setInput(data);
                d.finish();
                ByteArrayOutputStream bo = new ByteArrayOutputStream();
                byte[] buf = new byte[333];
                while (!d.finished()) bo.write(buf, 0, d.deflate(buf));
                d.end();
                byte[] comp = bo.toByteArray();
                Inflater inf = new Inflater(nowrap);
                byte[] out = new byte[data.length];
                int pos = 0, in = 0;
                while (!inf.finished()) {
                    if (inf.needsInput()) { int n = Math.min(77, comp.length - in); inf.setInput(comp, in, n); in += n; }
                    pos += inf.inflate(out, pos, Math.min(500, out.length - pos));
                }
                System.out.println("level " + level + " nowrap " + nowrap + " ok " + Arrays.equals(out, data)
                    + " compressed " + (comp.length < data.length) + " remaining " + inf.getRemaining()
                    + " adler " + (nowrap || inf.getAdler() == new Adler32() {{ update(data); }}.getValue()));
                inf.end();
            }
        }

        // GZIP round trip
        ByteArrayOutputStream gz = new ByteArrayOutputStream();
        try (GZIPOutputStream g = new GZIPOutputStream(gz)) { g.write(data); }
        try (GZIPInputStream g = new GZIPInputStream(new ByteArrayInputStream(gz.toByteArray()))) {
            System.out.println("gzip " + Arrays.equals(readAll(g), data));
        }

        // Write a jar with a manifest, read it with JarFile, ZipFile, ZipInputStream
        File jar = new File(dir, "t.jar");
        Manifest mf = new Manifest();
        mf.getMainAttributes().put(Attributes.Name.MANIFEST_VERSION, "1.0");
        mf.getMainAttributes().put(Attributes.Name.MAIN_CLASS, "com.example.Main");
        try (JarOutputStream jo = new JarOutputStream(new FileOutputStream(jar), mf)) {
            jo.putNextEntry(new JarEntry("data.txt"));
            jo.write(data);
            jo.closeEntry();
            ZipEntry stored = new ZipEntry("dir/stored.bin");
            stored.setMethod(ZipEntry.STORED);
            stored.setSize(3); stored.setCompressedSize(3);
            CRC32 c3 = new CRC32(); c3.update(new byte[] { 1, 2, 3 }); stored.setCrc(c3.getValue());
            jo.putNextEntry(stored);
            jo.write(new byte[] { 1, 2, 3 });
            jo.closeEntry();
        }
        try (JarFile jf = new JarFile(jar)) {
            System.out.println("jar main " + jf.getManifest().getMainAttributes().getValue("Main-Class") + " size " + jf.size());
            List<String> entries = new ArrayList<>();
            for (Enumeration<JarEntry> e = jf.entries(); e.hasMoreElements();) entries.add(e.nextElement().getName());
            System.out.println("entries " + entries);
            ZipEntry de = jf.getEntry("data.txt");
            System.out.println("entry size " + de.getSize() + " method " + de.getMethod() + " crc " + (de.getCrc() == crc32(data)));
            System.out.println("data " + Arrays.equals(readAll(jf.getInputStream(de)), data));
            System.out.println("stored " + Arrays.toString(readAll(jf.getInputStream(jf.getEntry("dir/stored.bin")))));
            System.out.println("dir lookup " + (jf.getEntry("dir") != null) + " missing " + jf.getEntry("nope"));
        }
        try (ZipInputStream zi = new ZipInputStream(new FileInputStream(jar))) {
            ZipEntry e;
            while ((e = zi.getNextEntry()) != null) System.out.println("zis " + e.getName() + " " + readAll(zi).length);
        }
        deleteTree(dir);
        System.out.println("cleaned " + !dir.exists());
    }

    static long crc32(byte[] b) { CRC32 c = new CRC32(); c.update(b); return c.getValue(); }

    static byte[] readAll(InputStream in) throws IOException {
        ByteArrayOutputStream bo = new ByteArrayOutputStream();
        byte[] buf = new byte[1000];
        int n;
        while ((n = in.read(buf)) > 0) bo.write(buf, 0, n);
        return bo.toByteArray();
    }

    static void deleteTree(File f) {
        File[] kids = f.listFiles();
        if (kids != null) for (File k : kids) deleteTree(k);
        f.delete();
    }
}
