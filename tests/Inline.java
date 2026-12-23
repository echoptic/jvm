/** Methods small enough that the compiler replaces calls with their code. */
public class Inline {
    static class Base {
        private int secret = 3;
        int i; long j; float f; double d; byte b; short s; char c; boolean z; Object o;
        int getI() { return i; } void setI(int v) { i = v; }
        long getJ() { return j; } void setJ(long v) { j = v; }
        float getF() { return f; } void setF(float v) { f = v; }
        double getD() { return d; } void setD(double v) { d = v; }
        byte getB() { return b; } void setB(int v) { b = (byte) v; }
        short getS() { return s; } void setS(int v) { s = (short) v; }
        char getC() { return c; } void setC(int v) { c = (char) v; }
        boolean getZ() { return z; } void setZ(boolean v) { z = v; }
        Object getO() { return o; } void setO(Object v) { o = v; }
        void mixed(long a, int x, double y, Object p) { j = a; i = x; d = y; o = p; }
        int kind() { return 1; }
        Object self() { return this; }
        int twice() { return kindOf() * 2; }
        private int kindOf() { return i + 5; }
        void nothing() { }
        String name() { return "base"; }
        long poly(long a, int s) { return (a << s) ^ (a >>> 3) + (int) a; }
    }
    static class Late extends Base {
        int kind() { return 2; }
        int getI() { return -i; }
        Object self() { return "late"; }
        void setO(Object v) { o = "[" + v + "]"; }
        String name() { return "late"; }
    }
    static class Holder {
        static int count;
        static int get() { return count; }
        static void set(int v) { count = v; }
        static double pi() { return 3.25; }
        static long big() { return 1L << 40; }
        static int neg(int a) { return -a; }
        static int second(long a, double b, int c) { return c; }
    }
    class Inner { int peek() { return hidden; } void poke(int v) { hidden = v; } }
    private int hidden = 7;
    static int peek(Base b) { return b.secret; }

    static long sum(Base b, int n) {
        long r = 0;
        for (int k = 0; k < n; k++) {
            b.setI(k); b.setJ(k * 3L); b.setF(k * 0.5f); b.setD(k * 0.25);
            b.setB(k); b.setS(k * 7); b.setC(k * 11); b.setZ((k & 1) == 0); b.setO(b.self());
            r += b.getI() + b.getJ() + (long) b.getF() + (long) b.getD() + b.getB() + b.getS() + b.getC();
            r += (b.getZ() ? 1 : 2) + b.kind() + b.twice() + b.name().length() + b.poly(r, k & 31);
            if (b.getO() == b) r++;
            b.nothing();
            b.mixed(r, k, 1.5, "m");
            r ^= b.j + b.i + (long) (b.d * 2) + b.o.hashCode();
            Holder.set(Holder.get() + 1);
            r += Holder.get() + (long) Holder.pi() + (Holder.big() >> 38) + Holder.neg(k) + Holder.second(1, 2, k);
        }
        return r;
    }
    static long inner(Inline x, int n) {
        Inner in = x.new Inner();
        long r = 0;
        for (int k = 0; k < n; k++) { in.poke(k + (int) r); r += in.peek(); }
        return r;
    }
    static int fail(Base b) { return b.getI(); }
    static int failStatic(Base b) { return peek(b); }
    static void where(Throwable t) {
        StackTraceElement[] s = t.getStackTrace();
        System.out.println(t.getClass().getName() + " in " + s[0].getMethodName() + " < " + s[1].getMethodName());
    }
    /** Old objects that get young references only through a setter. */
    static int garbage(int n) {
        Base[] old = new Base[64];
        for (int k = 0; k < old.length; k++) old[k] = new Base();
        int bad = 0;
        for (int k = 0; k < n; k++) {
            old[k & 63].setO(new int[] {k, k + 1, k + 2});
            int q = k - 40;
            if (q >= 0 && ((int[]) old[q & 63].getO())[1] != q + 1) bad++;
        }
        return bad;
    }

    public static void main(String[] a) {
        Base b = new Base();
        for (int r = 0; r < 30; r++) sum(b, 100);
        System.out.println(sum(b, 1000));
        // Loaded after sum() was compiled.
        Late l = new Late();
        System.out.println(sum(l, 1000) + " " + sum(b, 1000) + " " + Holder.count);
        System.out.println(inner(new Inline(), 50000));
        for (int k = 0; k < 20000; k++) { fail(b); failStatic(b); }
        try { fail(null); } catch (NullPointerException e) { where(e); }
        try { failStatic(null); } catch (NullPointerException e) { where(e); }
        System.out.println(garbage(3000000));
    }
}
