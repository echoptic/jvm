import java.util.*;
public class Misc {
    interface Greeter { String greet(String n); static Greeter polite() { return n -> "Dear " + n; } }
    static class Inner {}
    class NonStatic { int v = 7; }
    static int sInit = init("static field");
    static int init(String what) { System.out.println("init " + what); return 1; }
    static class Lazy { static { System.out.println("Lazy initialized"); } static int X = 5; }
    public static void main(String[] args) throws Exception {
        Object anon = new Object() { public String toString() { return "anon!"; } };
        class Local {}
        System.out.println(Inner.class.getSimpleName() + "|" + Inner.class.getName() + "|" + anon.getClass().getSimpleName() + "|" + anon.getClass().getName() + "|" + Local.class.getSimpleName() + "|" + anon + "|" + Inner.class.isMemberClass() + "|" + java.lang.reflect.Modifier.toString(Inner.class.getModifiers()));
        System.out.println(Greeter.polite().greet("Ada") + " " + new Misc().new NonStatic().v);
        System.out.println("before lazy"); System.out.println(Lazy.X);
        long l = 0x7fffffffL; int shift = 40; char ch = 'A'; ch += 2; short sh = Short.MAX_VALUE; sh++;
        System.out.println((l << shift) + " " + ch + " " + sh + " " + (5 & 3 | 8 ^ 2) + " " + (~7) + " " + Long.numberOfTrailingZeros(64) + " " + Integer.bitCount(255) + " " + Integer.reverse(1));
        StringBuilder sb = new StringBuilder();
        outer: for (int i = 0; i < 5; i++) { for (int j = 0; j < 5; j++) { if (j == 3) continue outer; if (i == 3) break outer; sb.append(i).append(j).append(' '); } }
        System.out.println(sb);
        switch (3) { case 1: case 2: System.out.println("small"); break; case 3: System.out.println("three"); default: System.out.println("fallthrough"); }
        int[] big = new int[1 << 20]; big[big.length - 1] = 9; System.out.println(big.length + " " + big[big.length - 1]);
        Iterator<Integer> it = Arrays.asList(1, 2, 3).iterator(); int s = 0; while (it.hasNext()) s += it.next(); System.out.println(s);
        System.out.println(Objects.requireNonNull("ok") + " " + Optional.ofNullable(null).orElse("empty") + " " + new Random(42).nextInt(100) + " " + Math.max(3, 7) + " " + Math.abs(-2.5) + " " + Math.floorMod(-7, 3));
        throw new IllegalArgumentException("boom at the end");
    }
}
