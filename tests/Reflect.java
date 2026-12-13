import java.lang.reflect.Array;
public class Reflect {
  static void arrays() {
    int[] ia = new int[3]; Array.set(ia, 0, 5); Array.setByte(ia, 1, (byte)-3); Array.setChar(ia, 2, 'A');
    System.out.println(ia[0]+" "+ia[1]+" "+ia[2]+" "+Array.get(ia,1)+" "+Array.getLong(ia,2)+" "+Array.getDouble(ia,0));
    double[] da = new double[2]; Array.setFloat(da, 0, 1.5f); Array.set(da, 1, 7); System.out.println(da[0]+" "+da[1]);
    String[] sa = new String[2]; Array.set(sa, 0, "hi"); System.out.println(Array.get(sa,0)+" "+Array.getLength(sa));
    try { Array.set(sa, 1, 3); } catch (IllegalArgumentException e) { System.out.println("IAE " + e.getMessage()); }
    try { Array.get(sa, 5); } catch (ArrayIndexOutOfBoundsException e) { System.out.println("AIOOBE"); }
    try { Array.setInt(new byte[1], 0, 1); } catch (IllegalArgumentException e) { System.out.println("IAE2"); }
    try { Array.setByte(new char[1], 0, (byte)1); } catch (IllegalArgumentException e) { System.out.println("IAE3"); }
    boolean[] ba = new boolean[1]; Array.set(ba, 0, true); System.out.println(Array.getBoolean(ba,0)+" "+Array.get(ba,0));
    long[] la = new long[1]; Array.setLong(la, 0, 1L<<40); System.out.println(Array.getLong(la,0)+" "+Array.getFloat(la,0));
    int[][][] m = (int[][][]) Array.newInstance(int.class, 2, 3, 4); m[1][2][3] = 9; System.out.println(m.length+" "+m[1].length+" "+m[1][2].length+" "+m[1][2][3]);
    Object[][] o = (Object[][]) Array.newInstance(String.class, 2, 0); System.out.println(o.getClass().getName()+" "+o[1].length);
    char[] ca = {'z'}; System.out.println(Array.getInt(ca,0)+" "+Array.get(ca,0));
  }
  interface Gen<T> { T get(T x); }
  interface Str extends Gen<String> { String get(String x); }
  static void lambdas() {
    java.util.Comparator<String> c = (java.util.Comparator<String> & java.io.Serializable) (p, q) -> p.length() - q.length();
    System.out.println((c instanceof java.io.Serializable) + " " + c.compare("aa", "b"));
    Runnable r = (Runnable & Cloneable) () -> System.out.println("run");
    r.run(); System.out.println(r instanceof Cloneable);
    Str b = s -> s + "!";
    Gen<String> g = b;
    System.out.println(g.get("hi") + b.get("yo"));
    System.out.println(java.time.LocalDate.of(2020, 1, 2) + " " + java.time.Instant.ofEpochSecond(0));
  }
  static class SeedEntry { SeedEntry(Object o, int w) {} }
  public class Inner {}
  enum E { A }
  static void nested() {
    for (Class<?> c : Reflect.class.getDeclaredClasses())
      System.out.println(c.getName() + " | " + c.getSimpleName() + " | " + c.getEnclosingClass() + " | " + c.isMemberClass());
    Runnable r = new Runnable() { public void run() {} };
    class Local {}
    System.out.println(r.getClass().getSimpleName() + "|" + r.getClass().isAnonymousClass() + "|" + Local.class.getSimpleName() + "|" + Local.class.isLocalClass() + "|" + Local.class.getEnclosingMethod());
  }
  public static void main(String[] x) { arrays(); lambdas(); nested(); }
}
