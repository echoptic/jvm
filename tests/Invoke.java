import java.lang.invoke.*;
import java.lang.reflect.*;
import java.util.*;

public class Invoke {
    private int x = 7;
    private static String sfield = "static";
    long big = 1L << 40;
    public Invoke() {}
    public Invoke(int x) { this.x = x; }
    public int getX() { return x; }
    private String secret(String a, int b) { return a + b; }
    static int add(int a, int b) { return a + b; }
    static long addL(long a, int b) { return a + b; }
    static double mix(int a, long b, double c, float d) { return a + b + c + d; }
    static String varargs(String... s) { return String.join(",", s); }
    interface Shape { double area(); }
    static class Sq implements Shape { double s; Sq(double s) { this.s = s; } public double area() { return s * s; } }
    static class Base { String who() { return "base"; } }
    static class Derived extends Base { String who() { return "derived"; } }

    public static void main(String[] args) throws Throwable {
        MethodHandles.Lookup l = MethodHandles.lookup();
        MethodHandle add = l.findStatic(Invoke.class, "add", MethodType.methodType(int.class, int.class, int.class));
        System.out.println("add " + (int) add.invokeExact(2, 3));
        System.out.println("add generic " + add.invoke(4, 5));
        System.out.println("addL " + (long) l.findStatic(Invoke.class, "addL", MethodType.methodType(long.class, long.class, int.class)).invokeExact(1L << 33, 1));
        System.out.println("mix " + (double) l.findStatic(Invoke.class, "mix", MethodType.methodType(double.class, int.class, long.class, double.class, float.class)).invokeExact(1, 2L, 3.5, 4.5f));
        MethodHandle getX = l.findVirtual(Invoke.class, "getX", MethodType.methodType(int.class));
        Invoke o = new Invoke(42);
        System.out.println("getX " + (int) getX.invokeExact(o));
        MethodHandle secret = l.findVirtual(Invoke.class, "secret", MethodType.methodType(String.class, String.class, int.class));
        System.out.println("secret " + (String) secret.invokeExact(o, "n", 1));
        MethodHandle ctor = l.findConstructor(Invoke.class, MethodType.methodType(void.class, int.class));
        System.out.println("ctor " + ((Invoke) ctor.invoke(9)).x);
        MethodHandle getter = l.findGetter(Invoke.class, "x", int.class);
        MethodHandle setter = l.findSetter(Invoke.class, "x", int.class);
        setter.invokeExact(o, 99);
        System.out.println("field " + (int) getter.invokeExact(o));
        System.out.println("long field " + (long) l.findGetter(Invoke.class, "big", long.class).invokeExact(o));
        MethodHandle sget = l.findStaticGetter(Invoke.class, "sfield", String.class);
        l.findStaticSetter(Invoke.class, "sfield", String.class).invokeExact("changed");
        System.out.println("static field " + (String) sget.invokeExact());
        MethodHandle area = l.findVirtual(Shape.class, "area", MethodType.methodType(double.class));
        System.out.println("iface " + (double) area.invokeExact((Shape) new Sq(3)));
        MethodHandle who = l.findVirtual(Base.class, "who", MethodType.methodType(String.class));
        System.out.println("virtual " + (String) who.invokeExact((Base) new Derived()));
        MethodHandle bound = getX.bindTo(new Invoke(5));
        System.out.println("bound " + (int) bound.invokeExact());
        MethodHandle ins = MethodHandles.insertArguments(add, 0, 100);
        System.out.println("insert " + (int) ins.invokeExact(1));
        MethodHandle filt = MethodHandles.filterReturnValue(add, l.findStatic(String.class, "valueOf", MethodType.methodType(String.class, int.class)));
        System.out.println("filter " + (String) filt.invokeExact(1, 2));
        MethodHandle drop = MethodHandles.dropArguments(add, 0, String.class);
        System.out.println("drop " + (int) drop.invokeExact("x", 3, 4));
        MethodHandle spread = add.asSpreader(Object[].class, 2);
        System.out.println("spread " + spread.invoke(new Object[]{6, 7}));
        MethodHandle va = l.findStatic(Invoke.class, "varargs", MethodType.methodType(String.class, String[].class));
        System.out.println("varargs " + va.invoke("a", "b", "c"));
        System.out.println("withArgs " + add.invokeWithArguments(10, 20));
        MethodHandle cst = MethodHandles.constant(String.class, "k");
        System.out.println("constant " + (String) cst.invokeExact());
        MethodHandle gwt = MethodHandles.guardWithTest(
            l.findStatic(Invoke.class, "isEven", MethodType.methodType(boolean.class, int.class)),
            MethodHandles.dropArguments(MethodHandles.constant(String.class, "even"), 0, int.class),
            MethodHandles.dropArguments(MethodHandles.constant(String.class, "odd"), 0, int.class));
        System.out.println("gwt " + (String) gwt.invokeExact(4) + " " + (String) gwt.invokeExact(5));
        Method m = Invoke.class.getDeclaredMethod("add", int.class, int.class);
        System.out.println("unreflect " + (int) l.unreflect(m).invokeExact(1, 1));
        Field f = Invoke.class.getDeclaredField("x");
        System.out.println("unreflectGetter " + (int) l.unreflectGetter(f).invokeExact(o));
        MethodHandle cat = MethodHandles.catchException(
            l.findStatic(Invoke.class, "boom", MethodType.methodType(String.class)),
            RuntimeException.class,
            MethodHandles.dropArguments(MethodHandles.constant(String.class, "caught"), 0, RuntimeException.class));
        System.out.println("catch " + (String) cat.invokeExact());
        MethodHandle typed = add.asType(MethodType.methodType(Object.class, Object.class, Object.class));
        System.out.println("asType " + typed.invoke((Object) 3, (Object) 4));
        try { add.invokeExact(1, 2); System.out.println("no WMTE"); } catch (WrongMethodTypeException e) { System.out.println("WMTE"); }
        try { l.findStatic(Invoke.class, "nope", MethodType.methodType(void.class)); } catch (NoSuchMethodException e) { System.out.println("NSME"); }
        MethodHandle forName = l.findStatic(Class.class, "forName", MethodType.methodType(Class.class, String.class));
        System.out.println("callerSensitive " + ((Class<?>) forName.invokeExact("java.util.ArrayList")).getName());
        MutableCallSite site = new MutableCallSite(MethodType.methodType(int.class, int.class, int.class));
        site.setTarget(add);
        System.out.println("callsite " + (int) site.dynamicInvoker().invokeExact(8, 8));
        Runnable r = MethodHandleProxies.asInterfaceInstance(Runnable.class, l.findStatic(Invoke.class, "hello", MethodType.methodType(void.class)));
        r.run();
        int sum = 0;
        for (int i = 0; i < 2000; i++) sum += (int) add.invokeExact(i, 1);
        System.out.println("loop " + sum);
    }
    static boolean isEven(int i) { return i % 2 == 0; }
    static String boom() { throw new RuntimeException("x"); }
    static void hello() { System.out.println("proxy hello"); }
}
