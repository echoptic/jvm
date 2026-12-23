import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.math.BigInteger;
import java.security.*;
import java.security.interfaces.*;
import java.security.spec.*;
import java.util.Arrays;
import javax.crypto.KeyAgreement;

/**
 * Elliptic curves: the native methods of sun.security.ec, called directly
 * with fixed seeds, which makes keys and signatures reproducible, and with
 * bad input; then the same through the public API.
 * expected/Ec.txt is from HotSpot 8: later versions have no such methods.
 * Left out is what HotSpot does with a seed that is too short, reading on
 * past its end, with a private key of 0, signing with it, and with the name
 * of an unknown curve, crashing.
 */
public class Ec {
    static Method supported, generate, sign, verify, derive;
    static final String[] NAMES = {"secp256r1", "secp384r1", "secp521r1", "secp256k1"};
    static final int[] BITS = {256, 384, 521, 256};

    static String hex(Object o) {
        if (o == null) return "null";
        if (o instanceof Object[]) {
            StringBuilder s = new StringBuilder();
            for (Object x : (Object[]) o) s.append(s.length() == 0 ? "" : " ").append(hex(x));
            return s.toString();
        }
        if (!(o instanceof byte[])) return o.toString();
        byte[] b = (byte[]) o;
        StringBuilder s = new StringBuilder(b.length + ":");
        for (byte x : b) s.append(String.format("%02x", x));
        return s.toString();
    }
    static Object call(Method m, Object... args) throws Exception {
        try {
            return m.invoke(null, args);
        } catch (InvocationTargetException e) {
            return e.getCause().toString();
        }
    }
    static void show(String what, Object o) {
        System.out.println(what + " " + hex(o));
    }
    static Method find(String c, String name, Class<?>... types) throws Exception {
        Method m = Class.forName("sun.security.ec." + c, true, ClassLoader.getSystemClassLoader()).getDeclaredMethod(name, types);
        m.setAccessible(true);
        return m;
    }
    static byte[] oid(String curve) throws Exception {
        AlgorithmParameters p = AlgorithmParameters.getInstance("EC");
        p.init(new ECGenParameterSpec(curve));
        return p.getEncoded();
    }
    /** Some fixed bytes. */
    static byte[] bytes(int n, int seed) {
        byte[] b = new byte[n];
        for (int i = 0; i < n; i++) b[i] = (byte) ((seed = seed * 1103515245 + 12345) >> 16);
        return b;
    }
    static byte[] fill(int n, int v) {
        byte[] b = new byte[n];
        Arrays.fill(b, (byte) v);
        return b;
    }
    static byte[] fixed(BigInteger v, int n) {
        byte[] b = v.toByteArray(), r = new byte[n];
        int len = Math.min(n, b.length);
        System.arraycopy(b, b.length - len, r, n - len, len);
        return r;
    }
    static byte[] join(byte[]... parts) {
        int n = 0;
        for (byte[] p : parts) n += p.length;
        byte[] r = new byte[n];
        n = 0;
        for (byte[] p : parts) {
            System.arraycopy(p, 0, r, n, p.length);
            n += p.length;
        }
        return r;
    }
    /** Signs. Of s and -s, which are both right, it returns the smaller one: on secp256k1 jvm8 always makes that one. */
    static Object sign(BigInteger order, Object... args) throws Exception {
        Object o = call(sign, args);
        if (!(o instanceof byte[]) || order.bitLength() != 256 || ((byte[]) args[2]).length == 10) return o;
        byte[] r = Arrays.copyOf((byte[]) o, 32);
        BigInteger s = new BigInteger(1, Arrays.copyOfRange((byte[]) o, 32, 64));
        return join(r, fixed(s.min(order.subtract(s)), 32));
    }
    static byte[] flip(byte[] b, int i) {
        b = b.clone();
        b[i] ^= 1;
        return b;
    }

    static void natives(String name, int bits) throws Exception {
        System.out.println("== " + name);
        byte[] curve = oid(name);
        int n = (bits + 7) / 8;
        AlgorithmParameters ap = AlgorithmParameters.getInstance("EC");
        ap.init(new ECGenParameterSpec(name));
        ECParameterSpec spec = ap.getParameterSpec(ECParameterSpec.class);
        BigInteger order = spec.getOrder(), prime = ((ECFieldFp) spec.getCurve().getField()).getP();
        show("supported", call(supported, (Object) curve));

        // Keys.
        Object[][] keys = new Object[4][];
        for (int i = 0; i < 4; i++) {
            keys[i] = (Object[]) call(generate, bits, curve, bytes(2 * n, i));
            show("key " + i, keys[i]);
        }
        show("key of 0", call(generate, bits, curve, fill(2 * n, 0)));
        show("key of ff", call(generate, bits, curve, fill(2 * n, 255)));
        show("key of n - 1", call(generate, bits, curve, fixed(order.subtract(BigInteger.ONE), 2 * n)));
        show("key, other size", call(generate, 1, curve, bytes(2 * n, 0)));
        for (int len : new int[] {2 * n + 1, 3 * n}) show("key, seed " + len, call(generate, bits, curve, bytes(len, 5)));
        byte[] priv = (byte[]) keys[0][0], pub = (byte[]) keys[0][1];
        byte[] priv1 = (byte[]) keys[1][0], pub1 = (byte[]) keys[1][1];

        // Shared secrets.
        show("secret", call(derive, priv, pub1, curve));
        show("secret again", call(derive, priv1, pub, curve));
        for (int i = 2; i < 4; i++) show("secret " + i, call(derive, keys[i][0], pub, curve));
        byte[] one = {1};
        show("secret of 1", call(derive, one, pub, curve));
        show("secret, zeros first", call(derive, join(new byte[3], priv), pub1, curve));
        show("secret of 0", call(derive, new byte[n], pub, curve));
        show("secret of n", call(derive, fixed(order, n), pub, curve));
        show("secret of n - 1", call(derive, fixed(order.subtract(BigInteger.ONE), n), pub, curve));
        show("secret of n + 1", call(derive, fixed(order.add(BigInteger.ONE), n), pub, curve));
        show("secret of nothing", call(derive, new byte[0], pub, curve));
        points("secret", pub, prime, n, new Try() {
            public Object with(byte[] point) throws Exception { return call(derive, priv, point, curve); }
        });

        // Signatures.
        for (int len : new int[] {0, 1, 20, 28, 32, 48, 64, 66, 80}) {
            byte[] digest = bytes(len, 7);
            Object s = sign(order, digest, priv, curve, bytes(2 * n, 8 + len), 0);
            show("sign " + len, s);
            if (!(s instanceof byte[])) continue;
            byte[] sig = (byte[]) s;
            System.out.println("verify " + call(verify, sig, digest, pub, curve) + " " + call(verify, sig, digest, pub1, curve)
                + " " + call(verify, flip(sig, 5), digest, pub, curve) + " " + call(verify, flip(sig, n + 5), digest, pub, curve)
                + (len == 0 ? "" : " " + call(verify, sig, flip(digest, 0), pub, curve)));
        }
        byte[] digest = bytes(32, 9), seed = bytes(2 * n, 10);
        byte[] sig = (byte[]) sign(order, digest, priv, curve, seed, 0);
        show("sign, timing", sign(order, digest, priv, curve, seed, 0x12345678));
        show("sign, zeros first", sign(order, digest, join(new byte[2], priv), curve, seed, 0));
        show("sign with 1", sign(order, digest, one, curve, seed, 0));
        show("sign with n + 1", sign(order, digest, fixed(order.add(BigInteger.ONE), n), curve, seed, 0));
        show("sign, longer seed", sign(order, digest, priv, curve, bytes(2 * n + 1, 5), 0));
        System.out.println("verify nothing " + call(verify, sig, new byte[0], pub, curve));

        // Java leaves out zeros that both r and s start with.
        int trimmed = 0;
        for (int i = 0; i < 400 && bits == 521; i++) {
            byte[] t = (byte[]) sign(order, digest, priv, curve, bytes(2 * n, 100 + i), 0);
            if (t[0] != 0 || t[n] != 0) continue;
            t = join(Arrays.copyOfRange(t, 1, n), Arrays.copyOfRange(t, n + 1, 2 * n));
            if (++trimmed > 5) break;
            System.out.println("verify trimmed " + t.length + " " + call(verify, t, digest, pub, curve) + " " + call(verify, flip(t, 9), digest, pub, curve));
        }

        // Signatures that are none.
        byte[] r = Arrays.copyOf(sig, n), s = Arrays.copyOfRange(sig, n, 2 * n), zero = new byte[n];
        BigInteger ri = new BigInteger(1, r), si = new BigInteger(1, s);
        byte[] max = fill(n, 255), high = fixed(order.subtract(si), n), big = fixed(order, n);
        byte[][] bad = {
            sig, join(r, high), join(zero, s), join(r, zero), join(zero, zero), join(big, s), join(r, big), join(max, max),
            new byte[0], r, Arrays.copyOf(sig, 2 * n - 1), Arrays.copyOf(sig, 2 * n - 2), Arrays.copyOf(sig, 2 * n + 1),
            Arrays.copyOf(sig, 2 * n + 2), join(new byte[1], r, new byte[1], s), join(s, r), new byte[2], new byte[1], new byte[400]};
        StringBuilder out = new StringBuilder("verify");
        for (byte[] b : bad) out.append(' ').append(call(verify, b, digest, pub, curve));
        System.out.println(out);
        points("verify", pub, prime, n, new Try() {
            public Object with(byte[] point) throws Exception { return call(verify, sig, digest, point, curve); }
        });
    }

    interface Try {
        Object with(byte[] point) throws Exception;
    }
    /** What happens with something that is not quite a public key. */
    static void points(String what, byte[] pub, BigInteger prime, int n, Try t) throws Exception {
        byte[] x = Arrays.copyOfRange(pub, 1, n + 1), y = Arrays.copyOfRange(pub, n + 1, 2 * n + 1);
        byte[] four = {4}, negated = fixed(prime.subtract(new BigInteger(1, y)), n);
        show(what + ", y negated", t.with(join(four, x, negated)));
        show(what + ", off the curve", t.with(flip(pub, 2 * n)));
        show(what + ", origin", t.with(join(four, new byte[2 * n])));
        show(what + ", x = p", t.with(join(four, fixed(prime, n), y)));
        show(what + ", infinity", t.with(new byte[1]));
        show(what + ", compressed", t.with(join(new byte[] {(byte) (2 + (y[n - 1] & 1))}, x)));
        show(what + ", hybrid", t.with(join(new byte[] {(byte) (6 + (y[n - 1] & 1))}, x, y)));
        show(what + ", empty", t.with(new byte[0]));
        show(what + ", short", t.with(Arrays.copyOf(pub, 2 * n)));
        show(what + ", long", t.with(Arrays.copyOf(pub, 2 * n + 2)));
    }

    static void api(String name) throws Exception {
        System.out.println("== API " + name);
        KeyPairGenerator g = KeyPairGenerator.getInstance("EC");
        g.initialize(new ECGenParameterSpec(name));
        KeyPair a = g.generateKeyPair(), b = g.generateKeyPair();
        System.out.println(a.getPrivate().getFormat() + " " + a.getPublic().getAlgorithm() + " " + a.getPublic().equals(b.getPublic()));
        KeyFactory f = KeyFactory.getInstance("EC");
        PublicKey pub = f.generatePublic(new X509EncodedKeySpec(a.getPublic().getEncoded()));
        PrivateKey priv = f.generatePrivate(new PKCS8EncodedKeySpec(a.getPrivate().getEncoded()));
        System.out.println(pub.equals(a.getPublic()) + " " + ((ECPrivateKey) priv).getS().equals(((ECPrivateKey) a.getPrivate()).getS()));
        KeyAgreement k = KeyAgreement.getInstance("ECDH"), l = KeyAgreement.getInstance("ECDH");
        k.init(priv);
        k.doPhase(b.getPublic(), true);
        l.init(b.getPrivate());
        l.doPhase(pub, true);
        byte[] x = k.generateSecret();
        System.out.println("agree " + x.length + " " + Arrays.equals(x, l.generateSecret()));
        for (String h : new String[] {"SHA1", "SHA224", "SHA256", "SHA384", "SHA512", "NONE"}) {
            byte[] text = bytes(h.equals("NONE") ? 32 : 1000, 3);
            StringBuilder out = new StringBuilder(h);
            for (int i = 0; i < 3; i++) {
                Signature s = Signature.getInstance(h + "withECDSA");
                s.initSign(priv);
                s.update(text);
                byte[] sig = s.sign();
                s.initVerify(pub);
                s.update(text);
                out.append(' ').append(s.verify(sig));
                s.initVerify(b.getPublic());
                s.update(text);
                out.append(' ').append(s.verify(sig));
            }
            System.out.println(out);
        }
    }

    public static void main(String[] args) throws Exception {
        Class<?> b = byte[].class;
        supported = find("ECKeyPairGenerator", "isCurveSupported", b);
        generate = find("ECKeyPairGenerator", "generateECKeyPair", int.class, b, b);
        sign = find("ECDSASignature", "signDigest", b, b, b, b, int.class);
        verify = find("ECDSASignature", "verifySignedDigest", b, b, b, b);
        derive = find("ECDHKeyAgreement", "deriveKey", b, b, b);
        for (int i = 0; i < NAMES.length; i++) natives(NAMES[i], BITS[i]);

        System.out.println("== no curve");
        byte[] good = oid("secp256r1"), key = bytes(32, 1), pub = join(new byte[] {4}, bytes(64, 1));
        for (byte[] c : new byte[][] {new byte[0], {6}, {6, 0}, {5, 0}, Arrays.copyOf(good, good.length - 1), Arrays.copyOf(good, good.length + 1), bytes(20, 1)}) {
            show("supported", call(supported, (Object) c));
            show("key", call(generate, 256, c, bytes(64, 1)));
            show("secret", call(derive, key, pub, c));
            show("sign", call(sign, key, key, c, bytes(64, 1), 0));
            show("verify", call(verify, new byte[64], key, pub, c));
        }
        for (String n : NAMES) api(n);
    }
}
