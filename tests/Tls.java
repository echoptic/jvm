import com.sun.net.httpserver.HttpsConfigurator;
import com.sun.net.httpserver.HttpsServer;
import java.io.*;
import java.net.*;
import java.security.KeyStore;
import java.security.cert.X509Certificate;
import java.util.*;
import javax.net.ssl.*;

/** TLS between two threads, with elliptic curve and RSA keys; HTTPS; and certificates that must be refused. */
public class Tls {
    static final char[] PASSWORD = "secret".toCharArray();
    static KeyStore all;

    /** Of the keys and trusted certificates, only those two. */
    static SSLContext context(String key, String trusted) throws Exception {
        KeyStore k = KeyStore.getInstance("JKS"), t = KeyStore.getInstance("JKS");
        k.load(null, null);
        t.load(null, null);
        if (key != null) k.setKeyEntry(key, all.getKey(key, PASSWORD), PASSWORD, all.getCertificateChain(key));
        t.setCertificateEntry("ca", all.getCertificate(trusted));
        KeyManagerFactory kf = KeyManagerFactory.getInstance("SunX509");
        kf.init(k, PASSWORD);
        TrustManagerFactory tf = TrustManagerFactory.getInstance("PKIX");
        tf.init(t);
        SSLContext c = SSLContext.getInstance("TLS");
        c.init(kf.getKeyManagers(), tf.getTrustManagers(), null);
        return c;
    }

    /** The server sends back what it gets, with every bit flipped. */
    static void echo(String key, String protocol, String suite, String trusted, String host) throws Exception {
        SSLServerSocket listener = (SSLServerSocket) context(key, "ca").getServerSocketFactory().createServerSocket(0, 5, InetAddress.getLoopbackAddress());
        Thread server = new Thread(() -> {
            try (Socket s = listener.accept()) {
                byte[] b = new byte[5000];
                int n;
                while ((n = s.getInputStream().read(b)) > 0) {
                    for (int i = 0; i < n; i++) b[i] ^= -1;
                    s.getOutputStream().write(b, 0, n);
                }
            } catch (IOException e) {
                // The client says what went wrong.
            }
        });
        server.start();
        String what = key + " " + protocol + " " + suite;
        try (SSLSocket s = (SSLSocket) context(null, trusted).getSocketFactory().createSocket(
                new Socket(InetAddress.getLoopbackAddress(), listener.getLocalPort()), host, listener.getLocalPort(), true)) {
            s.setEnabledProtocols(new String[] {protocol});
            s.setEnabledCipherSuites(new String[] {suite});
            SSLParameters p = s.getSSLParameters();
            p.setEndpointIdentificationAlgorithm("HTTPS");
            s.setSSLParameters(p);
            byte[] data = new byte[40000], back = new byte[data.length];
            new Random(1).nextBytes(data);
            s.startHandshake();
            for (int at = 0; at < data.length; at += 10000) {
                s.getOutputStream().write(data, at, 10000);
                new DataInputStream(s.getInputStream()).readFully(back, at, 10000);
            }
            for (int i = 0; i < back.length; i++) back[i] ^= -1;
            SSLSession e = s.getSession();
            X509Certificate c = (X509Certificate) e.getPeerCertificates()[0];
            System.out.println(what + ": " + Arrays.equals(data, back) + " " + e.getProtocol() + " " + e.getCipherSuite()
                + " " + c.getSubjectX500Principal() + " " + c.getSigAlgName() + " " + e.getPeerCertificates().length);
        } catch (SSLException e) {
            System.out.println(what + ", trusting " + trusted + ", at " + host + ": " + e.getClass().getName());
        }
        server.join();
        listener.close();
    }

    static void https() throws Exception {
        HttpsServer server = HttpsServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress(), 0), 5);
        server.setHttpsConfigurator(new HttpsConfigurator(context("p256", "ca")));
        server.createContext("/", x -> {
            byte[] b = (x.getRequestMethod() + " " + x.getRequestURI()).getBytes("UTF-8");
            x.sendResponseHeaders(200, b.length);
            x.getResponseBody().write(b);
            x.close();
        });
        server.start();
        SSLSocketFactory good = context(null, "ca").getSocketFactory(), bad = context(null, "other").getSocketFactory();
        for (int i = 0; i < 4; i++) {
            HttpsURLConnection c = (HttpsURLConnection) new URL("https", "localhost", server.getAddress().getPort(), "/session?n=" + i).openConnection(Proxy.NO_PROXY);
            c.setSSLSocketFactory(i == 2 ? bad : good);
            try (BufferedReader r = new BufferedReader(new InputStreamReader(c.getInputStream(), "UTF-8"))) {
                System.out.println("https " + c.getResponseCode() + " " + r.readLine());
            } catch (SSLException e) {
                System.out.println("https " + e.getClass().getName());
            }
        }
        server.stop(0);
    }

    public static void main(String[] args) throws Exception {
        all = KeyStore.getInstance("JKS");
        all.load(new ByteArrayInputStream(Base64.getDecoder().decode(KEYS)), PASSWORD);
        for (String key : new String[] {"p256", "p521", "rsa"}) {
            echo(key, "TLSv1.3", "TLS_AES_128_GCM_SHA256", "ca", "localhost");
            String type = key.equals("rsa") ? "RSA" : "ECDSA";
            echo(key, "TLSv1.2", "TLS_ECDHE_" + type + "_WITH_AES_128_GCM_SHA256", "ca", "localhost");
        }
        echo("p256", "TLSv1.3", "TLS_AES_256_GCM_SHA384", "ca", "localhost");
        // A stranger with the name of the authority; and a good certificate, but of another host.
        for (String protocol : new String[] {"TLSv1.3", "TLSv1.2"}) {
            String suite = protocol.equals("TLSv1.3") ? "TLS_AES_128_GCM_SHA256" : "TLS_ECDHE_ECDSA_WITH_AES_128_GCM_SHA256";
            echo("p256", protocol, suite, "other", "localhost");
            echo("wrong", protocol, suite, "ca", "localhost");
        }
        https();
    }

    /** Made with keytool, only for this test: p256, p521, rsa and wrong are signed by ca. */
    static final String KEYS =
        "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" +
        "pQ==";
}
