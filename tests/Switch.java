// tableswitch / lookupswitch, run enough times that the quickened forms are
// exercised too.
public class Switch {
    static int table(int v) {
        switch (v) {
            case -2: return 100;
            case -1: return 101;
            case 0: return 102;
            case 1: return 103;
            case 3: return 105;
            default: return -1;
        }
    }
    static int edge(int v) {
        switch (v) {
            case Integer.MAX_VALUE - 1: return 1;
            case Integer.MAX_VALUE: return 2;
            default: return 0;
        }
    }
    static int edgeLow(int v) {
        switch (v) {
            case Integer.MIN_VALUE: return 1;
            case Integer.MIN_VALUE + 1: return 2;
            default: return 0;
        }
    }
    static int lookup(int v) {
        switch (v) {
            case -1000000: return 1;
            case -5: return 2;
            case 7: return 3;
            case 1000: return 4;
            case 65536: return 5;
            case Integer.MAX_VALUE: return 6;
            default: return 0;
        }
    }
    static int one(int v) {
        switch (v) { case 42: return 1; default: return 0; }
    }
    static String str(String s) {
        switch (s) {
            case "alpha": return "A";
            case "beta": return "B";
            case "Aa": return "Aa";
            case "BB": return "BB"; // same hashCode as "Aa"
            default: return "?";
        }
    }
    enum Color { RED, GREEN, BLUE }
    static int color(Color c) {
        switch (c) { case RED: return 1; case BLUE: return 3; default: return 0; }
    }
    public static void main(String[] args) {
        int[] vals = { Integer.MIN_VALUE, Integer.MIN_VALUE + 1, -1000000, -3, -2, -1, 0, 1, 2, 3, 4, 7, 42,
            1000, 65536, Integer.MAX_VALUE - 1, Integer.MAX_VALUE };
        for (int round = 0; round < 3; round++) {
            StringBuilder sb = new StringBuilder();
            for (int v : vals) sb.append(table(v)).append(',').append(edge(v)).append(',').append(edgeLow(v))
                .append(',').append(lookup(v)).append(',').append(one(v)).append(' ');
            for (String s : new String[] { "alpha", "beta", "Aa", "BB", "gamma", "" }) sb.append(str(s)).append(' ');
            for (Color c : Color.values()) sb.append(color(c));
            System.out.println(sb);
        }
        long sum = 0;
        for (int i = -50; i < 50000; i++) sum += table(i % 7) * 3 + lookup(i) + edge(i);
        System.out.println(sum);
    }
}
