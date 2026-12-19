import java.util.Random;
import org.freertr.cry.cryHashCrc16;
import org.freertr.cry.cryHashCrcPoly;
import org.freertr.ifc.ifcPolka;

/**
 * Golden vectors for PolKA unicast decoding, computed with the Java
 * reference (ifcPolka.decodeRouteIdCrc). Each line: node polynomial
 * (16 low bits, as programmed into a dataplane), routeID (16 bytes hex),
 * expected next index (hex), case label.
 */
public class PolkaVectors {

    static String hex(byte[] b) {
        StringBuilder s = new StringBuilder();
        for (byte x : b) {
            s.append(String.format("%02x", x & 0xff));
        }
        return s.toString();
    }

    static int crcNext(int poly, byte[] rid) {
        return ifcPolka.decodeRouteIdCrc(new cryHashCrc16(poly, 0, 0, false), rid);
    }

    static int checks = 0;

    static void emit(StringBuilder out, cryHashCrcPoly[] co, int node, byte[] rid, String label) {
        int poly = co[node].intCoeff();
        int next = crcNext(poly, rid);
        // independent reference: unsigned polynomial remainder routeID mod nodeID over GF(2)
        int viaPoly = new cryHashCrcPoly(new java.math.BigInteger(1, rid)).div(co[node])[1].intCoeff();
        if (next != viaPoly) {
            throw new IllegalStateException("crc decode differs from unsigned polynomial remainder: " + label);
        }
        checks++;
        out.append(String.format("%04x %s %04x %s%n", poly & 0xffff, hex(rid), next, label));
    }

    /** route ID whose decode at this node is exactly target. */
    static byte[] forced(Random r, int poly, int target) {
        byte[] rid = new byte[16];
        r.nextBytes(rid);
        cryHashCrc16 h = new cryHashCrc16(poly, 0, 0, false);
        h.init();
        h.update(rid, 0, 14);
        int v = h.getCrc() ^ target;
        rid[14] = (byte) (v >>> 8);
        rid[15] = (byte) v;
        return rid;
    }

    public static void main(String[] args) {
        cryHashCrcPoly[] co = ifcPolka.generatePolynomial(65536, 10);
        Random r = new Random(20261219L);
        StringBuilder out = new StringBuilder();
        out.append("# PolKA CRC16 golden vectors, generatePolynomial(65536, 10), seed 20261219\n");
        out.append("# poly16 routeid next label\n");
        int[][] paths = {{1, 2, 3}, {2, 5, 7, 9}, {3, 4}, {7, 6, 5, 4, 3, 2, 1}};
        for (int[] p : paths) {
            byte[] rid = ifcPolka.encodeRouteIdUni(co, p);
            for (int k = 0; k < p.length; k++) {
                emit(out, co, p[k], rid, "path" + java.util.Arrays.toString(p).replace(" ", "") + "@" + p[k]);
            }
        }
        int[] targets = {0x0000, 0xffff, 0x0001, 0x8000, 0x7fff, 0xfffe};
        for (int node = 1; node < co.length; node++) {
            int poly = co[node].intCoeff();
            for (int t : targets) {
                emit(out, co, node, forced(r, poly, t), String.format("forced-%04x", t));
            }
            for (int i = 0; i < 4; i++) {
                byte[] rid = new byte[16];
                r.nextBytes(rid);
                emit(out, co, node, rid, "random");
            }
        }
        System.out.print(out);
        System.err.println(checks + " vectors, crc decode == polynomial decode for all");
    }
}
