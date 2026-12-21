package org.freertr.tab;

import org.freertr.addr.addrIP;
import org.freertr.addr.addrPrefix;
import org.freertr.addr.addrType;
import org.freertr.user.userFormat;
import org.freertr.util.bits;
import org.freertr.util.cmds;
import org.freertr.util.counter;

/**
 * one index to prefix entry
 *
 * @param <T> type of address
 * @author matecsaba
 */
public class tabIndex<T extends addrType> implements Comparable<tabIndex<T>> {

    /**
     * index
     */
    public final int index;

    /**
     * prefix
     */
    public final addrPrefix<T> prefix;

    /**
     * neighbors
     */
    public tabGen<tabIndex<T>> neighs;

    /**
     * bitmap
     */
    public int bitmap;

    /**
     * connected
     */
    public boolean conned;

    /**
     * counter
     */
    public counter cntr = new counter();

    /**
     * hardware counter
     */
    public counter hwCntr;

    /**
     * hardware counter of mpolka
     */
    public counter hwCntrM;

    /**
     * create entry
     *
     * @param idx index
     * @param prf prefix
     */
    public tabIndex(int idx, addrPrefix<T> prf) {
        index = idx;
        prefix = prf;
    }

    public String toString() {
        return index + " " + prefix;
    }

    /**
     * copy entry
     *
     * @return copy
     */
    public tabIndex<T> copyBytes() {
        tabIndex<T> n = new tabIndex<T>(index, prefix.copyBytes());
        n.conned = conned;
        n.bitmap = bitmap;
        if (neighs != null) {
            n.neighs = new tabGen<tabIndex<T>>(neighs);
        }
        return n;
    }

    /**
     * compare to entry
     *
     * @param o other entry
     * @return true if differs, false if equals
     */
    public boolean differs(tabIndex<T> o) {
        if (bitmap != o.bitmap) {
            return true;
        }
        if (conned != o.conned) {
            return true;
        }
        if (prefix == null) {
            if (o.prefix != null) {
                return true;
            }
        } else {
            if (o.prefix == null) {
                return true;
            }
            if (prefix.compareTo(o.prefix) != 0) {
                return true;
            }
        }
        if (neighs == null) {
            if (o.neighs != null) {
                return true;
            }
        } else {
            if (o.neighs == null) {
                return true;
            }
            if (neighs.size() != o.neighs.size()) {
                return true;
            }
            for (int i = 0; i < neighs.size(); i++) {
                if (neighs.get(i).index != o.neighs.get(i).index) {
                    return true;
                }
            }
        }
        return false;
    }

    public int compareTo(tabIndex<T> o) {
        if (index < o.index) {
            return -1;
        }
        if (index > o.index) {
            return +1;
        }
        return 0;
    }

    /**
     * is better than other
     *
     * @param o other entry
     * @return true if better, false if not
     */
    public boolean isBetter(tabIndex<T> o) {
        if (prefix.maskLen < o.prefix.maskLen) {
            return false;
        }
        if (prefix.maskLen > o.prefix.maskLen) {
            return true;
        }
        return prefix.compareTo(o.prefix) < 0;
    }

    /**
     * merge tables
     *
     * @param <T> type of address
     * @param trg target table
     * @param src source entry
     * @return true if added, false if not
     */
    public static <T extends addrType> boolean add2table(tabGen<tabIndex<T>> trg, tabIndex<T> src) {
        tabIndex<T> old = trg.add(src);
        if (old == null) {
            return true;
        }
        if (!src.isBetter(old)) {
            return false;
        }
        trg.put(src);
        return true;
    }

    /**
     * merge tables
     *
     * @param <T> type of address
     * @param trg target table
     * @param src source table
     * @return entries added
     */
    public static <T extends addrType> int mergeTable(tabGen<tabIndex<T>> trg, tabGen<tabIndex<T>> src) {
        if (src == null) {
            return -1;
        }
        int cnt = 0;
        for (int i = 0; i < src.size(); i++) {
            tabIndex<T> ntry = src.get(i);
            if (add2table(trg, ntry.copyBytes())) {
                cnt++;
            }
        }
        return cnt;
    }

    /**
     * convert tables
     *
     * @param <T> type of address
     * @param src source list
     * @return converted
     */
    public static <T extends addrType> String convertTable(tabGen<tabIndex<T>> src) {
        if (src == null) {
            return "null";
        }
        String a = "";
        for (int i = 0; i < src.size(); i++) {
            a += " " + src.get(i).index;
        }
        if (src.size() > 0) {
            a = a.substring(1, a.length());
        }
        return a;
    }

    /**
     * convert tables
     *
     * @param <T> type of address
     * @param cmd source list
     * @return converted
     */
    public static <T extends addrType> tabGen<tabIndex<T>> convertTable(cmds cmd) {
        tabGen<tabIndex<T>> res = new tabGen<tabIndex<T>>();
        for (;;) {
            String a = cmd.word();
            if (a.length() < 1) {
                break;
            }
            tabIndex<T> ntry = new tabIndex<T>(bits.str2num(a), null);
            res.put(ntry);
        }
        return res;
    }

    /**
     * compare tables
     *
     * @param <T> type of address
     * @param t1 first table
     * @param t2 second table
     * @return true if differs, false if equals
     */
    public static <T extends addrType> boolean compareTables(tabGen<tabIndex<T>> t1, tabGen<tabIndex<T>> t2) {
        if ((t1 == null) && (t2 == null)) {
            return false;
        }
        if (t1 == null) {
            return true;
        }
        if (t2 == null) {
            return true;
        }
        if (t1.size() != t2.size()) {
            return true;
        }
        for (int i = 0; i < t1.size(); i++) {
            tabIndex<T> ntry = t1.get(i);
            if (ntry.differs(t2.get(i))) {
                return true;
            }
        }
        return false;
    }

    /**
     * format table
     *
     * @param src source list
     * @return formatted
     */
    public static userFormat formatTable(tabGen<tabIndex<addrIP>> src) {
        userFormat lst = new userFormat("|", "index|conn|prefix|peers|bytes|mpolka");
        for (int i = 0; i < src.size(); i++) {
            tabIndex<addrIP> prf = src.get(i);
            if (prf == null) {
                continue;
            }
            String b = "";
            if (prf.neighs != null) {
                for (int o = 0; o < prf.neighs.size(); o++) {
                    b += " " + prf.neighs.get(o).index;
                }
            }
            String a = "";
            if (prf.hwCntr != null) {
                a = "+" + prf.hwCntr.byteRx;
            }
            String c = "";
            if (prf.hwCntrM != null) {
                c = "+" + prf.hwCntrM.byteRx;
            }
            lst.add(prf.index + "|" + prf.conned + "|" + addrPrefix.ip2str(prf.prefix) + "|" + b + "|" + prf.cntr.byteRx + a + "|" + c);
        }
        return lst;
    }

}
