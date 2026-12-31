package org.freertr.user;

import java.util.ArrayList;
import java.util.List;
import org.freertr.util.bits;
import org.freertr.util.cmds;

/**
 * formatter system
 *
 * @author matecsaba
 */
public class userFormat {

    /**
     * table modes
     */
    public enum tableMode {

        /**
         * raw mode
         */
        raw,
        /**
         * normal mode
         */
        normal,
        /**
         * table mode
         */
        table,
        /**
         * fancy mode
         */
        fancy,
        /**
         * json mode
         */
        json,
        /**
         * csv mode
         */
        csv,
        /**
         * html mode
         */
        html,

    }

    /**
     * convert table mode to string
     *
     * @param mod table mode
     * @return string
     */
    public static String tabmod2str(tableMode mod) {
        switch (mod) {
            case raw:
                return "raw";
            case normal:
                return "normal";
            case table:
                return "table";
            case fancy:
                return "fancy";
            case json:
                return "json";
            case csv:
                return "csv";
            case html:
                return "html";
            default:
                return "unknown";
        }
    }

    /**
     * convert string to table mode
     *
     * @param a string
     * @return table mode
     */
    public static tableMode str2tabmod(String a) {
        if (a.length() < 1) {
            return tableMode.table;
        }
        if (a.equals("raw")) {
            return tableMode.raw;
        }
        if (a.equals("normal")) {
            return tableMode.normal;
        }
        if (a.equals("table")) {
            return tableMode.table;
        }
        if (a.equals("fancy")) {
            return tableMode.fancy;
        }
        if (a.equals("json")) {
            return tableMode.json;
        }
        if (a.equals("csv")) {
            return tableMode.csv;
        }
        if (a.equals("html")) {
            return tableMode.html;
        }
        return null;
    }

    /**
     * list possible table modes
     *
     * @param h help to append
     * @param beg beginning
     */
    public static void listTableModes(userHelp h, int beg) {
        h.add(null, false, beg, new int[]{-1}, "normal", "select normal mode");
        h.add(null, false, beg, new int[]{-1}, "table", "select table mode");
        h.add(null, false, beg, new int[]{-1}, "fancy", "select fancy mode");
        h.add(null, false, beg, new int[]{-1}, "json", "select json mode");
        h.add(null, false, beg, new int[]{-1}, "csv", "select csv mode");
        h.add(null, false, beg, new int[]{-1}, "raw", "select raw mode");
        h.add(null, false, beg, new int[]{-1}, "html", "select html mode");
    }

    private String separator;

    private List<userFormatLine> lines;

    private userFormatLine header;

    private userFormatLine summary;

    private List<Integer> size;

    /**
     * set separator
     *
     * @param sep source separator
     * @param head header line
     * @param summ summary line
     */
    public userFormat(String sep, String head, String summ) {
        separator = "" + sep;
        lines = new ArrayList<userFormatLine>();
        size = new ArrayList<Integer>();
        header = string2line(head);
        summary = string2line(summ);
        updateSizes(header);
    }

    /**
     * set separator
     *
     * @param sep source separator
     * @param head header line
     */
    public userFormat(String sep, String head) {
        separator = "" + sep;
        lines = new ArrayList<userFormatLine>();
        size = new ArrayList<Integer>();
        header = string2line(head);
        summary = null;
        updateSizes(header);
    }

    /**
     * clear added lines
     */
    public void clear() {
        lines = new ArrayList<userFormatLine>();
        size = new ArrayList<Integer>();
        updateSizes(header);
    }

    /**
     * format all lines
     *
     * @param sep separator to use
     * @return formatted table
     */
    public List<String> formatAll(tableMode sep) {
        List<String> res = new ArrayList<String>();
        formatLines(res, sep);
        return res;
    }

    /**
     * get index of header
     *
     * @return header index
     */
    public int headerIdx() {
        if (summary != null) {
            return 1;
        }
        return 0;
    }

    /**
     * add body line
     *
     * @param s string to add
     */
    public void add(String s) {
        userFormatLine ntry = string2line(s);
        lines.add(ntry);
        updateSizes(ntry);
    }

    /**
     * add body line
     *
     * @param s string to add
     */
    public void add(String[] s) {
        userFormatLine ntry = new userFormatLine(s);
        lines.add(ntry);
        updateSizes(ntry);
    }

    /**
     * add body lines
     *
     * @param lst lines to add
     */
    public void add(List<String> lst) {
        for (int i = 0; i < lst.size(); i++) {
            userFormatLine ntry = string2line(lst.get(i));
            lines.add(ntry);
            updateSizes(ntry);
        }
    }

    /**
     * add body lines
     *
     * @param lst lines to add
     */
    public void add(userFormat lst) {
        for (int i = 0; i < lst.lines.size(); i++) {
            userFormatLine ntry = lst.lines.get(i);
            lines.add(ntry);
            updateSizes(ntry);
        }
    }

    private int getLineSize(userFormatLine dat) {
        int i = dat.cells.length;
        int o = size.size();
        if (i < o) {
            return i;
        } else {
            return o;
        }
    }

    private void updateSizes(userFormatLine res) {
        for (int i = size.size(); i < res.cells.length; i++) {
            size.add(0);
        }
        for (int i = 0; i < getLineSize(res); i++) {
            int o = res.cells[i].length();
            if (o < size.get(i)) {
                continue;
            }
            size.set(i, o);
        }
    }

    private userFormatLine string2line(String s) {
        cmds cmd = new cmds("tab", s);
        List<String> cl = new ArrayList<String>();
        for (;;) {
            if (cmd.size() < 1) {
                break;
            }
            s = cmd.word(separator);
            cl.add(s.trim());
        }
        String ca[] = new String[cl.size()];
        for (int i = 0; i < ca.length; i++) {
            ca[i] = cl.get(i);
        }
        return new userFormatLine(ca);
    }

    private String formatSep(tableMode sep, String fil) {
        String res = "";
        if (sep == tableMode.fancy) {
            res += " |" + fil;
        }
        for (int i = 0; i < size.size(); i++) {
            res += bits.padEnd("", size.get(i), fil);
            if ((i + 1) >= size.size()) {
                continue;
            }
            switch (sep) {
                case fancy:
                    res += fil + "|" + fil;
                    break;
                case table:
                    res += " | ";
                    break;
                default:
                    break;
            }
        }
        if (sep == tableMode.fancy) {
            res += fil + "|";
        }
        return res;
    }

    private String formatSumm(userFormatLine dat, tableMode sep) {
        String s = "";
        switch (sep) {
            case fancy:
                s += " | ";
                break;
            case html:
                s += "<tr>";
                break;
            case json:
                s += "\"summ\":{";
                break;
            default:
                break;
        }
        int p = 0;
        for (int i = 0; i < dat.cells.length; i++) {
            String a = dat.cells[i];
            int o = bits.str2num(a.substring(0, 1));
            a = a.substring(1, a.length());
            int q = 0;
            for (int z = 0; z < o; z++) {
                q += size.get(p);
                p++;
            }
            switch (sep) {
                case html:
                    s += "<td colspan=" + o + ">";
                    break;
                case json:
                    s += "\"col" + i + "\":\"";
                    break;
                default:
                    break;
            }
            if (sep == tableMode.raw) {
                s += a;
            } else {
                switch (sep) {
                    case normal:
                        q += (o - 1) * 2;
                        break;
                    case fancy:
                        q += (o - 1) * 3;
                        break;
                    case table:
                        q += (o - 1) * 3;
                        break;
                    default:
                        break;
                }
                s += bits.padEnd(a, q, " ");
            }
            switch (sep) {
                case html:
                    s += "</td>";
                    break;
                case json:
                    s += "\"";
                    break;
                default:
                    break;
            }
            if (p >= size.size()) {
                continue;
            }
            switch (sep) {
                case normal:
                    s += "  ";
                    break;
                case fancy:
                    s += " | ";
                    break;
                case table:
                    s += " | ";
                    break;
                case csv:
                    s += ";";
                    break;
                case raw:
                    s += ";";
                    break;
                case json:
                    s += ",";
                    break;
                default:
                    break;
            }
        }
        switch (sep) {
            case fancy:
                s += " |";
                break;
            case html:
                s += "</tr>";
                break;
            case json:
                s += "},";
                break;
            default:
                break;
        }
        return bits.trimE(s);
    }

    private String formatLine(String nam, boolean mor, userFormatLine dat, tableMode sep) {
        String s = "";
        switch (sep) {
            case fancy:
                s += " | ";
                break;
            case html:
                s += "<tr>";
                break;
            case json:
                s += "\"" + nam + "\":{";
                break;
            default:
                break;
        }
        for (int i = 0; i < size.size(); i++) {
            String a;
            if (i < dat.cells.length) {
                a = dat.cells[i];
            } else {
                a = "";
            }
            boolean lst = (i + 1) >= size.size();
            switch (sep) {
                case html:
                    s += "<td>";
                    break;
                case json:
                    s += "\"col" + i + "\":\"";
                    break;
                case raw:
                    break;
                case fancy:
                    a = bits.padEnd(a, size.get(i), " ");
                    break;
                case normal:
                case table:
                case csv:
                    if (lst) {
                        break;
                    }
                    a = bits.padEnd(a, size.get(i), " ");
                    break;
                default:
                    break;
            }
            s += a;
            switch (sep) {
                case html:
                    s += "</td>";
                    break;
                case json:
                    s += "\"";
                    break;
                default:
                    break;
            }
            if (lst) {
                continue;
            }
            switch (sep) {
                case normal:
                    s += "  ";
                    break;
                case fancy:
                    s += " | ";
                    break;
                case table:
                    s += " | ";
                    break;
                case csv:
                    s += ";";
                    break;
                case raw:
                    s += ";";
                    break;
                case json:
                    s += ",";
                    break;
                default:
                    break;
            }
        }
        switch (sep) {
            case fancy:
                s += " |";
                break;
            case html:
                s += "</tr>";
                break;
            case json:
                s += "}";
                if (mor) {
                    s += ",";
                }
                break;
            default:
                break;
        }
        return bits.trimE(s);
    }

    private void formatLines(List<String> trg, tableMode sep) {
        if (sep == tableMode.fancy) {
            trg.add(formatSep(sep, "~"));
        }
        if (summary != null) {
            trg.add(formatSumm(summary, sep));
        }
        final int len = lines.size() - 1;
        trg.add(formatLine("head", len >= 0, header, sep));
        if (sep == tableMode.fancy) {
            trg.add(formatSep(sep, "-"));
        }
        for (int i = 0; i <= len; i++) {
            trg.add(formatLine("row" + i, i < len, lines.get(i), sep));
        }
        if (sep == tableMode.fancy) {
            trg.add(formatSep(sep, "_"));
        }
    }

}

class userFormatLine {

    public final String[] cells;

    public userFormatLine(String[] c) {
        cells = c;
    }

}
