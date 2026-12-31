package org.freertr.user;

import java.util.List;
import org.freertr.util.bits;

/**
 * fancy system
 *
 * @author matecsaba
 */
public class userFancy {

    private userFancy() {
    }

    /**
     * colorize a zeroes character
     *
     * @param ch character to match
     * @param def default color
     * @param cols colors to pick
     * @return chosen color
     */
    public static int zeroesColor(int ch, int def, int[] cols) {
        switch (ch) {
            case 'o':
            case '0':
            case '@':
            case 'O':
            case '3':
                return cols[bits.random(0, cols.length)];
            default:
                return def;
        }
    }

    /**
     * color modes
     */
    public enum colorMode {
        /**
         * normal
         */
        normal,
        /**
         * header
         */
        header,
        /**
         * rainbow
         */
        rainbow,
        /**
         * zeroes
         */
        zeroes,
        /**
         * prompt
         */
        prompt

    }

    /**
     * convert string to color mode
     *
     * @param a string
     * @return color mode
     */
    public static colorMode str2colmod(String a) {
        if (a.length() < 1) {
            return colorMode.header;
        }
        if (a.equals("normal")) {
            return colorMode.normal;
        }
        if (a.equals("header")) {
            return colorMode.header;
        }
        if (a.equals("rainbow")) {
            return colorMode.rainbow;
        }
        if (a.equals("zeroes")) {
            return colorMode.zeroes;
        }
        if (a.equals("prompt")) {
            return colorMode.prompt;
        }
        return colorMode.normal;
    }

    /**
     * convert color mode to string
     *
     * @param mod table mode
     * @return string
     */
    public static String colmod2str(colorMode mod) {
        switch (mod) {
            case normal:
                return "normal";
            case header:
                return "header";
            case rainbow:
                return "rainbow";
            case zeroes:
                return "zeroes";
            case prompt:
                return "prompt";
            default:
                return "unknown";
        }
    }

    /**
     * list possible color modes
     *
     * @param h help to append
     * @param beg beginning
     */
    public static void listColorModes(userHelp h, int beg) {
        h.add(null, false, beg, new int[]{-1}, "normal", "select normal mode");
        h.add(null, false, beg, new int[]{-1}, "header", "select header mode");
        h.add(null, false, beg, new int[]{-1}, "rainbow", "select rainbow mode");
        h.add(null, false, beg, new int[]{-1}, "zeroes", "select zeroes mode");
        h.add(null, false, beg, new int[]{-1}, "prompt", "select prompt mode");
    }

    /**
     * boxer modes
     */
    public enum boxerMode {
        /**
         * normal
         */
        normal,
        /**
         * simple
         */
        simple,
        /**
         * cowsay
         */
        cowsay,
        /**
         * bear
         */
        bear,
        /**
         * boy
         */
        boy,
        /**
         * girl
         */
        girl,
        /**
         * baby
         */
        baby,
        /**
         * mouse
         */
        mouse,
        /**
         * panther
         */
        panther,
        /**
         * santa
         */
        santa,
        /**
         * sunset
         */
        sunset,
        /**
         * horse
         */
        horse,
        /**
         * cat
         */
        cat,
        /**
         * dog
         */
        dog,
        /**
         * flower
         */
        flower,

    }

    /**
     * convert string to color mode
     *
     * @param a string
     * @return color mode
     */
    public static boxerMode str2boxmod(String a) {
        if (a.length() < 1) {
            return boxerMode.normal;
        }
        if (a.equals("normal")) {
            return boxerMode.normal;
        }
        if (a.equals("simple")) {
            return boxerMode.simple;
        }
        if (a.equals("cowsay")) {
            return boxerMode.cowsay;
        }
        if (a.equals("bear")) {
            return boxerMode.bear;
        }
        if (a.equals("boy")) {
            return boxerMode.boy;
        }
        if (a.equals("girl")) {
            return boxerMode.girl;
        }
        if (a.equals("baby")) {
            return boxerMode.baby;
        }
        if (a.equals("mouse")) {
            return boxerMode.mouse;
        }
        if (a.equals("panther")) {
            return boxerMode.panther;
        }
        if (a.equals("santa")) {
            return boxerMode.santa;
        }
        if (a.equals("sunset")) {
            return boxerMode.sunset;
        }
        if (a.equals("horse")) {
            return boxerMode.horse;
        }
        if (a.equals("cat")) {
            return boxerMode.cat;
        }
        if (a.equals("dog")) {
            return boxerMode.dog;
        }
        if (a.equals("flower")) {
            return boxerMode.flower;
        }
        return boxerMode.normal;
    }

    /**
     * convert color mode to string
     *
     * @param mod table mode
     * @return string
     */
    public static String boxmod2str(boxerMode mod) {
        switch (mod) {
            case normal:
                return "normal";
            case simple:
                return "simple";
            case cowsay:
                return "cowsay";
            case bear:
                return "bear";
            case boy:
                return "boy";
            case girl:
                return "girl";
            case baby:
                return "baby";
            case mouse:
                return "mouse";
            case panther:
                return "panther";
            case santa:
                return "santa";
            case sunset:
                return "sunset";
            case horse:
                return "horse";
            case cat:
                return "cat";
            case dog:
                return "dog";
            case flower:
                return "flower";
            default:
                return "unknown";
        }
    }

    /**
     * list possible boxer modes
     *
     * @param h help to append
     * @param beg beginning
     */
    public static void listBoxerModes(userHelp h, int beg) {
        h.add(null, false, beg, new int[]{-1}, "normal", "select normal mode");
        h.add(null, false, beg, new int[]{-1}, "simple", "select simple mode");
        h.add(null, false, beg, new int[]{-1}, "cowsay", "select cowsay mode");
        h.add(null, false, beg, new int[]{-1}, "bear", "select bear mode");
        h.add(null, false, beg, new int[]{-1}, "boy", "select boy mode");
        h.add(null, false, beg, new int[]{-1}, "girl", "select girl mode");
        h.add(null, false, beg, new int[]{-1}, "baby", "select baby mode");
        h.add(null, false, beg, new int[]{-1}, "mouse", "select mouse mode");
        h.add(null, false, beg, new int[]{-1}, "panther", "select panther mode");
        h.add(null, false, beg, new int[]{-1}, "santa", "select santa mode");
        h.add(null, false, beg, new int[]{-1}, "sunset", "select sunset mode");
        h.add(null, false, beg, new int[]{-1}, "horse", "select horse mode");
        h.add(null, false, beg, new int[]{-1}, "cat", "select cat mode");
        h.add(null, false, beg, new int[]{-1}, "dog", "select dog mode");
        h.add(null, false, beg, new int[]{-1}, "flower", "select flower mode");
    }

    /**
     * apply boxing
     *
     * @param lst list to apply
     * @param mod mode to use
     * @param box need to box
     */
    public static void applyBoxing(List<String> lst, boxerMode mod, boolean box) {
        if (mod == boxerMode.normal) {
            return;
        }
        int max = 0;
        for (int i = 0; i < lst.size(); i++) {
            int o = lst.get(i).length();
            if (o < max) {
                continue;
            }
            max = o;
        }
        if (box) {
            for (int i = 0; i < lst.size(); i++) {
                String a = lst.get(i);
                a = "| " + bits.padEnd(a, max, " ") + " |";
                lst.set(i, a);
            }
            lst.add(0, " /" + bits.padEnd("", max, "~") + "\\");
            lst.add(" \\" + bits.padEnd("", max, "_") + "/");
            max += 4;
        }
        String[] headL = new String[0];
        String[] footL = new String[0];
        String headM = null;
        String footM = null;
        int len;
        switch (mod) {
            case simple:
                len = 0;
                break;
            case cowsay:
                footL = new String[]{
                    "\\",
                    " \\   ^__^",
                    "  \\  (oo)\\_______",
                    "     (__)\\       )\\/\\",
                    "         ||----w |",
                    "         ||     ||",};
                len = 21;
                break;
            case bear:
                headL = new String[]{
                    "         ,---.           ,---.",
                    "        / /\"`.\\.--\"\"\"--./,'\"\\ \\",
                    "        \\ \\    _       _    / /",
                    "         `./  / __   __ \\  \\,'",
                    "          /    /_O)_(_O\\    \\",
                    "          |  .-'  ___  `-.  |",
                    "       .--|       \\_/       |--.",
                    "     ,'    \\   \\   |   /   /    `.",
                    "    /       `.  `--^--'  ,'       \\",
                    " .-\"\"\"\"\"-.    `--.___.--'     .-\"\"\"\"\"-.",
                    "/         \\                  /         \\",
                    "\\         /                  \\         /",};
                headM = " `-`--`--'                    `--'--'-'";
                footL = new String[]{
                    "       )__________|__|__________(",
                    "       )__________|__|__________(",
                    "      |            ||            |",
                    "      |____________||____________|",
                    "        ),-----.(      ),-----.(",
                    "      ,'   ==.   \\    /  .==    `.",
                    "     /            )  (            \\",
                    "     `==========='    `==========='",};
                len = 39;
                break;
            case boy:
                headL = new String[]{
                    "     .-\"\"\"-.",
                    "    / .===. \\",
                    "    \\/ o o \\/",
                    "    ( \\___/ )",};
                headM = "ooo  \\_____/";
                footM = "              ooo";
                footL = new String[]{
                    "     |  |  |",
                    "     |_ | _|",
                    "     |  |  |",
                    "     |__|__|",
                    "     /-'Y'-\\",
                    "    (__/ \\__)",};
                len = 17;
                break;
            case girl:
                headL = new String[]{
                    "      .-\"```\"-.",
                    "     /_______; \\",
                    "    (_________)\\|",
                    "    / / o o \\ \\(_)",
                    "   / ( \\___/ ) \\",};
                headM = "ooo\\__\\_____/__/";
                footM = "                ooo";
                footL = new String[]{
                    "   /           \\",
                    "  /:.:.:.:.:.:.:\\",
                    "      |  |  |",
                    "      \\==|==/",
                    "      /-'Y'-\\",
                    "     (__/ \\__)",};
                len = 19;
                break;
            case baby:
                headL = new String[]{
                    "       \\\\\\/" + "//",
                    "      / _  _ \\",
                    "    (| (o)(o) |)",};
                headM = "  .OOOo--()--oOOO.";
                footM = ".oooO";
                footL = new String[]{
                    " (   )   Oooo.",
                    "  \\ (    (   )",
                    "   \\_)    ) /",
                    "         (_/",};
                len = 18;
                break;
            case mouse:
                headL = new String[]{
                    " .--,       .--,",
                    "( (  \\.---./  ) )",
                    " '.__/o   o\\__.'",
                    "    {=  ^  =}",
                    "     >  -  <",};
                headM = " .\"\"`       `\"\".";
                footL = new String[]{
                    "   ___)( )(___",
                    "  (((__) (__)))",};
                len = 17;
                break;
            case panther:
                headL = new String[]{
                    "   _\\|/_",
                    "   (o o)",};
                headM = "oOO {_} OOo";
                len = 11;
                break;
            case santa:
                headL = new String[]{
                    "        .-\"``\"-.",
                    "       /______; \\",
                    "      {_______}\\|",
                    "      (/ o o \\)(_)",
                    "      (.-.).-.)",
                    "     (    ^    )",};
                headM = "ooo   '-.___.-'";
                footM = "                 ooo";
                footL = new String[]{
                    "      |_  |  _|",
                    "      \\___|___/",
                    "      {___|___}",
                    "       |_ | _|",
                    "       /-'Y'-\\",
                    "      (__/ \\__)",};
                len = 20;
                break;
            case sunset:
                headL = new String[]{
                    "           .",
                    "      .    |    .",
                    "       \\   |   /",
                    "   '.   \\  '  /   .'",
                    "     '. .'```'. .'",};
                headM = ":::::::`       `:::::::";
                len = 23;
                break;
            case horse:
                headL = new String[]{
                    "  |\\\\/|",
                    "  / \" '\\",
                    "  /o o  \\",
                    " /    ) |",
                    "'  _.'  |",};
                headM = "'-'/    \\";
                len = 9;
                break;
            case cat:
                headL = new String[]{
                    "        /\\             /\\",
                    "       |`\\\\_,--=\"=--,_//`|",
                    "       \\ .\"  :'. .':  \". /",
                    "      ==)  _ :  '  : _  (==",
                    "        |>/O\\   _   /O\\<|",
                    "        | \\-\"~` _ `~\"-/ |",
                    "       >|`===. \\_/ .===`|<",
                    " .-\"-.   \\==='  |  '===/   .-\"-.",
                    "{'. '`}   \\,  .-'-.  ,/   {.'. '}",};
                headM = "`\"---\"`     `~-===-~`     `\"---\"`";
                len = 33;
                break;
            case dog:
                headL = new String[]{
                    "      __   _,--=\"=--,_   __",
                    "     /  \\.\"    .-.    \"./  \\",
                    "    /  ,/  _   : :   _  \\/` \\",
                    "    \\  `| /o\\  :_:  /o\\ |\\__/",
                    "     `-'| :=\"~` _ `~\"=: |",
                    "        \\`     (_)     `/",
                    " .-\"-.   \\      |      /   .-\"-.",
                    "{     }  |  /,.-'-.,\\  |  {     }",};
                headM = "(_)_)_)  \\_/`~-===-~`\\_/  (_(_(_)";
                len = 33;
                break;
            case flower:
                headL = new String[]{
                    "   _ _  ",
                    " _{ ' }_",
                    "{ `.!.` }",
                    "',_/Y\\_,'",
                    "  {_,_}",
                    "    |",
                    "  (\\|  /)",
                    "   \\| //",};
                headM = "    |//";
                len = 9;
                break;
            default:
                return;
        }
        int i = lst.size();
        if (i < 1) {
            return;
        }
        String a = bits.padBeg("", (max - len) / 2, " ");
        applyBoxing(lst, 0, a, headM);
        applyBoxing(lst, i - 1, a, footM);
        for (i = 0; i < headL.length; i++) {
            lst.add(i, a + headL[i]);
        }
        for (i = 0; i < footL.length; i++) {
            lst.add(a + footL[i]);
        }
    }

    private static void applyBoxing(List<String> lst, int idx, String beg, String mod) {
        if (mod == null) {
            return;
        }
        beg += mod;
        byte[] ned = beg.getBytes();
        byte[] str = bits.padEnd(lst.get(idx), ned.length, " ").getBytes();
        for (int i = 0; i < ned.length; i++) {
            int o = ned[i];
            if (o <= 32) {
                continue;
            }
            if (o == 'D') {
                o = ' ';
            }
            str[i] = (byte) o;
        }
        lst.set(idx, new String(str));
    }

}
