package org.freertr.user;

import java.io.File;
import java.util.List;
import org.freertr.addr.addrIP;
import org.freertr.cfg.cfgInit;
import org.freertr.enc.encUrl;
import org.freertr.pipe.pipeDiscard;
import org.freertr.pipe.pipeLine;
import org.freertr.pipe.pipeSetting;
import org.freertr.pipe.pipeSide;
import org.freertr.rtr.rtrLsrp;
import org.freertr.rtr.rtrPvrp;
import org.freertr.util.bits;
import org.freertr.util.cmds;

/**
 * remote management
 *
 * @author matecsaba
 */
public class userRemote {

    private final pipeSide pip;

    private final userReader rdr;

    private final userRemoteCtx ctx;

    /**
     * create instance
     *
     * @param conn connection
     * @param base base url
     */
    public userRemote(pipeSide conn, encUrl base) {
        rdr = new userReader(conn, null);
        ctx = new userRemoteUrl(base);
        rdr.setContext(ctx, "url-" + base.server + ">");
        pip = conn;
    }

    /**
     * create instance
     *
     * @param conn connection
     * @param hdr handler
     * @param adr address
     */
    public userRemote(pipeSide conn, rtrPvrp hdr, addrIP adr) {
        rdr = new userReader(conn, null);
        ctx = new userRemotePvrp(hdr, adr);
        rdr.setContext(ctx, "pvrp-" + adr + ">");
        pip = conn;
    }

    /**
     * create instance
     *
     * @param conn connection
     * @param hdr handler
     * @param adr address
     */
    public userRemote(pipeSide conn, rtrLsrp hdr, addrIP adr) {
        rdr = new userReader(conn, null);
        ctx = new userRemoteLsrp(hdr, adr);
        rdr.setContext(ctx, "lsrp-" + adr + ">");
        pip = conn;
    }

    /**
     * do rounds
     */
    public void doer() {
        for (;;) {
            String s = rdr.readLine(null);
            if (s == null) {
                return;
            }
            pipeSetting.putTimestamp(pip);
            cmds cmd = new cmds("rem", s);
            s = cmd.word();
            if (s.equals(cmds.finish)) {
                return;
            }
            List<String> res = ctx.performCommand(s, cmd.getRemaining());
            if (res == null) {
                res = bits.str2lst("nothing returned");
            }
            rdr.putStrArr(res);
        }
    }

}

abstract class userRemoteCtx implements userContext {

    public abstract List<String> performCommand(String s, String r);

    public boolean endOfCmd(String s) {
        return false;
    }

    public String repairLine(String s) {
        if (s.startsWith("ex")) {
            return cmds.finish;
        }
        s = guessLine(s);
        if (s == null) {
            return "";
        }
        return s;
    }

}

class userRemoteUrl extends userRemoteCtx {

    private final encUrl rem;

    private final String tempFile;

    public userRemoteUrl(encUrl base) {
        tempFile = cfgInit.getRWpath() + "api" + bits.randomD() + userUpgrade.tmpExt;
        rem = base;
    }

    public List<String> performCommand(String s, String r) {
        if (s.startsWith("sh")) {
            s = "/.api./show/" + r;
        } else {
            s = "/.api./exec/" + s + " " + r;
        }
        return doApi(s);
    }

    private List<String> doApi(String s) {
        s = rem.toURL(true, true, false, true) + s;
        pipeLine pipe = new pipeLine(32768, false);
        pipeDiscard.discard(pipe.getSide());
        pipeSide pip = pipe.getSide();
        pip.setTime(120000);
        userFlash.doReceive(pip, encUrl.parseOne(s), new File(tempFile));
        List<String> got = bits.txt2buf(tempFile);
        userFlash.delete(tempFile);
        return got;
    }

    public String guessLine(String s) {
        s = "/.api./show/parser fixed " + s;
        List<String> res = doApi(s);
        if (res == null) {
            return null;
        }
        if (res.size() < 1) {
            return null;
        }
        s = res.get(0);
        if (s.length() < 1) {
            return null;
        }
        return s;
    }

    public List<String> getHelp(String s, boolean oneLine) {
        s = "/.api./show/parser help " + s;
        List<String> res = doApi(s);
        if (res != null) {
            return res;
        }
        return bits.str2lst("nothing returned");
    }

}

class userRemotePvrp extends userRemoteCtx {

    private final rtrPvrp rtr;

    private final addrIP rem;

    public userRemotePvrp(rtrPvrp hdr, addrIP adr) {
        rtr = hdr;
        rem = adr;
    }

    public List<String> performCommand(String s, String r) {
        return rtr.showRemote(rem, s + " " + r);
    }

    public String guessLine(String s) {
        s = "show parser fixed " + s;
        List<String> res = rtr.showRemote(rem, s);
        if (res == null) {
            return null;
        }
        if (res.size() < 1) {
            return null;
        }
        s = res.get(0);
        if (s.length() < 1) {
            return null;
        }
        return s;
    }

    public List<String> getHelp(String s, boolean oneLine) {
        s = "show parser help " + s;
        List<String> res = rtr.showRemote(rem, s);
        if (res != null) {
            return res;
        }
        return bits.str2lst("nothing returned");
    }

}

class userRemoteLsrp extends userRemoteCtx {

    private final rtrLsrp rtr;

    private final addrIP rem;

    public userRemoteLsrp(rtrLsrp hdr, addrIP adr) {
        rtr = hdr;
        rem = adr;
    }

    public List<String> performCommand(String s, String r) {
        return rtr.showRemote(rem, s + " " + r);
    }

    public String guessLine(String s) {
        s = "show parser fixed " + s;
        List<String> res = rtr.showRemote(rem, s);
        if (res == null) {
            return null;
        }
        if (res.size() < 1) {
            return null;
        }
        s = res.get(0);
        if (s.length() < 1) {
            return null;
        }
        return s;
    }

    public List<String> getHelp(String s, boolean oneLine) {
        s = "show parser help " + s;
        List<String> res = rtr.showRemote(rem, s);
        if (res != null) {
            return res;
        }
        return bits.str2lst("nothing returned");
    }

}
