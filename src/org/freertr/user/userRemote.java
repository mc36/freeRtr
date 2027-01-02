package org.freertr.user;

import java.io.File;
import java.util.ArrayList;
import java.util.List;
import org.freertr.cfg.cfgInit;
import org.freertr.clnt.clntCurl;
import org.freertr.enc.encUrl;
import org.freertr.pipe.pipeSetting;
import org.freertr.pipe.pipeSide;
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
        ctx = new userRemoteUrl(conn, base);
        rdr.setContext(ctx, base.server + ">");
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

    private final pipeSide pip;

    private final String tempFile;

    public userRemoteUrl(pipeSide conn, encUrl base) {
        tempFile = cfgInit.getRWpath() + "api" + bits.randomD() + userUpgrade.tmpExt;
        rem = base;
        pip = conn;
    }

    private List<String> doApi(String u) {
        u = rem.toURL(true, true, false, true) + u;
        userFlash.doReceive(pip, encUrl.parseOne(u), new File(tempFile));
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

    public List<String> performCommand(String s, String r) {
        if (s.startsWith("sh")) {
            s = "/.api./show/" + r;
        } else {
            s = "/.api./exec/" + s + " " + r;
        }
        List<String> res = doApi(s);
        if (res != null) {
            return res;
        }
        return bits.str2lst("nothing returned");
    }

}
