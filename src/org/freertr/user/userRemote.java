package org.freertr.user;

import java.util.List;
import org.freertr.clnt.clntCurl;
import org.freertr.enc.encUrl;
import org.freertr.pipe.pipeSide;
import org.freertr.util.cmds;

/**
 * remote management
 *
 * @author matecsaba
 */
public class userRemote {

    private final encUrl rem;

    private final pipeSide pip;

    /**
     * create instance
     *
     * @param conn connection
     * @param base base url
     */
    public userRemote(pipeSide conn, encUrl base) {
        rem = base;
        pip = conn;
    }

    /**
     * do rounds
     */
    public void doer() {
        userReader rdr = new userReader(pip, null);
        userExec exe = new userExec(pip, rdr);
        cmds cmd;
        for (;;) {
            rdr.setContext(exe.getHelping(), rem.server + ">");
            String s = rdr.readLine(null);
            if (s == null) {
                return;
            }
            exe.doTimestamp();
            cmd = new cmds("rem", s);
            cmd.pipe = pip;
            s = cmd.word();
            if (s.equals(cmds.finish)) {
                return;
            }
            if (s.startsWith("sh")) {
                s = rem.toURL(true, true, false, true) + "/.api./show/" + cmd.getRemaining();
            } else {
                s = rem.toURL(true, true, false, true) + "/.api./exec/" + cmd.getOriginal();
            }
            List<String> res = clntCurl.doGetUrl(pip, s);
            if (res == null) {
                cmd.error("nothing returned");
                return;
            }
            rdr.putStrArr(res);
        }
    }

}
