--
--##############################################################################
--
-- Copyright 2026-present VixESrtr contributors
--
-- Licensed under the Apache License, Version 2.0 (the "License");
-- you may not use this file except in compliance with the License.
-- You may obtain a copy of the License at
--
--     http://www.apache.org/licenses/LICENSE-2.0
--
-- Unless required by applicable law or agreed to in writing, software
-- distributed under the License is distributed on an "AS IS" BASIS,
-- WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
-- See the License for the specific language governing permissions and
-- limitations under the License.
--
--##############################################################################
--
-- Wireshark dissector for the PolKA / M-PolKA header of VixESrtr (ethertype 0x8842).
--   ver(1) ttl(1) proto(2) routeid(16), then the packet of type proto.
-- Install: copy to ~/.local/lib/wireshark/plugins/ (or run wireshark -X lua_script:polka.lua).
-- Preference "Nodes" (Edit > Preferences > Protocols > POLKA): name=coefficient pairs,
-- e.g. "r1=65537 r4=65539"; the coefficient is the node's polkapoly value.  For each
-- node the tree shows the remainder the node computes: for PolKA the polka index of the
-- next hop (0 = last hop), for M-PolKA a bitmap: bit0 = local delivery,
-- bit i+1 = the i-th neighbor of the node ordered by polka index.

local polka = Proto("polka", "PolKA source routing")
local f_ver = ProtoField.uint8("polka.version", "Version", base.DEC, { [0] = "PolKA (unicast)", [1] = "M-PolKA (multicast)" })
local f_ttl = ProtoField.uint8("polka.ttl", "TTL", base.DEC)
local f_proto = ProtoField.uint16("polka.proto", "Protocol", base.HEX)
local f_route = ProtoField.bytes("polka.routeid", "Route ID")
local f_rem = ProtoField.uint16("polka.remainder", "Remainder", base.DEC)
local f_local = ProtoField.bool("polka.local", "Local delivery")
local f_nei = ProtoField.uint8("polka.neighbor", "Copy to neighbor #", base.DEC)
polka.fields = { f_ver, f_ttl, f_proto, f_route, f_rem, f_local, f_nei }
polka.prefs.nodes = Pref.string("Nodes", "", "name=coefficient pairs, separated by spaces or commas")

local etypes = DissectorTable.get("ethertype")

-- same as crc16mktab/crc16calc in misc/forward/p4emu_tab.h
local function remainder(rid, coeff)
    local r = 0
    for i = 0, 13 do
        r = r ~ (rid:get_index(i) << 8)
        for _ = 1, 8 do
            r = r << 1
            if r & 0x10000 ~= 0 then r = r ~ coeff end
        end
        r = r & 0xffff
    end
    return r ~ ((rid:get_index(14) << 8) | rid:get_index(15))
end

local function nodes()
    local res = {}
    for name, coeff in string.gmatch(polka.prefs.nodes, "([^%s,=]+)=(%w+)") do
        res[#res + 1] = { name, tonumber(coeff) }
    end
    return res
end

function polka.dissector(tvb, pinfo, tree)
    if tvb:len() < 20 then return 0 end
    local ver = tvb(0, 1):uint()
    local t = tree:add(polka, tvb(0, 20))
    t:add(f_ver, tvb(0, 1))
    t:add(f_ttl, tvb(1, 1))
    t:add(f_proto, tvb(2, 2))
    t:add(f_route, tvb(4, 16))
    pinfo.cols.protocol = ver == 1 and "M-PolKA" or "PolKA"
    local rid = tvb(4, 16):bytes()
    for _, n in ipairs(nodes()) do
        local r = remainder(rid, n[2])
        local nt = t:add(f_rem, tvb(4, 16), r):prepend_text("node " .. n[1] .. ": ")
        if ver == 1 then
            nt:add(f_local, tvb(4, 16), r & 1 ~= 0)
            for i = 1, 15 do
                if r & (1 << i) ~= 0 then nt:add(f_nei, tvb(4, 16), i - 1) end
            end
        elseif r == 0 then
            nt:append_text(" (last hop, decapsulate)")
        end
    end
    if not etypes:try(tvb(2, 2):uint(), tvb(20):tvb(), pinfo, tree) then
        Dissector.get("data"):call(tvb(20):tvb(), pinfo, tree)
    end
    return 20
end

etypes:add(0x8842, polka)
