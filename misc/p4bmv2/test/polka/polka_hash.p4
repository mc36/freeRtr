/*
 * PolKA decode conformance probe for BMv2.
 * Same computation as misc/p4bmv2/include/ig_ctl_polka.p4:
 *   nres = hash(crc16_custom, base 0, data = routeid >> 16 (112 bits), max 2^16)
 *   next = nres ^ (routeid & 0xffff)
 * The result is written into polka.proto and the packet is sent back on port 0.
 */
#include <core.p4>
#include <v1model.p4>

header ethernet_t { bit<48> dst; bit<48> src; bit<16> ethertype; }
header polka_t { bit<8> version; bit<8> ttl; bit<16> proto; bit<128> routeid; }
struct headers { ethernet_t ethernet; polka_t polka; }
struct metadata { }

parser P(packet_in pkt, out headers hdr, inout metadata md, inout standard_metadata_t sm) {
    state start {
        pkt.extract(hdr.ethernet);
        transition select(hdr.ethernet.ethertype) { 0x8842: polka; default: accept; }
    }
    state polka { pkt.extract(hdr.polka); transition accept; }
}

control VC(inout headers hdr, inout metadata md) { apply { } }

control I(inout headers hdr, inout metadata md, inout standard_metadata_t sm) {
    apply {
        sm.egress_spec = 0;
        if (hdr.polka.isValid()) {
            bit<112> ndata = (bit<112>) (hdr.polka.routeid >> 16);
            bit<16> diff = (bit<16>) hdr.polka.routeid;
            bit<16> nres = 0;
            hash(nres, HashAlgorithm.crc16_custom, 16w0, { ndata }, 32w65536);
            hdr.polka.proto = nres ^ diff;
        }
    }
}

control E(inout headers hdr, inout metadata md, inout standard_metadata_t sm) { apply { } }
control CC(inout headers hdr, inout metadata md) { apply { } }
control D(packet_out pkt, in headers hdr) { apply { pkt.emit(hdr); } }

V1Switch(P(), VC(), I(), E(), CC(), D()) main;
