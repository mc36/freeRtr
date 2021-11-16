#ifndef _TABLE_SIZE_P4_
#define _TABLE_SIZE_P4_

#define _WEDGE100BF32X_
#define HAVE_MPLS
//#define HAVE_BRIDGE
#define HAVE_DUPLAB
#define HAVE_BIER
//#define HAVE_MCAST
#define HAVE_POLKA

#define IPV4_LPM_TABLE_SIZE                    2048
#define IPV6_LPM_TABLE_SIZE                    1024
#define IPV4_MCAST_TABLE_SIZE                  512
#define IPV6_MCAST_TABLE_SIZE                  512
#define IPV4_HOST_TABLE_SIZE                   512
#define IPV6_HOST_TABLE_SIZE                   512
#define MPLS_TABLE_SIZE                        1024
#define POLKA_TABLE_SIZE                       256
#define PORT_TABLE_SIZE                        512
#define MAC_TABLE_SIZE                         512
#define BUNDLE_TABLE_SIZE                      512
#define VLAN_TABLE_SIZE                        512
#define NEXTHOP_TABLE_SIZE                     1024
#define IPV4_OUTACL_TABLE_SIZE                 512
#define IPV6_OUTACL_TABLE_SIZE                 512
#define IPV4_OUTQOS_TABLE_SIZE                 512
#define IPV6_OUTQOS_TABLE_SIZE                 512

#endif // _TABLE_SIZE_P4_
