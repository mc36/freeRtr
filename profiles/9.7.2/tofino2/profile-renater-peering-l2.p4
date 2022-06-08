#ifdef PROFILE_RENATER_PEERING_L2
#define HAVE_BRIDGE
#define HAVE_INACL
#define HAVE_OUTACL

#define PORT_TABLE_SIZE                        512

#define BUNDLE_TABLE_SIZE                      128

#define VLAN_TABLE_SIZE                        512

#define IPV4_LPM_TABLE_SIZE            28645

#define IPV6_LPM_TABLE_SIZE            7161

#define IPV4_HOST_TABLE_SIZE                   256
#define IPV6_HOST_TABLE_SIZE                   256

#define NEXTHOP_TABLE_SIZE                     512


#define MAC_TABLE_SIZE                 34783

#define IPV4_INACL_TABLE_SIZE          7161
#define IPV6_INACL_TABLE_SIZE          3580

#define IPV4_OUTACL_TABLE_SIZE         7161
#define IPV6_OUTACL_TABLE_SIZE         3580
#define _TABLE_SIZE_P4_
#endif
