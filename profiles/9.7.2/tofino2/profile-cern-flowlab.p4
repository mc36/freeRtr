#ifdef PROFILE_CERN_FLOWLAB
#define HAVE_ALPM
#define HAVE_PBR

#define PORT_TABLE_SIZE                        512

#define BUNDLE_TABLE_SIZE                      128

#define VLAN_TABLE_SIZE                        512

#define IPV4_LPM_TABLE_SIZE            4352

#define IPV6_LPM_TABLE_SIZE            34816

#define IPV4_HOST_TABLE_SIZE                   256
#define IPV6_HOST_TABLE_SIZE                   256

#define NEXTHOP_TABLE_SIZE                     512

#define IPV4_PBRACL_TABLE_SIZE         1088

#define IPV6_PBRACL_TABLE_SIZE         8704
#define _TABLE_SIZE_P4_
#endif
