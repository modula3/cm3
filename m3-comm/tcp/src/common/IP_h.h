/* see IP.i3 */

#ifdef __cplusplus
extern "C" {
#endif

STRUCT_TYPEDEF(addrinfo)
STRUCT_TYPEDEF(hostent)
STRUCT_TYPEDEF(sockaddr)
STRUCT_TYPEDEF(sockaddr_storage)
STRUCT_TYPEDEF(sockaddr_un)
STRUCT_TYPEDEF(sockaddr_in)
STRUCT_TYPEDEF(sockaddr_in6)
STRUCT_TYPEDEF(in_addr)
STRUCT_TYPEDEF(in6_addr)
STRUCT_TYPEDEF(IP__Endpoint)

/* functions */
#define GetAddress          IPInternal__GetAddress
//#define GetAddrInfo       IPInternal__GetAddrInfo // Clashes with Windows.h.
#define GetCanonicalByAddr  IPInternal__GetCanonicalByAddr
#define GetCanonicalByName  IPInternal__GetCanonicalByName
#define GetHostAddr         IPInternal__GetHostAddr
#define GetHostByName       IPInternal__GetHostByName
//#define GetNameInfo       IPInternal__GetNameInfo // Clashes with Windows.h.

int
GetHostByName(const char* s, int* res, hostent** h);

int
GetCanonicalByName(const char* s, TEXT* text, hostent** h);

int
GetCanonicalByAddr(const int* addr, TEXT* result, hostent** h);

int
GetHostAddr(int* address, hostent** h);

int
IPInternal__GetAddrInfo(IP__Endpoint** endpoint, const char* node, const char* port);

int
IPInternal__GetNameInfo(
    int family,
    int port,
    const void* addr,
    TEXT* hostText,
    TEXT* serviceText);

void
IPInternal__CopyStoT(const char* name, TEXT* text);

void
IPInternal__Init(void);

void
IPInternal__NewEndpoint4(IP__Endpoint** endpoint, int port, const in_addr* address);

void
IPInternal__NewEndpoint6(IP__Endpoint** endpoint, int port, const in6_addr* address);

void
IPError__Die(void);

INTEGER
IPInternal__getsockname_in(INTEGER fd, char* address, INTEGER* port);

#ifdef __cplusplus
} /* extern "C" */
#endif
