#ifndef __DJGPP__
#ifndef INCLUDED_M3CORE_H
#include "m3core.h"
#endif
#ifndef _WIN32
/* Posix says include <arpa/inet.h>, but FreeBSD 4 inet.h
   requires netinet/in.h
 */
#include <netinet/in.h>
#include <arpa/inet.h>
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* ntohl are sometimes macros (FreeBSD 4) so we don't use M3WRAP1 */

m3_uint32_t Uin__ntohl(m3_uint32_t x) { return ntohl(x); }
UINT16 Uin__ntohs(UINT16 x) { return ntohs(x); }
m3_uint32_t Uin__htonl(m3_uint32_t x) { return htonl(x); }
UINT16 Uin__htons(UINT16 x) { return htons(x); }

#ifdef __cplusplus
} /* extern "C" */
#endif
#endif
