#include "platform_helper.h"

char *Help_GetPlatform() {
#if defined(__APPLE__) && defined(__MACH__)
    return "MacOS";
#endif

#ifdef _WIN32
    return "Windows";
#endif
}
