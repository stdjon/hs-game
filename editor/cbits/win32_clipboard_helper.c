#ifdef _WIN32
#include "clipboard_helper.h"

#include <windows.h>

void Help_SetClipboardData(const char *string, size_t len) {
    HGLOBAL hgmem = GlobalAlloc(GMEM_MOVEABLE, len);
    if(hgmem) {
        LPVOID ptr = GlobalLock(hgmem);
        if(ptr) {
            memcpy(ptr, string, len);
            GlobalUnlock(hgmem);
            if(OpenClipboard(0)) {
                EmptyClipboard();
                SetClipboardData(CF_TEXT, hgmem);
                CloseClipboard();
            }
        }
    }
}
#endif

