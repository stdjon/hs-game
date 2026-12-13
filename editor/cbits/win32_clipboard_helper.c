#include "win32_clipboard_helper.h"

#ifdef _WIN32
#include <windows.h>
#endif

void Help_SetClipboardData(const char *string, size_t len) {
#ifdef _WIN32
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
#endif
}

