#if defined(__APPLE__) && defined(__MACH__)
#include "clipboard_helper.h"

#include <objc/NSObjCRuntime.h>
#include <objc/objc-runtime.h>
#include <stdlib.h>
#include <string.h>

extern id const NSPasteboardTypeString;

void Help_SetClipboardData(const char *string, size_t len) {
    char *buffer = (char*)malloc(len + 1);
    if(buffer) {
        memcpy(buffer, string, len);
        buffer[len] = 0;

        Class NSPasteboard = objc_getClass("NSPasteboard");
        Class NSString = objc_getClass("NSString");

        id pboard = ((id (*)(Class, SEL))objc_msgSend)(
            NSPasteboard, sel_registerName("generalPasteboard"));

        id nsStr = ((id (*)(Class, SEL, const char *))objc_msgSend)(
            NSString, sel_registerName("stringWithUTF8String:"), buffer);
        free(buffer);

        ((void (*)(id, SEL))objc_msgSend)(pboard, sel_registerName("clearContents"));
        ((bool (*)(id, SEL, id, id))objc_msgSend)(
            pboard, sel_registerName("setString:forType:"), nsStr, NSPasteboardTypeString);
    }
}
#endif
