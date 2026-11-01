#define NK_IMPLEMENTATION
#include "nuklearhelper.h"
#include <memory.h>
#include <stddef.h>

_Static_assert(sizeof(struct nk_command) == 2 * sizeof(nk_size),
    "Mismatched struct size in nk_command.");
_Static_assert(offsetof(struct nk_command, next) == sizeof(nk_size),
    "Misaligned data member in nk_command.");

struct nk_user_font *Help_nk_alloc_user_font(
    int id, float height, nk_text_width_f width) {

    struct nk_user_font *font =
        (struct nk_user_font*)malloc(sizeof(struct nk_user_font));
    if(font) {
        font->userdata.id = id;
        font->height = height;
        font->width = width;
    }
    return font;
}

void Help_nk_free_user_font(struct nk_user_font *font) {
    free(font);
}

struct nk_context *Help_nk_alloc_context(const struct nk_user_font *font) {
    struct nk_context *ctx =
        (struct nk_context*)malloc(sizeof(struct nk_context));
    bool ok = false;
    if(ctx) {
        ok = nk_init_default(ctx, font);
    }
    if(!ok) {
        free(ctx);
        ctx = NULL;
    }
    return ctx;
}

void Help_nk_free_context(struct nk_context *ctx) {
    if(ctx) {
        nk_free(ctx);
        free(ctx);
    }
}

nk_bool Help_nk_begin(struct nk_context *ctx,
    const char *title, struct nk_rect *bounds, nk_flags flags) {
    struct nk_rect tmp;
    memcpy(&tmp, bounds, sizeof(tmp));
    return nk_begin(ctx, title, tmp, flags);
}

void Help_nk_foreach(
    struct nk_context *ctx, void (*callback)(const struct nk_command*)) {
    const struct nk_command *cmd = 0;
    nk_foreach(cmd, ctx) {
        callback(cmd);
    }
    nk_clear(ctx);
}
