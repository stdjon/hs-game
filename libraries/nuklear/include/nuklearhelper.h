#ifndef NUKLEARHELPER_H_
#define NUKLEARHELPER_H_

#include <stdbool.h>
#define NK_BOOL bool

#define NK_INCLUDE_DEFAULT_ALLOCATOR
//#define NK_INCLUDE_STANDARD_BOOL
#include "nuklear.h"


struct nk_user_font *Help_nk_alloc_user_font(
    int id, float height, nk_text_width_f width);
void Help_nk_free_user_font(struct nk_user_font *font);
struct nk_context *Help_nk_alloc_context(const struct nk_user_font *font);
void Help_nk_free_context(struct nk_context *ctx);
bool Help_nk_begin(struct nk_context *ctx,
    const char *title, struct nk_rect *bounds, nk_flags flags);
void Help_nk_foreach(
    struct nk_context *ctx, void (*callback)(const struct nk_command*));

#endif//NUKLEARHELPER_H_
