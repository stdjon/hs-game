#include "ttfhelper.h"

SDL_Surface * SDLCALL Help_TTF_RenderText_Blended(
    TTF_Font *font, const char *text, size_t length, SDL_Color *fg) {
    SDL_Color tmp;
    memcpy(&tmp, fg, sizeof(tmp));
    return TTF_RenderText_Blended(font, text, length, tmp);
}
