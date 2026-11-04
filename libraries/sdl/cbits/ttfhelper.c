#include "ttfhelper.h"

SDL_Surface * SDLCALL Help_TTF_RenderText_Solid(
    TTF_Font *font, const char *text, size_t length, SDL_Color *fg) {
    SDL_Color tmp;
    memcpy(&tmp, fg, sizeof(tmp));
    return TTF_RenderText_Solid(font, text, length, tmp);
}

SDL_Surface * SDLCALL Help_TTF_RenderText_Shaded(
    TTF_Font *font, const char *text, size_t length, SDL_Color *fg, SDL_Color *bg) {
    SDL_Color tmpf, tmpb;
    memcpy(&tmpf, fg, sizeof(tmpf));
    memcpy(&tmpb, bg, sizeof(tmpb));
    return TTF_RenderText_Shaded(font, text, length, tmpf, tmpb);
}

SDL_Surface * SDLCALL Help_TTF_RenderText_Blended(
    TTF_Font *font, const char *text, size_t length, SDL_Color *fg) {
    SDL_Color tmp;
    memcpy(&tmp, fg, sizeof(tmp));
    return TTF_RenderText_Blended(font, text, length, tmp);
}
