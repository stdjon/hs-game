#ifndef TTFHELPER_H_
#define TTFHELPER_H_

#include <SDL3_ttf/SDL_ttf.h>

extern SDL_DECLSPEC SDL_Surface * SDLCALL Help_TTF_RenderText_Solid(
    TTF_Font *font, const char *text, size_t length, SDL_Color *fg);

extern SDL_DECLSPEC SDL_Surface * SDLCALL Help_TTF_RenderText_Shaded(
    TTF_Font *font, const char *text, size_t length, SDL_Color *fg, SDL_Color *bg);

extern SDL_DECLSPEC SDL_Surface * SDLCALL Help_TTF_RenderText_Blended(
    TTF_Font *font, const char *text, size_t length, SDL_Color *fg);

#endif//TTFHELPER_H_
