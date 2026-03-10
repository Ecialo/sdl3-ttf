#include "SDL3/SDL.h"
#include "SDL3_ttf/SDL_ttf.h"

// SDL_ttf render APIs pass SDL_Color by value. These wrappers accept
// pointers, which are easier to work with from Haskell FFI.

SDL_Surface *TTF_RenderText_Solid_p(TTF_Font *font, const char *text, size_t length, SDL_Color *fg)
{
  return TTF_RenderText_Solid(font, text, length, *fg);
}

SDL_Surface *TTF_RenderText_Solid_Wrapped_p(TTF_Font *font, const char *text, size_t length, SDL_Color *fg, int wrapLength)
{
  return TTF_RenderText_Solid_Wrapped(font, text, length, *fg, wrapLength);
}

SDL_Surface *TTF_RenderText_Shaded_p(TTF_Font *font, const char *text, size_t length, SDL_Color *fg, SDL_Color *bg)
{
  return TTF_RenderText_Shaded(font, text, length, *fg, *bg);
}

SDL_Surface *TTF_RenderText_Blended_p(TTF_Font *font, const char *text, size_t length, SDL_Color *fg)
{
  return TTF_RenderText_Blended(font, text, length, *fg);
}

SDL_Surface *TTF_RenderText_Blended_Wrapped_p(TTF_Font *font, const char *text, size_t length, SDL_Color *fg, int wrapLength)
{
  return TTF_RenderText_Blended_Wrapped(font, text, length, *fg, wrapLength);
}

SDL_Surface *TTF_RenderText_LCD_p(TTF_Font *font, const char *text, size_t length, SDL_Color *fg, SDL_Color *bg)
{
  return TTF_RenderText_LCD(font, text, length, *fg, *bg);
}

SDL_Surface *TTF_RenderGlyph_Solid_p(TTF_Font *font, Uint32 ch, SDL_Color *fg)
{
  return TTF_RenderGlyph_Solid(font, ch, *fg);
}

SDL_Surface *TTF_RenderGlyph_Shaded_p(TTF_Font *font, Uint32 ch, SDL_Color *fg, SDL_Color *bg)
{
  return TTF_RenderGlyph_Shaded(font, ch, *fg, *bg);
}

SDL_Surface *TTF_RenderGlyph_Blended_p(TTF_Font *font, Uint32 ch, SDL_Color *fg)
{
  return TTF_RenderGlyph_Blended(font, ch, *fg);
}

SDL_Surface *TTF_RenderGlyph_LCD_p(TTF_Font *font, Uint32 ch, SDL_Color *fg, SDL_Color *bg)
{
  return TTF_RenderGlyph_LCD(font, ch, *fg, *bg);
}
