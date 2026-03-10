# sdl3-ttf

#### Haskell bindings to SDL3_ttf

Based on fork of haskell sdl2-ttf

Haskell bindings for the True Type Font library for SDL.

- libsdl <https://www.libsdl.org>
- sdl3-ttf <https://github.com/libsdl-org/SDL_ttf>

⚠️ **Dependencies updated:** this package now depends on the [sdl3](https://github.com/klukaszek/sdl3-hs) bindings at commit `ee3010adbfb8018552a24474a95a00ca667d3d95` rather than on `sdl2`.

Please report an issue if you encounter a bug
or feel that something is missing.

##### Install

```bash
git clone git@github.com:haskell-game/sdl3-ttf.git
cd sdl3-ttf
cabal install
```

##### Example

Font example by https://www.1001freefonts.com/organ.font

A small example executable is included with the library. It loads a given font
and uses it to display text in various ways. You can find it in the `example`
directory.
