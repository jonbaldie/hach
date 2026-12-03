# libgrapheme character breaking

This subset of [libgrapheme 3.0.0](https://dl.suckless.org/libgrapheme/libgrapheme-3.0.0.tar.gz)
provides `grapheme_next_character_break_utf8` for Hach's prompt editor.
The C files and headers are from upstream, with the unused word-breaking
helper removed from `src/util.c` and `src/util.h` so the word-break tables
are not needed. `gen/character.h`
is generated from the release's Unicode 17.0.0 data with `make gen/character.h`
in the extracted upstream tree. It is checked in so Cabal can build offline
with a C compiler alone, without running the upstream generators.

See `LICENSE` for libgrapheme's ISC license and `LICENSE-Unicode` for the
Unicode data license.
