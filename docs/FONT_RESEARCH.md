# Choosing a Lisp-machine face for Generix

**Prototype LILAC Mono as an Iosevka Fixed custom build.** A saved build plan gives us control over cell width, punctuation, and weight. Use JetBrains Mono NL as the readily available comparison. Judge both on actual 11 px panel labels and 13 px Listener text before choosing. [Iosevka build plans](https://github.com/be5invis/Iosevka/blob/main/doc/custom-build.md) · [JetBrains Mono NL](https://github.com/JetBrains/JetBrainsMono)

## What to borrow from the Lisp machines

The MIT Lisp Machine Manual uses `tvfont` in its display examples. For a visual reference to Symbolics Genera, Common-Lisp.net displays CPTFONT and CPTFONTB recovered from a Genera 8.5 world at integer multiples of the original pixel grid. A separate LispM-Font reconstruction supplies a TTF based on a 13-point MIT CPTFONT bitmap conversion. Use the first specimen to compare actual Genera pixels and the second to study what survives outline conversion. The available provenance establishes CPTFONT for that TTF. TVFONT needs its own verified specimen. [MIT manual](https://tumbleweed.nu/r/lm-3/uv/chinual2nd.html) · [Genera specimen and recovery notice](https://www.common-lisp.net/skins/?skin=genera) · [LispM-Font sources](https://github.com/unjordy/LispM-Font)

For a CADR-inspired design, give the lowercase a high x-height, keep the apertures of `c` and `e` open, and leave daylight between successive closing parentheses. Give `λ` a visible upper stroke, square off the brackets, and keep backquote, quote, and comma distinct. A useful specimen is `(mapcar (λ (x) (<= x 0)) '(1 [l] I))`. Count parentheses and read the comparison at native resolution. Disable programming ligatures so the two source characters in `<=` remain individually visible beside `≤`.

## Linux candidates

| Face | Where I would use it |
| --- | --- |
| Iosevka Fixed | Best starting point for a reproducible custom face. Try a wider cell first if nested forms feel cramped. [Build guide](https://github.com/be5invis/Iosevka/blob/main/doc/custom-build.md) |
| JetBrains Mono NL | Ready-made editor baseline with tall lowercase. The NL build also preserves operator spelling in other applications that enable shaping. [Design](https://www.jetbrains.com/lp/mono/) · [NL edition](https://github.com/JetBrains/JetBrainsMono) |
| IBM Plex Mono | Compare regular and medium on light and dark chrome. A candidate for a desktop that also uses the companion Plex Sans. [IBM Plex family](https://github.com/IBM/plex) |
| Atkinson Hyperlegible Mono | Accessibility reference for distinguishing `I/l/1` and `O/0`. Compare its punctuation in the small status strip. [Braille Institute specimens](https://www.brailleinstitute.org/freefont/) |
| Commit Mono | Neutral comparison for punctuation spacing. Use its specimen with smart kerning off to model Generix’s fixed cells. [Interactive specimen](https://commitmono.com/) |
| Ioskeley Mono | Try this open Iosevka-based take on Berkeley Mono if a wider, geometric terminal face is preferred. Its build plan gives us concrete variants to compare. [Project and recipe](https://github.com/ahatem/IoskeleyMono) |

## Roadmap to a bundled face

1. Pin the Iosevka release and save a `private-build-plans.toml` for LILAC Mono. Start with upright regular and bold, fixed spacing, no ligatures. Print the specimen above, nested forms ten levels deep, and a box-drawing grid at 11, 13, and 16 px at 1× and 2×.
2. Draw original symbol outlines on the same baseline and advance as the text. Extend the Iosevka build or keep an independent UFO symbol source and compile it with `fontmake -u LilacSymbols.ufo -o ttf`. Test box seams at cell edges, the two sizes of disclosure triangle, and each Braille dot. [fontmake](https://github.com/googlefonts/fontmake)
3. Check the built font’s Unicode map and advances, compare FreeType pixel output against the specimen, then bundle the approved TTF, upstream license, notices and reproducible recipe in `assets/fonts/`. Use historical reconstructions for visual comparison while establishing redistribution terms for any proposed imported outlines.

## Coverage in this worktree

The literal audit of all `.lisp` files under `lisp/` and `apps/`, including comments, found `·` (19), `λ` (2), `—` (22), and `…` (6). Side2 also constructs U+FFFD when decoding text. Runtime terminal contents and user input have an open repertoire. The built-in strikes cover the UI symbols and all 256 Braille patterns. The primary and installed fallback faces retain priority. The regression test scans the source trees and draws the symbols using a primary face containing only a question mark and the metric reference letter M, with no system fallback faces attached.
