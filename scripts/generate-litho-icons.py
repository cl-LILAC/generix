#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.10"
# dependencies = ["pillow"]
# ///
"""Generate the Chroma Lithograph Pass 4 unified icon set for Generix.

Renders all 44 icons (10 core, 6 Workbench modes, 28 built-in apps & stock
menu entries) at 4x supersampling using pure deterministic vector geometry,
downscales with LANCZOS + subtle alpha cleanup, writes non-interlaced 8-bit
RGBA PNGs, validates every PNG header, and renders an inspection contact sheet
at /tmp/litho-icons-contact-sheet.png.
"""

from __future__ import annotations

import math
import os
import struct
import sys
import zlib
from pathlib import Path
from typing import Callable

from PIL import Image, ImageDraw

REPO_ROOT = Path(__file__).resolve().parent.parent

# ---------------------------------------------------------------------------
# Official Chroma Lithograph Editorial Palette
# ---------------------------------------------------------------------------
INK = (24, 24, 22, 255)            # #181816 archival charcoal ink
INK_SOFT = (66, 64, 58, 255)       # #42403A secondary technical ink
SHADOW = (24, 24, 22, 102)         # #18181666 subtle 1px graphic offset shadow
PAPER = (245, 242, 232, 255)       # #F5F2E8 warm ivory paper body
PAPER_HI = (252, 250, 244, 255)    # #FCFAF4 crisp highlight
STONE = (229, 223, 206, 255)       # #E5DFCE warm stone secondary surface
STONE_DARK = (196, 189, 171, 255)  # #C4BDAB muted stone rule / trim
WELL_DARK = (34, 35, 31, 255)      # #22231F charcoal screen / CRT well

VERMILION = (212, 77, 40, 255)     # #D44D28 signal / live / audio / alert / lambda
VERMILION_LT = (242, 188, 170, 255)
COBALT = (33, 87, 176, 255)        # #2157B0 code / browser / network / systems
COBALT_LT = (182, 204, 236, 255)
JADE = (27, 125, 76, 255)          # #1B7D4C agents / GBC / processes / healthy
JADE_LT = (168, 218, 191, 255)
AMBER = (196, 123, 14, 255)        # #C47B0E files / notes / docs / calendar / news
AMBER_LT = (242, 214, 158, 255)
LILAC = (110, 66, 173, 255)        # #6E42AD Lisp / REPL / inspector / CHROMA
LILAC_LT = (206, 188, 232, 255)

TRANSPARENT = (0, 0, 0, 0)

# Supersample scale (4x -> 128x128 for 32x32, 96x96 for 24x24)
SCALE = 4


# ---------------------------------------------------------------------------
# Drawing Primitives (4x coordinate space; for 32x32 canvas is 0..128)
# ---------------------------------------------------------------------------
def new_canvas(final_size: int) -> tuple[Image.Image, ImageDraw.ImageDraw]:
    s = final_size * SCALE
    im = Image.new("RGBA", (s, s), TRANSPARENT)
    return im, ImageDraw.Draw(im)


def rrect(
    draw: ImageDraw.ImageDraw,
    box: tuple[float, float, float, float],
    radius: float = 12,
    fill=None,
    outline=None,
    width: int = 8,
) -> None:
    draw.rounded_rectangle(box, radius=radius, fill=fill, outline=outline, width=width)


def plate(
    draw: ImageDraw.ImageDraw,
    box: tuple[float, float, float, float] = (8, 8, 116, 116),
    radius: float = 12,
    fill=PAPER,
    outline=INK,
    width: int = 8,
    shadow_offset: int = 4,
) -> None:
    """Draw a signature Chroma Lithograph architectural plate with hard offset shadow."""
    x0, y0, x1, y1 = box
    if shadow_offset:
        rrect(
            draw,
            (x0 + shadow_offset, y0 + shadow_offset, x1 + shadow_offset, y1 + shadow_offset),
            radius=radius,
            fill=SHADOW,
        )
    rrect(draw, box, radius=radius, fill=fill, outline=outline, width=width)


def draw_lambda_glyph(
    draw: ImageDraw.ImageDraw,
    cx: float,
    cy: float,
    h: float,
    color=INK,
    stroke: int = 10,
) -> None:
    """Draw a bold, unmistakable architectural lambda glyph centered around (cx, cy)."""
    top_y = cy - h * 0.46
    bot_y = cy + h * 0.46
    mid_y = cy - h * 0.04
    w = h * 0.72
    # Top small serif foot + main descending diagonal (top-left -> bottom-right)
    draw.line(
        [(cx - w * 0.30, top_y), (cx - w * 0.08, top_y), (cx + w * 0.36, bot_y)],
        fill=color,
        width=stroke,
        joint="curve",
    )
    # Left leg branching from middle of spine to bottom-left
    draw.line(
        [(cx + w * 0.06, mid_y), (cx - w * 0.36, bot_y)],
        fill=color,
        width=stroke,
    )
    # Crisp bottom serif feet for architectural print feel
    foot = stroke * 0.55
    draw.line(
        [(cx - w * 0.46, bot_y), (cx - w * 0.22, bot_y)],
        fill=color,
        width=max(4, stroke - 2),
    )
    draw.line(
        [(cx + w * 0.22, bot_y), (cx + w * 0.48, bot_y)],
        fill=color,
        width=max(4, stroke - 2),
    )


def draw_chevron(
    draw: ImageDraw.ImageDraw,
    x: float,
    cy: float,
    w: float,
    h: float,
    color=INK,
    stroke: int = 8,
) -> None:
    draw.line(
        [(x, cy - h / 2), (x + w, cy), (x, cy + h / 2)],
        fill=color,
        width=stroke,
        joint="curve",
    )


def finalize(im: Image.Image, final_size: int) -> Image.Image:
    """Downscale 4x canvas to final_size with LANCZOS and crisp alpha cleanup."""
    out = im.resize((final_size, final_size), Image.Resampling.LANCZOS).convert("RGBA")
    px = out.load()
    for y in range(final_size):
        for x in range(final_size):
            r, g, b, a = px[x, y]
            if a < 20:
                px[x, y] = (0, 0, 0, 0)
            elif a >= 240:
                px[x, y] = (r, g, b, 255)
    return out


# ---------------------------------------------------------------------------
# Group 1: Core 10 Icons (assets/icons/*.png)
# ---------------------------------------------------------------------------
def icon_lambda() -> Image.Image:
    # 24x24 -> 96x96 at 4x
    im, d = new_canvas(24)
    plate(d, (6, 6, 86, 86), radius=12, fill=PAPER, outline=INK, width=8, shadow_offset=4)
    # Vermilion header/signal stripe across top inside frame
    d.rectangle((12, 12, 80, 30), fill=VERMILION)
    d.line([(12, 30), (80, 30)], fill=INK, width=5)
    # Bold architectural lambda centered comfortably in the paper body
    draw_lambda_glyph(d, cx=46, cy=56, h=38, color=INK, stroke=9)
    # Re-stroke outer border cleanly over stripe corners
    rrect(d, (6, 6, 86, 86), radius=12, outline=INK, width=8)
    return finalize(im, 24)


def icon_sun() -> Image.Image:
    # 24x24 -> 96x96 at 4x
    im, d = new_canvas(24)
    cx, cy = 46, 46
    # Shadow for disc
    d.ellipse((cx - 24 + 3, cy - 24 + 3, cx + 24 + 3, cy + 24 + 3), fill=SHADOW)
    # 8 crisp geometric radial ticks (bold ink ticks with subtle paper rim for dark mode)
    for i in range(8):
        ang = i * math.pi / 4.0
        r0, r1 = 29, 43
        p0 = (cx + r0 * math.cos(ang), cy + r0 * math.sin(ang))
        p1 = (cx + r1 * math.cos(ang), cy + r1 * math.sin(ang))
        d.line([p0, p1], fill=PAPER, width=12)
        d.line([p0, p1], fill=INK, width=6)
    # Sun body: crisp warm paper ring + bold amber core + charcoal ink outline
    d.ellipse((cx - 24, cy - 24, cx + 24, cy + 24), fill=PAPER, outline=INK, width=8)
    d.ellipse((cx - 15, cy - 15, cx + 15, cy + 15), fill=AMBER, outline=INK, width=4)
    d.ellipse((cx - 6, cy - 6, cx + 2, cy + 2), fill=PAPER_HI)
    return finalize(im, 24)


def icon_workbench() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 12, 116, 112), radius=10, fill=PAPER, outline=INK, width=8)
    # Vermilion title flag across top
    d.rectangle((14, 18, 110, 38), fill=VERMILION)
    d.line([(14, 38), (110, 38)], fill=INK, width=6)
    # Left stone mode rail
    d.rectangle((14, 40, 42, 106), fill=STONE)
    d.line([(42, 40), (42, 106)], fill=INK, width=6)
    # Rail pips
    d.rectangle((22, 50, 34, 58), fill=VERMILION)
    d.rectangle((22, 68, 34, 76), fill=INK_SOFT)
    d.rectangle((22, 86, 34, 94), fill=INK_SOFT)
    # Right pane: cobalt code bars
    d.rectangle((52, 50, 98, 58), fill=COBALT)
    d.rectangle((58, 66, 102, 74), fill=INK)
    d.rectangle((58, 82, 88, 90), fill=COBALT)
    d.rectangle((52, 96, 78, 102), fill=INK_SOFT)
    rrect(d, (8, 12, 116, 112), radius=10, outline=INK, width=8)
    return finalize(im, 32)


def icon_files() -> Image.Image:
    im, d = new_canvas(32)
    # Shadow of folder + tab
    d.polygon(
        [(12, 22), (56, 22), (66, 36), (120, 36), (120, 116), (12, 116)],
        fill=SHADOW,
    )
    # Back amber spine & tab
    d.polygon(
        [(8, 18), (52, 18), (64, 34), (116, 34), (116, 112), (8, 112)],
        fill=AMBER,
        outline=INK,
    )
    # Crisp outline around tab+back
    d.line(
        [(8, 18), (52, 18), (64, 34), (116, 34), (116, 112), (8, 112), (8, 18)],
        fill=INK,
        width=8,
        joint="curve",
    )
    # Front warm ivory folio
    rrect(d, (8, 42, 116, 112), radius=8, fill=PAPER, outline=INK, width=8)
    # Archival ink catalog rules
    d.rectangle((24, 58, 92, 66), fill=INK)
    d.rectangle((24, 74, 100, 82), fill=AMBER)
    d.rectangle((24, 90, 76, 98), fill=INK_SOFT)
    return finalize(im, 32)


def icon_side2() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 10, 116, 114), radius=10, fill=PAPER, outline=INK, width=8)
    # Vermilion left rail
    d.rectangle((14, 16, 34, 108), fill=VERMILION)
    d.line([(34, 16), (34, 108)], fill=INK, width=6)
    # Center vertical split between two agent panes
    d.line([(76, 16), (76, 108)], fill=INK, width=6)
    # Left pane: jade live mission dot + ink telemetry bars
    d.ellipse((44, 26, 66, 48), fill=JADE, outline=INK, width=5)
    d.rectangle((42, 58, 68, 66), fill=INK)
    d.rectangle((42, 74, 64, 82), fill=INK_SOFT)
    d.rectangle((42, 90, 68, 98), fill=JADE)
    # Right pane: secondary agent readout
    d.rectangle((84, 28, 104, 50), fill=STONE, outline=INK, width=4)
    d.rectangle((84, 62, 104, 70), fill=COBALT)
    d.rectangle((84, 78, 100, 86), fill=INK)
    d.rectangle((84, 94, 104, 100), fill=INK_SOFT)
    rrect(d, (8, 10, 116, 114), radius=10, outline=INK, width=8)
    return finalize(im, 32)


def icon_fleet() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=12, fill=PAPER, outline=INK, width=8)
    # Topology connecting lines (triangle hub)
    top = (62, 34)
    bl = (34, 86)
    br = (90, 86)
    d.line([top, bl], fill=INK, width=8)
    d.line([top, br], fill=INK, width=8)
    d.line([bl, br], fill=INK, width=8)
    # 3 architectural node boxes with cobalt/jade pips
    nodes = [
        (top, COBALT),
        (bl, JADE),
        (br, JADE),
    ]
    for (nx, ny), col in nodes:
        rrect(d, (nx - 18, ny - 18, nx + 18, ny + 18), radius=6, fill=PAPER_HI, outline=INK, width=6)
        d.rectangle((nx - 10, ny - 10, nx + 10, ny + 10), fill=col)
    return finalize(im, 32)


def icon_displays() -> Image.Image:
    im, d = new_canvas(32)
    # Secondary smaller display (back-right)
    plate(d, (54, 12, 116, 70), radius=6, fill=STONE, outline=INK, width=8)
    d.rectangle((62, 20, 108, 62), fill=COBALT_LT)
    d.rectangle((92, 26, 102, 38), fill=JADE)
    # Stand for secondary (paper-filled with ink border so it reads on dark mode)
    d.rectangle((70, 74, 102, 86), fill=PAPER, outline=INK, width=5)
    # Primary larger display (front-left)
    plate(d, (8, 32, 88, 94), radius=8, fill=PAPER, outline=INK, width=8)
    d.rectangle((16, 40, 80, 86), fill=COBALT)
    # Drafting crosshair ticks inside cobalt viewport
    d.line([(48, 42), (48, 84)], fill=PAPER, width=4)
    d.line([(18, 63), (78, 63)], fill=PAPER, width=4)
    d.rectangle((22, 46, 36, 58), fill=AMBER)
    # Primary stand (warm stone fill + ink outline for dark & light contrast)
    d.rectangle((42, 92, 54, 106), fill=STONE, outline=INK, width=4)
    d.rectangle((26, 102, 70, 114), fill=PAPER, outline=INK, width=5)
    return finalize(im, 32)


def icon_notes() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (16, 8, 112, 116), radius=8, fill=PAPER, outline=INK, width=8)
    # Amber editorial header band
    d.rectangle((22, 14, 106, 36), fill=AMBER)
    d.line([(22, 36), (106, 36)], fill=INK, width=6)
    # Vertical vermilion margin rule
    d.line([(36, 38), (36, 108)], fill=VERMILION, width=4)
    # Crisp ruled ink text lines
    d.rectangle((46, 48, 98, 56), fill=INK)
    d.rectangle((46, 64, 92, 72), fill=INK_SOFT)
    d.rectangle((46, 80, 98, 88), fill=INK)
    d.rectangle((46, 96, 78, 104), fill=INK_SOFT)
    rrect(d, (16, 8, 112, 116), radius=8, outline=INK, width=8)
    return finalize(im, 32)


def icon_settings() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=12, fill=PAPER, outline=INK, width=8)
    # 3 Dieter Rams / Braun horizontal slider tracks & knobs
    rows = [
        (34, 42, VERMILION),
        (62, 82, COBALT),
        (90, 52, AMBER),
    ]
    for ry, kx, col in rows:
        d.line([(24, ry), (100, ry)], fill=INK, width=8)
        rrect(d, (kx - 12, ry - 12, kx + 12, ry + 12), radius=4, fill=col, outline=INK, width=6)
    return finalize(im, 32)


def icon_lock() -> Image.Image:
    im, d = new_canvas(32)
    # Clean architectural U-shackle: thick stone/paper U with crisp outer & inner ink outline
    # Draw outer silhouette in ink, inner U body in paper, inner cutout transparent!
    shackle = Image.new("RGBA", im.size, TRANSPARENT)
    sd = ImageDraw.Draw(shackle)
    # Outer charcoal U
    sd.pieslice((26, 8, 98, 80), start=180, end=360, fill=INK)
    sd.rectangle((26, 44, 98, 60), fill=INK)
    # Paper core U
    sd.pieslice((33, 15, 91, 73), start=180, end=360, fill=PAPER)
    sd.rectangle((33, 44, 91, 60), fill=PAPER)
    # Inner charcoal border
    sd.pieslice((43, 25, 81, 63), start=180, end=360, fill=INK)
    sd.rectangle((43, 44, 81, 60), fill=INK)
    # Punch transparent center hole
    sd.pieslice((49, 31, 75, 57), start=180, end=360, fill=TRANSPARENT)
    sd.rectangle((49, 44, 75, 60), fill=TRANSPARENT)
    im.alpha_composite(shackle)
    # Lock body
    plate(d, (16, 52, 108, 114), radius=10, fill=PAPER, outline=INK, width=8)
    # Top stone accent strip
    d.rectangle((24, 58, 100, 70), fill=STONE)
    d.line([(24, 70), (100, 70)], fill=INK, width=4)
    # Keyhole with bold vermilion pip
    d.ellipse((49, 73, 75, 97), fill=VERMILION, outline=INK, width=6)
    d.rectangle((56, 88, 68, 106), fill=INK)
    rrect(d, (16, 52, 108, 114), radius=10, outline=INK, width=8)
    return finalize(im, 32)


# ---------------------------------------------------------------------------
# Group 2: Private Workbench 6 Icons (assets/icons/workbench/*.png, 32x32)
# ---------------------------------------------------------------------------
def icon_wb_repl() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 10, 116, 114), radius=10, fill=PAPER, outline=INK, width=8)
    # Lilac header bar
    d.rectangle((14, 16, 110, 36), fill=LILAC)
    d.line([(14, 36), (110, 36)], fill=INK, width=6)
    # Lambda + prompt arrow
    draw_lambda_glyph(d, cx=42, cy=68, h=42, color=INK, stroke=9)
    draw_chevron(d, x=72, cy=68, w=22, h=28, color=LILAC, stroke=9)
    # Eval result rule
    d.rectangle((24, 96, 98, 104), fill=LILAC)
    rrect(d, (8, 10, 116, 114), radius=10, outline=INK, width=8)
    return finalize(im, 32)


def icon_wb_lisp_shell() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 10, 116, 114), radius=10, fill=PAPER, outline=INK, width=8)
    # Cobalt header stripe
    d.rectangle((14, 16, 110, 38), fill=COBALT)
    d.line([(14, 38), (110, 38)], fill=INK, width=6)
    # Amber prompt pip in header
    d.ellipse((22, 21, 34, 33), fill=AMBER)
    # Command prompt >_ on warm paper
    draw_chevron(d, x=26, cy=68, w=26, h=34, color=COBALT, stroke=10)
    d.rectangle((62, 82, 100, 92), fill=INK)
    d.rectangle((62, 52, 86, 62), fill=AMBER)
    rrect(d, (8, 10, 116, 114), radius=10, outline=INK, width=8)
    return finalize(im, 32)


def icon_wb_terminal() -> Image.Image:
    im, d = new_canvas(32)
    # Warm ivory outer bezel framing a charcoal screen -> pops on BOTH light and dark!
    plate(d, (8, 12, 116, 112), radius=10, fill=PAPER, outline=INK, width=8)
    rrect(d, (18, 22, 106, 102), radius=4, fill=WELL_DARK, outline=INK, width=4)
    # Crisp ivory > prompt + bold jade block cursor
    draw_chevron(d, x=28, cy=56, w=22, h=28, color=PAPER, stroke=9)
    d.rectangle((62, 42, 84, 70), fill=JADE)
    d.rectangle((28, 82, 74, 90), fill=STONE_DARK)
    return finalize(im, 32)


def icon_wb_docs() -> Image.Image:
    im, d = new_canvas(32)
    # Open book silhouette with shadow
    plate(d, (8, 18, 116, 110), radius=8, fill=PAPER, outline=INK, width=8)
    # Center spine fold
    d.line([(62, 20), (62, 108)], fill=INK, width=8)
    # Left page lines
    d.rectangle((20, 34, 52, 42), fill=INK)
    d.rectangle((20, 50, 52, 58), fill=INK_SOFT)
    d.rectangle((20, 66, 52, 74), fill=INK)
    d.rectangle((20, 82, 46, 90), fill=INK_SOFT)
    # Right page lines
    d.rectangle((72, 50, 104, 58), fill=INK)
    d.rectangle((72, 66, 104, 74), fill=INK_SOFT)
    d.rectangle((72, 82, 98, 90), fill=INK)
    # Bold amber bookmark ribbon sticking out at top-right
    d.polygon([(78, 10), (100, 10), (100, 52), (89, 42), (78, 52)], fill=AMBER)
    d.line(
        [(78, 10), (100, 10), (100, 52), (89, 42), (78, 52), (78, 10)],
        fill=INK,
        width=6,
    )
    return finalize(im, 32)


def icon_wb_logs() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=10, fill=PAPER, outline=INK, width=8)
    # 3 structured chronological log rows with severity pips
    rows = [
        (30, JADE, 100),
        (60, AMBER, 88),
        (90, VERMILION, 96),
    ]
    for ry, col, end_x in rows:
        d.rectangle((22, ry - 10, 40, ry + 8), fill=col, outline=INK, width=4)
        d.rectangle((48, ry - 6, end_x, ry + 4), fill=INK)
    # Subtle dividing rules
    d.line([(20, 45), (104, 45)], fill=STONE_DARK, width=4)
    d.line([(20, 75), (104, 75)], fill=STONE_DARK, width=4)
    return finalize(im, 32)


def icon_wb_pin() -> Image.Image:
    im, d = new_canvas(32)
    # Paper tack-disc medallion so pushpin reads crisply on dark & light
    plate(d, (8, 8, 116, 116), radius=54, fill=PAPER, outline=INK, width=8)
    # Bold vertical architectural pushpin centered inside medallion
    # Needle
    d.polygon([(56, 74), (68, 74), (62, 106)], fill=INK)
    # Collar base
    rrect(d, (28, 60, 96, 78), radius=6, fill=VERMILION, outline=INK, width=6)
    # Stem
    d.rectangle((44, 38, 80, 64), fill=VERMILION, outline=INK, width=6)
    # Top cap
    rrect(d, (32, 20, 92, 42), radius=8, fill=VERMILION, outline=INK, width=6)
    # Paper specular notch on cap
    d.rectangle((42, 27, 66, 33), fill=PAPER_HI)
    return finalize(im, 32)


# ---------------------------------------------------------------------------
# Group 3: NEW Built-In Apps & Stock Menu Icons (assets/icons/apps/*.png, 32x32)
# ---------------------------------------------------------------------------
def icon_app_listener() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 10, 116, 114), radius=10, fill=PAPER, outline=INK, width=8)
    # Lilac presentation chip bar at top
    d.rectangle((14, 16, 110, 44), fill=LILAC_LT)
    d.line([(14, 44), (110, 44)], fill=INK, width=6)
    rrect(d, (22, 22, 66, 38), radius=4, fill=LILAC, outline=INK, width=4)
    rrect(d, (72, 22, 102, 38), radius=4, fill=PAPER_HI, outline=INK, width=4)
    # Eval console line with bold lilac > prompt
    draw_chevron(d, x=22, cy=64, w=18, h=22, color=LILAC, stroke=9)
    d.rectangle((48, 58, 102, 68), fill=INK)
    # Presentation output chip
    rrect(d, (22, 80, 100, 104), radius=6, fill=LILAC, outline=INK, width=6)
    d.rectangle((34, 88, 82, 96), fill=PAPER_HI)
    rrect(d, (8, 10, 116, 114), radius=10, outline=INK, width=8)
    return finalize(im, 32)


def icon_app_inspector() -> Image.Image:
    im, d = new_canvas(32)
    # Slot table card
    plate(d, (8, 8, 98, 108), radius=8, fill=PAPER, outline=INK, width=8)
    # Cobalt key column
    d.rectangle((14, 14, 44, 102), fill=COBALT_LT)
    d.line([(44, 14), (44, 102)], fill=INK, width=6)
    for ry in (30, 52, 74):
        d.rectangle((20, ry, 38, ry + 8), fill=COBALT)
        d.rectangle((52, ry, 88, ry + 8), fill=INK_SOFT)
    rrect(d, (8, 8, 98, 108), radius=8, outline=INK, width=8)
    # Overlaid cobalt-rimmed magnifying glass (bottom-right)
    d.line([(86, 86), (114, 114)], fill=INK, width=16)
    d.line([(88, 88), (112, 112)], fill=COBALT, width=8)
    d.ellipse((50, 48, 100, 98), fill=PAPER_HI, outline=INK, width=8)
    d.ellipse((56, 54, 94, 92), outline=COBALT, width=6)
    d.ellipse((64, 62, 74, 72), fill=COBALT_LT)
    return finalize(im, 32)


def icon_app_docs_examiner() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 10, 116, 114), radius=8, fill=PAPER, outline=INK, width=8)
    # Cobalt left index sidebar
    d.rectangle((14, 16, 44, 108), fill=COBALT)
    d.line([(44, 16), (44, 108)], fill=INK, width=6)
    for ry in (28, 48, 68, 88):
        d.rectangle((22, ry, 36, ry + 8), fill=PAPER)
    # Right technical schematic box + doc lines
    d.rectangle((54, 24, 104, 60), fill=COBALT_LT, outline=INK, width=6)
    d.line([(62, 50), (76, 34), (96, 48)], fill=COBALT, width=6)
    d.rectangle((54, 72, 104, 80), fill=INK)
    d.rectangle((54, 88, 92, 96), fill=INK_SOFT)
    rrect(d, (8, 10, 116, 114), radius=8, outline=INK, width=8)
    return finalize(im, 32)


def icon_app_lisp_editor() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=8, fill=PAPER, outline=INK, width=8)
    # Left paren '(' and right paren ')' cleanly framing (λ|) without overlap
    d.arc((18, 26, 44, 98), start=112, end=248, fill=LILAC, width=10)
    d.arc((84, 26, 110, 98), start=292, end=68, fill=LILAC, width=10)
    # Bold architectural lambda centered slightly left of cursor
    draw_lambda_glyph(d, cx=52, cy=62, h=42, color=INK, stroke=9)
    # Crisp vermilion vertical cursor bar inside right paren
    d.rectangle((76, 28, 86, 94), fill=VERMILION)
    return finalize(im, 32)


def icon_app_bar_customizer() -> Image.Image:
    im, d = new_canvas(32)
    # Desktop schematic frame
    plate(d, (8, 10, 116, 114), radius=10, fill=PAPER, outline=INK, width=8)
    # Upper workspace preview area in stone
    d.rectangle((14, 16, 110, 66), fill=STONE)
    # Crisp downward customization arrow pointing to bottom plinth bar
    d.rectangle((58, 24, 68, 46), fill=INK)
    d.polygon([(46, 44), (80, 44), (63, 62)], fill=VERMILION)
    # Bottom instrument plinth bar with 3 widget slots + vermilion pip
    d.line([(14, 66), (110, 66)], fill=INK, width=6)
    d.rectangle((14, 68, 110, 108), fill=PAPER)
    d.rectangle((20, 76, 44, 100), fill=COBALT, outline=INK, width=4)
    d.rectangle((50, 76, 74, 100), fill=JADE, outline=INK, width=4)
    d.rectangle((80, 76, 104, 100), fill=AMBER, outline=INK, width=4)
    # Vermilion anchor pip
    d.ellipse((22, 22, 38, 38), fill=VERMILION, outline=INK, width=4)
    rrect(d, (8, 10, 116, 114), radius=10, outline=INK, width=8)
    return finalize(im, 32)


def icon_app_meta_run() -> Image.Image:
    im, d = new_canvas(32)
    # Target-lit outer corner brackets around the command matrix bar
    for pts in [
        [(6, 30), (6, 12), (28, 12)],
        [(96, 12), (118, 12), (118, 30)],
        [(6, 94), (6, 112), (28, 112)],
        [(96, 112), (118, 112), (118, 94)],
    ]:
        d.line(pts, fill=VERMILION, width=10, joint="curve")
    # Horizontal command matrix plate centered inside brackets
    plate(d, (12, 26, 112, 98), radius=8, fill=PAPER, outline=INK, width=8)
    # Vermilion left prompt block with crisp ivory lambda
    d.rectangle((18, 32, 60, 92), fill=VERMILION)
    d.line([(60, 32), (60, 92)], fill=INK, width=6)
    draw_lambda_glyph(d, cx=39, cy=62, h=38, color=PAPER_HI, stroke=8)
    # Command prompt chevron & query cursor block on right
    draw_chevron(d, x=68, cy=62, w=16, h=24, color=INK, stroke=8)
    d.rectangle((92, 54, 104, 70), fill=COBALT)
    rrect(d, (12, 26, 112, 98), radius=8, outline=INK, width=8)
    return finalize(im, 32)


def icon_app_process_inspector() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 12, 116, 112), radius=10, fill=PAPER, outline=INK, width=8)
    # Dark oscilloscope CRT screen inside paper bezel
    rrect(d, (16, 20, 108, 104), radius=4, fill=WELL_DARK, outline=INK, width=4)
    # Subtle scope baseline
    d.line([(20, 64), (104, 64)], fill=INK_SOFT, width=4)
    # Bright phosphor jade pulse waveform + vermilion peak spike
    scope_jade = (46, 186, 114, 255)
    pts_jade = [(20, 66), (40, 66), (50, 84), (62, 30), (76, 88), (86, 66), (104, 66)]
    d.line(pts_jade, fill=scope_jade, width=11, joint="curve")
    # Vermilion hot peak cap
    d.line([(56, 54), (62, 30), (69, 58)], fill=VERMILION, width=11, joint="curve")
    d.ellipse((54, 23, 70, 39), fill=VERMILION)
    return finalize(im, 32)


def icon_app_ai_quota() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=10, fill=PAPER, outline=INK, width=8)
    # Crisp baseline
    d.line([(20, 100), (104, 100)], fill=INK, width=8)
    # 3 vertical equalizer quota bars: jade (tall), cobalt (med), amber (low-med)
    bars = [
        (22, 30, 44, JADE),
        (51, 48, 73, COBALT),
        (80, 64, 102, AMBER),
    ]
    for x0, top_y, x1, col in bars:
        d.rectangle((x0, top_y, x1, 98), fill=col, outline=INK, width=6)
    # Threshold mark line
    d.line([(20, 22), (104, 22)], fill=STONE_DARK, width=4)
    return finalize(im, 32)


def icon_app_nyxt_bridge() -> Image.Image:
    im, d = new_canvas(32)
    # Circular architectural globe / compass medallion
    plate(d, (8, 8, 116, 116), radius=54, fill=PAPER, outline=INK, width=8)
    # Cobalt globe fill
    d.ellipse((18, 18, 106, 106), fill=COBALT, outline=INK, width=6)
    # Crisp paper equator & meridian axis
    d.line([(62, 20), (62, 104)], fill=PAPER, width=7)
    d.line([(20, 62), (104, 62)], fill=PAPER, width=7)
    # Bold vermilion compass pointer diamond at center
    d.polygon([(62, 30), (80, 62), (62, 94), (44, 62)], fill=VERMILION, outline=INK)
    d.line([(62, 30), (80, 62), (62, 94), (44, 62), (62, 30)], fill=INK, width=6)
    d.ellipse((55, 55, 69, 69), fill=PAPER_HI)
    return finalize(im, 32)


def icon_app_gbc_studio() -> Image.Image:
    im, d = new_canvas(32)
    # Iconic Game Boy Color vertical shell silhouette
    plate(d, (16, 6, 108, 118), radius=14, fill=PAPER, outline=INK, width=8)
    # Screen bezel (charcoal) + jade/cobalt LCD screen
    rrect(d, (26, 16, 98, 64), radius=6, fill=WELL_DARK, outline=INK, width=4)
    d.rectangle((36, 24, 90, 56), fill=JADE_LT)
    # Crisp cobalt/jade pixel blocks inside LCD
    d.rectangle((44, 30, 62, 48), fill=COBALT)
    d.rectangle((66, 36, 82, 48), fill=JADE)
    # Power LED pip
    d.ellipse((28, 30, 36, 38), fill=VERMILION)
    # Black D-pad on lower-left
    d.rectangle((30, 78, 56, 90), fill=INK)
    d.rectangle((37, 71, 49, 97), fill=INK)
    # Vermilion A & B round buttons on lower-right
    d.ellipse((80, 69, 98, 87), fill=VERMILION, outline=INK, width=4)
    d.ellipse((64, 85, 82, 103), fill=VERMILION, outline=INK, width=4)
    return finalize(im, 32)


def icon_app_image_viewer() -> Image.Image:
    im, d = new_canvas(32)
    # Framed lithograph print mat
    plate(d, (8, 12, 116, 112), radius=8, fill=PAPER, outline=INK, width=8)
    # Sky & sun
    d.rectangle((18, 22, 106, 86), fill=COBALT_LT, outline=INK, width=5)
    d.ellipse((74, 28, 96, 50), fill=AMBER, outline=INK, width=4)
    # Geometric lithograph mountains
    d.polygon([(20, 84), (48, 42), (76, 84)], fill=JADE, outline=INK)
    d.polygon([(56, 84), (80, 54), (104, 84)], fill=COBALT, outline=INK)
    d.line([(20, 84), (48, 42), (76, 84)], fill=INK, width=5)
    d.line([(56, 84), (80, 54), (104, 84)], fill=INK, width=5)
    # Loupe ring detail in lower-right
    d.ellipse((74, 72, 104, 102), fill=PAPER_HI, outline=INK, width=6)
    d.ellipse((81, 79, 97, 95), outline=VERMILION, width=4)
    return finalize(im, 32)


def icon_app_screenshot_studio() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 10, 116, 114), radius=10, fill=PAPER, outline=INK, width=8)
    # 4 crisp viewfinder crop brackets inside
    b = 8
    # Top-left
    d.line([(24, 46), (24, 26), (44, 26)], fill=INK, width=b)
    # Top-right
    d.line([(80, 26), (100, 26), (100, 46)], fill=INK, width=b)
    # Bottom-left
    d.line([(24, 78), (24, 98), (44, 98)], fill=INK, width=b)
    # Bottom-right
    d.line([(80, 98), (100, 98), (100, 78)], fill=INK, width=b)
    # Center vermilion shutter target circle + crosshair ticks
    d.line([(62, 34), (62, 90)], fill=INK_SOFT, width=4)
    d.line([(34, 62), (90, 62)], fill=INK_SOFT, width=4)
    d.ellipse((44, 44, 80, 80), fill=VERMILION, outline=INK, width=6)
    d.ellipse((55, 55, 69, 69), fill=PAPER_HI)
    return finalize(im, 32)


def icon_app_chroma_visual() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=10, fill=PAPER, outline=INK, width=8)
    # 4x4 pixel sprite grid palette
    grid = [
        [PAPER,     VERMILION, VERMILION, PAPER],
        [COBALT,    AMBER,     AMBER,     COBALT],
        [COBALT,    JADE,      LILAC,     COBALT],
        [STONE,     JADE,      JADE,      STONE],
    ]
    x0, y0 = 18, 18
    cell = 22
    for row in range(4):
        for col in range(4):
            cx0 = x0 + col * cell
            cy0 = y0 + row * cell
            d.rectangle((cx0, cy0, cx0 + cell, cy0 + cell), fill=grid[row][col], outline=INK, width=4)
    rrect(d, (8, 8, 116, 116), radius=10, outline=INK, width=8)
    return finalize(im, 32)


def icon_app_calendar() -> Image.Image:
    im, d = new_canvas(32)
    # Top binding rings
    d.rectangle((32, 6, 44, 24), fill=INK)
    d.rectangle((80, 6, 92, 24), fill=INK)
    plate(d, (10, 16, 114, 114), radius=10, fill=PAPER, outline=INK, width=8)
    # Vermilion editorial top band
    d.rectangle((16, 22, 108, 44), fill=VERMILION)
    d.line([(16, 44), (108, 44)], fill=INK, width=6)
    # Re-draw crisp binding rings over band
    d.rectangle((32, 8, 44, 28), fill=PAPER, outline=INK, width=4)
    d.rectangle((80, 8, 92, 28), fill=PAPER, outline=INK, width=4)
    # Crisp 3x3 date grid with highlighted amber/vermilion date square
    for row in range(3):
        for col in range(3):
            gx = 24 + col * 28
            gy = 54 + row * 18
            fill_c = AMBER if (row == 1 and col == 1) else (INK if (row + col) % 2 == 0 else STONE_DARK)
            d.rectangle((gx, gy, gx + 18, gy + 11), fill=fill_c)
    rrect(d, (10, 16, 114, 114), radius=10, outline=INK, width=8)
    return finalize(im, 32)


def icon_app_hardware_rack() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 10, 116, 114), radius=8, fill=PAPER, outline=INK, width=8)
    # 3 horizontal 19" studio rack units
    units = [
        (16, 46, JADE, COBALT),
        (48, 78, AMBER, INK),
        (80, 108, JADE, VERMILION),
    ]
    for y0, y1, led_col, knob_col in units:
        d.rectangle((14, y0, 110, y1), fill=STONE if y0 == 48 else PAPER)
        cy = (y0 + y1) // 2
        # Left status LED (bold enough to read at 16px)
        d.ellipse((20, cy - 9, 38, cy + 9), fill=led_col, outline=INK, width=4)
        # Middle vent / meter bar
        d.rectangle((46, cy - 4, 78, cy + 4), fill=INK)
        # Right rotary knob
        d.ellipse((86, cy - 9, 104, cy + 9), fill=knob_col, outline=INK, width=4)
    d.line([(14, 47), (110, 47)], fill=INK, width=6)
    d.line([(14, 79), (110, 79)], fill=INK, width=6)
    rrect(d, (8, 10, 116, 114), radius=8, outline=INK, width=8)
    return finalize(im, 32)


def icon_app_lispcalc() -> Image.Image:
    im, d = new_canvas(32)
    # Braun ET66-inspired vertical calculator
    plate(d, (14, 6, 110, 118), radius=10, fill=PAPER, outline=INK, width=8)
    # Recessed LCD readout at top
    d.rectangle((24, 18, 100, 42), fill=WELL_DARK, outline=INK, width=4)
    d.rectangle((58, 26, 92, 34), fill=JADE_LT)
    # 3x3 tactile key grid with iconic vermilion '=' key at bottom-right
    for row in range(3):
        for col in range(3):
            kx = 24 + col * 26
            ky = 52 + row * 20
            if row == 2 and col == 2:
                fill_c = VERMILION
            elif col == 2:
                fill_c = AMBER
            else:
                fill_c = STONE
            d.rectangle((kx, ky, kx + 20, ky + 14), fill=fill_c, outline=INK, width=4)
    return finalize(im, 32)


def icon_app_lispamp() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 16, 116, 108), radius=10, fill=PAPER, outline=INK, width=8)
    # Charcoal display well on top half with amber/jade spectrum bars
    d.rectangle((18, 26, 106, 66), fill=WELL_DARK, outline=INK, width=4)
    bars = [
        (26, 48, JADE),
        (40, 34, AMBER),
        (54, 42, JADE),
        (68, 30, VERMILION),
        (82, 40, AMBER),
        (94, 50, JADE),
    ]
    for bx, top_y, col in bars:
        d.rectangle((bx, top_y, bx + 9, 62), fill=col)
    # Lower control deck: bold vermilion play triangle + stop/track blocks
    d.polygon([(24, 74), (24, 98), (48, 86)], fill=VERMILION)
    d.line([(24, 74), (24, 98), (48, 86), (24, 74)], fill=INK, width=4)
    d.rectangle((58, 78, 74, 94), fill=STONE, outline=INK, width=4)
    d.rectangle((82, 78, 102, 94), fill=COBALT, outline=INK, width=4)
    return finalize(im, 32)


def icon_app_hacker_news() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=10, fill=PAPER, outline=INK, width=8)
    # Iconic vermilion-orange Y badge (top-left editorial plate)
    d.rectangle((16, 16, 74, 74), fill=VERMILION, outline=INK, width=6)
    # Bold ivory 'Y' letterform
    d.line([(28, 26), (45, 48), (62, 26)], fill=PAPER_HI, width=10, joint="curve")
    d.line([(45, 46), (45, 66)], fill=PAPER_HI, width=10)
    # Newspaper headline rules to right & bottom
    d.rectangle((82, 22, 106, 30), fill=INK)
    d.rectangle((82, 38, 106, 46), fill=INK_SOFT)
    d.rectangle((82, 54, 102, 62), fill=AMBER)
    d.rectangle((20, 84, 104, 92), fill=INK)
    d.rectangle((20, 98, 84, 106), fill=INK_SOFT)
    return finalize(im, 32)


def icon_app_diffusion_studio() -> Image.Image:
    im, d = new_canvas(32)
    # Outer Chroma Lithograph architectural plate
    plate(d, (8, 8, 116, 116), radius=10, fill=PAPER, outline=INK, width=8, shadow_offset=4)
    # Darkroom litho print well inside warm paper frame
    d.rectangle((18, 18, 106, 92), fill=WELL_DARK, outline=INK, width=5)
    # Warm stone litho registration strip across bottom of plate
    d.rectangle((18, 92, 106, 106), fill=STONE)
    d.line([(18, 92), (106, 92)], fill=INK, width=5)
    # Micro CMYK-inspired litho ink register blocks on the stone strip
    d.rectangle((24, 96, 44, 103), fill=VERMILION)
    d.rectangle((50, 96, 70, 103), fill=COBALT)
    d.rectangle((76, 96, 96, 103), fill=AMBER)
    # 2x2 litho halftone register dots + 4-point generative diamond sparkle inside darkroom well
    # Top-left: Vermilion dot
    d.ellipse((26, 24, 56, 54), fill=VERMILION, outline=INK, width=4)
    # Bottom-left: Cobalt dot
    d.ellipse((26, 58, 56, 86), fill=COBALT, outline=INK, width=4)
    # Bottom-right: Amber dot
    d.ellipse((62, 58, 92, 86), fill=AMBER, outline=INK, width=4)
    # Top-right: Crisp 4-point PAPER_HI diamond sparkle
    sx, sy = 80, 40
    sparkle = [
        (sx, sy - 20),
        (sx + 6, sy - 6),
        (sx + 20, sy),
        (sx + 6, sy + 6),
        (sx, sy + 20),
        (sx - 6, sy + 6),
        (sx - 20, sy),
        (sx - 6, sy - 6),
    ]
    d.polygon(sparkle, fill=PAPER_HI)
    # Secondary micro sparkle at center intersection for tactile darkroom gleam
    cx, cy = 58, 56
    d.polygon([(cx, cy - 8), (cx + 3, cy - 3), (cx + 8, cy), (cx + 3, cy + 3),
               (cx, cy + 8), (cx - 3, cy + 3), (cx - 8, cy), (cx - 3, cy - 3)], fill=PAPER_HI)
    # Re-stroke outer border crisply
    rrect(d, (8, 8, 116, 116), radius=10, outline=INK, width=8)
    return finalize(im, 32)


def icon_app_agent_bus() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 10, 116, 114), radius=10, fill=PAPER, outline=INK, width=8)
    # Central horizontal data bus rail
    d.line([(20, 62), (104, 62)], fill=INK, width=10)
    # Vertical taps to 3 agent message nodes (top-left lilac, bottom-mid jade, top-right cobalt)
    taps = [
        (34, 34, LILAC),
        (62, 90, JADE),
        (90, 34, COBALT),
    ]
    for nx, ny, col in taps:
        d.line([(nx, 62), (nx, ny)], fill=INK, width=8)
        rrect(d, (nx - 16, ny - 16, nx + 16, ny + 16), radius=6, fill=col, outline=INK, width=6)
        d.ellipse((nx - 4, ny - 4, nx + 4, ny + 4), fill=PAPER_HI)
    return finalize(im, 32)


def icon_app_llm_chat() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=10, fill=PAPER, outline=INK, width=8)
    # Structured speech/prompt bubble (dark archival well inside paper plate)
    rrect(d, (18, 18, 106, 86), radius=10, fill=WELL_DARK, outline=INK, width=6)
    # Crisp bottom-left architectural speech tail
    d.polygon([(28, 82), (48, 82), (24, 104)], fill=WELL_DARK)
    d.line([(28, 82), (24, 104), (48, 82)], fill=INK, width=6, joint="curve")
    # Left side: bold LILAC + JADE live token bars
    rrect(d, (28, 30, 68, 42), radius=4, fill=LILAC)
    rrect(d, (28, 48, 58, 60), radius=4, fill=JADE)
    rrect(d, (28, 66, 66, 76), radius=4, fill=LILAC_LT)
    # Right side: crisp architectural lambda glyph + jade spark pip
    draw_lambda_glyph(d, 85, 56, 36, color=PAPER_HI, stroke=7)
    d.rectangle((86, 26, 98, 38), fill=JADE)
    # Subtle lower status telemetry rule on paper base
    rrect(d, (56, 94, 82, 104), radius=3, fill=JADE)
    rrect(d, (88, 94, 104, 104), radius=3, fill=LILAC)
    return finalize(im, 32)


def icon_app_epoch() -> Image.Image:
    """Stack the saved Lisp desktop over the separate OS restore point."""
    im, d = new_canvas(32)
    for cy, top, edge in [(76, COBALT_LT, COBALT), (57, STONE, AMBER), (38, LILAC_LT, LILAC)]:
        rim = [(8, cy), (64, cy + 25), (119, cy)]
        d.polygon(rim + [(119, cy + 15), (64, cy + 40), (8, cy + 15)],
                  fill=edge, outline=INK, width=5)
        d.line([(64, cy + 25), (64, cy + 38)], fill=INK, width=5)
        d.line([(78, cy + 26), (101, cy + 15)], fill=PAPER_HI, width=4)
        d.polygon(rim + [(64, cy - 28)], fill=top, outline=INK, width=6)
    # Lambda projected onto the top plane.
    d.line([(46, 30), (57, 26), (81, 46)], fill=LILAC, width=8, joint="curve")
    d.line([(66, 33), (42, 44)], fill=LILAC, width=8)
    return finalize(im, 32)


def icon_app_service_manager() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=12, fill=PAPER, outline=INK, width=8, shadow_offset=4)
    # Recessed WELL_DARK service-rack housing inside a crisp warm ivory PAPER bezel
    rrect(d, (18, 18, 106, 106), radius=6, fill=WELL_DARK, outline=INK, width=4)
    # 3 crisp horizontal service-rack blades with JADE/COBALT live pips & VERMILION alert dot
    blades = [
        (24, 46, STONE, JADE, COBALT),
        (51, 73, PAPER, JADE, COBALT),
        (78, 100, STONE, VERMILION, COBALT),
    ]
    for y0, y1, bg, pip_col, bar_col in blades:
        rrect(d, (24, y0, 100, y1), radius=3, fill=bg, outline=INK, width=3)
        cy = (y0 + y1) // 2
        # Left live status pip (jade healthy / vermilion alert)
        d.ellipse((29, cy - 6, 41, cy + 6), fill=pip_col, outline=INK, width=3)
        # Central cobalt service blade telemetry bar
        d.rectangle((48, cy - 4, 80, cy + 4), fill=bar_col)
        # Right rack latch indicator
        d.rectangle((86, cy - 4, 94, cy + 4), fill=INK)
    # Re-stroke outer plate border crisply
    rrect(d, (8, 8, 116, 116), radius=12, outline=INK, width=8)
    return finalize(im, 32)


def icon_app_layout() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 10, 116, 114), radius=10, fill=PAPER, outline=INK, width=8)
    # BSP 3-pane tiling grid
    # Left master pane with cobalt top bar
    d.rectangle((14, 16, 62, 34), fill=COBALT)
    # Top-right pane with jade top bar
    d.rectangle((66, 16, 110, 34), fill=JADE)
    # Bottom-right pane with amber top bar
    d.rectangle((66, 64, 110, 80), fill=AMBER)
    # Crisp 2px internal split rules
    d.line([(64, 14), (64, 110)], fill=INK, width=8)
    d.line([(64, 62), (112, 62)], fill=INK, width=8)
    d.line([(14, 34), (110, 34)], fill=INK, width=5)
    d.line([(66, 80), (110, 80)], fill=INK, width=5)
    rrect(d, (8, 10, 116, 114), radius=10, outline=INK, width=8)
    return finalize(im, 32)


def icon_app_workspaces() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=10, fill=PAPER, outline=INK, width=8)
    # 2x2 activity rocker switch array
    cells = [
        (20, 20, VERMILION, PAPER_HI),  # Active workspace
        (66, 20, STONE, COBALT),
        (20, 66, STONE, JADE),
        (66, 66, STONE, AMBER),
    ]
    for cx0, cy0, bg, pip in cells:
        rrect(d, (cx0, cy0, cx0 + 38, cy0 + 38), radius=6, fill=bg, outline=INK, width=6)
        d.rectangle((cx0 + 12, cy0 + 12, cx0 + 26, cy0 + 26), fill=pip)
    return finalize(im, 32)


def icon_app_theme() -> Image.Image:
    im, d = new_canvas(32)
    # 3 overlapping stepped lithograph ink swatches (stone, cobalt, vermilion)
    swatches = [
        ((10, 10, 74, 82), STONE, PAPER),
        ((30, 24, 94, 96), COBALT, COBALT_LT),
        ((50, 38, 114, 112), VERMILION, PAPER),
    ]
    for box, col, tab_col in swatches:
        plate(d, box, radius=8, fill=col, outline=INK, width=8, shadow_offset=4)
        # Registration paper strip at bottom of swatch
        x0, y0, x1, y1 = box
        d.rectangle((x0 + 6, y1 - 22, x1 - 6, y1 - 6), fill=tab_col)
        d.line([(x0 + 6, y1 - 22), (x1 - 6, y1 - 22)], fill=INK, width=5)
        rrect(d, box, radius=8, outline=INK, width=8)
    return finalize(im, 32)


def icon_app_reload() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=54, fill=PAPER, outline=INK, width=8)
    # Bold cobalt circular refresh arc (~260 deg) + crisp arrowhead
    d.arc((26, 26, 98, 98), start=55, end=325, fill=COBALT, width=14)
    # Sharp arrowhead pointing down-right around top-right gap
    d.polygon([(72, 20), (104, 24), (96, 54)], fill=INK)
    d.polygon([(76, 24), (99, 28), (94, 48)], fill=COBALT)
    return finalize(im, 32)


def icon_app_quit() -> Image.Image:
    im, d = new_canvas(32)
    plate(d, (8, 8, 116, 116), radius=54, fill=PAPER, outline=INK, width=8)
    # Bold charcoal power-off ring with clean open top gap
    d.arc((24, 28, 100, 102), start=318, end=222, fill=INK, width=14)
    # Strong vertical vermilion power bar at top center
    rrect(d, (54, 16, 70, 68), radius=6, fill=VERMILION, outline=INK, width=5)
    return finalize(im, 32)


# ---------------------------------------------------------------------------
# Complete Icon Manifest (40 icons)
# ---------------------------------------------------------------------------
MANIFEST: list[tuple[str, str, int, Callable[[], Image.Image]]] = [
    # Core 10 (assets/icons/*.png)
    ("core", "assets/icons/lambda.png", 24, icon_lambda),
    ("core", "assets/icons/sun.png", 24, icon_sun),
    ("core", "assets/icons/workbench.png", 32, icon_workbench),
    ("core", "assets/icons/files.png", 32, icon_files),
    ("core", "assets/icons/side2.png", 32, icon_side2),
    ("core", "assets/icons/fleet.png", 32, icon_fleet),
    ("core", "assets/icons/displays.png", 32, icon_displays),
    ("core", "assets/icons/notes.png", 32, icon_notes),
    ("core", "assets/icons/settings.png", 32, icon_settings),
    ("core", "assets/icons/lock.png", 32, icon_lock),
    # Private Workbench 6 (assets/icons/workbench/*.png)
    ("workbench", "assets/icons/workbench/repl.png", 32, icon_wb_repl),
    ("workbench", "assets/icons/workbench/lisp-shell.png", 32, icon_wb_lisp_shell),
    ("workbench", "assets/icons/workbench/terminal.png", 32, icon_wb_terminal),
    ("workbench", "assets/icons/workbench/docs.png", 32, icon_wb_docs),
    ("workbench", "assets/icons/workbench/logs.png", 32, icon_wb_logs),
    ("workbench", "assets/icons/workbench/pin.png", 32, icon_wb_pin),
    # Built-In Apps & Stock Menu 28 (assets/icons/apps/*.png)
    ("apps", "assets/icons/apps/listener.png", 32, icon_app_listener),
    ("apps", "assets/icons/apps/inspector.png", 32, icon_app_inspector),
    ("apps", "assets/icons/apps/docs-examiner.png", 32, icon_app_docs_examiner),
    ("apps", "assets/icons/apps/lisp-editor.png", 32, icon_app_lisp_editor),
    ("apps", "assets/icons/apps/bar-customizer.png", 32, icon_app_bar_customizer),
    ("apps", "assets/icons/apps/meta-run.png", 32, icon_app_meta_run),
    ("apps", "assets/icons/apps/process-inspector.png", 32, icon_app_process_inspector),
    ("apps", "assets/icons/apps/ai-quota.png", 32, icon_app_ai_quota),
    ("apps", "assets/icons/apps/nyxt-bridge.png", 32, icon_app_nyxt_bridge),
    ("apps", "assets/icons/apps/gbc-studio.png", 32, icon_app_gbc_studio),
    ("apps", "assets/icons/apps/image-viewer.png", 32, icon_app_image_viewer),
    ("apps", "assets/icons/apps/screenshot-studio.png", 32, icon_app_screenshot_studio),
    ("apps", "assets/icons/apps/chroma-visual.png", 32, icon_app_chroma_visual),
    ("apps", "assets/icons/apps/calendar.png", 32, icon_app_calendar),
    ("apps", "assets/icons/apps/hardware-rack.png", 32, icon_app_hardware_rack),
    ("apps", "assets/icons/apps/lispcalc.png", 32, icon_app_lispcalc),
    ("apps", "assets/icons/apps/lispamp.png", 32, icon_app_lispamp),
    ("apps", "assets/icons/apps/hacker-news.png", 32, icon_app_hacker_news),
    ("apps", "assets/icons/apps/diffusion-studio.png", 32, icon_app_diffusion_studio),
    ("apps", "assets/icons/apps/agent-bus.png", 32, icon_app_agent_bus),
    ("apps", "assets/icons/apps/llm-chat.png", 32, icon_app_llm_chat),
    ("apps", "assets/icons/apps/epoch.png", 32, icon_app_epoch),
    ("apps", "assets/icons/apps/service-manager.png", 32, icon_app_service_manager),
    ("apps", "assets/icons/apps/layout.png", 32, icon_app_layout),
    ("apps", "assets/icons/apps/workspaces.png", 32, icon_app_workspaces),
    ("apps", "assets/icons/apps/theme.png", 32, icon_app_theme),
    ("apps", "assets/icons/apps/reload.png", 32, icon_app_reload),
    ("apps", "assets/icons/apps/quit.png", 32, icon_app_quit),
]


def verify_png_format(path: Path, expected_size: int) -> tuple[int, int, int]:
    """Verify 8-bit RGBA non-interlaced PNG header + opaque pixel presence + premul CRC32."""
    raw = path.read_bytes()
    assert raw[:8] == b"\x89PNG\r\n\x1a\n", f"{path}: bad PNG signature"
    assert raw[12:16] == b"IHDR", f"{path}: missing IHDR"
    w, h, bit_depth, color_type, comp, filt, interlace = struct.unpack(">IIBBBBB", raw[16:29])
    assert (w, h) == (expected_size, expected_size), f"{path}: got {w}x{h}, expected {expected_size}x{expected_size}"
    assert bit_depth == 8, f"{path}: bit_depth={bit_depth} != 8"
    assert color_type == 6, f"{path}: color_type={color_type} != 6 (RGBA)"
    assert comp == 0 and filt == 0 and interlace == 0, f"{path}: non-standard IHDR flags"

    im = Image.open(path)
    assert im.mode == "RGBA", f"{path}: mode={im.mode} != RGBA"
    buf = bytearray()
    has_opaque = False
    for r, g, b, a in im.get_flattened_data():
        if a == 255:
            has_opaque = True
        pr = (r * a + 127) // 255
        pg = (g * a + 127) // 255
        pb = (b * a + 127) // 255
        buf.extend((pb, pg, pr, a))
    assert has_opaque, f"{path}: no fully opaque pixels"
    crc = zlib.crc32(buf) & 0xFFFFFFFF
    return w, h, crc


def generix_scale_icon(im: Image.Image, size: int) -> Image.Image:
    """Replicate generix.icons:%scale-icon-pixels exact floor(d * s / size) sampling."""
    sw, sh = im.size
    src = im.load()
    out = Image.new("RGBA", (size, size), TRANSPARENT)
    dst = out.load()
    for dy in range(size):
        sy = (dy * sh) // size
        for dx in range(size):
            sx = (dx * sw) // size
            dst[dx, dy] = src[sx, sy]
    return out


def build_contact_sheet(rendered: list[tuple[str, str, Image.Image]], out_path: Path) -> None:
    """Render all 40 icons at 32x32 & 16x16 (exact Generix sampling) on Light & Dark."""
    cols = 5
    rows = math.ceil(len(rendered) / cols)
    cell_w = 248
    cell_h = 92
    pad = 16
    header_h = 44
    W = pad * 2 + cols * cell_w
    H = pad * 2 + header_h + rows * cell_h

    sheet = Image.new("RGBA", (W, H), (235, 230, 217, 255))
    d = ImageDraw.Draw(sheet)
    d.rectangle((0, 0, W, header_h), fill=INK)
    d.text((16, 14), "CHROMA LITHOGRAPH PASS 4 -- 40 ICONS (NATIVE & 16px GENERIX-SCALED ON LIGHT #F5F2E8 + DARK #1F201D)", fill=PAPER)

    light_bg = (245, 242, 232, 255)   # #F5F2E8
    dark_bg = (31, 32, 29, 255)       # #1F201D

    for idx, (group, rel_path, im) in enumerate(rendered):
        r = idx // cols
        c = idx % cols
        x0 = pad + c * cell_w
        y0 = pad + header_h + r * cell_h
        name = Path(rel_path).stem
        sz = im.size[0]
        im16 = generix_scale_icon(im, 16)

        # Card frame
        d.rectangle((x0, y0, x0 + cell_w - 8, y0 + cell_h - 8), fill=(250, 248, 242, 255), outline=(180, 174, 158, 255), width=1)
        # Label row
        d.text((x0 + 6, y0 + 4), f"[{group[:3]}] {name} ({sz}px)", fill=INK)

        # Left half: Light Stone swatch
        lx0, ly0, lx1, ly1 = x0 + 6, y0 + 20, x0 + 118, y0 + 78
        d.rectangle((lx0, ly0, lx1, ly1), fill=light_bg, outline=(205, 199, 184, 255), width=1)
        # Paste native (centered vertically) + 16px + 2x zoomed 16px
        ny = ly0 + (58 - sz) // 2
        sheet.alpha_composite(im, (lx0 + 10, ny))
        sheet.alpha_composite(im16, (lx0 + 52, ly0 + (58 - 16) // 2))
        sheet.alpha_composite(im16.resize((32, 32), Image.Resampling.NEAREST), (lx0 + 74, ly0 + (58 - 32) // 2))

        # Right half: Dark Charcoal swatch
        dx0, dy0, dx1, dy1 = x0 + 122, y0 + 20, x0 + 234, y0 + 78
        d.rectangle((dx0, dy0, dx1, dy1), fill=dark_bg, outline=INK, width=1)
        sheet.alpha_composite(im, (dx0 + 10, dy0 + (58 - sz) // 2))
        sheet.alpha_composite(im16, (dx0 + 52, dy0 + (58 - 16) // 2))
        sheet.alpha_composite(im16.resize((32, 32), Image.Resampling.NEAREST), (dx0 + 74, dy0 + (58 - 32) // 2))

    sheet.save(out_path, format="PNG")


def main() -> int:
    rendered: list[tuple[str, str, Image.Image]] = []
    core_crcs: list[tuple[str, int, int]] = []

    for group, rel_path, expected_size, fn in MANIFEST:
        out_path = REPO_ROOT / rel_path
        out_path.parent.mkdir(parents=True, exist_ok=True)
        im = fn()
        assert im.size == (expected_size, expected_size), f"{rel_path}: wrong size {im.size}"
        im.convert("RGBA").save(out_path, format="PNG", compress_level=9)
        w, h, crc = verify_png_format(out_path, expected_size)
        rendered.append((group, rel_path, im))
        if group == "core":
            core_crcs.append((Path(rel_path).stem, expected_size, crc))

    contact_sheet = Path("/tmp/litho-icons-contact-sheet.png")
    build_contact_sheet(rendered, contact_sheet)

    print(f"Generated and verified {len(rendered)} non-interlaced 8-bit RGBA PNG icons.")
    print(f"Contact sheet: {contact_sheet}")
    print("\nCore 10 premultiplied BGRA CRC32 checksums (for tests/test-wave-j1.lisp):")
    for stem, sz, crc in core_crcs:
        print(f"  (:{stem} {sz} #x{crc:08x})")
    return 0


if __name__ == "__main__":
    sys.exit(main())
