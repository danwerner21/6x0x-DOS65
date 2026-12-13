#!/usr/bin/env python3
"""Vanguard screen mock-ups for the README: docs/*.png.

    python3 tools/screens.py

Composes whole screens from the game's own art (palette, sprites, the
instruments' font, map tiles, the panel overlay) laid out the way the
game lays them out (video.asm, frontier.asm, title.asm, scores.asm),
with made-up but typical game states.  They are not captures from the
hardware.

Geometry (as on the card): 640 x 384 pixels.  The tile area is 320 x 160
steps, each step 2 x 2 pixels; sprites are placed in steps.  Text cells
are 8 x 16 pixels (7 glyph columns, each glyph row two lines); in Mixed
mode text rows 20-23 sit below the tiles.  Output is scaled x2.
"""
import os
import random
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import pack  # noqa: E402

OUT = os.path.join(pack.ROOT, "docs")
W, H, SCALE = 640, 384, 2
SC_X0, SC_Y0 = pack.SC_COL0 * 4, pack.SC_ROW0 * 8
TC = dict(LABEL=0x05, DIGIT=0x04, MSG=0x05, HELP=0x0C, GOOD=0x0F, BAD=0x07,
          SHIP=0x0A, INFO=0x0B, PLATE=0xC0, PLATE_END=0x0C, OFF=0x01)
HELP = "ARROWS TURN/SPEED  SPACE BEAM  T TORPEDO  E POWER  M MAP  J JUMP  P PAUSE"
PRESS = "PRESS SPACE OR FIRE TO LAUNCH  -  ESC QUITS"


class Screen:
    def __init__(self, pal):
        self.pal = list(pal)
        self.px = [[(0, 0, 0)] * W for _ in range(H)]
        self.font = {code: rows for code, _, rows in pack.read_hud()}
        self.spr = dict(pack.read_sprites())
        self.map = dict(pack.read_map())

    # tile area, in steps
    def step(self, x, y, rgb):
        if 0 <= x < 320 and 0 <= y < 160:
            for dy in (0, 1):
                for dx in (0, 1):
                    self.px[2 * y + dy][2 * x + dx] = rgb

    def overlay(self, beam=None):
        """The panel frames and crosshair; the beam's lines lit if beam is a colour"""
        img = pack.build()[4]
        for y in range(160):
            for x in range(320):
                v = img[y][x]
                if v == 2:
                    self.step(x, y, self.pal[pack.C_FRAME])
                elif v == 1 and beam:
                    self.step(x, y, beam)

    def sprite(self, name, x, y, dbl=False, flip=False):
        k = 2 if dbl else 1
        g = self.spr[name]
        for r in range(16 * k):
            for c in range(16 * k):
                v = g[r // k][(15 - c // k) if flip else c // k]
                if v:
                    self.step(x + c, y + r, self.pal[v])

    def stars(self, seed, n=34):
        rnd = random.Random(seed)
        for _ in range(n):
            self.step(rnd.randrange(pack.FV_COL0 * 4 + 2, 318), rnd.randrange(2, 158),
                      self.pal[rnd.choice((1, 0xC, 0xC, 3))])

    def blip(self, dx, dy, col):
        """A scanner dot, dx / dy units from the Vanguard (1/8 scale)"""
        self.step(SC_X0 + 64 + dx // 8, SC_Y0 + 64 + dy // 8, self.pal[col])

    def tile(self, c, r, name, col, c2=0):
        g = self.map[name]
        for y in range(8):
            for x in range(4):
                v = g[y][x]
                if v == 3:
                    self.step(c * 4 + x, r * 8 + y, self.pal[col])
                elif v == 2:
                    self.step(c * 4 + x, r * 8 + y, self.pal[c2 & 15])

    # text, in cells
    def text(self, col, row, s, colr):
        for i, ch in enumerate(s):
            code = ord(ch) if isinstance(ch, str) else ch
            rows = self.font.get(code, [0] * 8)
            for y in range(8):
                for x in range(8):
                    on = x < 7 and rows[y] >> x & 1
                    rgb = self.pal[colr & 15] if on else self.pal[colr >> 4]
                    for dy in (0, 1):
                        self.px[row * 16 + 2 * y + dy][(col + i) * 8 + x] = rgb

    def plate(self, col, row, s):
        self.text(col, row, [11], TC["PLATE_END"])
        self.text(col + 1, row, s, TC["PLATE"])
        self.text(col + 1 + len(s), row, [12], TC["PLATE_END"])

    def gauge(self, col, row, frac):
        n = 14
        px = round(frac * n * 7)
        colr = TC["GOOD"] if px * 2 >= n * 7 else (TC["MSG"] if px * 4 >= n * 7 else TC["BAD"])
        self.text(col, row, [1], colr)
        self.text(col + 1, row, [3 + max(0, min(7, px - 7 * i)) for i in range(n)], colr)
        self.text(col + 1 + n, row, [2], colr)

    def icons(self, col, row, glyph, n, cells, on, off):
        for i in range(cells):
            self.text(col + i, row, [glyph], on if i < n else off)

    def save(self, name):
        os.makedirs(OUT, exist_ok=True)
        rgb = []
        for line in self.px:
            for _ in range(SCALE):
                for p in line:
                    rgb.extend(p * SCALE)
        pack.png(os.path.join(OUT, name), W * SCALE, H * SCALE, rgb)
        print("docs/" + name)


def hud(s, score, shields, hull, time, energy, torps, speed, heading, msg, msgcol,
        high, sector, raiders, ships, power):
    """The instruments, rows 20-23 (video.asm hud_static, hud_readouts)"""
    s.plate(0, 20, "SCORE"); s.text(8, 20, f"{score:6d}", TC["DIGIT"])
    s.plate(16, 20, "SHIELDS"); s.gauge(26, 20, shields)
    s.plate(44, 20, "HULL"); s.gauge(51, 20, hull)
    s.plate(68, 20, "TIME"); s.text(75, 20, time, TC["DIGIT"])
    s.plate(7, 21, "ENERGY"); s.gauge(16, 21, energy)
    s.plate(33, 21, "TORPS"); s.icons(41, 21, 15, torps, 10, TC["INFO"], TC["OFF"])
    s.plate(52, 21, "SPEED"); s.icons(60, 21, 16, speed, 4, TC["SHIP"], TC["OFF"])
    s.plate(65, 21, "HEADING"); s.text(75, 21, f"{heading:03d}", TC["DIGIT"]); s.text(78, 21, [20], TC["DIGIT"])
    s.text((80 - len(msg)) // 2, 22, msg, msgcol)
    s.plate(0, 23, "HIGH"); s.text(7, 23, f"{high:6d}", TC["DIGIT"])
    s.plate(15, 23, "SECTOR"); s.text(24, 23, sector, TC["INFO"])
    s.plate(28, 23, "RAIDERS"); s.icons(38, 23, 14, raiders, 6, 0x09, 0x00)
    s.plate(46, 23, "SHIPS"); s.icons(54, 23, 13, ships, 5, TC["SHIP"], 0x00)
    s.plate(61, 23, "POWER"); s.text(69, 23, power, {"BALANCE": TC["DIGIT"], "SHIELDS": TC["INFO"], "WEAPONS": TC["MSG"]}[power])


def gameplay(pal):
    s = Screen(pal)
    s.overlay(beam=(0x80, 0xE0, 0xFF))
    s.stars(11)
    cx, cy = pack.CX, pack.CY
    s.sprite("DART16", cx - 16, cy - 44, dbl=True)       # in line with the crosshair, under the beam
    s.sprite("WEDGE12", cx + 34, cy - 50)
    s.sprite("SHADE8", cx - 62, cy - 34)
    s.sprite("ROCK12", cx - 76, cy + 26)
    s.sprite("BOLT1", cx + 18, cy + 22)
    s.sprite("BOLT2", cx + 44, cy - 20)
    s.sprite("TORP2", cx - 40, cy + 6)
    s.sprite("BURST3", cx + 62, cy + 34)
    s.sprite("CRUISER2", SC_X0 + 56, SC_Y0 + 56)
    for dx, dy in ((40, -70), (210, -240), (-150, -160)):
        s.blip(dx, dy, 9)
    s.blip(-260, 120, 0xC)
    s.blip(120, 260, 6)
    s.blip(24, -36, 5)
    hud(s, 4700, 0.55, 0.85, "2:14", 0.35, 6, 2, 45, "SECTOR C2 - OUTPOST - 3 RAIDERS", TC["BAD"],
        12400, "C2", 3, 3, "BALANCE")
    s.save("gameplay.png")


def frontier_map(pal):
    s = Screen(pal)
    s.overlay()
    s.stars(23)
    s.sprite("POST16", pack.CX - 16, pack.CY - 60, dbl=True)
    # the map (frontier.asm map_lines, map_contents): 8 x 4 tiles a sector
    c0, r0 = pack.SC_COL0, pack.SC_ROW0
    for r in range(16):
        for c in range(32):
            top, left = r % 4 == 0 and r, c % 8 == 0 and c
            if top and left:
                s.tile(c0 + c, r0 + r, "GX", 0, 0x08)
            elif top:
                s.tile(c0 + c, r0 + r, "GH", 0, 0x08)
            elif left:
                s.tile(c0 + c, r0 + r, "GV", 0, 0x08)
    raid = {0: 3, 1: 2, 3: 1, 11: 2}
    posts = {6: 7, 8: 4, 11: 6, 14: 8}
    you, cursor = 6, 8
    for sec in range(16):
        x, y = sec % 4, sec // 4
        c, r = c0 + 8 * x, r0 + 4 * y
        nc = 0x5 if sec == cursor else 0xC
        s.tile(c + 1, r + 1, "CH_" + "ABCD"[x], nc)
        s.tile(c + 2, r + 1, "CH_" + "1234"[y], nc)
        if raid.get(sec):
            s.tile(c + 1, r + 2, "RAID_L", 9); s.tile(c + 2, r + 2, "RAID_R", 9)
            s.tile(c + 3, r + 2, f"CH_{raid[sec]}", 9)
        if sec in posts:
            h = posts[sec]
            col = 0xF if h >= 5 else (5 if h >= 3 else 7)
            s.tile(c + 5, r + 2, "POST_L", col); s.tile(c + 6, r + 2, "POST_R", col)
            s.tile(c + 5, r + 3, f"CH_{h}", col)
        if sec == 13:
            s.tile(c + 5, r + 2, "DEPOT_L", 0xB); s.tile(c + 6, r + 2, "DEPOT_R", 0xB)
        if sec == you:
            s.tile(c + 1, r + 3, "YOU_L", 0xA); s.tile(c + 2, r + 3, "YOU_R", 0xA)
    hud(s, 6900, 0.9, 0.7, "1:38", 0.8, 8, 1, 2, "JUMP TO A3: 80 ENERGY - J TO GO", TC["INFO"],
        12400, "C2", 0, 3, "SHIELDS")
    s.save("map.png")


def title(pal):
    s = Screen(pal)
    s.overlay()
    s.stars(37)
    s.sprite("DEPOT12", pack.CX + 30, pack.CY + 6)
    s.sprite("CRUISER4", SC_X0 + 56, SC_Y0 + 56)
    s.blip(150, 60, 0xB)
    wave = (10, 11, 12, 13, 14, 13, 12, 11)
    for i, ch in enumerate("VANGUARD"):                  # title.asm logo_write
        s.sprite("LOGO" + ch, 32 + 32 * i, wave[(2 * i + 3) & 7], dbl=True)
    s.text(11, 20, "COMMAND THE PATROL CRUISER VANGUARD AND HOLD THE FRONTIER", TC["DIGIT"])
    s.text(2, 21, "GUARD FOUR OUTPOSTS - JUMP TO MEET THE RAIDERS - DOCK AT THE DEPOT TO REPAIR", TC["DIGIT"])
    s.text(18, 22, PRESS, TC["MSG"])
    s.text(3, 23, HELP, TC["HELP"])
    s.save("title.png")


def scores(pal):
    """The high score page in plain text mode (scores.asm scores_show)"""
    s = Screen(pal)
    for r in range(24):
        s.text(0, r, " " * 80, TC["DIGIT"])
    s.text(32, 2, "V A N G U A R D", TC["GOOD"])
    s.text(34, 5, "TOP CAPTAINS", TC["LABEL"])
    table = ((12400, "ACE"), (5000, "CPT"), (4000, "CDR"), (3000, "LTN"), (2000, "ENS"))
    for i, (sc, nm) in enumerate(table):
        line = ("1ST2ND3RD4TH5TH"[3 * i:3 * i + 3] + "   " + f"{sc:6d}" + "   " + nm)
        s.text(31, 9 + 2 * i, line, TC["LABEL"] if i == 0 else TC["DIGIT"])
    s.text(18, 20, PRESS, TC["MSG"])
    s.text(3, 22, HELP, TC["HELP"])
    s.save("scores.png")


def main():
    pal = pack.read_palette()
    gameplay(pal)
    frontier_map(pal)
    title(pal)
    scores(pal)


if __name__ == "__main__":
    main()
