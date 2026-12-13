#!/usr/bin/env python3
"""Skywatch scene maker: draws the valley -> art/valley.txt.

The battery's view is side-on: the night sky, a far mountain ridge, the
valley floor, the gun's mound in the middle and four towns.  This draws
the lower part of the screen (rows SCENE_Y-159, in steps: 320 across)
three times, with every town intact, damaged and ruined; tools/pack.py
cuts it into tiles and keeps each town's tiles in each state.  It also
lists the stars (single dots higher up).

The ridge is made of runs with slopes of 0, 1/2, 1 or 2 rows a step, so
its edge tiles repeat and few glyphs are needed.  Deterministic.

Output format:
    rows Y N            the picture's first row and its height
    towns X X X X W     each town's left edge (steps, a multiple of 4), width
    townrows A B        the towns' tile rows, A to B
    pivot X Y           the barrel's pivot (steps)
    star X Y C          a star: position, palette colour
    state S             then N rows of 320: "." sky, 0-F palette
"""
import os
import random

HERE = os.path.dirname(os.path.abspath(__file__))
ART = os.path.join(HERE, "..", "art")

SCENE_Y = 96            # tile row 12
HEIGHT = 160 - SCENE_Y
GROUND = 148            # the valley floor's top row
TOWNS = (20, 80, 212, 272)
TOWN_W = 28
TOWN_ROWS = (15, 18)    # tile rows (y 120-151)
PIVOT = (160, 127)
RIDGE = (3,)            # colour
C_RIDGE, C_GROUND, C_MOUND, C_GUN = "3", "8", "E", "D"
C_TOWN, C_WIN, C_FIRE, C_EMBER = "9", "5", "6", "7"

# the ridge: start height, then (run, slope) pairs
RIDGE_START = 126
RIDGE_RUNS = [(16, -0.5), (12, -1), (8, 0), (4, -1), (8, 0), (16, 1), (8, 0.5), (16, 0),
              (8, -1), (12, -0.5), (8, 0), (12, 1), (24, 0.5), (16, 0), (24, -0.5), (8, -1),
              (4, -2), (8, 0), (12, 1), (8, 0), (16, -0.5), (8, -1), (8, 0), (16, 1),
              (8, 0.5), (12, 0), (20, 0.5)]


def ridge_heights():
    h, y = [], float(RIDGE_START)
    for run, slope in RIDGE_RUNS:
        for _ in range(run):
            h.append(int(y))
            y += slope
    if len(h) < 320:
        h += [h[-1]] * (320 - len(h))
    return h[:320]


def blank():
    return [["."] * 320 for _ in range(HEIGHT)]


def put(img, x, y, c):
    if 0 <= x < 320 and SCENE_Y <= y < 160:
        img[y - SCENE_Y][x] = c


def landscape(img):
    h = ridge_heights()
    for x in range(320):
        for y in range(h[x], 160):
            put(img, x, y, C_RIDGE)
        for y in range(GROUND, 160):
            put(img, x, y, C_GROUND)
    # the gun's mound: flat top 148-171 at y 132, sides sloping 1:1
    for x in range(124, 196):
        top = max(132, 132 + max(147 - x, x - 172))
        for y in range(top, GROUND + 4):
            put(img, x, y, C_MOUND)
    # the turret: a dome on the mound
    px, py = PIVOT
    for y in range(py - 3, 133):
        for x in range(px - 8, px + 8):
            if (x - px + 0.5) ** 2 / 49 + (y - 132) ** 2 / 36 <= 1:
                put(img, x, y, C_GUN)


def town_plan(t):
    """The buildings of town t: (left, width, height) within its footprint"""
    rnd = random.Random(100 + t)
    out, x = [], 1
    while x < TOWN_W - 3:
        w = rnd.choice((4, 5, 6, 7))
        w = min(w, TOWN_W - 1 - x)
        out.append((x, w, rnd.choice((8, 10, 12, 14, 18, 22))))
        x += w + rnd.choice((0, 1, 1, 2))
    return out


def draw_town(img, t, state):
    x0 = TOWNS[t]
    rnd = random.Random(200 + t * 10 + state)
    for i, (bx, w, hgt) in enumerate(town_plan(t)):
        if state == 0:
            top = GROUND - hgt
            for y in range(top, GROUND):
                for x in range(x0 + bx, x0 + bx + w):
                    put(img, x, y, C_TOWN)
            for y in range(top + 2, GROUND - 2, 3):          # windows, mostly lit
                for x in range(x0 + bx + 1, x0 + bx + w - 1, 2):
                    if rnd.random() < 0.7:
                        put(img, x, y, C_WIN)
        elif state == 1:
            hit = i % 2 == 0
            hh = hgt * 3 // 5 if hit else hgt
            top = GROUND - hh
            for x in range(x0 + bx, x0 + bx + w):
                jag = rnd.choice((0, 1, 2)) if hit else 0
                for y in range(top + jag, GROUND):
                    put(img, x, y, C_TOWN)
            for y in range(top + 3, GROUND - 2, 3):
                for x in range(x0 + bx + 1, x0 + bx + w - 1, 2):
                    if rnd.random() < 0.35:
                        put(img, x, y, C_WIN)
            if hit:                                          # burning
                for x in range(x0 + bx, x0 + bx + w):
                    if rnd.random() < 0.6:
                        put(img, x, top - 1 + rnd.choice((0, 1)), C_FIRE)
                    if rnd.random() < 0.3:
                        put(img, x, top - 2, C_EMBER)
        else:
            for x in range(x0 + bx, x0 + bx + w):            # rubble
                for y in range(GROUND - rnd.choice((1, 2, 3, 4)), GROUND):
                    put(img, x, y, C_TOWN if rnd.random() < 0.7 else C_RIDGE)
                if rnd.random() < 0.15:
                    put(img, x, GROUND - 5, C_EMBER)


def stars():
    rnd = random.Random(7)
    out = []
    while len(out) < 44:
        x = rnd.randrange(80) * 4 + rnd.choice((1, 2))
        y = rnd.randrange(11) * 8 + rnd.choice((1, 3, 5))
        if any(abs(x - a) < 8 and abs(y - b) < 8 for a, b, _ in out):
            continue
        out.append((x, y, rnd.choice("CCCC34")))
    return out


def main():
    lines = ["# Skywatch valley - GENERATED by tools/scene.py.  Do not edit.",
             f"rows {SCENE_Y} {HEIGHT}",
             "towns " + " ".join(map(str, TOWNS)) + f" {TOWN_W}",
             f"townrows {TOWN_ROWS[0]} {TOWN_ROWS[1]}",
             f"pivot {PIVOT[0]} {PIVOT[1]}"]
    lines += [f"star {x} {y} {c}" for x, y, c in stars()]
    for state in range(3):
        img = blank()
        landscape(img)
        for t in range(len(TOWNS)):
            draw_town(img, t, state)
        lines.append(f"state {state}")
        lines += ["".join(r) for r in img]
    open(os.path.join(ART, "valley.txt"), "w", encoding="utf8", newline="\n").write("\n".join(lines) + "\n")
    print("valley.txt: 3 states, %d stars" % len(stars()))


if __name__ == "__main__":
    main()
