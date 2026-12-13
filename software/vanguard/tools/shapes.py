#!/usr/bin/env python3
"""Vanguard sprite maker: art/ships.txt -> art/sprites.txt.

The cruiser (seen from above, for the scanner) and the raiders (seen
head-on, for the forward view) are drawn by hand in art/ships.txt.  This
rotates the cruiser clockwise to 22.5, 45, 67.5 and 90 degrees (the game
flips those for the other headings), shrinks each raider to the smaller
sizes it shows at a distance, and draws the shots, torpedoes and bursts.
Deterministic; tools/pack.py reads the result.

Order (the game's SP_* numbers come from it):
    CRUISER0-4                upright, then each 22.5 degrees clockwise
    DART16 DART12 DART8 DART4 near to far
    BOLT1-3                   a raider's shot, near to far
    TORP1-3                   a torpedo, near to far
    BURST1-5                  an explosion, in time
    WEDGE16-4  SHADE16-4      the other raiders, near to far
    GHOST16-4                 a cloaked Shade: its outline, dim
    MINE1-3                   a mine, near to far
    ROCK16-4                  an asteroid, near to far
    POST16-4  DEPOT16-4       an outpost, the depot, near to far
    LOGOV LOGOA LOGON LOGOG LOGOU LOGOR LOGOD   the title's letters
"""
import math
import os
import random

HERE = os.path.dirname(os.path.abspath(__file__))
ART = os.path.join(HERE, "..", "art")
R = random.Random(23)
SIZES = (16, 12, 8, 4)


def read_shapes():
    shapes, lines, i = {}, open(os.path.join(ART, "ships.txt"), encoding="utf8").read().splitlines(), 0
    while i < len(lines):
        ln = lines[i].strip()
        if ln.startswith("shape "):
            name = ln.split()[1]
            rows = [r.strip() for r in lines[i + 1:i + 17]]
            if len(rows) != 16 or any(len(r) != 16 for r in rows):
                raise SystemExit(f"shapes.py: {name} needs 16 rows of 16")
            shapes[name] = [list(r) for r in rows]
            i += 17
        else:
            i += 1
    return shapes


def grid():
    return [["."] * 16 for _ in range(16)]


def rotate(g, deg):
    """Clockwise on screen (y down), about the centre, 3x3 supersampled."""
    if deg == 0:
        return [r[:] for r in g]
    t = math.radians(deg)
    c, s = math.cos(t), math.sin(t)
    out = grid()
    for y in range(16):
        for x in range(16):
            votes = {}
            for sy in (-1 / 3, 0, 1 / 3):
                for sx in (-1 / 3, 0, 1 / 3):
                    dx, dy = x + sx - 7.5, y + sy - 7.5
                    ux = dx * c + dy * s
                    uy = -dx * s + dy * c
                    px, py = round(ux + 7.5), round(uy + 7.5)
                    v = g[py][px] if 0 <= px < 16 and 0 <= py < 16 else "."
                    votes[v] = votes.get(v, 0) + 1
            best = max(votes.items(), key=lambda kv: (kv[1], kv[0] != "."))
            opaque = sum(n for v, n in votes.items() if v != ".")
            if best[0] == "." and opaque >= 4:
                best = max(((v, n) for v, n in votes.items() if v != "."), key=lambda kv: kv[1])
            out[y][x] = best[0]
    return out


def shrink(g, size):
    """The picture at size x size, centred: each new pixel takes the most
    common colour of its patch, if enough of the patch is drawn."""
    if size == 16:
        return [r[:] for r in g]
    out = grid()
    o = (16 - size) // 2
    k = 16 / size
    for ty in range(size):
        for tx in range(size):
            votes, n = {}, 0
            for y in range(int(ty * k), int((ty + 1) * k)):
                for x in range(int(tx * k), int((tx + 1) * k)):
                    n += 1
                    if g[y][x] != ".":
                        votes[g[y][x]] = votes.get(g[y][x], 0) + 1
            if votes and sum(votes.values()) * 3 >= n:
                out[o + ty][o + tx] = max(votes.items(), key=lambda kv: kv[1])[0]
    return out


def orb(radius, core, rim, spikes=False):
    g = grid()
    for y in range(16):
        for x in range(16):
            d = math.hypot(x - 7.5, y - 7.5)
            if d < radius * 0.55:
                g[y][x] = core
            elif d < radius:
                g[y][x] = rim
            elif spikes and d < radius + 2 and (abs(x - 7.5) < 0.6 or abs(y - 7.5) < 0.6):
                g[y][x] = rim
    return g


def burst(stage):
    g = grid()
    for y in range(16):
        for x in range(16):
            d = math.hypot(x - 7.5, y - 7.5)
            a = math.atan2(y - 7.5, x - 7.5)
            spike = abs(math.cos(3 * a)) > 0.9
            if stage == 0:
                if d < 1.8: g[y][x] = "4"
                elif d < 3.0: g[y][x] = "5"
            elif stage == 1:
                if d < 2.2: g[y][x] = "4"
                elif d < 3.8: g[y][x] = "5"
                elif d < 4.8: g[y][x] = "6"
                elif spike and d < 6.4: g[y][x] = "5"
            elif stage == 2:
                if d < 1.4: g[y][x] = "5"
                elif 3.4 < d < 6.2 and R.random() < 0.7: g[y][x] = "6" if d < 4.8 else "7"
                elif spike and d < 7.6: g[y][x] = "5"
            elif stage == 3:
                if 4.4 < d < 7.6 and R.random() < 0.35: g[y][x] = "7" if R.random() < 0.6 else "6"
                elif spike and 6.0 < d < 7.9: g[y][x] = "6"
            else:
                if 5.4 < d < 7.9 and R.random() < 0.14: g[y][x] = "7"
    return g


def ghost(g):
    """The outline of a shape (its pixels next to empty space), in dim 1"""
    out = grid()
    for y in range(16):
        for x in range(16):
            if g[y][x] == ".":
                continue
            edge = any(not (0 <= y + dy < 16 and 0 <= x + dx < 16) or g[y + dy][x + dx] == "."
                       for dy, dx in ((-1, 0), (1, 0), (0, -1), (0, 1)))
            if edge:
                out[y][x] = "1"
    return out


def rock(radius, seed):
    """A lumpy asteroid: lit grey upper left, dark lower right, craters"""
    r = random.Random(seed)
    bumps = [r.uniform(-0.18, 0.18) for _ in range(8)]
    g = grid()
    for y in range(16):
        for x in range(16):
            dx, dy = x - 7.5, y - 7.5
            a = (math.atan2(dy, dx) / (2 * math.pi) * 8) % 8
            i = int(a)
            f = a - i
            lump = bumps[i] * (1 - f) + bumps[(i + 1) % 8] * f
            d = math.hypot(dx, dy)
            if d < radius * (1 + lump):
                lit = (-dx - dy) / max(d, 0.1)
                g[y][x] = "C" if lit > -0.35 else "1"
    if radius > 3:
        for _ in range(int(radius) - 2):
            cx, cy = r.uniform(5, 10), r.uniform(5, 10)
            for y in range(16):
                for x in range(16):
                    if g[y][x] == "C" and math.hypot(x - cx, y - cy) < radius * 0.18:
                        g[y][x] = "1"
    return g


# the title's logo: one double-size sprite a letter (A is used twice),
# from a 7x7 squared-off font drawn twice as big: white to cyan down the
# letter, with a dark blue shadow down and right
LOGO = "VANGURD"
FONT = {
    "V": ["##...##", "##...##", "##...##", "##...##", ".##.##.", ".##.##.", "..###.."],
    "A": [".#####.", "##...##", "##...##", "#######", "##...##", "##...##", "##...##"],
    "N": ["##...##", "###..##", "####.##", "##.####", "##..###", "##...##", "##...##"],
    "G": [".######", "##.....", "##.....", "##..###", "##...##", "##...##", ".#####."],
    "U": ["##...##", "##...##", "##...##", "##...##", "##...##", "##...##", ".#####."],
    "R": ["######.", "##...##", "##...##", "######.", "##.##..", "##..##.", "##...##"],
    "D": ["#####..", "##..##.", "##...##", "##...##", "##...##", "##..##.", "#####.."],
}


def letter(ch):
    g = grid()
    on = lambda x, y: 0 <= x < 14 and 0 <= y < 14 and FONT[ch][y // 2][x // 2] == "#"
    for y in range(16):
        for x in range(16):
            if on(x, y):
                g[y][x] = "4" if y < 4 else ("B" if y < 9 else "A")
            elif on(x - 1, y - 1):
                g[y][x] = "8"
    return g


def main():
    shapes = read_shapes()
    out = ["# Vanguard sprites - GENERATED by tools/shapes.py from art/ships.txt.",
           "# Do not edit: change art/ships.txt and run tools/shapes.py."]
    sprites = [(f"CRUISER{a}", rotate(shapes["CRUISER"], a * 22.5)) for a in range(5)]
    sprites += [(f"DART{s}", shapes.get(f"DART{s}") or shrink(shapes["DART"], s)) for s in SIZES]  # (a drawn size wins)
    sprites += [(f"BOLT{i + 1}", orb(r, "5", "7")) for i, r in enumerate((3.2, 2.2, 1.2))]
    sprites += [(f"TORP{i + 1}", orb(r, "4", "B", spikes=True)) for i, r in enumerate((3.0, 2.0, 1.1))]
    sprites += [(f"BURST{i + 1}", burst(i)) for i in range(5)]
    for kind in ("WEDGE", "SHADE"):
        sprites += [(f"{kind}{s}", shapes.get(f"{kind}{s}") or shrink(shapes[kind], s)) for s in SIZES]
    sprites += [(f"GHOST{s}", ghost(shapes.get(f"SHADE{s}") or shrink(shapes["SHADE"], s))) for s in SIZES]
    sprites += [(f"MINE{i + 1}", orb(r, "7", "C", spikes=True)) for i, r in enumerate((3.4, 2.3, 1.3))]
    sprites += [(f"ROCK{s}", rock(s * 0.44, 7)) for s in SIZES]
    for kind in ("POST", "DEPOT"):
        sprites += [(f"{kind}{s}", shapes.get(f"{kind}{s}") or shrink(shapes[kind], s)) for s in SIZES]
    sprites += [(f"LOGO{ch}", letter(ch)) for ch in LOGO]
    for name, g in sprites:
        out.append("")
        out.append(f"sprite {name}")
        out += ["".join(r) for r in g]
    open(os.path.join(ART, "sprites.txt"), "w", encoding="utf8", newline="\n").write("\n".join(out) + "\n")
    print(f"sprites.txt: {len(sprites)} sprites")


if __name__ == "__main__":
    main()
