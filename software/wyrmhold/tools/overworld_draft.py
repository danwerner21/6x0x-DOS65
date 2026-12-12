"""Drafting aid for the Wyrmhold overworld (64x64): NOT part of the build.

    py -I tools/overworld_draft.py DRAFT.txt [--holes]

Builds the map from authored shapes (coasts, the River Wyrm and Wyrmmere,
the Greyspine and the Eastern Peaks, forests, the March, roads that bridge
water, the landmarks), roughens the edges with a position hash, fills
sealed pockets, prints walking distances from the start, and writes 64
rows to DRAFT.txt.  Preview with tools/map_preview.py --rows DRAFT.txt.

world.asm (ow_src) is the map of record and may since have been edited by
hand: copy rows from a draft into it deliberately, never wholesale by
habit.  Landmark coordinates here must match defines.asm.
"""
import math
import sys

W = H = 64
G = [["." for _ in range(W)] for _ in range(H)]


def hsh(x, y, s=0):
    n = (x * 374761393 + y * 668265263 + s * 2147483647) & 0xFFFFFFFF
    n = (n ^ (n >> 13)) * 1274126177 & 0xFFFFFFFF
    return ((n ^ (n >> 16)) & 0xFFFF) / 65536.0


def put(x, y, c):
    if 0 <= x < W and 0 <= y < H:
        G[y][x] = c


def get(x, y):
    return G[y][x] if 0 <= x < W and 0 <= y < H else "~"


def blob(cx, cy, rx, ry, c, rough=0.25, seed=1, only=None):
    for y in range(int(cy - ry - 2), int(cy + ry + 3)):
        for x in range(int(cx - rx - 2), int(cx + rx + 3)):
            d = ((x - cx) / rx) ** 2 + ((y - cy) / ry) ** 2
            if d <= 1 + rough * (hsh(x, y, seed) - 0.5) * 2:
                if only is None or get(x, y) in only:
                    put(x, y, c)


def line_pts(pts):
    """4-connected path through waypoints (steps alternate like a diagonal)."""
    out = [pts[0]]
    for (x0, y0), (x1, y1) in zip(pts, pts[1:]):
        x, y = x0, y0
        while (x, y) != (x1, y1):
            dx, dy = x1 - x, y1 - y
            # step along the longer remaining axis, ties favour x
            if abs(dx) >= abs(dy) and dx:
                x += 1 if dx > 0 else -1
            else:
                y += 1 if dy > 0 else -1
            out.append((x, y))
    return out


def stroke(pts, c, width=1, only=None):
    for x, y in line_pts(pts):
        for dy in range(width):
            for dx in range(width):
                if only is None or get(x + dx, y + dy) in only:
                    put(x + dx, y + dy, c)


# ---- 1. sea all round, coasts roughened ----------------------------------
for y in range(H):
    for x in range(W):
        north = 2 + int(1.6 * hsh(x // 4, 0, 7))
        south = H - 3 - int(2 * hsh(x // 3, 1, 8))
        west = 1 + int(1.2 * hsh(0, y // 3, 9))
        east = W - 6 - int(3 * hsh(1, y // 4, 10))
        # Eastmere bay: the sea bites in north-east
        if 4 <= y <= 12:
            east -= int(4 * math.sin((y - 4) / 8 * math.pi))
        # the south-east sound where the river meets the sea
        if 46 <= y <= 60:
            east -= int(7 * math.sin((y - 46) / 14 * math.pi))
        if y < north or y >= south or x < west or x >= east:
            G[y][x] = "~"

# headland west of Eastmere
blob(53, 4, 3, 2, ".", 0.3, 3, only="~")

# ---- 2. the Greyspine (west) and the Eastern Peaks ------------------------
for y in range(3, 50):
    w = 3 + int(3 * hsh(2, y // 2, 11)) + (3 if 18 <= y <= 30 else 0)
    for x in range(1, 1 + w):
        if get(x, y) != "~":
            put(x, y, "^")
# a gap in the Greyspine where the Tarn lies
blob(9, 7, 2.5, 1.8, "~", 0.2, 4)

# Eastern Peaks: a ring of mountains around the lair's hollow
blob(51, 30, 8, 10, "^", 0.35, 12, only=".")
blob(51, 30, 3.2, 4.5, ".", 0.2, 13)          # the hollow
# the gorge into it from the north
stroke([(51, 19), (51, 22), (50, 24), (50, 26)], ".")
# northern spurs
blob(46, 21, 3, 2, "^", 0.4, 14, only=".")
blob(57, 22, 2.5, 3, "^", 0.4, 15, only=".")
stroke([(51, 19), (51, 22), (50, 24), (50, 27)], ".", 2)
stroke([(52, 36), (53, 38), (52, 41)], ".", 1)                      # the southern cleft

# Vale hills with the cairn, and the March ridge
blob(11, 24, 2, 1.5, "^", 0.5, 16, only=".")
blob(16, 27, 1.2, 1, "^", 0.5, 17, only=".")

# ---- 3. the River Wyrm and the castle lake ---------------------------------
river = [(10, 8), (12, 10), (15, 12), (20, 13), (26, 13)]
stroke(river, "~", 2)
blob(31, 12, 5.2, 3.4, "~", 0.2, 5)          # Wyrmmere
stroke([(36, 13), (41, 13), (41, 20), (40, 26), (40, 34), (39, 40), (38, 46)], "~", 2)
# the delta: channels into the southern sea
stroke([(38, 46), (34, 50), (30, 53), (27, 57), (26, 61)], "~", 2)
# the Valebrook from the Greyspine past Valehaven
stroke([(9, 33), (14, 34), (20, 35), (27, 35), (33, 36), (39, 37)], "~", 1)

# ---- 4. forests -----------------------------------------------------------
blob(18, 5, 6, 3, "&", 0.4, 20, only=".")      # Northwood
blob(23, 8, 3, 2, "&", 0.5, 21, only=".")
blob(45, 9, 2.5, 2, "&", 0.5, 22, only=".")
blob(35, 25, 3, 4, "&", 0.4, 23, only=".")     # Kingswood
blob(28, 29, 3, 2.5, "&", 0.5, 24, only=".")
blob(12, 42, 4, 3, "&", 0.4, 25, only=".")     # the Whispering wood
blob(57, 42, 3, 3, "&", 0.4, 26, only=".")
blob(19, 21, 2, 1.5, "&", 0.5, 27, only=".")
for (gx, gy, r) in [(38, 5, 1.5), (47, 4, 2), (55, 13, 1.3), (44, 12, 1.2), (14, 18, 1.5),
                   (9, 13, 1.2), (21, 26, 1.3), (32, 32, 1.5), (30, 40, 2), (36, 44, 1.5),
                   (18, 38, 1.4), (44, 45, 2), (49, 41, 1.5), (6, 47, 1.5)]:
    blob(gx, gy, r * 1.3, r, "&", 0.6, int(gx * 7 + gy), only=".")
for (gx, gy, r) in [(36, 20, 1.6), (25, 6, 1.4), (33, 6, 1.5), (19, 30, 1.3), (35, 38, 1.4),
                    (47, 37, 1.6), (12, 37, 1.3)]:
    blob(gx, gy, r * 1.4, r, "h", 0.6, int(gx * 5 + gy), only=".")
blob(33, 45, 1.6, 1, "~", 0.3, 50)            # a mere in the south vale
for (gx, gy, r, c) in [(38, 9, 1.4, "&"), (24, 19, 1.3, "h"), (33, 20, 1.2, "&"), (40, 4, 1.2, "h"),
                       (50, 15, 1.3, "h"), (55, 17, 1.0, "&"), (9, 21, 1.2, "&"), (31, 27, 1.0, "h")]:
    blob(gx, gy, r * 1.3, r, c, 0.6, int(gx * 3 + gy * 11), only=".")
# clearings
blob(18, 5, 1.4, 0.9, ".", 0.2, 28)

# ---- 5. the Sunken March ----------------------------------------------------
blob(20, 54, 13, 6, "%", 0.5, 30, only=".")
blob(44, 53, 8, 5, "%", 0.5, 31, only=".")
blob(33, 58, 6, 3, "%", 0.5, 32, only=".")
# lagoons and black channels round the shrine island
blob(15, 56, 4, 2.5, "~", 0.3, 33)
blob(19, 52, 3, 1.6, "~", 0.3, 34)
blob(9, 51, 2, 2, "~", 0.3, 35)
blob(17, 56, 2.2, 1.5, "%", 0.2, 36)          # the shrine island
stroke([(21, 52), (21, 61)], "~", 1)           # the black channel east of it
stroke([(20, 52), (20, 54)], "~", 1)

# hills skirting every range
for y in range(H):
    for x in range(W):
        if G[y][x] == "." and any(get(x + dx, y + dy) == "^" for dx in (-1, 0, 1) for dy in (-1, 0, 1)):
            if hsh(x, y, 40) < 0.7:
                G[y][x] = "h"
blob(13, 25, 5.5, 4.2, "h", 0.3, 41, only=".")

# ---- 6. roads and bridges ------------------------------------------------------
def road(pts):
    for x, y in line_pts(pts):
        c = get(x, y)
        if c == "~":
            put(x, y, "=")
        elif c in ".&h%":
            put(x, y, ":")


road([(17, 16), (24, 16), (29, 16), (31, 16), (31, 13)])           # start -> castle
road([(31, 16), (36, 16), (44, 16), (47, 13), (50, 10), (53, 10), (53, 9)])   # -> Eastmere
road([(47, 14), (50, 17), (51, 19)])                               # -> the gorge
road([(29, 16), (28, 20), (26, 24), (25, 28), (24, 32), (24, 34)])  # -> Valehaven
road([(25, 41), (30, 42), (36, 42), (42, 42), (46, 43)])            # south bridge -> the Fenward
road([(24, 34), (24, 38), (25, 41), (27, 44), (28, 47), (27, 49)])  # -> the March (fades)
road([(15, 12), (15, 15), (17, 16)])                               # old bridge north
road([(27, 49), (26, 51), (25, 53), (23, 55)])                     # the broken causeway to the ford

# ---- 7. landmarks -------------------------------------------------------------
LM = {}


def mark(name, x, y, c):
    put(x, y, c)
    LM[name] = (x, y)


for (ix, iy) in [(30, 11), (31, 11), (32, 11), (30, 12), (32, 12), (30, 13), (32, 13)]:
    put(ix, iy, "h")                           # the castle's rocky islet
for cx, cy in line_pts([(51, 34), (51, 35), (52, 36), (52, 37), (53, 38), (53, 41)]):
    if get(cx, cy) == "^":
        put(cx, cy, ".")                        # the southern cleft, after the skirts
mark("castle", 31, 12, "C")
mark("eastmere", 53, 8, "T")
mark("valehaven", 23, 34, "T")
mark("lair", 51, 33, "O")
mark("shrine", 17, 56, "O")
mark("cache", 18, 4, "&")
mark("cairn", 13, 25, "h")
mark("waystone", 24, 38, ":")

for k, v in LM.items():
    print(k, v)

PASS = set(".&:=h%TOC")
FORD = [(19, 56), (22, 56)]
for fx, fy in FORD:
    put(fx, fy, "%")
start = (25, 16)
from collections import deque
def bfs(src, block=set()):
    d = {src: 0}
    q = deque([src])
    while q:
        x, y = q.popleft()
        for nx, ny in ((x+1,y),(x-1,y),(x,y+1),(x,y-1)):
            if (nx, ny) in d or (nx, ny) in block: continue
            c = get(nx, ny)
            if c not in PASS: continue
            d[(nx, ny)] = d[(x, y)] + 1
            # entrances are stepped on, not walked through
            if c in "TOC" and (nx, ny) != src: continue
            q.append((nx, ny))
    return d
d = bfs(start)
# small sealed pockets: rock
seen = set()
for y in range(H):
    for x in range(W):
        if G[y][x] in PASS and (x, y) not in d and (x, y) not in seen:
            comp = bfs((x, y)); seen |= set(comp)
            if len(comp) < 8:
                for (cx, cy) in comp:
                    if G[cy][cx] not in "TOC":
                        G[cy][cx] = "^"
            else:
                print("sealed region", len(comp), "at", (x, y))
d = bfs(start)
print("ford", FORD, [get(*p) for p in FORD], "walk between:", bfs(FORD[0]).get(FORD[1]))
print("start", start, get(*start))
for k, v in LM.items():
    print(f"  {k:10s} {v} steps {d.get(v)}")
reach = len(d); land = sum(1 for y in range(H) for x in range(W) if G[y][x] in PASS)
print("reachable", reach, "of", land, "walkable")
if "--holes" in sys.argv:
    for y in range(H):
        print("%2d " % y + "".join("?" if G[y][x] in PASS and (x, y) not in d else G[y][x] for x in range(W)))

with open(sys.argv[1] if len(sys.argv) > 1 else "ow_new.txt", "w") as fh:
    for row in G:
        fh.write("".join(row) + "\n")
