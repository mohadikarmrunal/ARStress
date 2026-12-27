"""ARStress board-frame VuMark (one VuMark framing the whole board), written WITHOUT Illustrator.
Format copies DuploVuMark.svg exactly (classic Illustrator export that Vuforia accepted): same header and layer order,
'x,y' point pairs, one solid black Border polygon (outer edge = contour) with a hole for the board, code elements as
4-point polygons on the border (bright = white, dark = black). The hole (board area) is left empty: Vuforia ignores it,
the website draws the board there. Description groups IDtype:numeric / IDlength:4 / Elements:28, MaxID 15 (4 bits).
IDs: id = 2*type + guidance, type A=0 B=1 P=2, guidance off=0 on=1 -> 0..5.
Usage: python make_frame_vumark.py <path to DuploVuMark.svg>     (units = board units, board = 780 x 482)"""
import re, sys
BW, BH = 780.0, 482.0        # board
T = 58.0                     # top/bottom band (>= 5% of the largest dimension)
S = 144.0                    # left/right code columns
CH = 116.0                   # cut top-left corner (>= 10% of largest dimension), breaks rotational symmetry
M = 16.0                     # white clear space outside the contour
W, H = BW + 2 * S, BH + 2 * T
L = max(W, H)
MIN_EL, MIN_EDGE, MIN_SIDE = 0.03 * L, 0.05 * L, 0.10 * L
EW = EH = 36.0               # code block size
f = lambda x, y: f"{x + M:.3f},{y + M:.3f}"
outer = [(W, 0), (W, H), (0, H), (0, CH), (CH, 0)]
hole = [(S, T), (S, T + BH), (S + BW, T + BH), (S + BW, T)]          # opposite winding: board area stays empty

# 14 blocks per side: 2 columns x 7 rows, each >= MIN_EDGE from the outer contour (incl. the slanted corner)
def column_blocks(xc, ys0=None):
    xs = [xc, xc + EW + 8]
    ys0 = MIN_EDGE + 4 if ys0 is None else ys0
    ys1 = H - MIN_EDGE - 4
    step = (ys1 - ys0 - EH) / 6
    return [(x, ys0 + r * step) for r in range(7) for x in xs]
left = column_blocks(MIN_EDGE + 6, CH + MIN_EDGE * 2 ** .5 - (MIN_EDGE + 6) + 2)   # start below the cut corner
right = column_blocks(W - MIN_EDGE - 6 - (2 * EW + 8))
elems = left + right
def poly(i, pre, style):
    x, y = elems[i]
    return f'\t<polygon id="{pre}{i:04d}"{style} points="{" ".join(f(a, b) for a, b in [(x+EW, y), (x+EW, y+EH), (x, y+EH), (x, y)])} \t"/>'

dup = open(sys.argv[1], encoding="utf-8", errors="replace").read()
desc = re.search(r'<g id="VuMark-Description".*?\n</g>\n', dup, re.S).group(0)
desc = desc.replace('id="VuMark:DuploVuMark"', 'id="VuMark:ARStressFrame"').replace('id="MaxID:10"', 'id="MaxID:15"')
for need in ['VuMark:ARStressFrame', 'IDtype:numeric', 'IDlength:4', 'MaxID:15', 'Elements:28']:
    if f'id="{need}"' not in desc: raise SystemExit("description missing " + need)
VW, VH = W + 2 * M, H + 2 * M
vb = f"0 0 {VW:g} {VH:g}"
opts, hpts = " ".join(f(x, y) for x, y in outer), " ".join(f(x, y) for x, y in hole)
# Feedback layer, as Vuforia's "Verify" script writes it (Duplo and PCB templates have it; Vuforia reads the
# element centres -> bit-locations and the circle radius -> bit-radius from here; an empty layer gives a
# database that the engine refuses with DATABASE_LOAD_ERROR).
d = MIN_EDGE
inner = [(W - d, d), (W - d, H - d), (d, H - d), (d, CH + d * (2 ** .5 - 1)), (CH + d * (2 ** .5 - 1), d)]
ipts = " ".join(f(x, y) for x, y in inner)
FB = 'style="fill:none;stroke:#E6007E;stroke-miterlimit:10;"'
circles = [f'\t<circle id="c{i:04d}" style="fill:none;stroke:#E6007E;stroke-width:0.75;stroke-miterlimit:10;" '
           f'cx="{elems[i][0] + EW/2 + M:.3f}" cy="{elems[i][1] + EH/2 + M:.3f}" r="{EW/4:.3f}"/>' for i in range(28)]
feedback = "\n".join([f'\t<polygon {FB} points="{opts} \t"/>', *circles, f'\t<polygon {FB} points="{ipts} \t"/>',
    f'\t<path id="MinimumContourClearSpace" style="opacity:0.5;fill-rule:evenodd;clip-rule:evenodd;fill:#E6007E;" '
    f'd="M{opts.replace(" ", "L")}z M{ipts.replace(" ", "L")}z"/>'])
svg = f'''<?xml version="1.0" encoding="utf-8"?>
<!-- Generator: Adobe Illustrator 25.0.0, SVG Export Plug-In . SVG Version: 6.00 Build 0)  -->
<svg version="1.1" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" x="0px" y="0px"
\t viewBox="{vb}" style="enable-background:new {vb};" xml:space="preserve">
<g id="VuMark-UserData">
</g>
<g id="VuMark-Background">
</g>
<g id="VuMark-BrightElements">
{chr(10).join(poly(i, "b", ' style="fill:#FFFFFF;"') for i in range(28))}
</g>
<g id="VuMark-ClearSpace">
\t<rect style="fill:#FFFFFF;" width="{VW:g}" height="{VH:g}"/>
</g>
<g id="VuMark-Border">
\t<path d="M{opts.replace(' ', 'L')}z M{hpts.replace(' ', 'L')}z"/>
</g>
<g id="VuMark-DarkElements">
{chr(10).join(poly(i, "d", "") for i in range(28))}
</g>
<g id="VuMark-Origin">
\t
\t\t<circle id="VuMark_Origin_Locator" style="fill:none;stroke:#E6007E;stroke-width:0.75;stroke-miterlimit:10;" cx="{W/2 + M:.3f}" cy="{H/2 + M:.3f}" r="10"/>
</g>
<g id="VuMark-Contour">
\t<polygon id="contour" style="fill:none;stroke:#E6007E;stroke-miterlimit:10;" points="{opts} \t"/>
</g>
<g id="VuMark-AsymmetryMarker">
</g>
<g id="VuMark-Feedback">
{feedback}
</g>
{desc}</svg>
'''
open("ARStress_FrameVuMark.svg", "w", encoding="utf-8").write(svg)
# rule checks
sides = [H, W, H - CH, CH * 2 ** .5, W - CH]
assert len(elems) == 28 and min(EW, EH) >= MIN_EL
assert min(sides) >= MIN_SIDE and min(T, S) >= MIN_EDGE
for x, y in elems:
    assert x >= MIN_EDGE and W - (x + EW) >= MIN_EDGE and y >= MIN_EDGE and H - (y + EH) >= MIN_EDGE, (x, y)
    assert (x + y - CH) / 2 ** .5 >= MIN_EDGE, ("too close to the cut corner", x, y)
    assert x + EW <= S or x >= S + BW, ("block over the board", x)
mm = 216.0 / 780
print(f"OK: frame {W:g} x {H:g} units = {W*mm/10:.1f} x {H*mm/10:.1f} cm; blocks {EW:g} (min {MIN_EL:.1f}); "
      f"bands {T:g}/{S:g} and block distance >= {MIN_EDGE:.1f}; shortest side {min(sides):.1f} (min {MIN_SIDE:.1f}); "
      f"full SVG width incl. clear space {VW*mm/1000:.4f} m")
