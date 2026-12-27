"""ARStress strip VuMark template (vertical, left/right of each board), written WITHOUT Illustrator.
Format copies DuploVuMark.svg exactly (an Illustrator 'classic' SVG export via Vuforia's script, which Vuforia accepted):
same header and layer order, 'x,y' point pairs, one solid black Border polygon (= the contour), code elements as
4-point polygons on top of the border (bright = white, dark = black), description groups IDtype:numeric / IDlength:4 /
Elements:28, MaxID raised 10 -> 15 (same 4 bits, same 28 elements). A file in Illustrator's newer SVG export style
(space-separated points, mixed shapes in the border) was rejected by Vuforia before (pcbcheck, Nov 2024).
IDs: id = 4*type + 2*side + guidance, type A=0 B=1 P=2, side left=0 right=1, guidance off=0 on=1 -> 0..11.
Usage: python make_vumark.py <path to DuploVuMark.svg>"""
import re, sys
W, H = 120.0, 482.0          # contour size in board units (board = 780 x 482 -> 0.2769 mm per unit)
M = 12.0                     # white clear space around the contour
CH = 56.0                    # cut top-left corner: breaks rotational symmetry; contour side >= 10% of 482 (48.2)
INSET = 30.0                 # elements stay >= 5% of 482 (24.1) away from the contour
COLS, ROWS, CGAP, RGAP = 2, 14, 6.0, 3.0

f = lambda x, y: f"{x + M:.3f},{y + M:.3f}"
contour = [(W, 0), (W, H), (0, H), (0, CH), (CH, 0)]          # clockwise like the Duplo contour, 5 sides
cpts = " ".join(f(x, y) for x, y in contour)

x0, x1 = INSET, W - INSET
y0 = CH + INSET * 0.75 + 4    # start below the cut corner (keeps >= INSET from the slanted side)
y1 = H - INSET
ew = (x1 - x0 - (COLS - 1) * CGAP) / COLS
eh = (y1 - y0 - (ROWS - 1) * RGAP) / ROWS
elems = [(x0 + c * (ew + CGAP), y0 + r * (eh + RGAP)) for r in range(ROWS) for c in range(COLS)]
def poly(i, pre, style):
    x, y = elems[i]
    pts = " ".join(f(px, py) for px, py in [(x + ew, y), (x + ew, y + eh), (x, y + eh), (x, y)])
    return f'\t<polygon id="{pre}{i:04d}"{style} points="{pts} \t"/>'

dup = open(sys.argv[1], encoding="utf-8", errors="replace").read()
desc = re.search(r'<g id="VuMark-Description".*?\n</g>\n', dup, re.S).group(0)
desc = desc.replace('id="VuMark:DuploVuMark"', 'id="VuMark:ARStressStrip"').replace('id="MaxID:10"', 'id="MaxID:15"')
for need in ['VuMark:ARStressStrip', 'IDtype:numeric', 'IDlength:4', 'MaxID:15', 'Elements:28']:
    if f'id="{need}"' not in desc: raise SystemExit("description missing " + need)
VW, VH = W + 2 * M, H + 2 * M
vb = f"0 0 {VW:g} {VH:g}"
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
\t<polygon points="{cpts} \t"/>
</g>
<g id="VuMark-DarkElements">
{chr(10).join(poly(i, "d", "") for i in range(28))}
</g>
<g id="VuMark-Origin">
\t
\t\t<circle id="VuMark_Origin_Locator" style="fill:none;stroke:#E6007E;stroke-width:0.75;stroke-miterlimit:10;" cx="{W/2 + M:.3f}" cy="{H/2 + M:.3f}" r="10"/>
</g>
<g id="VuMark-Contour">
\t<polygon id="contour" style="fill:none;stroke:#E6007E;stroke-miterlimit:10;" points="{cpts} \t"/>
</g>
<g id="VuMark-AsymmetryMarker">
</g>
<g id="VuMark-Feedback">
</g>
{desc}</svg>
'''
open("ARStress_StripVuMark.svg", "w", encoding="utf-8").write(svg)
# rule checks
L = max(W, H); sides = [H, W, H - CH, CH * 2 ** .5, W - CH]
assert len(elems) == 28 and min(ew, eh) >= 0.03 * L, (ew, eh)
assert min(sides) >= 0.10 * L, sides
for x, y in elems:   # distance from the slanted side x + y = CH
    assert (x + y - CH) / 2 ** .5 >= 0.05 * L and x >= 0.05 * L and W - (x + ew) >= 0.05 * L and H - (y + eh) >= 0.05 * L
print(f"OK: elements {ew:.1f} x {eh:.1f} (min {0.03*L:.1f}); shortest side {min(sides):.1f} (min {0.10*L:.1f}); "
      f"elements >= {0.05*L:.1f} from the contour; canvas {VW:g} x {VH:g} units = {VW*0.27692:.1f} x {VH*0.27692:.1f} mm")
