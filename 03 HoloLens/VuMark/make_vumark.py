"""ARStress strip VuMark template (vertical, sits left/right of the board).
Layout follows Vuforia's design rules and the layer structure of an Illustrator export that Vuforia accepted
(DuploVuMark.svg): VuMark-* layers, 28 bright + 28 dark elements (ids b0000/d0000...), description groups
IDtype:numeric / IDlength:4 / Elements:28 (copied from that file), MaxID raised from 10 to 15 (same 4 bits, same 28 elements).
IDs: id = 4*type + 2*side + guidance, type A=0 B=1 P=2, side left=0 right=1, guidance off=0 on=1 -> 0..11."""
import re, sys
W, H = 120.0, 482.0             # strip size in board units (board = 780 x 482 -> 0.2769 mm per unit)
BORDER = 26.0                   # >= 5% of the largest dimension (24.1)
CHAMFER = 52.0                  # cut top-left corner: contour side >= 10% of largest dimension (48.2), breaks rotational symmetry
GAP = 5.0                       # clear space between border and elements
COLS, ROWS = 2, 14              # 28 elements
DARK, BRIGHT = "#231f20", "#ffffff"

# outer contour (border meets the white clear space outside): pentagon with the cut corner
contour = [(CHAMFER, 0), (W, 0), (W, H), (0, H), (0, CHAMFER)]
# inner edge of the border ring (follows the chamfer, offset inwards)
c2 = CHAMFER + BORDER * 0.4142 * 2   # inner chamfer, keeps the ring roughly even along the cut
inner = [(BORDER + (c2 - BORDER) if c2 > BORDER else BORDER, BORDER), (W - BORDER, BORDER), (W - BORDER, H - BORDER), (BORDER, H - BORDER), (BORDER, c2)]
ix0, iy0, ix1, iy1 = BORDER + GAP, BORDER + GAP, W - BORDER - GAP, H - BORDER - GAP
ew = (ix1 - ix0 - (COLS - 1) * 4) / COLS
# leave the chamfered corner area free: start rows below the inner chamfer
iy0 = max(iy0, c2 + GAP)
eh_total = iy1 - iy0
eh = (eh_total - (ROWS - 1) * 3) / ROWS
elems = []
for r in range(ROWS):
    for c in range(COLS):
        x = ix0 + c * (ew + 4); y = iy0 + r * (eh + 3)
        elems.append((x, y, ew, eh))
assert len(elems) == 28
M = 12.0   # white clear space around the outside of the contour
pts = lambda P: " ".join(f"{x+M:.3f} {y+M:.3f}" for x, y in P)

dup = open(sys.argv[1], encoding="utf-8", errors="replace").read()   # accepted export, for the description layer
desc = re.search(r'<g id="VuMark-Description".*?\n</g>\n', dup, re.S)
if not desc: raise SystemExit("description layer not found")
desc = desc.group(0).replace('id="VuMark:DuploVuMark"', 'id="VuMark:ARStressStrip"')
if 'VuMark:ARStressStrip' not in desc: raise SystemExit("template name not found in description")
# 12 IDs (3 board types x 2 sides x guidance on/off): max ID 15 still needs 4 bits -> 28 elements, like max ID 10
desc = desc.replace('id="MaxID:10"', 'id="MaxID:15"')
if 'id="MaxID:15"' not in desc or 'id="Elements:28"' not in desc or 'id="IDlength:4"' not in desc:
    raise SystemExit("description values not as expected")

def rects(prefix, fill):
    return "\n".join(f'\t<rect id="{prefix}{i:04d}" x="{x+M:.3f}" y="{y+M:.3f}" width="{w:.3f}" height="{h:.3f}" style="fill:{fill};"/>'
                     for i, (x, y, w, h) in enumerate(elems))

svg = f'''<?xml version="1.0" encoding="utf-8"?>
<!-- ARStress strip VuMark template, written to the layer structure of Vuforia's Illustrator export -->
<svg version="1.1" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" x="0px" y="0px"
\t viewBox="0 0 {W + 2*M} {H + 2*M}" xml:space="preserve">
<g id="VuMark-UserData">
</g>
<g id="VuMark-Background">
\t<polygon points="{pts(inner)}" style="fill:#FFFFFF;"/>
</g>
<g id="VuMark-BrightElements">
{rects("b", BRIGHT)}
</g>
<g id="VuMark-ClearSpace">
\t<rect x="0" y="0" width="{W + 2*M}" height="{H + 2*M}" style="fill:#FFFFFF;"/>
</g>
<g id="VuMark-Border">
\t<path style="fill:{DARK};fill-rule:evenodd;" d="M{pts(contour).replace(' ', ',', 0)} Z M{pts(inner)} Z"/>
</g>
<g id="VuMark-DarkElements">
{rects("d", DARK)}
</g>
<g id="VuMark-Origin">
\t<circle style="fill:none;stroke:#EC008C;stroke-width:0.75;stroke-miterlimit:10;" cx="{W/2+M:.3f}" cy="{H/2+M:.3f}" r="10"/>
</g>
<g id="VuMark-Contour">
\t<polygon style="fill:none;stroke:#EC008C;stroke-miterlimit:10;" points="{pts(contour)}"/>
</g>
<g id="VuMark-AsymmetryMarker">
</g>
<g id="VuMark-Feedback">
</g>
{desc}</svg>
'''
open("ARStress_StripVuMark.svg", "w", encoding="utf-8").write(svg)
print(f"element size {ew:.1f} x {eh:.1f} units (min {0.03*H:.1f}); border {BORDER} (min {0.05*H:.1f}); "
      f"shortest contour side {min(CHAMFER*1.4142, W-CHAMFER, CHAMFER):.1f} (min {0.10*H:.1f})")
