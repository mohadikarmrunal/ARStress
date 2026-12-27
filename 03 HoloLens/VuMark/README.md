# Strip VuMark

`ARStress_StripVuMark.svg` is the VuMark template for the strips left and right of each board
(120 x 482 board units = 3.3 x 13.3 cm next to the 21.6 cm board, plus a white margin; total width 144 units = 39.9 mm).

It was written by `make_vumark.py` (no Illustrator) in the exact format of an Illustrator 'classic' export that Vuforia accepted
(DuploVuMark.svg: same layer order, 'x,y' point pairs, one solid black border polygon with white code blocks on it).
A first version in Illustrator's newer SVG style failed in the Target Manager, like the earlier PCB VuMark (pcbcheck, Nov 2024).
Layer structure of the accepted export
(28 bright + 28 dark elements, numeric IDs; max ID 15 = 4 bits, which also needs exactly 28 elements). Checked against Vuforia's design rules:
code blocks 27 x 24 units (min 3% of 482 = 14.5), blocks at least 24.1 units (5%) inside the outline, shortest outline side 64 (min 10% = 48.2),
corner angles 90° / 135° (max 150°), one cut corner so the shape is not the same upside down.

Instance IDs carry board type, side and whether guidance is on, so the HoloLens decides offline (no network):
`id = 4*type + 2*side + guidance` with type A = 0, B = 1, practice P = 2; side left = 0, right = 1; guidance off = 0, on = 1.

| ID | board | side | guidance |
|---|---|---|---|
| 0 / 1 | A | left | off / on |
| 2 / 3 | A | right | off / on |
| 4 / 5 | B | left | off / on |
| 6 / 7 | B | right | off / on |
| 8 / 9 | P (practice) | left | off / on |
| 10 / 11 | P (practice) | right | off / on |

Regenerate: `python make_vumark.py <path to an accepted Illustrator VuMark export>.svg`

## Board-frame VuMark (preferred)

`ARStress_FrameVuMark.svg` is one large VuMark that frames the whole board: wide code columns left and right,
narrower bands top and bottom (needed to close the outline), and an empty middle where the website draws the board.
Frame 1068 x 598 board units = 29.6 x 16.6 cm around the 21.6 cm board; full SVG width incl. clear space = 0.3046 m
(enter this width in the Target Manager). Rule checks: code blocks 36 units (min 3% of 1068 = 32.0), bands and block
distance from the outline >= 53.4 (5%), shortest outline side 164 (min 10% = 106.8). Written by `make_frame_vumark.py`
in the same accepted Illustrator export format. Preview: `frame_preview.png`.

IDs: `id = 2*type + guidance`, type A = 0, B = 1, practice P = 2; guidance off = 0, on = 1.

| ID | board | guidance |
|---|---|---|
| 0 / 1 | A | off / on |
| 2 / 3 | B | off / on |
| 4 / 5 | P (practice) | off / on |
