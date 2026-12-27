# Strip VuMark

`ARStress_StripVuMark.svg` is the VuMark template for the strips left and right of each board
(120 x 482 board units = 3.3 x 13.3 cm next to the 21.6 cm board, plus a white margin; total width 144 units = 39.9 mm).

It was written by `make_vumark.py` (no Illustrator) to the layer structure of an Illustrator export that Vuforia accepted
(28 bright + 28 dark elements, numeric IDs; max ID 15 = 4 bits, which also needs exactly 28 elements). Checked against Vuforia's design rules:
code blocks 27 x 24 units (min 3% of 482 = 14.5), border 26 (min 5% = 24.1), shortest contour side 68 (min 10% = 48.2),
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
