# Strip VuMark

`ARStress_StripVuMark.svg` is the VuMark template for the strips left and right of each board
(120 x 482 board units = 3.3 x 13.3 cm next to the 21.6 cm board, plus a white margin; total width 144 units = 39.9 mm).

It was written by `make_vumark.py` (no Illustrator) to the layer structure of an Illustrator export that Vuforia accepted
(28 bright + 28 dark elements, numeric IDs, max ID 10). Checked against Vuforia's design rules:
code blocks 27 x 24 units (min 3% of 482 = 14.5), border 26 (min 5% = 24.1), shortest contour side 68 (min 10% = 48.2),
corner angles 90° / 135° (max 150°), one cut corner so the shape is not the same upside down.

Instance IDs: A left = 1, A right = 2, B left = 3, B right = 4, practice P left = 5, P right = 6.

Regenerate: `python make_vumark.py <path to an accepted Illustrator VuMark export>.svg`
