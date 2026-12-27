"""Builds lab.html from index.html (the online test version), so both stay the same apart from the lab add-on.
Run after every change to index.html:  python make_lab.py"""
import re, pathlib
here = pathlib.Path(__file__).parent
s = (here / "index.html").read_text(encoding="utf-8")

def once(old, new):
    global s
    n = s.count(old)
    if n != 1: raise SystemExit(f"expected exactly one {old!r} in index.html, found {n}")
    s = s.replace(old, new)

s, n = re.subn(r"<title>.*?</title>", "<title>Board Inspection Study – Lab</title>", s, count=1, flags=re.S)
if n != 1: raise SystemExit("no <title> in index.html")
once("</head>", '<script>window.LAB_DEFER=true</script><script src="config.js"></script>\n</head>')   # lab.js starts the session after login
once("const swap=Math.random()<.5", "const swap=(window.LAB_SWAP!=null)?window.LAB_SWAP:Math.random()<.5")  # same board types when resuming
once("else run();", "else if(!window.LAB_DEFER)run();")
once("</body>", '<script src="lab.js"></script>\n</body>')
(here / "lab.html").write_text(s, encoding="utf-8")
print("lab.html written")
