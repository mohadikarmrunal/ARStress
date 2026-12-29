/* Board marker (Vuforia VuMark) and real board size, shared by lab.html (the study) and guidance.html (headset practice).
   - Every board has a VuMark strip standing upright on its LEFT (vumark/ARStress_VuMark_<id>.svg: database ARStress_VuMark,
     template PCB_Check, made in Illustrator; the TUM logo in its background layer is removed, Vuforia ignores that layer).
     The marker ID tells the HoloLens the board type and whether to show guidance, so it decides offline:
       id = 2*type + guidance   (type A=0, B=1, practice P=2; guidance off=0, on=1)
     Boards being worked on: guidance = what the study shows on that board (opt.overlay). Other boards: opt.holo.
   - Boards being worked on never show the guidance on screen (it comes from the HoloLens).
   - Draws every board at the same real width (BOARD_MM) whatever the browser zoom or window size, using the monitor's
     pixel size (mm per pixel). Default: Fujitsu 24" at 1920x1080. Other screens: add ?mmpx=<value>.
   - A page can listen to boards being worked on with window.LAB_ON_BOARD = (fam, opt) => {...}.
   Geometry (board units; board 780 x 482 = 160 x 98.9 mm) -> must match StudyController.cs:
     marker SVG 601 x 258.143 incl. clear space, turned 90 deg anticlockwise, drawn 482 x 207.03 (as tall as the board),
     then a gap of GAP, then the board. Marker centre -> board centre = MW/2 + GAP + W/2 = 515.5 units = 105.74 mm.
     The marker's white clear-space box is removed (the light page is the clear space); keep nothing else within ~1 cm of it.
     Right of the board: a narrow barcode-look strip, decoration only, mirroring the marker's black part. */
(function () {
  const W = 780, H = 482, BOARD_MM = 160;   // 160 x 98.9 mm: leaves plenty of room on laptops and the 24" lab monitor, and fits the HoloLens field of view
  const MW = H * 258.143 / 601, GAP = 22;            // marker width once upright (207.03), gap to the board (6.1 mm)
  const BX = MW + GAP;
  // black part of the marker (left strip), in page units: x 17.6-189.5, y 39.5-440.5 (the rest is clear space, now transparent)
  const KX1 = MW * 236.215 / 258.143, KY0 = H * (1 - 551.804 / 601), KY1 = H * (1 - 51.804 / 601);
  const RX = BX + W + (BX - KX1), RW = 65;          // right strip: same gap to the board as the black part, 18 mm wide
  const FW = RX + RW + MW * 21.929 / 258.143, FH = H;
  // right strip: decoration only (a barcode look, for symmetry); the HoloLens uses the left marker. Same bars on every board.
  const BARS = (() => {
    let seed = 20261229, y = KY0, out = '';
    const rnd = () => (seed = (seed * 1103515245 + 12345) % 2147483648) / 2147483648;
    while (y < KY1 - 2) {
      const h = Math.min(2 + Math.floor(rnd() * 4) * 2, KY1 - y);   // bar 2-8 units (0.6-2.2 mm)
      out += `<rect x="${RX.toFixed(2)}" y="${y.toFixed(2)}" width="${RW}" height="${h.toFixed(2)}"/>`;
      y += h + 2 + Math.floor(rnd() * 3) * 2;                       // gap 2-6 units
    }
    return `<g fill="#000">${out}</g>`;
  })();
  // mm per screen (device) pixel: the strip must appear at its real size (98.9 mm tall), otherwise the HoloLens puts
  // the guidance in front of or behind the screen. A page cannot measure the screen, so it comes from, in this order:
  //   ?mmpx=... in the link (tests)  >  the value saved on this computer by setup.html (bank-card check, kept in this
  //   browser until its site data is cleared)  >  the Fujitsu 24" lab monitor at 1920x1080 (527 mm / 1920 px = 0.2745).
  // Browser zoom is cancelled out with devicePixelRatio.
  const saved = (() => { try { return JSON.parse(localStorage.getItem('arstress_screen') || 'null'); } catch (e) { return null; } })();
  const mmpx = parseFloat(new URLSearchParams(location.search).get('mmpx')) || (saved && saved.mmpx) || 0.2745;
  window.ARSTRESS_SCREEN = { mmpx, source: new URLSearchParams(location.search).get('mmpx') ? 'link' : saved ? 'setup' : 'default', saved };
  const TYPE = { A: 0, B: 1, P: 2 };
  const markerId = (name, on) => 2 * (TYPE[name] !== undefined ? TYPE[name] : 0) + (on ? 1 : 0);

  const origBoard = boardSVG;
  boardSVG = function (fam, b, opt = {}) {
    const live = !!opt.interactive;
    const inner = origBoard(fam, b, live ? { ...opt, overlay: false } : opt);
    if (live && typeof window.LAB_ON_BOARD === 'function') window.LAB_ON_BOARD(fam, opt);
    const id = markerId(fam.name, live ? !!opt.overlay : !!opt.holo);
    const nested = inner.replace('<svg ', `<svg x="${BX.toFixed(3)}" y="0" width="${W}" height="${H}" `);
    // marker drawn H long x MW high, then turned 90 deg anticlockwise: its right edge points up, its top points left
    return `<svg class="labboard${live ? ' live' : ''}" data-vumark="${id}" viewBox="0 0 ${FW.toFixed(3)} ${FH}" xmlns="http://www.w3.org/2000/svg">` +
      `<g transform="translate(0 ${H}) rotate(-90)"><image href="vumark/ARStress_VuMark_${id}.svg" x="0" y="0" width="${H}" height="${MW.toFixed(3)}" preserveAspectRatio="none"/></g>` +
      nested + BARS + `</svg>`;
  };

  const st = document.createElement('style');
  st.textContent = '.boardwrap svg.labboard svg{width:' + W + 'px;height:' + H + 'px;max-height:none;border-radius:10px}' +
    // every board: the same real size, centred; text cards that hold a board widen to fit it
    '.boardwrap svg.labboard{width:var(--board-css-px);max-width:none;max-height:none;height:auto;margin:0 auto}' +
    '.card:has(.boardwrap){max-width:calc(var(--board-css-px) + 46px)}' +
    // the page column must not be narrower than the board, otherwise the board sticks out on the right
    '#app:has(svg.labboard){max-width:max(1180px, calc(var(--board-css-px) + 80px))}' +
    // if the window itself is narrower than the board, keep it centred (cut equally on both sides)
    '.boardwrap svg.labboard{display:block;margin:0;position:relative;left:50%;transform:translateX(-50%)}' +
    // board and on-screen manual sit together as one centred group
    '.work:has(svg.labboard){justify-content:center}.work .boardwrap:has(svg.labboard){flex:none}' +
    '.work:has(svg.labboard)~.actions{justify-content:center;text-align:center}';
  document.head.appendChild(st);
  const fixWidth = () => document.documentElement.style.setProperty('--board-css-px',
    (BOARD_MM * FW / W / (mmpx * (window.devicePixelRatio || 1))).toFixed(1) + 'px');   // marker + gap + board, so the board is BOARD_MM wide
  fixWidth(); window.addEventListener('resize', fixWidth);   // zooming changes devicePixelRatio and fires resize
})();
