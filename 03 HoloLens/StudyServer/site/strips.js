/* Board frame (Vuforia VuMark) and real board size, shared by lab.html (the study) and guidance.html (headset practice).
   - Every board sits inside a VuMark frame (vumark/frame_<id>.svg, made by Vuforia from ARStress_FrameVuMark).
     The frame's ID tells the HoloLens the board type and whether to show guidance, so it decides offline:
       id = 2*type + guidance   (type A=0, B=1, practice P=2; guidance off=0, on=1)
     Boards being worked on: guidance = what the study shows on that board (opt.overlay). Other boards: opt.holo.
   - Boards being worked on never show the guidance on screen (it comes from the HoloLens).
   - Draws every board at the same real width (BOARD_MM) whatever the browser zoom or window size, using the monitor's
     pixel size (mm per pixel). Default: Fujitsu 24" at 1920x1080. Other screens: add ?mmpx=<value>.
   - A page can listen to boards being worked on with window.LAB_ON_BOARD = (fam, opt) => {...}.
   Geometry (board units; board 780 x 482) -> must match make_frame_vumark.py and StudyController.cs:
     frame SVG 1100 x 630 incl. clear space, board at (160, 74); board centre = VuMark origin. */
(function () {
  const W = 780, H = 482, FW = 1100, FH = 630, BX = 160, BY = 74, BOARD_MM = 216;
  const mmpx = parseFloat(new URLSearchParams(location.search).get('mmpx')) || 0.2767;
  const TYPE = { A: 0, B: 1, P: 2 };
  const frameId = (name, on) => 2 * (TYPE[name] !== undefined ? TYPE[name] : 0) + (on ? 1 : 0);

  const origBoard = boardSVG;
  boardSVG = function (fam, b, opt = {}) {
    const live = !!opt.interactive;
    const inner = origBoard(fam, b, live ? { ...opt, overlay: false } : opt);
    if (live && typeof window.LAB_ON_BOARD === 'function') window.LAB_ON_BOARD(fam, opt);
    const id = frameId(fam.name, live ? !!opt.overlay : !!opt.holo);
    const nested = inner.replace('<svg ', `<svg x="${BX}" y="${BY}" width="${W}" height="${H}" `);
    return `<svg class="labboard${live ? ' live' : ''}" data-vumark="${id}" viewBox="0 0 ${FW} ${FH}" xmlns="http://www.w3.org/2000/svg">` +
      `<image href="vumark/frame_${id}.svg" x="0" y="0" width="${FW}" height="${FH}"/>` + nested + `</svg>`;
  };

  const st = document.createElement('style');
  st.textContent = '.boardwrap svg.labboard svg{width:' + W + 'px;height:' + H + 'px;max-height:none;border-radius:10px}' +
    // every board: the same real size, centred; text cards that hold a board widen to fit it
    '.boardwrap svg.labboard{width:var(--board-css-px);max-width:none;max-height:none;height:auto;margin:0 auto}' +
    '.card:has(.boardwrap){max-width:calc(var(--board-css-px) + 46px)}' +
    // board and on-screen manual sit together as one centred group
    '.work:has(svg.labboard){justify-content:center}.work .boardwrap:has(svg.labboard){flex:none}' +
    '.work:has(svg.labboard)~.actions{justify-content:center;text-align:center}';
  document.head.appendChild(st);
  const fixWidth = () => document.documentElement.style.setProperty('--board-css-px',
    (BOARD_MM * FW / W / (mmpx * (window.devicePixelRatio || 1))).toFixed(1) + 'px');   // whole frame, so the board is BOARD_MM wide
  fixWidth(); window.addEventListener('resize', fixWidth);   // zooming changes devicePixelRatio and fires resize
})();
