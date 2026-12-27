/* Tracking strips and real board size, shared by lab.html (the study) and guidance.html (headset practice).
   - Puts two barcode-like tracking strips on every board (one above, one below; each board type has its own pair),
     inside the same SVG, so strips and board always keep the same size ratio. The HoloLens app finds the board by them.
   - Draws every board at the same fixed real width (BOARD_MM), centred, whatever the browser zoom or window size,
     using the monitor's pixel size (mm per pixel). Default: Fujitsu 24" at 1920x1080. Other screens: add ?mmpx=<value>.
   - Boards being worked on never show the guidance on screen (in the study it comes from the HoloLens).
     A page can listen to them with window.LAB_ON_BOARD = (fam, opt) => {...}.
   Geometry (board units; the board itself is 780 x 482) -> must match StudyController.cs:
     strips 780 x STRIP_H, STRIP_GAP above and below the board; BOARD_MM = StudyController.stripWidth. */
(function () {
  const STRIP_H = 60, STRIP_GAP = 12, W = 780, H = 482, BOARD_MM = 216;
  const TOP = -(STRIP_GAP + STRIP_H), VIEW_H = H + 2 * (STRIP_GAP + STRIP_H);
  const mmpx = parseFloat(new URLSearchParams(location.search).get('mmpx')) || 0.2767;
  const typeOf = name => (['A', 'B', 'P'].includes(name) ? name : 'A');

  const origBoard = boardSVG;
  boardSVG = function (fam, b, opt = {}) {
    const live = !!opt.interactive;
    const inner = origBoard(fam, b, live ? { ...opt, overlay: false } : opt);
    if (live && typeof window.LAB_ON_BOARD === 'function') window.LAB_ON_BOARD(fam, opt);
    const t = typeOf(fam.name);
    const nested = inner.replace('<svg ', `<svg x="0" y="0" width="${W}" height="${H}" `);
    return `<svg class="labboard${live ? ' live' : ''}" viewBox="0 ${TOP} ${W} ${VIEW_H}" xmlns="http://www.w3.org/2000/svg">` +
      `<rect x="0" y="${TOP}" width="${W}" height="${VIEW_H}" fill="#fff"/>` +
      `<image href="strip_${t}_top.png" x="0" y="${TOP}" width="${W}" height="${STRIP_H}" preserveAspectRatio="none"/>` +
      nested +
      `<image href="strip_${t}_bottom.png" x="0" y="${H + STRIP_GAP}" width="${W}" height="${STRIP_H}" preserveAspectRatio="none"/>` +
      `</svg>`;
  };

  const st = document.createElement('style');
  st.textContent = '.boardwrap svg.labboard svg{width:' + W + 'px;height:' + H + 'px;max-height:none;border-radius:10px}' +
    // every board: the same fixed real width, centred; text cards that hold a board widen to fit it
    '.boardwrap svg.labboard{width:var(--board-css-px);max-width:none;max-height:none;height:auto;margin:0 auto}' +
    '.card:has(.boardwrap){max-width:calc(var(--board-css-px) + 46px)}' +
    // board and on-screen manual sit together as one centred group
    '.work:has(svg.labboard){justify-content:center}.work .boardwrap:has(svg.labboard){flex:none}' +
    '.work:has(svg.labboard)~.actions{justify-content:center;text-align:center}';
  document.head.appendChild(st);
  const fixWidth = () => document.documentElement.style.setProperty('--board-css-px',
    (BOARD_MM / (mmpx * (window.devicePixelRatio || 1))).toFixed(1) + 'px');
  fixWidth(); window.addEventListener('resize', fixWidth);   // zooming changes devicePixelRatio and fires resize
})();
