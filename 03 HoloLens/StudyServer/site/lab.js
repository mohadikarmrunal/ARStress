/* Lab add-on for the board-inspection study (loaded only by lab.html).
   - Puts two barcode-like tracking strips on every board (one above, one below, per board type),
     inside the same SVG, so strips and board always keep the same size ratio.
   - Draws boards being worked on at a fixed real width (BOARD_MM) whatever the browser zoom or window size,
     using the monitor's pixel size (mm per pixel). Default: Fujitsu 24" at 1920x1080. Other screens: add ?mmpx=<value>.
   - Talks to the study server it was loaded from (WebSocket /ws): sends board type, block and
     guidance on/off for the HoloLens, and logs HoloLens events into the session log.
   - Saves the session to the server automatically (after every block, and in full at the end).
   Geometry (board units; the board itself is 780 x 482):
     strips: 780 x STRIP_H, STRIP_GAP above and below the board  -> must match StudyController.cs */
(function () {
  const STRIP_H = 60, STRIP_GAP = 12, W = 780, H = 482, BOARD_MM = 216;
  const TOP = -(STRIP_GAP + STRIP_H), VIEW_H = H + 2 * (STRIP_GAP + STRIP_H);
  const params = new URLSearchParams(location.search);
  const onServer = location.protocol === 'http:' || location.protocol === 'https:';
  const pid = params.get('pid') || '';
  const mmpx = parseFloat(params.get('mmpx')) || 0.2767;   // mm per screen pixel (Fujitsu 24\" 1920x1080)
  const sid = new Date().toISOString().replace(/[-:T]/g, '').slice(0, 14) + '_' + Math.random().toString(36).slice(2, 7);
  let ws = null, connected = false, hololens = 0, lastSent = '';
  const state = { board: null, guidance: false, block: null, no: null };

  /* ---------- status line (experimenter only) ---------- */
  const dot = document.createElement('div');
  dot.style.cssText = 'position:fixed;right:8px;bottom:8px;z-index:9999;font:11px system-ui;padding:3px 8px;border-radius:10px;background:#eee;opacity:.85';
  let saveNote = '';
  const setDot = () => {
    const hl = hololens > 0 ? `● HoloLens ×${hololens}` : '○ no HoloLens';
    dot.textContent = (connected ? '● server' : '○ server offline') + ' · ' + hl + (saveNote ? ' · ' + saveNote : '');
    dot.style.color = connected && hololens > 0 ? '#0a7a2f' : connected ? '#8a6d00' : '#a33';
    dot.style.display = document.body.classList.contains('part') ? 'none' : 'block';
  };
  document.body.appendChild(dot); setInterval(setDot, 1000); setDot();

  /* ---------- WebSocket to the study server ---------- */
  function connect() {
    if (!onServer) return;
    const url = (location.protocol === 'https:' ? 'wss://' : 'ws://') + location.host + '/ws?role=page';
    try { ws = new WebSocket(url); } catch (e) { setTimeout(connect, 2000); return; }
    ws.onopen = () => { connected = true; lastSent = ''; send(true); };
    ws.onclose = () => { connected = false; hololens = 0; setTimeout(connect, 2000); };
    ws.onerror = () => { try { ws.close(); } catch (e) {} };
    ws.onmessage = ev => {
      let m; try { m = JSON.parse(ev.data); } catch (e) { return; }
      if (m.type === 'server_status') {
        const before = hololens; hololens = m.hololens || 0;
        if (hololens !== before) safeLog(hololens > before ? 'hl_connected' : 'hl_disconnected', { hololens });
        if (hololens > before) { lastSent = ''; send(true); }
        return;
      }
      if (m.event) safeLog('hl_' + m.event, m);
    };
  }
  function send(force) {
    const msg = JSON.stringify({ type: 'state', ...state });
    if (!force && msg === lastSent) return;
    lastSent = msg;
    if (ws && ws.readyState === 1) ws.send(msg);
  }
  connect();

  /* ---------- saving to the server ---------- */
  function snapshot() {
    return {
      condition: S.armKey, sessionStart: S.sessionStart, sessionEnd: S.sessionEnd || null,
      blockSeconds: S.blockMs / 1000, times: S.times,
      boards: (S.boards || []).map(({ _b, _m, ...r }) => r),
      questionnaires: S.qs, vas: S.vas, events: S.events, review: S.review, drawn: S.drawn
    };
  }
  async function save(final, data) {
    if (!onServer) return;
    try {
      const r = await fetch('/api/session', {
        method: 'POST', headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ sid, pid, final, saved: new Date().toISOString(), data: data || snapshot() })
      });
      saveNote = r.ok ? (final ? 'saved ✓' : 'autosaved') : 'save failed';
    } catch (e) { saveNote = 'save failed'; }
    setDot();
  }
  // Final save: the results screen's "Download data (JSON)" button holds the complete dataset.
  // When it appears, run it once with the browser download turned into a server save.
  const origDownload = download;
  let capture = false;
  download = function (name, text, type) {
    if (capture && /\.json$/.test(name)) { let d; try { d = JSON.parse(text); } catch (e) { d = { raw: text }; } save(true, d); return; }
    return origDownload(name, text, type);
  };
  let finalDone = false;
  setInterval(() => {
    const dj = document.getElementById('dj');
    if (dj && !finalDone && dj.onclick) { finalDone = true; capture = true; try { dj.onclick(); } finally { capture = false; } }
  }, 500);

  /* ---------- log hook: block number, forwarding, autosave ---------- */
  const origLog = logEvent;
  let inHook = false;
  function safeLog(type, data) { inHook = true; try { origLog(type, data); } finally { inHook = false; } }
  logEvent = function (type, data = {}) {
    origLog(type, data);
    if (inHook) return;
    if (type === 'setup') { if (pid) origLog('participant', { pid, session: sid }); save(false); }
    if (type === 'block_start') { state.block = data.block; send(); }
    if (type === 'block_end') { state.block = null; state.guidance = false; send(); save(false); }
    if (ws && ws.readyState === 1) ws.send(JSON.stringify({ type: 'log', event: type, data }));
  };

  /* ---------- board hook: tracking strips + guidance state ---------- */
  const typeOf = name => (['A', 'B', 'P'].includes(name) ? name : 'A');
  const origBoard = boardSVG;
  boardSVG = function (fam, b, opt = {}) {
    const live = !!opt.interactive;                // boards being worked on (practice and blocks)
    const inner = origBoard(fam, b, live ? { ...opt, overlay: false } : opt);
    if (live) { state.board = fam.name; state.guidance = !!opt.overlay; state.no = opt.boardNo || null; send(); }
    const t = typeOf(fam.name);
    const nested = inner.replace('<svg ', `<svg x="0" y="0" width="${W}" height="${H}" `);
    return `<svg class="labboard${live ? ' live' : ''}" viewBox="0 ${TOP} ${W} ${VIEW_H}" xmlns="http://www.w3.org/2000/svg">` +
      `<rect x="0" y="${TOP}" width="${W}" height="${VIEW_H}" fill="#fff"/>` +
      `<image href="strip_${t}_top.png" x="0" y="${TOP}" width="${W}" height="${STRIP_H}" preserveAspectRatio="none"/>` +
      nested +
      `<image href="strip_${t}_bottom.png" x="0" y="${H + STRIP_GAP}" width="${W}" height="${STRIP_H}" preserveAspectRatio="none"/>` +
      `</svg>`;
  };

  /* ---------- styles: nested board keeps its size; live boards get a fixed real width ---------- */
  const st = document.createElement('style');
  st.textContent = '.boardwrap svg.labboard svg{width:' + W + 'px;height:' + H + 'px;max-height:none;border-radius:10px}' +
    '.boardwrap svg.labboard.live{width:var(--board-css-px);max-width:none;max-height:none;height:auto}';
  document.head.appendChild(st);
  const fixWidth = () => document.documentElement.style.setProperty('--board-css-px',
    (BOARD_MM / (mmpx * (window.devicePixelRatio || 1))).toFixed(1) + 'px');
  fixWidth(); window.addEventListener('resize', fixWidth);   // zooming changes devicePixelRatio and fires resize
})();
