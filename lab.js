/* Lab add-on for the board-inspection study (loaded only by lab.html).
   - Draws a tracking marker (one per board type) at a fixed place left of the board,
     inside the same SVG, so marker and board always keep the same size ratio on any monitor.
   - Sends board type, block and guidance on/off to the HoloLens over a WebSocket,
     and replaces the on-screen AR overlay (the HoloLens draws it instead).
   - Logs HoloLens events (marker tracked/lost, guidance shown/hidden) into the session log.
   Open lab.html from disk or plain http (not https), e.g. lab.html?hl=192.168.0.23
   Geometry (board units; the board itself is 780 x 482):
     marker: square, side MARKER, top-left at (-(GAP+MARKER), 0)  -> must match MarkerBoard.cs */
(function () {
  const MARKER = 240, GAP = 30, W = 780, H = 482;
  const PORT = 8765;
  const params = new URLSearchParams(location.search);
  const hlHost = params.get('hl');
  let ws = null, connected = false, lastSent = '', state = { board: null, guidance: false, block: null, no: null };

  /* ---------- status dot (experimenter only) ---------- */
  const dot = document.createElement('div');
  dot.style.cssText = 'position:fixed;right:8px;bottom:8px;z-index:9999;font:11px system-ui;padding:3px 8px;border-radius:10px;background:#eee;color:#333;opacity:.8';
  const setDot = () => {
    dot.textContent = hlHost ? (connected ? '● HoloLens connected' : '○ HoloLens not connected') : '○ no HoloLens address (?hl=IP)';
    dot.style.color = connected ? '#0a7a2f' : '#a33';
    dot.style.display = document.body.classList.contains('part') ? 'none' : 'block';
  };
  document.body.appendChild(dot); setInterval(setDot, 1000); setDot();

  /* ---------- WebSocket link ---------- */
  function connect() {
    if (!hlHost) return;
    try { ws = new WebSocket(`ws://${hlHost}:${PORT}/`); } catch (e) { setTimeout(connect, 2000); return; }
    ws.onopen = () => { connected = true; lastSent = ''; send(true); safeLog('hl_connected', {}); };
    ws.onclose = () => { if (connected) safeLog('hl_disconnected', {}); connected = false; setTimeout(connect, 2000); };
    ws.onerror = () => { try { ws.close(); } catch (e) {} };
    ws.onmessage = ev => {
      try { const m = JSON.parse(ev.data); if (m && m.event) safeLog('hl_' + m.event, m); } catch (e) {}
    };
  }
  function send(force) {
    const msg = JSON.stringify({ type: 'state', ...state });
    if (!force && msg === lastSent) return;
    lastSent = msg;
    if (ws && ws.readyState === 1) ws.send(msg);
  }
  connect();

  /* ---------- log hook: keep block number, forward events ---------- */
  const origLog = logEvent;
  let inHook = false;
  function safeLog(type, data) { inHook = true; try { origLog(type, data); } finally { inHook = false; } }
  logEvent = function (type, data = {}) {
    origLog(type, data);
    if (inHook) return;
    if (type === 'block_start') { state.block = data.block; }
    if (type === 'block_end') { state.block = null; state.guidance = false; send(); }
    if (ws && ws.readyState === 1) ws.send(JSON.stringify({ type: 'log', event: type, data }));
  };

  /* ---------- board hook: marker + guidance state ---------- */
  const markerFor = name => `marker_${['A', 'B', 'P'].includes(name) ? name : 'A'}.png`;
  const origBoard = boardSVG;
  boardSVG = function (fam, b, opt = {}) {
    const wantOverlay = !!opt.overlay;
    const live = !!opt.interactive;               // boards being worked on (practice and blocks)
    const inner = origBoard(fam, b, { ...opt, overlay: false });
    if (!live) return inner;                       // reference/review boards: unchanged
    state.board = fam.name; state.guidance = wantOverlay; state.no = opt.boardNo || null; send();
    const nested = inner.replace('<svg ', `<svg x="0" y="0" width="${W}" height="${H}" `);
    const vx = -(GAP + MARKER);
    return `<svg class="labboard" viewBox="${vx} 0 ${W - vx} ${H}" xmlns="http://www.w3.org/2000/svg">` +
      `<rect x="${vx}" y="0" width="${MARKER}" height="${MARKER}" fill="#fff"/>` +
      `<image href="${markerFor(fam.name)}" x="${vx}" y="0" width="${MARKER}" height="${MARKER}"/>` +
      nested + `</svg>`;
  };

  /* ---------- styles: keep the nested board at its own size ---------- */
  const st = document.createElement('style');
  st.textContent = '.boardwrap svg.labboard svg{width:' + W + 'px;height:' + H + 'px;max-height:none;border-radius:10px}';
  document.head.appendChild(st);
})();
