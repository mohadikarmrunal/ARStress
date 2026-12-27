/* Lab add-on for the board-inspection study (loaded only by lab.html, which make_lab.py builds from index.html).
   - Participants log in with a code. The database (Supabase, see config.js) returns the code's treatment and slot,
     and the last save if the session broke off: finished steps are skipped and the interrupted step starts again.
   - Saves the session to the database after every step and in full at the end (backup download if that fails).
   - Puts two barcode-like tracking strips on every board (one above, one below, per board type),
     inside the same SVG, so strips and board always keep the same size ratio.
   - Draws every board at the same fixed real width (BOARD_MM), centred, whatever the browser zoom or window size,
     using the monitor's pixel size (mm per pixel). Default: Fujitsu 24" at 1920x1080. Other screens: add ?mmpx=<value>.
   - Experimenter test run without login: add ?tester to the address (original settings screen, saved without a code).
   - If opened from the local study server instead, it also links to the HoloLens over WebSocket.
   Geometry (board units; the board itself is 780 x 482):
     strips: 780 x STRIP_H, STRIP_GAP above and below the board  -> must match StudyController.cs */
(function () {
  const STRIP_H = 60, STRIP_GAP = 12, W = 780, H = 482, BOARD_MM = 216;
  const TOP = -(STRIP_GAP + STRIP_H), VIEW_H = H + 2 * (STRIP_GAP + STRIP_H);
  const params = new URLSearchParams(location.search);
  const onServer = location.protocol === 'http:' || location.protocol === 'https:';
  const cfg = window.ARSTRESS_CONFIG || {};
  const DB = cfg.supabaseUrl && cfg.supabaseKey ? cfg.supabaseUrl.replace(/\/+$/, '') : '';
  const studyServer = !DB && onServer && !/github\.io$/.test(location.hostname);
  const isTest = params.has('tester') || (!DB && !studyServer);
  let code = null, slot = null, resumeData = null, resumeTo = 0, purged = false;
  const lab = { step: 0 };   // steps of the session finished so far
  const mmpx = parseFloat(params.get('mmpx')) || 0.2767;   // mm per screen pixel (Fujitsu 24\" 1920x1080)
  let sid = new Date().toISOString().replace(/[-:T]/g, '').slice(0, 14) + '_' + Math.random().toString(36).slice(2, 7);
  let ws = null, connected = false, hololens = 0, lastSent = '';
  const state = { board: null, guidance: false, block: null, no: null };

  /* ---------- status line (experimenter only) ---------- */
  const dot = document.createElement('div');
  dot.style.cssText = 'position:fixed;right:8px;bottom:8px;z-index:9999;font:11px system-ui;padding:3px 8px;border-radius:10px;background:#eee;opacity:.85';
  let saveNote = '';
  const setDot = () => {
    const hl = hololens > 0 ? `● HoloLens ×${hololens}` : '○ no HoloLens';
    const link = DB ? '● database' : studyServer ? (connected ? '● server' : '○ server offline') : '○ data is NOT saved';
    dot.textContent = link + (studyServer ? ' · ' + hl : '') + (code ? ' · ' + code : '') + (saveNote ? ' · ' + saveNote : '');
    dot.style.color = /FAILED|NOT|offline/.test(dot.textContent) ? '#a33' : '#0a7a2f';
    dot.style.display = document.body.classList.contains('part') ? 'none' : 'block';
  };
  document.body.appendChild(dot); setInterval(setDot, 1000); setDot();

  /* ---------- WebSocket to the study server ---------- */
  function connect() {
    if (!studyServer) return;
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

  /* ---------- saving ---------- */
  const dbHeaders = () => Object.assign({ 'Content-Type': 'application/json', apikey: cfg.supabaseKey },
    /^sb_/.test(cfg.supabaseKey) ? {} : { Authorization: 'Bearer ' + cfg.supabaseKey });   // new publishable keys go in apikey only
  function snapshot() {
    return {
      condition: S.armKey, sessionStart: S.sessionStart, sessionEnd: S.sessionEnd || null,
      blockSeconds: S.blockMs / 1000, times: S.times,
      boards: (S.boards || []).map(({ _b, _m, ...r }) => r),
      questionnaires: S.qs, vas: S.vas, events: S.events, review: S.review, drawn: S.drawn
    };
  }
  let retryTimer = null;
  async function save(final, data, fallback) {
    const payload = data || snapshot();
    payload.code = code; payload.slot = slot;
    payload.lab = { step: lab.step, sid, state: JSON.parse(JSON.stringify(S)) };   // everything needed to resume
    let ok = false;
    try {
      let r = null;
      if (DB) r = await fetch(DB + '/rest/v1/saves', { method: 'POST', headers: Object.assign(dbHeaders(), { Prefer: 'return=minimal' }),
        body: JSON.stringify({ sid, pid: code, final, data: payload }) });
      else if (studyServer) r = await fetch('/api/session', { method: 'POST', headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ sid, pid: code || '', final, saved: new Date().toISOString(), data: payload }) });
      ok = !!(r && r.ok);
    } catch (e) {}
    if (!DB && !studyServer) return;
    saveNote = ok ? (final ? 'saved ✓' : 'autosaved') : 'save FAILED, retrying';
    clearTimeout(retryTimer);
    if (!ok) {
      if (fallback) fallback();                                   // final save failed: download a backup file now
      retryTimer = setTimeout(() => save(final, data), 10000);    // and keep trying
    }
    setDot();
  }
  // Final save: the results screen's "Download data (JSON)" button holds the complete dataset.
  // When it appears, run it once with the browser download turned into a server save.
  const origDownload = download;
  let capture = false;
  download = function (name, text, type) {
    if (capture && /\.json$/.test(name)) { let d; try { d = JSON.parse(text); } catch (e) { d = { raw: text }; } save(true, d, () => origDownload(name, text, type)); return; }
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
    if (type === 'setup') save(false);
    if (type === 'block_start') { state.block = data.block; send(); }
    if (type === 'block_end') { state.block = null; state.guidance = false; send(); }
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

  /* ---------- styles: nested board keeps its size; every board gets the same fixed real width ---------- */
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

  /* ---------- steps: save after each, skip finished ones when resuming ---------- */
  // Only steps called straight from run() count; a step that calls another wrapped one doesn't shift the numbering.
  const STEPS = ['intro', 'training', 'announcement', 'rest', 'vasScreen', 'reminder', 'block', 'questionnaire',
                 'familiarise', 'drawAndReview', 'results'];
  let stepNo = 0, depth = 0;
  function purgeInterrupted(name, args) {
    // The step that was interrupted starts again: drop what it had recorded so far.
    if (name === 'block') {
      const n = args[0];
      for (let i = S.boards.length - 1; i >= 0; i--) if (S.boards[i].block === n) S.boards.splice(i, 1);
      for (let i = S.vas.length - 1; i >= 0; i--) if (S.vas[i].block === n && (S.vas[i].tag === 'mid' || S.vas[i].tag === 'after_removal')) S.vas.splice(i, 1);
      if (S.times) delete S.times[n];
    }
    safeLog('resumed', { at_step: stepNo, step: name, args: args.filter(a => typeof a !== 'object') });
  }
  STEPS.forEach(name => {
    const orig = window[name];
    if (typeof orig !== 'function') return;
    window[name] = function (...args) {
      if (depth > 0) return orig.apply(this, args);
      const k = ++stepNo;
      if (k <= resumeTo) return Promise.resolve();                    // finished before the break
      if (resumeTo && !purged) { purged = true; purgeInterrupted(name, args); }
      depth++;
      return Promise.resolve(orig.apply(this, args)).finally(() => { depth--; }).then(v => {
        lab.step = k;
        if (name !== 'results') save(false);
        return v;
      });
    };
  });

  /* ---------- setup: from the login, or restored from the last save ---------- */
  const origSetup = setup;
  let login = null;
  window.setup = async function () {
    if (resumeData) {
      const st = resumeData.lab.state;
      Object.keys(st).forEach(k => { S[k] = st[k]; });
      window.LAB_SWAP = !!(S.famOf && S.famOf[1] === 'B');           // same board types per block as before
      document.body.classList.toggle('part', !S.tester);
      safeLog('resume_login', { code, logins: login.logins, finished_steps: resumeTo });
      return;
    }
    if (!login) return origSetup();                                   // experimenter test run: settings screen
    const box = document.getElementById('app'); if (box) box.style.visibility = 'hidden';
    const p = origSetup();                                            // fill the settings automatically from the login
    const arm = document.querySelector(`input[name=arm][value="${login.arm}"]`); if (arm) arm.checked = true;
    const set = (id, prop, v) => { const el = document.getElementById(id); if (el) el[prop] = v; };
    set('len', 'value', login.block_minutes || 15); set('snd', 'checked', true); set('guide', 'checked', true); set('tst', 'checked', false);
    document.getElementById('go').click();
    await p;
    if (box) box.style.visibility = '';
    safeLog('participant', { code, slot, logins: login.logins });
  };

  async function askLogin() {
    show(`<div class="card" style="max-width:520px;margin:12vh auto 0"><h1>Welcome</h1>
      <p>Please type the participant code from your slip.</p>
      <p><input id="lcode" autocomplete="off" autocapitalize="characters" spellcheck="false"
        style="font:600 28px ui-monospace,monospace;letter-spacing:.15em;width:100%;padding:10px;text-transform:uppercase"></p>
      <p id="lmsg" style="min-height:1.4em;color:#a33"></p>
      <div class="row"><button class="primary big" id="lgo">Start</button></div></div>`);
    const input = document.getElementById('lcode'), msg = document.getElementById('lmsg');
    input.focus();
    input.addEventListener('keydown', e => { if (e.key === 'Enter') document.getElementById('lgo').click(); });
    for (;;) {
      await waitClick('#lgo');
      const typed = input.value.trim();
      if (!typed) { msg.textContent = 'Please type your code.'; continue; }
      msg.style.color = '#555'; msg.textContent = 'Checking…';
      let res = null, failed = false;
      try {
        const r = await fetch(DB + '/rest/v1/rpc/login', { method: 'POST', headers: dbHeaders(), body: JSON.stringify({ p_code: typed }) });
        if (!r.ok) failed = true; else res = await r.json();
      } catch (e) { failed = true; }
      msg.style.color = '#a33';
      if (failed) { msg.textContent = 'The study database cannot be reached. Please tell the experimenter.'; continue; }
      if (!res) { msg.textContent = 'This code is not known. Please check it and try again.'; continue; }
      if (res.completed) { msg.textContent = 'This code has already completed the study. Please tell the experimenter.'; continue; }
      return res;
    }
  }

  async function startLab() {
    if (!isTest) {
      login = await askLogin();
      code = login.code; slot = login.slot || null;
      if (login.resume && login.resume.lab && login.resume.lab.state) {
        resumeData = login.resume; resumeTo = resumeData.lab.step || 0;
        if (resumeData.lab.sid) sid = resumeData.lab.sid;                 // continue the same session record
      }
    }
    run();
  }
  if (window.LAB_DEFER) startLab();
})();
