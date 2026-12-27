/* Guidance preview page (guidance.html, built from index.html by make_lab.py).
   Shows a board with the AR guidance exactly as the website draws it - the HoloLens app draws the same
   marks, in the same colour, as light floating over the screen. For briefing participants before the study. */
(function () {
  const S0 = { type: 'A', no: 1, on: true };
  const st = document.createElement('style');
  st.textContent = `
    .gp{max-width:1000px;margin:0 auto;padding:18px}
    .gp h1{margin:0 0 6px}
    .gp .lead{color:#555;margin:0 0 14px}
    .gp .bar{display:flex;gap:8px;flex-wrap:wrap;align-items:center;margin:10px 0 14px}
    .gp .bar button{padding:8px 14px;border-radius:8px;border:1px solid #c9ccd1;background:#fff;cursor:pointer;font:inherit}
    .gp .bar button.on{background:#1f5f8b;color:#fff;border-color:#1f5f8b}
    .gp .bar .sp{flex:1}
    .gp .board svg{width:100%;height:auto;display:block;border-radius:10px}
    .gp .legend{display:grid;grid-template-columns:repeat(auto-fit,minmax(220px,1fr));gap:10px;margin-top:16px}
    .gp .legend div{background:#fff;border:1px solid #e1e3e6;border-radius:10px;padding:10px 12px;font-size:.95rem}
    .gp .legend b{display:block;margin-bottom:2px}
    .gp .note{margin-top:14px;color:#555;font-size:.92rem}`;
  document.head.appendChild(st);

  function draw() {
    const fam = makeFamily(S0.type, SEEDS[S0.type]);
    const svg = boardSVG(fam, makeBoard(fam, S0.no), { overlay: S0.on, boardNo: S0.no });
    const btn = (id, label, on) => `<button id="${id}" class="${on ? 'on' : ''}">${label}</button>`;
    show(`<div class="gp">
      <h1>How the AR guidance looks</h1>
      <p class="lead">With the HoloLens, these marks appear on top of the board on your screen. They show how a
        correct board looks, so you can compare each part with it. The guidance never marks the faults for you.</p>
      <div class="bar">
        ${btn('tA', 'Board type A', S0.type === 'A')}${btn('tB', 'Board type B', S0.type === 'B')}
        <span class="sp"></span>
        ${btn('gon', 'Guidance on', S0.on)}${btn('goff', 'Guidance off', !S0.on)}
        <button id="next">Another board</button>
      </div>
      <div class="board">${svg}</div>
      <div class="legend">
        <div><b>Numbered areas 1–6</b>The board is split into six areas, so you can check it piece by piece.</div>
        <div><b>Outlines</b>Every part that should be there has an outline. An outline with no part inside means a part is missing.</div>
        <div><b>Arrows</b>On capacitors, diodes and chips, the arrow points to where the marked end should be. A part facing the other way is in backwards.</div>
        <div><b>Colour bands</b>Next to each resistor, the correct colour bands. If the resistor's bands look different, it is the wrong resistor.</div>
      </div>
      <p class="note">Burn marks and solder blobs have no guidance mark; you still need to look for those yourself.
        In the HoloLens the marks are drawn as light, so they look slightly brighter and float a little above the screen.</p>
    </div>`);
    const on = (id, f) => document.getElementById(id).addEventListener('click', () => { f(); draw(); });
    on('tA', () => { S0.type = 'A'; }); on('tB', () => { S0.type = 'B'; });
    on('gon', () => { S0.on = true; }); on('goff', () => { S0.on = false; });
    on('next', () => { S0.no = S0.no % 40 + 1; });
  }
  draw();
})();
