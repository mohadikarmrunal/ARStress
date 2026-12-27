/* Headset practice page (guidance.html, built from index.html by make_lab.py).
   Shows one board with its tracking strips, at the same real size as in the study, but WITHOUT guidance on the screen.
   Wearing the HoloLens with the app running, the guidance appears on the board, so people can get used to it.
   Add ?onscreen to the address to draw the guidance on the screen instead (for briefing without a headset). */
(function () {
  const onscreen = new URLSearchParams(location.search).has('onscreen');
  const S0 = { type: 'A', no: 1 };
  const st = document.createElement('style');
  st.textContent = `
    .gp{max-width:1100px;margin:0 auto;padding:14px 18px}
    .gp h1{margin:0 0 4px;font-size:1.4rem}
    .gp .lead{color:#555;margin:0 0 10px}
    .gp .bar{display:flex;gap:8px;flex-wrap:wrap;align-items:center;justify-content:center;margin:8px 0 12px}
    .gp .bar button{padding:8px 14px;border-radius:8px;border:1px solid #c9ccd1;background:#fff;cursor:pointer;font:inherit}
    .gp .bar button.on{background:#1f5f8b;color:#fff;border-color:#1f5f8b}
    .gp .note{margin-top:12px;color:#555;font-size:.92rem;text-align:center}`;
  document.head.appendChild(st);

  function draw() {
    const fam = makeFamily(S0.type, SEEDS[S0.type]);
    const board = boardSVG(fam, makeBoard(fam, S0.no), { overlay: onscreen, holo: true, boardNo: S0.no });
    const btn = (id, label, on) => `<button id="${id}" class="${on ? 'on' : ''}">${label}</button>`;
    show(`<div class="gp">
      <h1>Practise with the AR guidance</h1>
      <p class="lead">${onscreen
        ? 'The light blue marks show the guidance as the HoloLens draws it. Here it is on the screen, for a briefing without a headset.'
        : 'Put on the HoloLens and start the app. Look at the board from about arm’s length: the guidance appears on it in light blue. The small dot at the edge of your view turns green when the board is recognised by its black frame.'}</p>
      <div class="bar">
        ${btn('tA', 'Board type A', S0.type === 'A')}${btn('tB', 'Board type B', S0.type === 'B')}${btn('tP', 'Practice board', S0.type === 'P')}
        <button id="next">Another board</button>
      </div>
      <div class="boardwrap">${board}</div>
      <p class="note">Numbered areas split the board into six parts. Outlines show where each part should be (an empty outline: a part is missing).
        Arrows show which way capacitors, diodes and chips should face. Colour bands show each resistor's correct colours.
        Burn marks and solder blobs are not marked; look for those yourself.</p>
    </div>`);
    const on = (id, f) => document.getElementById(id).addEventListener('click', () => { f(); draw(); });
    on('tA', () => { S0.type = 'A'; }); on('tB', () => { S0.type = 'B'; }); on('tP', () => { S0.type = 'P'; });
    on('next', () => { S0.no = S0.no % 40 + 1; });
  }
  draw();
})();
