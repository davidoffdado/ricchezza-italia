/* Menu, formati e grafico a linee: usati da tutte le pagine */
const $ = (s, r = document) => r.querySelector(s), I = window.ITALIA;
const mig = n => { const [a, d] = String(n).split('.'); return a.replace(/\B(?=(\d{3})+(?!\d))/g, '.') + (d ? ',' + d : ''); };
const euro = v => v == null ? '-' : mig(Math.round(v)) + '\u00a0€';
const arr = v => { const p = Math.pow(10, Math.max(Math.floor(Math.log10(Math.abs(v) || 1)) - 2, 0)); return Math.round(v / p) * p; };   // tre cifre significative
const euroT = v => v >= 999500 ? num(v / 1e6, v < 1e7 ? 2 : 1) + ' milioni di\u00a0€' : euro(arr(v));
const num = (v, d = 0) => v == null ? '-' : mig(v.toFixed(d)), perc = (v, d = 1) => v == null ? '-' : num(v, d).replace(/,0+$/, '') + '%';
// articolo giusto davanti a una percentuale: art('il','8%') = l'8%, art('nel','0,5%') = nello 0,5%. dentro: testo da mettere attorno al numero
const ART = { il: ["l'", 'lo '], nel: ["nell'", 'nello '], dal: ["dall'", 'dallo '], al: ["all'", 'allo '], del: ["dell'", 'dello '] };
const art = (a, p, t = x => x) => (/^(8|11(?!\d))/.test(p) ? ART[a][0] : /^0/.test(p) ? ART[a][1] : a + ' ') + t(p);
const milaE = v => num(v / 1000, v % 1000 ? 1 : 0) + ' mila', gr = p => `<b>${p}</b>`;
const breve = s => s.split('/')[0], ult = a => a[a.length - 1], esc = s => String(s).replace(/[&<>"]/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]));
const PAG = [['index.html', "l'Italia in breve"], ['territori.html', 'comuni, province, regioni'], ['chi.html', 'chi ha di più'], ['poverta.html', 'povertà'], ['tempo.html', 'nel tempo'], ['guida.html', 'guida: indici e limiti'], ['guida.html#dati', 'dati e fonti']];
(() => { const qui = location.pathname.split('/').pop() || 'index.html';
  $('.side').innerHTML = `<a class="side-nome" href="index.html">Ricchezza Italia</a><div class="side-chi">redditi, patrimoni e disuguaglianze</div><nav aria-label="Pagine">${PAG.map(([h, t]) => `<a href="${h}"${h === qui ? ' aria-current="page"' : ''}>${t}</a>`).join('')}</nav>`;
  $('main').insertAdjacentHTML('beforeend', `<footer>Un progetto di <a href="https://www.davidruffini.com">David Ruffini</a>. Elaborazioni su dati MEF, Istat, Banca d'Italia, BCE, Eurostat, World Inequality Database. Redditi: anno d'imposta ${I.anno}. Patrimoni: ${ult(I.bce.trim).replace(/(\d+)-Q(\d)/, (_, a, q) => q + '° trimestre ' + a)}. <a href="guida.html#limiti">Limiti</a>, <a href="https://github.com/davidoffdado/ricchezza-italia">codice</a>.</footer>`); })();
const reale = (v, anno) => v == null ? null : v * I.ipca[I.anno] / I.ipca[anno];

/* linee(el, {serie:[{nome, col, punti:[[x,y]], tratt}], fy, fx, min0, h}) : una sola scala, croce e riquadro al passaggio, tabella sotto */
function linee(el, o) {
  const W = Math.max(el.clientWidth, 280), H = o.h || 250, m = { t: 14, r: Math.min(130, W * .27), b: 24, l: 50 }, fy = o.fy, fx = o.fx || (x => x);
  const s = o.serie.map(k => ({ ...k, punti: k.punti.filter(p => p[1] != null) })).filter(k => k.punti.length);
  const xs = [...new Set(s.flatMap(k => k.punti.map(p => p[0])))].sort((a, b) => a - b), ys = s.flatMap(k => k.punti.map(p => p[1]));
  let a = o.min0 === false ? Math.min(...ys) : 0, b = Math.max(...ys); if (o.min0 === false) { const d = (b - a) || 1; a = Math.max(a - d * .25, 0); b += d * .15; }
  const g = (b - a) / 4, p10 = Math.pow(10, Math.floor(Math.log10(g))), passo = [1, 2, 2.5, 5, 10].map(k => k * p10).find(k => k >= g); a = Math.floor(a / passo + 1e-9) * passo; b = Math.ceil(b / passo - 1e-9) * passo;
  const X = x => m.l + (x - xs[0]) / (ult(xs) - xs[0] || 1) * (W - m.l - m.r), Y = y => H - m.b - (y - a) / (b - a) * (H - m.t - m.b);
  let h = ''; for (let y = a; y <= b + passo / 9; y += passo) h += `<line x1="${m.l}" x2="${W - m.r}" y1="${Y(y)}" y2="${Y(y)}" stroke="${y === 0 ? '#111' : '#e4e4e4'}"/><text x="${m.l - 6}" y="${Y(y) + 4}" text-anchor="end">${(o.fa || fy)(+y.toFixed(6))}</text>`;
  const nt = Math.max(2, Math.floor((W - m.l - m.r) / 70)), i0 = Math.floor(xs[0]), i1 = Math.floor(ult(xs)), st = [1, 2, 3, 5, 10, 20].find(k => (i1 - i0) / k <= nt);
  for (let x = Math.ceil(xs[0] / st) * st; x <= ult(xs); x += st) h += `<text x="${X(x)}" y="${H - 6}" text-anchor="middle">${x}</text>`;
  s.forEach(k => { h += `<path d="M${k.punti.map(p => X(p[0]).toFixed(1) + ',' + Y(p[1]).toFixed(1)).join('L')}" fill="none" stroke="${k.col}" stroke-width="2" stroke-linejoin="round"${k.tratt ? ' stroke-dasharray="5 4"' : ''}/>`; });
  const et = s.map(k => ({ n: k.nome, y: Y(ult(k.punti)[1]), y0: Y(ult(k.punti)[1]), x: X(ult(k.punti)[0]), c: k.col })).sort((p, q) => p.y - q.y);
  for (let i = 1; i < et.length; i++) if (et[i].y - et[i - 1].y < 15) et[i].y = et[i - 1].y + 15;
  const su = et.length ? Math.max(0, ult(et).y - (H - m.b + 2)) : 0; et.forEach(e => { e.y -= su; h += `<circle cx="${e.x}" cy="${e.y0}" r="4" fill="${e.c}" stroke="#fff" stroke-width="2"/><text class="et" x="${e.x + 9}" y="${e.y + 4}">${esc(e.n)}</text>`; });
  h += `<line class="cr" y1="${m.t}" y2="${H - m.b}" stroke="#111" stroke-width="1" visibility="hidden"/><g class="pt"></g>`;
  const righe = o.tab ? xs.filter(o.tab) : xs;
  el.innerHTML = `<svg viewBox="0 0 ${W} ${H}" role="img" aria-label="${esc(o.titolo || s.map(k => k.nome).join(', '))}">${h}</svg><div class="tip"></div><details><summary>Dati in tabella</summary><div class="scorri"><table><thead><tr><th>Anno</th>${s.map(k => `<th>${esc(k.nome)}</th>`).join('')}</tr></thead><tbody>${righe.map(x => `<tr><td>${fx(x)}</td>${s.map(k => { const p = k.punti.find(p => p[0] === x); return `<td>${p ? fy(p[1]) : ''}</td>`; }).join('')}</tr>`).reverse().join('')}</tbody></table></div></details>`;
  const svg = $('svg', el), tip = $('.tip', el), cr = $('.cr', el), pt = $('.pt', el);
  const via = () => { tip.style.display = 'none'; cr.setAttribute('visibility', 'hidden'); pt.innerHTML = ''; };
  svg.onpointermove = svg.onpointerdown = e => { const r = svg.getBoundingClientRect(), mx = (e.clientX - r.left) * W / r.width; const x = xs.reduce((p, c) => Math.abs(X(c) - mx) < Math.abs(X(p) - mx) ? c : p);
    const v = s.map(k => [k, k.punti.find(p => p[0] === x)]).filter(z => z[1]); cr.setAttribute('x1', X(x)); cr.setAttribute('x2', X(x)); cr.setAttribute('visibility', 'visible');
    pt.innerHTML = v.map(([k, p]) => `<circle cx="${X(x)}" cy="${Y(p[1])}" r="4.5" fill="${k.col}" stroke="#fff" stroke-width="2"/>`).join('');
    tip.innerHTML = `<b>${fx(x)}</b><br>` + v.sort((p, q) => q[1][1] - p[1][1]).map(([k, p]) => `<i style="background:${k.col}"></i>${esc(k.nome)}: ${fy(p[1])}`).join('<br>'); tip.style.display = 'block';
    const l = X(x) * r.width / W; tip.style.left = Math.max(0, l + 12 + tip.offsetWidth > r.width ? l - tip.offsetWidth - 12 : l + 12) + 'px'; tip.style.top = '8px'; };
  svg.onpointerleave = via;
}
const ridisegna = f => { f(); let w = innerWidth, t; addEventListener('resize', () => { if (innerWidth === w) return; w = innerWidth; clearTimeout(t); t = setTimeout(f, 150); }); };
const leggiEuro = s => { let t = String(s).replace(/[€\s]/g, ''); t = t.replace(/\.(?=\d{3}(\D|$))/g, '').replace(',', '.'); const v = parseFloat(t); return isFinite(v) ? v : null; };
/* barre orizzontali con il valore scritto accanto: voci [[nome, valore]], tutte con lo stesso massimo se dato */
function barre(el, voci, f, col = '#2a78d6', max) { const m = max || Math.max(...voci.map(v => v[1])); el.innerHTML = `<table class="barre"><tbody>${voci.map(([n, v]) => `<tr><td>${esc(n)}</td><td><span class="ba" style="width:${Math.max(72 * v / m, .5)}%;background:${col}"></span> ${f(v)}</td></tr>`).join('')}</tbody></table>`; }
