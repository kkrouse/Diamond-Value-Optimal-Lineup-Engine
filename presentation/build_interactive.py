#!/usr/bin/env python3
"""Build a single self-contained interactive HTML page: browse the optimal
lineup for any year 1976-2026. Embeds lineups_by_year.json inline so the file
works offline with no server."""
import json, pathlib

here = pathlib.Path(__file__).parent
data = json.loads((here / "lineups_by_year.json").read_text())
years = sorted(int(y) for y in data)
ymin, ymax = years[0], years[-1]

HTML = r"""<!DOCTYPE html>
<html lang="en"><head><meta charset="UTF-8">
<meta name="viewport" content="width=device-width, initial-scale=1.0">
<title>Diamond Value — Browse Lineups</title>
<style>
  :root{--navy:#142a3d;--navy2:#1d3a52;--ink:#1a2631;--gray:#5c6b7a;
    --brick:#b03a2e;--brickl:#c96a5e;--paper:#fbfcfd;--hair:#e3e8ee;
    --ice:#ecf1f6;--mist:#9cb2c6;--green:#2e7d5b;}
  *{box-sizing:border-box;}
  body{margin:0;background:var(--paper);color:var(--ink);
    font-family:-apple-system,"Segoe UI",Calibri,sans-serif;}
  .top{background:var(--navy);color:var(--ice);padding:26px 28px 22px;}
  .top .eyebrow{color:var(--brickl);font-weight:700;font-size:12px;
    letter-spacing:3px;text-transform:uppercase;}
  .top h1{font-family:Georgia,serif;font-size:32px;margin:6px 0 2px;}
  .top p{color:var(--mist);margin:0;font-size:15px;}
  .wrap{max-width:840px;margin:0 auto;padding:28px;}
  .controls{display:flex;align-items:center;gap:18px;flex-wrap:wrap;
    background:#fff;border:1px solid var(--hair);border-radius:10px;
    padding:18px 20px;margin-bottom:22px;}
  .yearbig{font-family:Georgia,serif;font-size:46px;font-weight:700;
    color:var(--brick);min-width:120px;}
  .sliderbox{flex:1;min-width:240px;}
  input[type=range]{width:100%;accent-color:var(--navy);}
  .rangelbl{display:flex;justify-content:space-between;color:var(--gray);
    font-size:12px;margin-top:4px;}
  .nav button{background:var(--navy);color:#fff;border:none;border-radius:8px;
    width:42px;height:42px;font-size:20px;cursor:pointer;}
  .nav button:hover{background:var(--navy2);}
  .nav button:disabled{opacity:.3;cursor:default;}
  .meta{color:var(--gray);font-size:13px;margin:0 0 10px 2px;}
  table{width:100%;border-collapse:collapse;background:#fff;
    border:1px solid var(--hair);border-radius:10px;overflow:hidden;}
  th{background:#0f2236;color:#cfe3fb;font-size:11px;letter-spacing:1px;
    text-transform:uppercase;padding:11px 14px;text-align:left;}
  th.r,td.r{text-align:right;}
  td{padding:10px 14px;border-top:1px solid #eef1f5;font-size:15px;}
  tr:hover td{background:#f7fafc;}
  .ord{font-family:Georgia,serif;font-weight:700;color:var(--brick);
    font-size:18px;width:40px;}
  .pos{display:inline-block;min-width:30px;text-align:center;background:#eaf1f7;
    color:var(--navy);font-weight:700;font-size:12px;padding:2px 8px;
    border-radius:5px;}
  .nm{font-weight:600;}
  .num{font-variant-numeric:tabular-nums;color:var(--ink);}
  footer{color:var(--gray);font-size:12px;text-align:center;margin:26px 0 50px;}
  .badge{display:inline-block;background:var(--green);color:#fff;font-size:11px;
    font-weight:700;padding:2px 9px;border-radius:5px;margin-left:8px;
    vertical-align:middle;letter-spacing:.5px;}
</style></head>
<body>
<div class="top">
  <div class="eyebrow">Diamond Value · Optimal Lineup Engine</div>
  <h1>Browse the Best Lineup, Any Year</h1>
  <p>The optimal nine for each season from __YMIN__ to __YMAX__, in batting order.</p>
</div>
<div class="wrap">
  <div class="controls">
    <div class="yearbig" id="yearbig">2026</div>
    <div class="sliderbox">
      <input type="range" id="slider" min="__YMIN__" max="__YMAX__" value="__YMAX__">
      <div class="rangelbl"><span>__YMIN__</span><span>__YMAX__</span></div>
    </div>
    <div class="nav">
      <button id="prev">&#8249;</button>
      <button id="next">&#8250;</button>
    </div>
  </div>
  <p class="meta" id="meta"></p>
  <table>
    <thead><tr><th>#</th><th>Pos</th><th>Player</th>
      <th class="r">wOBA</th><th class="r">wRC+</th></tr></thead>
    <tbody id="rows"></tbody>
  </table>
  <footer>Stats are season-representative (latest in-season snapshot) and
  park-adjusted. 2026 is the live current-season lineup.</footer>
</div>
<script>
const DATA = __DATA__;
const YMIN = __YMIN__, YMAX = __YMAX__;
const slider = document.getElementById('slider');
const yearbig = document.getElementById('yearbig');
const rows = document.getElementById('rows');
const meta = document.getElementById('meta');
const prev = document.getElementById('prev'), next = document.getElementById('next');

function render(y){
  yearbig.textContent = y;
  slider.value = y;
  const live = (y == YMAX);
  meta.innerHTML = "Optimal lineup for " + y +
    (live ? '<span class="badge">LIVE 2026</span>' : '');
  const lu = DATA[y] || [];
  rows.innerHTML = lu.map(p =>
    `<tr><td class="ord">${p.ord}</td>`+
    `<td><span class="pos">${p.pos}</span></td>`+
    `<td class="nm">${p.name}</td>`+
    `<td class="r num">${p.woba}</td>`+
    `<td class="r num">${p.wrc}</td></tr>`).join('');
  prev.disabled = (y <= YMIN);
  next.disabled = (y >= YMAX);
}
slider.addEventListener('input', e => render(+e.target.value));
prev.addEventListener('click', () => render(Math.max(YMIN, +slider.value - 1)));
next.addEventListener('click', () => render(Math.min(YMAX, +slider.value + 1)));
document.addEventListener('keydown', e => {
  if(e.key==='ArrowLeft')  render(Math.max(YMIN, +slider.value - 1));
  if(e.key==='ArrowRight') render(Math.min(YMAX, +slider.value + 1));
});
render(YMAX);
</script>
</body></html>"""

html = (HTML
        .replace("__DATA__", json.dumps(data, separators=(",", ":")))
        .replace("__YMIN__", str(ymin))
        .replace("__YMAX__", str(ymax)))
(here / "browse_lineups.html").write_text(html)
print(f"Wrote browse_lineups.html  ({len(html)//1024} KB, {ymin}-{ymax})")
