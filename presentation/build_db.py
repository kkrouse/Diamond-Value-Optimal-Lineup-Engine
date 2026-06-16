#!/usr/bin/env python3
"""Build browse_db.html: a self-contained interactive baseball database with
four tabs — Browse by Year, All-Time Lineup, Player Search, Leaderboards.
Embeds db_data.json inline so the file works offline with no server.
Run:  python3 presentation/build_db.py   (after export_data.R)"""
import json, pathlib
here = pathlib.Path(__file__).parent
data = json.loads((here / "db_data.json").read_text())
years = sorted(int(y) for y in data["byYear"])
ymin, ymax = years[0], years[-1]

HTML = r"""<!DOCTYPE html><html lang="en"><head><meta charset="UTF-8">
<meta name="viewport" content="width=device-width, initial-scale=1.0">
<title>Diamond Value — Interactive Database</title>
<style>
:root{--navy:#142a3d;--navy2:#1d3a52;--ink:#1a2631;--gray:#5c6b7a;
  --brick:#b03a2e;--brickl:#c96a5e;--paper:#fbfcfd;--hair:#e3e8ee;
  --ice:#ecf1f6;--mist:#9cb2c6;--green:#2e7d5b;--gold:#c8993c;}
*{box-sizing:border-box;}
body{margin:0;background:var(--paper);color:var(--ink);
  font-family:-apple-system,"Segoe UI",Calibri,sans-serif;}
.top{background:var(--navy);color:var(--ice);padding:22px 28px 0;}
.top .eyebrow{color:var(--brickl);font-weight:700;font-size:12px;
  letter-spacing:3px;text-transform:uppercase;}
.top h1{font-family:Georgia,serif;font-size:30px;margin:6px 0 14px;}
.tabs{display:flex;gap:4px;}
.tab{background:none;border:none;color:var(--mist);font-size:14px;font-weight:600;
  padding:11px 18px;cursor:pointer;border-bottom:3px solid transparent;font-family:inherit;}
.tab:hover{color:var(--ice);}
.tab.active{color:#fff;border-bottom-color:var(--brick);}
.wrap{max-width:860px;margin:0 auto;padding:26px 28px 60px;}
.panel{display:none;} .panel.active{display:block;}
.controls{display:flex;align-items:center;gap:18px;flex-wrap:wrap;background:#fff;
  border:1px solid var(--hair);border-radius:10px;padding:16px 20px;margin-bottom:20px;}
.yearbig{font-family:Georgia,serif;font-size:44px;font-weight:700;color:var(--brick);min-width:115px;}
.sliderbox{flex:1;min-width:220px;}
input[type=range]{width:100%;accent-color:var(--navy);}
.rangelbl{display:flex;justify-content:space-between;color:var(--gray);font-size:12px;margin-top:4px;}
.nav button{background:var(--navy);color:#fff;border:none;border-radius:8px;
  width:40px;height:40px;font-size:19px;cursor:pointer;}
.nav button:hover{background:var(--navy2);} .nav button:disabled{opacity:.3;cursor:default;}
.meta{color:var(--gray);font-size:13px;margin:0 0 10px 2px;}
table{width:100%;border-collapse:collapse;background:#fff;border:1px solid var(--hair);
  border-radius:10px;overflow:hidden;}
th{background:#0f2236;color:#cfe3fb;font-size:11px;letter-spacing:1px;text-transform:uppercase;
  padding:10px 14px;text-align:left;cursor:default;}
th.r,td.r{text-align:right;} th.sortable{cursor:pointer;} th.sortable:hover{color:#fff;}
td{padding:9px 14px;border-top:1px solid #eef1f5;font-size:14.5px;}
tr:hover td{background:#f7fafc;}
.ord{font-family:Georgia,serif;font-weight:700;color:var(--brick);font-size:17px;width:38px;}
.pos{display:inline-block;min-width:30px;text-align:center;background:#eaf1f7;color:var(--navy);
  font-weight:700;font-size:12px;padding:2px 8px;border-radius:5px;}
.nm{font-weight:600;} .num{font-variant-numeric:tabular-nums;}
.search{width:100%;padding:13px 16px;font-size:16px;border:1px solid var(--hair);
  border-radius:10px;font-family:inherit;margin-bottom:6px;}
.hint{color:var(--gray);font-size:12.5px;margin:0 0 16px 2px;}
.badge{display:inline-block;background:var(--green);color:#fff;font-size:11px;font-weight:700;
  padding:2px 9px;border-radius:5px;margin-left:8px;letter-spacing:.5px;}
.crown{color:var(--gold);}
footer{color:var(--gray);font-size:12px;text-align:center;margin:30px 0 10px;}
.statcard{display:inline-block;background:#fff;border:1px solid var(--hair);border-radius:9px;
  padding:12px 18px;margin:0 10px 10px 0;}
.statcard .v{font-family:Georgia,serif;font-size:24px;font-weight:700;color:var(--navy);}
.statcard .l{font-size:11px;color:var(--gray);text-transform:uppercase;letter-spacing:1px;}
</style></head>
<body>
<div class="top">
  <div class="eyebrow">Diamond Value · Optimal Lineup Engine</div>
  <h1>Interactive Baseball Database</h1>
  <div class="tabs">
    <button class="tab active" data-p="year">Browse by Year</button>
    <button class="tab" data-p="alltime">All-Time Lineup</button>
    <button class="tab" data-p="search">Player Search</button>
    <button class="tab" data-p="leaders">Leaderboards</button>
  </div>
</div>
<div class="wrap">

  <!-- YEAR -->
  <div class="panel active" id="p-year">
    <div class="controls">
      <div class="yearbig" id="yearbig"></div>
      <div class="sliderbox">
        <input type="range" id="slider" min="__YMIN__" max="__YMAX__" value="__YMAX__">
        <div class="rangelbl"><span>__YMIN__</span><span>__YMAX__</span></div>
      </div>
      <div class="nav"><button id="prev">&#8249;</button><button id="next">&#8250;</button></div>
    </div>
    <p class="meta" id="ymeta"></p>
    <table><thead><tr><th>#</th><th>Pos</th><th>Player</th>
      <th class="r">wOBA</th><th class="r">wRC+</th></tr></thead>
      <tbody id="yrows"></tbody></table>
  </div>

  <!-- ALL-TIME -->
  <div class="panel" id="p-alltime">
    <p class="meta">The single best player at each position across 1976–2025,
      each at his peak season, in batting order. <span class="crown">★</span> offense-only.</p>
    <table><thead><tr><th>#</th><th>Pos</th><th>Player</th><th class="r">Peak</th>
      <th class="r">wOBA</th><th class="r">wRC+</th></tr></thead>
      <tbody id="atrows"></tbody></table>
  </div>

  <!-- SEARCH -->
  <div class="panel" id="p-search">
    <input class="search" id="q" placeholder="Type a player name… (e.g. Bonds, Trout, Griffey)">
    <p class="hint" id="shint"></p>
    <table><thead><tr><th>Player</th><th class="r">Days in Lineup</th><th class="r">Span</th>
      <th>Pos</th><th class="r">Peak wOBA</th><th class="r">Peak wRC+</th></tr></thead>
      <tbody id="srows"></tbody></table>
  </div>

  <!-- LEADERS -->
  <div class="panel" id="p-leaders">
    <p class="meta">Most days as the best player at their position, all-time
      (1976–2025). Click a column to sort.</p>
    <table><thead><tr><th>#</th><th>Player</th>
      <th class="r sortable" data-k="days">Days ▾</th>
      <th class="r">Span</th><th>Pos</th>
      <th class="r sortable" data-k="peak_wrc">Peak wRC+</th></tr></thead>
      <tbody id="lrows"></tbody></table>
  </div>

  <footer>Stats are season-representative and park-adjusted. 2026 is live.
    Offense-only model · Diamond Value</footer>
</div>
<script>
const DB = __DATA__;
const YMIN=__YMIN__, YMAX=__YMAX__;

/* tabs */
document.querySelectorAll('.tab').forEach(t=>t.addEventListener('click',()=>{
  document.querySelectorAll('.tab').forEach(x=>x.classList.remove('active'));
  document.querySelectorAll('.panel').forEach(x=>x.classList.remove('active'));
  t.classList.add('active');
  document.getElementById('p-'+t.dataset.p).classList.add('active');
}));

/* year browser */
const slider=document.getElementById('slider'), yearbig=document.getElementById('yearbig'),
  yrows=document.getElementById('yrows'), ymeta=document.getElementById('ymeta'),
  prev=document.getElementById('prev'), next=document.getElementById('next');
function renderYear(y){
  yearbig.textContent=y; slider.value=y;
  ymeta.innerHTML="Optimal lineup for "+y+(y==YMAX?'<span class="badge">LIVE</span>':'');
  const lu=DB.byYear[y]||[];
  yrows.innerHTML=lu.map(p=>`<tr><td class="ord">${p.ord}</td>
    <td><span class="pos">${p.pos}</span></td><td class="nm">${p.name}</td>
    <td class="r num">${p.woba}</td><td class="r num">${p.wrc}</td></tr>`).join('');
  prev.disabled=(y<=YMIN); next.disabled=(y>=YMAX);
}
slider.oninput=e=>renderYear(+e.target.value);
prev.onclick=()=>renderYear(Math.max(YMIN,+slider.value-1));
next.onclick=()=>renderYear(Math.min(YMAX,+slider.value+1));
document.addEventListener('keydown',e=>{
  if(!document.getElementById('p-year').classList.contains('active'))return;
  if(e.key==='ArrowLeft')renderYear(Math.max(YMIN,+slider.value-1));
  if(e.key==='ArrowRight')renderYear(Math.min(YMAX,+slider.value+1));
});
renderYear(YMAX);

/* all-time */
const at=DB.allTime||[];
document.getElementById('atrows').innerHTML=at.map(p=>`<tr><td class="ord">${p.ord}</td>
  <td><span class="pos">${p.pos}</span></td><td class="nm">${p.name}</td>
  <td class="r num">${p.season}</td><td class="r num">${p.woba}</td>
  <td class="r num">${p.wrc}</td></tr>`).join('');

/* search */
const q=document.getElementById('q'), srows=document.getElementById('srows'),
  shint=document.getElementById('shint'), players=DB.players;
function renderSearch(){
  const term=q.value.trim().toLowerCase();
  let hits = term ? players.filter(p=>p.player_name.toLowerCase().includes(term)) : players.slice(0,50);
  shint.textContent = term ? hits.length+" match"+(hits.length===1?"":"es")
    : "Showing the 50 most-featured players. Type to search all "+players.length+".";
  hits=hits.slice(0,200);
  srows.innerHTML=hits.map(p=>`<tr><td class="nm">${p.player_name}</td>
    <td class="r num">${p.days}</td><td class="r num">${p.first_yr}–${p.last_yr}</td>
    <td>${p.positions}</td><td class="r num">${p.peak_woba}</td>
    <td class="r num">${p.peak_wrc}</td></tr>`).join('');
}
q.addEventListener('input',renderSearch); renderSearch();

/* leaderboards */
let leaders=DB.leaders.slice(), lkey='days';
function renderLeaders(){
  leaders.sort((a,b)=>b[lkey]-a[lkey]);
  document.getElementById('lrows').innerHTML=leaders.map((p,i)=>`<tr>
    <td class="ord">${i+1}</td><td class="nm">${p.name}</td>
    <td class="r num">${p.days}</td><td class="r num">${p.span}</td>
    <td>${p.pos}</td><td class="r num">${p.peak_wrc}</td></tr>`).join('');
}
document.querySelectorAll('th.sortable').forEach(th=>th.addEventListener('click',()=>{
  lkey=th.dataset.k; renderLeaders();
}));
renderLeaders();
</script>
</body></html>"""

html = (HTML.replace("__DATA__", json.dumps(data, separators=(",",":")))
            .replace("__YMIN__", str(ymin)).replace("__YMAX__", str(ymax)))
(here / "browse_db.html").write_text(html)
print(f"Wrote browse_db.html  ({len(html)//1024} KB)")
