// Curling Model site: one page, hash routes.
//   #/                    upcoming games with pregame prices
//   #/price?a=ID&b=ID&g=GAME   pricing screen: pregame or live via an end-by-end linescore
//   #/ratings             team + player Elo
//   #/about               how it works
"use strict";

const E = window.CurlingEngine;
const app = document.getElementById("app");
let DATA = null;
let TEAM = {};        // team_id -> team
const SPREADS = [-3.5, -2.5, -1.5, 1.5, 2.5, 3.5];
const TOTALS = [6.5, 7.5, 8.5, 9.5, 10.5, 11.5, 12.5, 13.5];

const esc = (s) => String(s ?? "").replace(/[&<>"']/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));
const pct = (p) => (100 * p).toFixed(1) + "%";
const odds = (p) => E.fmtAmerican(p);
const fmtDate = (s) => new Date(s + "T12:00:00").toLocaleDateString(undefined, { weekday: "short", month: "short", day: "numeric" });
const signed = (x, d = 1) => (x > 0 ? "+" : "") + x.toFixed(d);

fetch("data/model.json?v=" + Date.now())
  .then((r) => r.json())
  .then((d) => {
    DATA = d;
    d.teams.forEach((t) => (TEAM[t.id] = t));
    document.getElementById("updated").textContent = d.updated;
    window.addEventListener("hashchange", route);
    route();
  })
  .catch((e) => { app.innerHTML = `<p>Couldn't load model data: ${esc(e)}</p>`; });

function route() {
  const [path, qs] = location.hash.replace(/^#/, "").split("?");
  const q = new URLSearchParams(qs || "");
  const tab = { "/price": "price", "/ratings": "ratings", "/about": "about" }[path] || "games";
  document.querySelectorAll(".nav-tab").forEach((a) => a.classList.toggle("active", a.dataset.tab === tab));
  window.scrollTo(0, 0);
  ({ games: viewGames, price: viewPrice, ratings: viewRatings, about: viewAbout })[tab](q);
}

// Rating for a side: game line-up if we have it, else the team's latest line-up
function sideRating(side) {
  if (side.lineup && side.lineup.length) return E.teamRating(side.lineup, DATA.players, DATA.model.init_rating);
  const t = TEAM[side.team_id];
  return t ? t.rating : DATA.model.init_rating;
}

// ---------------------------------------------------------------- Games
function viewGames() {
  const up = DATA.upcoming;
  if (!up.length) {
    app.innerHTML = `<h1>Upcoming games</h1>
      <p class="hint">No upcoming Grand Slam games with confirmed line-ups right now. Use
      <a href="#/price">Price a game</a> to price any matchup.</p>`;
    return;
  }
  const byDay = {};
  up.forEach((g) => (byDay[g.date] = byDay[g.date] || []).push(g));
  let html = `<h1>Upcoming games</h1>
    <p class="hint">Pregame fair prices with hammer not yet decided (50/50). Click a game for spreads, totals,
    hammer-known prices and live pricing by end.</p>`;
  for (const [day, games] of Object.entries(byDay)) {
    html += `<div class="day-label">${fmtDate(day)} <span class="muted">${esc(games[0].event)}</span></div><div class="game-strip">`;
    for (const g of games) {
      const ra = sideRating(g.a), rb = sideRating(g.b);
      const hammer = g.hammer_a === true ? "a" : g.hammer_a === false ? "b" : null;
      const pr = E.priceGame(DATA, { a: ra, b: rb }, { end: 1, a: 0, b: 0, hammer });
      const fav = pr.pA >= 0.5 ? "a" : "b";
      const status = g.status === "In Progress" ? `<span class="live-dot"></span>In progress` :
        `${esc(g.draw)}${g.time ? " · " + esc(g.time) : ""}${g.sheet ? " · Sheet " + esc(g.sheet) : ""}`;
      html += `<a class="game-card" href="#/price?g=${g.id}">
        <div class="game-status">${status} <span class="pool-tag">${g.pool === "women" ? "W" : "M"}</span></div>
        ${gameRow(g.a.name, ra, pr.pA, fav === "a")}
        ${gameRow(g.b.name, rb, 1 - pr.pA, fav === "b")}
        <div class="game-foot"><span>Spread ${esc(fav === "a" ? g.a.name : g.b.name)} −1.5:
          <b>${odds(fav === "a" ? pr.spread(-1.5) : 1 - pr.spread(1.5))}</b></span>
          <span>Exp. total <b>${pr.expTotal.toFixed(1)}</b></span></div>
      </a>`;
    }
    html += `</div>`;
  }
  app.innerHTML = html;
}

function gameRow(name, rating, p, fav) {
  return `<div class="game-team ${fav ? "fav" : ""}">
    <div class="game-team-name"><span class="full">${esc(name)}</span><span class="muted">${rating.toFixed(0)}</span></div>
    <div class="ml"><span class="ml-p">${pct(p)}</span><span class="ml-o">${odds(p)}</span></div>
  </div>`;
}

// ---------------------------------------------------------------- Price
// State lives in the URL so a priced game can be shared/bookmarked.
function viewPrice(q) {
  let A, B, gameMeta = null;
  if (q.get("g")) {
    const g = DATA.upcoming.find((x) => String(x.id) === q.get("g"));
    if (g) { A = g.a; B = g.b; gameMeta = g; }
  }
  if (!A) {
    const ta = TEAM[q.get("a")], tb = TEAM[q.get("b")];
    A = ta ? { team_id: ta.id, name: ta.name, lineup: ta.lineup } : null;
    B = tb ? { team_id: tb.id, name: tb.name, lineup: tb.lineup } : null;
  }
  const pool = (A && TEAM[A.team_id]?.pool) || q.get("pool") || "men";
  const teams = DATA.teams.filter((t) => t.pool === pool && recent(t)).sort((x, y) => x.name.localeCompare(y.name));
  const opt = (sel) => `<option value="">Choose team…</option>` +
    teams.map((t) => `<option value="${t.id}" ${sel && sel.team_id === t.id ? "selected" : ""}>${esc(t.name)} (${t.rating.toFixed(0)})</option>`).join("");

  // linescore: ends[i] = [ptsA, ptsB] or null (not played yet)
  const ls = (q.get("ls") || "").split(",").filter(Boolean).map((s) => s.split("-").map(Number));
  const h1 = q.get("h") || (gameMeta && gameMeta.hammer_a != null ? (gameMeta.hammer_a ? "a" : "b") : "");

  app.innerHTML = `
    <h1>Price a game</h1>
    <p class="hint">Pick two teams (or open a game from <a href="#/">Games</a>). Set who has hammer in the 1st end if
    known, then fill in the linescore end by end as the game is played: prices update to the state after the last completed end.</p>
    <div class="price-form">
      <div class="pill-group" id="pool">
        <button class="pill ${pool === "men" ? "active" : ""}" data-pool="men">Men</button>
        <button class="pill ${pool === "women" ? "active" : ""}" data-pool="women">Women</button>
      </div>
      <select id="ta" class="filter-input">${opt(A)}</select>
      <span class="vs">vs</span>
      <select id="tb" class="filter-input">${opt(B)}</select>
    </div>
    <div id="pricing"></div>`;

  app.querySelectorAll("#pool .pill").forEach((b) => b.addEventListener("click", () => { location.hash = `#/price?pool=${b.dataset.pool}`; }));
  const sel = () => {
    const a = app.querySelector("#ta").value, b = app.querySelector("#tb").value;
    if (a && b) location.hash = `#/price?a=${a}&b=${b}`;
  };
  app.querySelector("#ta").addEventListener("change", sel);
  app.querySelector("#tb").addEventListener("change", sel);

  if (A && B) renderPricing(A, B, ls, h1, gameMeta);
}

// Active = played in the current season (seasons start Sept 1), or within the last 120 days
function recent(t) {
  const now = new Date(DATA.data_through + "T12:00:00");
  const seasonStart = new Date(now.getMonth() >= 8 ? now.getFullYear() : now.getFullYear() - 1, 8, 1);
  const last = new Date(t.last_game + "T12:00:00");
  return last >= seasonStart || (now - last) / 864e5 < 120;
}

function renderPricing(A, B, ls, h1, gameMeta) {
  const box = app.querySelector("#pricing");
  const ra = sideRating(A), rb = sideRating(B);
  const N = DATA.model.ends_total;

  // Walk the linescore to the current state
  let sa = 0, sb = 0, h = h1 || null, played = 0;
  for (const e of ls) {
    if (!e || e.length !== 2 || e.some(Number.isNaN)) break;
    sa += e[0]; sb += e[1]; played++;
    if (h) { if (e[0] > 0) h = "b"; else if (e[1] > 0) h = "a"; }
  }
  const nextEnd = played + 1;
  const tiedAfterReg = played >= N && sa === sb;
  const over = played >= N ? !tiedAfterReg : false;

  const lsCells = (side) => {
    let row = "";
    for (let i = 0; i < N + 1; i++) {
      const v = ls[i] ? ls[i][side] : "";
      const disabled = i > played || (i === N && !(played >= N && tiedAfterReg) && !ls[N]);
      row += `<td><input class="ls-in" inputmode="numeric" data-end="${i}" data-side="${side}" value="${v ?? ""}" ${disabled && i !== played ? "disabled" : ""}></td>`;
    }
    return row;
  };

  const hdr = Array.from({ length: N }, (_, i) => `<th>${i + 1}</th>`).join("") + `<th>EE</th>`;
  let html = `
    <div class="matchup">
      ${lineupCard(A, ra)}
      <div class="matchup-mid">
        <div class="hammer-pick"><div class="picker-label">1st-end hammer</div>
          <div class="pill-group" id="hammer">
            <button class="pill ${h1 === "a" ? "active" : ""}" data-h="a">${esc(A.name)}</button>
            <button class="pill ${!h1 ? "active" : ""}" data-h="">Unknown</button>
            <button class="pill ${h1 === "b" ? "active" : ""}" data-h="b">${esc(B.name)}</button>
          </div></div>
      </div>
      ${lineupCard(B, rb)}
    </div>
    <div class="table-wrap ls-wrap"><table class="stat-table linescore">
      <thead><tr><th>Team</th>${hdr}<th>Total</th></tr></thead>
      <tbody>
        <tr><td>${hammerDot(h1 === "a")}${esc(A.name)}</td>${lsCells(0)}<td class="tot">${sa}</td></tr>
        <tr><td>${hammerDot(h1 === "b")}${esc(B.name)}</td>${lsCells(1)}<td class="tot">${sb}</td></tr>
      </tbody></table></div>
    <div class="ls-actions"><button class="pill" id="undo">Undo last end</button><button class="pill" id="clear">Clear</button>
      <span class="muted">Enter both teams' points for the next end (0 and 0 = blank). Press Enter or Tab to move on.</span></div>`;

  if (over) {
    html += `<div class="state-banner">Final: ${esc(A.name)} ${sa} – ${sb} ${esc(B.name)}</div>`;
    box.innerHTML = html;
  } else {
    const state = { end: nextEnd, a: sa, b: sb, hammer: h };
    const stateDesc = played === 0 ? "Pregame" :
      `After ${played} end${played > 1 ? "s" : ""} · ${esc(A.name)} ${sa}–${sb} ${esc(B.name)} · ` +
      (h ? `${esc(h === "a" ? A.name : B.name)} has hammer` : "hammer unknown");
    const pr = E.priceGame(DATA, { a: ra, b: rb }, state);
    const pre = played > 0 ? E.priceGame(DATA, { a: ra, b: rb }, { end: 1, a: 0, b: 0, hammer: h1 || null }) : null;
    html += `<div class="state-banner">${stateDesc}${played === 0 && !h ? " · hammer TBD (50/50 blend)" : ""}</div>`;
    html += priceTables(A, B, pr, pre);
    box.innerHTML = html;
  }

  // --- events
  const setHash = (newLs, newH) => {
    const p = new URLSearchParams();
    if (gameMeta) p.set("g", gameMeta.id); else { p.set("a", A.team_id); p.set("b", B.team_id); }
    if (newH) p.set("h", newH);
    if (newLs.length) p.set("ls", newLs.map((e) => e.join("-")).join(","));
    history.replaceState(null, "", "#/price?" + p.toString());
    renderPricing(A, B, newLs, newH, gameMeta);
    const next = box.querySelector(`.ls-in[data-end="${newLs.length}"][data-side="0"]`);
    if (next && !next.disabled) next.focus();
  };
  box.querySelectorAll("#hammer .pill").forEach((b) => b.addEventListener("click", () => setHash(ls.slice(0, played), b.dataset.h)));
  box.querySelector("#undo").addEventListener("click", () => setHash(ls.slice(0, Math.max(0, played - 1)), h1));
  box.querySelector("#clear").addEventListener("click", () => setHash([], h1));

  const commit = () => {
    const a = box.querySelector(`.ls-in[data-end="${played}"][data-side="0"]`);
    const b = box.querySelector(`.ls-in[data-end="${played}"][data-side="1"]`);
    if (!a || !b) return;
    const va = a.value.trim(), vb = b.value.trim();
    if (va === "" || vb === "") return;
    const x = parseInt(va, 10), y = parseInt(vb, 10);
    if (Number.isNaN(x) || Number.isNaN(y) || x < 0 || y < 0 || x > 8 || y > 8 || (x > 0 && y > 0)) {
      a.classList.add("bad"); b.classList.add("bad"); return;  // only one team can score in an end
    }
    setHash([...ls.slice(0, played), [x, y]], h1);
  };
  box.querySelectorAll(`.ls-in[data-end="${played}"]`).forEach((inp) => {
    inp.addEventListener("keydown", (ev) => {
      if (ev.key === "Enter") { ev.preventDefault(); if (inp.dataset.side === "0") box.querySelector(`.ls-in[data-end="${played}"][data-side="1"]`).focus(); else commit(); }
    });
    inp.addEventListener("change", commit);
  });
}

const hammerDot = (on) => `<span class="hdot ${on ? "on" : ""}" title="${on ? "Hammer in the 1st end" : ""}"></span>`;

function lineupCard(side, rating) {
  const pos = { SKIP: 0, FOURTH: 1, THIRD: 2, SECOND: 3, LEAD: 4 };
  const ps = (side.lineup || []).map((id) => ({ id, ...(DATA.players[String(id)] || { name: "Unknown", rating: DATA.model.init_rating, position: "" }) }))
    .sort((x, y) => (pos[x.position] ?? 9) - (pos[y.position] ?? 9));
  return `<div class="to-card lineup-card">
    <div class="to-card-head"><span class="to-label">${esc(side.name)}</span><span class="rating-big">${rating.toFixed(0)}</span></div>
    <table class="mini"><tbody>${ps.map((p) =>
      `<tr><td class="name">${esc(p.name)}</td><td class="muted">${esc((p.position || "").toLowerCase())}</td><td class="num">${p.rating.toFixed(0)}</td></tr>`).join("")}
    </tbody></table></div>`;
}

function priceTables(A, B, pr, pre) {
  const mlRow = (name, p, p0) => `<tr><td class="name">${esc(name)}</td><td class="num">${pct(p)}</td><td class="num odds">${odds(p)}</td>
    ${pre ? `<td class="num muted">${pct(p0)}</td>` : ""}</tr>`;
  const ml = `<div class="to-card"><div class="to-card-head"><span class="to-label">Moneyline</span></div>
    <table class="mini"><thead><tr><th></th><th class="num">Prob</th><th class="num">American</th>${pre ? `<th class="num">Pregame</th>` : ""}</tr></thead><tbody>
    ${mlRow(A.name, pr.pA, pre && pre.pA)}${mlRow(B.name, 1 - pr.pA, pre && 1 - pre.pA)}</tbody></table>
    <div class="exp">Expected margin <b>${esc(A.name)} ${signed(pr.expMargin, 2)}</b> · Expected total <b>${pr.expTotal.toFixed(2)}</b></div></div>`;

  const spRows = SPREADS.map((s) => {
    const pa = pr.spread(s), pb = 1 - pr.spread(s);   // B's line is the mirror: B +s covers when A doesn't cover -... -> B at -s
    return `<tr><td class="num">${signed(s)}</td><td class="num">${pct(pa)}</td><td class="num odds">${odds(pa)}</td>
      <td class="num sep">${signed(-s)}</td><td class="num">${pct(pb)}</td><td class="num odds">${odds(pb)}</td></tr>`;
  }).join("");
  const sp = `<div class="to-card"><div class="to-card-head"><span class="to-label">Spread</span></div>
    <table class="mini"><thead><tr><th class="num" colspan="3">${esc(A.name)}</th><th class="num sep" colspan="3">${esc(B.name)}</th></tr>
    <tr><th class="num">Line</th><th class="num">Prob</th><th class="num">American</th><th class="num sep">Line</th><th class="num">Prob</th><th class="num">American</th></tr></thead>
    <tbody>${spRows}</tbody></table></div>`;

  const lo = Math.floor(pr.expTotal) - 3.5, totals = Array.from({ length: 8 }, (_, i) => lo + i).filter((t) => t > 0);
  const toRows = (totals.length ? totals : TOTALS).map((t) => {
    const o = pr.over(t);
    return `<tr><td class="num">${t.toFixed(1)}</td><td class="num">${pct(o)}</td><td class="num odds">${odds(o)}</td>
      <td class="num sep">${pct(1 - o)}</td><td class="num odds">${odds(1 - o)}</td></tr>`;
  }).join("");
  const to = `<div class="to-card"><div class="to-card-head"><span class="to-label">Total points</span></div>
    <table class="mini"><thead><tr><th class="num">Line</th><th class="num">Over</th><th class="num">American</th><th class="num sep">Under</th><th class="num">American</th></tr></thead>
    <tbody>${toRows}</tbody></table></div>`;

  return `<div class="card-grid price-grid">${ml}${sp}${to}</div>${marginChart(A, B, pr)}`;
}

// Final margin distribution as a simple bar chart (A's margin)
function marginChart(A, B, pr) {
  const ms = Object.keys(pr.marginP).map(Number).filter((m) => pr.marginP[m] > 0.002).sort((x, y) => x - y);
  if (!ms.length) return "";
  const mx = Math.max(...ms.map((m) => pr.marginP[m]));
  const bars = ms.map((m) => `<div class="mbar-col" title="${esc(m > 0 ? A.name + " by " + m : B.name + " by " + -m)}: ${pct(pr.marginP[m])}">
      <div class="mbar ${m > 0 ? "a" : "b"}" style="height:${(100 * pr.marginP[m] / mx).toFixed(1)}%"></div>
      <div class="mbar-lbl">${m > 0 ? "+" + m : m}</div></div>`).join("");
  return `<div class="to-card"><div class="to-card-head"><span class="to-label">Final margin</span>
    <span class="to-sub">${esc(A.name)} (+) vs ${esc(B.name)} (−)</span></div><div class="mchart">${bars}</div></div>`;
}

// ---------------------------------------------------------------- Ratings
function viewRatings(q) {
  const pool = q.get("pool") || "men";
  const teams = DATA.teams.filter((t) => t.pool === pool && recent(t)).sort((x, y) => y.rating - x.rating);
  const rows = teams.map((t, i) => `<tr>
    <td class="num">${i + 1}</td>
    <td><a href="#/price?a=${t.id}">${esc(t.name)}</a></td>
    <td class="num" data-v="${t.rating}"><b>${t.rating.toFixed(0)}</b></td>
    <td class="num" data-v="${t.w / Math.max(1, t.w + t.l)}">${t.w}–${t.l}</td>
    <td class="lineup-cell">${t.lineup.map((id) => esc((DATA.players[id] || {}).name || "")).join(", ")}</td>
    <td class="num muted">${esc(t.last_game)}</td></tr>`).join("");
  app.innerHTML = `
    <h1>Ratings</h1>
    <p class="hint">Player-level Elo. A team's rating is the average of its latest four players, so line-up changes carry over.
    1500 = new player. Record is the last 365 days. Teams that have played this season.</p>
    <div class="filters"><div class="pill-group" id="pool">
      <button class="pill ${pool === "men" ? "active" : ""}" data-pool="men">Men</button>
      <button class="pill ${pool === "women" ? "active" : ""}" data-pool="women">Women</button></div>
      <input class="filter-input" id="filt" placeholder="Filter teams or players…"></div>
    <div class="table-wrap"><table class="stat-table sortable" id="rt">
      <thead><tr><th data-sort="num">#</th><th data-sort="str">Team</th><th data-sort="num">Rating</th><th data-sort="num">Record (1y)</th><th>Line-up</th><th data-sort="str">Last game</th></tr></thead>
      <tbody>${rows}</tbody></table></div>`;
  app.querySelectorAll("#pool .pill").forEach((b) => b.addEventListener("click", () => { location.hash = `#/ratings?pool=${b.dataset.pool}`; }));
  app.querySelector("#filt").addEventListener("input", (e) => {
    const s = e.target.value.toLowerCase();
    app.querySelectorAll("#rt tbody tr").forEach((r) => (r.hidden = s && !r.textContent.toLowerCase().includes(s)));
  });
  sortable(app.querySelector("#rt"));
}

function sortable(table) {
  table.querySelectorAll("th[data-sort]").forEach((th) => th.addEventListener("click", () => {
    const i = [...th.parentNode.children].indexOf(th), num = th.dataset.sort === "num";
    const desc = !th.classList.contains("sorted-desc");
    table.querySelectorAll("th").forEach((h) => h.classList.remove("sorted-asc", "sorted-desc"));
    th.classList.add(desc ? "sorted-desc" : "sorted-asc");
    const val = (r) => { const c = r.children[i]; return num ? parseFloat(c.dataset.v ?? c.textContent) : c.textContent.toLowerCase(); };
    const rows = [...table.tBodies[0].rows].sort((x, y) => { const a = val(x), b = val(y); const c = num ? a - b : a.localeCompare(b); return desc ? -c : c; });
    table.tBodies[0].append(...rows);
  }));
}

// ---------------------------------------------------------------- About
function viewAbout() {
  app.innerHTML = `<div class="prose">
  <h1>How it works</h1>
  <p class="hint">Fair (no-vig) prices for curling moneylines, spreads and totals, pregame and live by end. Built from game
  results only: no sportsbook lines go in. Data through <b>${esc(DATA.data_through)}</b> (${DATA.n_games.toLocaleString()} games).</p>

  <h2>1. Ratings</h2>
  <p>Every player has an Elo rating. A team's strength is the average of the four players in its line-up, so a substitute or a
  roster change moves the team rating automatically. After each game every player on a side gets the same update, scaled up for
  bigger margins of victory. The expected result accounts for who had hammer in the first end, so winning the coin toss isn't
  credited as skill. All games count the same: no extra weight for Slams, playoffs or finals.</p>

  <h2>2. Scoring an end</h2>
  <p>For any rating gap, a fitted model gives the chance of every end result from the hammer team's side: steal 3+, steal 2,
  steal 1, blank, score 1, 2, 3 or 4+. Ratings are fixed for the whole game.</p>

  <h2>3. Playing it out exactly</h2>
  <p>The game state is the end, both scores and who has hammer. Starting from the current state, the model pushes the
  probability of every state forward one end at a time: a team that scores gives up hammer, a blank keeps it, and tied games go to
  extra ends. No random simulation: the final-score distribution is exact, and computing it takes milliseconds in your browser.</p>

  <h2>4. Concessions are priced in</h2>
  <p>About half of games end in a handshake. Before each end, the trailing team may concede (more likely the bigger the deficit
  and the fewer the ends left; less likely with hammer), and the game ends at the current score. So spreads and totals settle on
  the score at the handshake. Check your book's rules match.</p>

  <h2>5. Prices</h2>
  <p>Probabilities convert to fair American odds: favourite −100·p/(1−p), underdog +100·(1−p)/p. There's no margin: both sides add
  to 100%. Pregame prices before the coin toss / draw-to-the-button blend the two hammer cases 50/50.</p>

  <h2>Limits</h2>
  <ul>
    <li>Data: Grand Slam of Curling only, from October 2024 (8-end games). Olympics / Worlds / national championships aren't
      in the ratings yet.</li>
    <li>The end model uses the rating gap only, not the score or the end number. A stronger team scores more and gives up less,
      so pregame expected totals barely move between matchups (~10.9): totals are driven by the game state, not team styles.</li>
    <li>Ratings are new and untuned; teams with few games are uncertain.</li>
  </ul></div>`;
}
