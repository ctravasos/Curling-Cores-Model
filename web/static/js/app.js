// Curling Model site: one page, hash routes.
//   #/                         tournaments: pick an event
//   #/event?id=EVENT           outrights + every game in the event
//   #/price?e=EVENT&g=GAME     price one game: pregame or live via an end-by-end linescore
//   #/price?f=team|mixed&a=ID&b=ID   price any matchup
//   #/ratings?pool=men|women|mixed   ratings
//   #/about                    how it works
"use strict";

const E = window.CurlingEngine;
const app = document.getElementById("app");
let DATA = null;
let TEAM = {};          // id -> team (4-player teams and mixed doubles pairs)
const SPREADS = [-3.5, -2.5, -1.5, 1.5, 2.5, 3.5];
const N_SIMS = 10000;
const POOLS = [["men", "Men"], ["women", "Women"], ["mixed", "Mixed doubles"]];

const esc = (s) => String(s ?? "").replace(/[&<>"']/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));
const pct = (p) => (100 * p).toFixed(1) + "%";
const odds = (p) => E.fmtAmerican(p);
// Outright probabilities come from 10k sims: below ~0.1% they're noise, so show a floor
const MIN_OUT = 0.001;
const pctOut = (p) => (p < MIN_OUT ? "<0.1%" : pct(p));
const oddsOut = (p) => (p < MIN_OUT ? "+50000" : odds(p));
const fmtDate = (s) => new Date(s + "T12:00:00").toLocaleDateString(undefined, { weekday: "short", month: "short", day: "numeric" });
const fmtRange = (a, b) => a === b ? fmtDate(a) : `${fmtDate(a)} – ${fmtDate(b)}`;
const signed = (x, d = 1) => (x > 0 ? "+" : "") + x.toFixed(d);
const modelFor = (key) => DATA.models[key === "mixed" ? "mixed" : "team"];
const poolOf = (ev) => ev.format_key === "mixed" ? "mixed" : /^women/i.test(ev.division) ? "women" : "men";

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
  const views = { "/event": ["events", viewEvent], "/price": ["price", viewPrice],
                  "/ratings": ["ratings", viewRatings], "/about": ["about", viewAbout] };
  const [tab, view] = views[path] || ["events", viewEvents];
  document.querySelectorAll(".nav-tab").forEach((a) => a.classList.toggle("active", a.dataset.tab === tab));
  window.scrollTo(0, 0);
  view(q);
}

// Rating for a side: game line-up if we have it, else the event/team rating
function sideRating(side, M, ev) {
  const key = M.blank_keeps === false ? "rating_md" : "rating";
  if (side.lineup && side.lineup.length) return E.teamRating(side.lineup, DATA.players, M.init_rating, key);
  const et = ev && ev.teams.find((t) => t.id === String(side.id));
  if (et) return et.rating;
  const t = TEAM[side.id];
  return t ? t.rating : M.init_rating;
}

const eventById = (id) => DATA.events.find((e) => e.id === id);
const hasLineup = (side) => side && side.lineup && side.lineup.length > 0;
// Outrights need a rating for every team: hold them back while over a quarter of
// the field has no confirmed or projected line-up.
const missingLineups = (ev) => ev.teams.filter((t) => !t.lineup || !t.lineup.length).length;
const outrightsReady = (ev) => missingLineups(ev) <= ev.teams.length / 4;

// ---------------------------------------------------------------- Tournaments list
function viewEvents() {
  const order = { live: 0, upcoming: 1, final: 2 };
  const evs = [...DATA.events].sort((a, b) => order[a.status] - order[b.status] ||
    (a.status === "final" ? b.start.localeCompare(a.start) : a.start.localeCompare(b.start)) ||
    a.division.localeCompare(b.division));
  const card = (e) => {
    const n = e.games.filter((g) => !g.done).length;
    const fav = favourite(e);
    return `<a class="event-card ${e.status}" href="#/event?id=${encodeURIComponent(e.id)}">
      <div class="event-top"><span class="status-tag ${e.status}">${{ live: "Live", upcoming: "Upcoming", final: "Final" }[e.status]}</span>
        <span class="pool-tag">${esc(e.division)}</span></div>
      <div class="event-name">${esc(e.name)}</div>
      <div class="muted">${fmtRange(e.start, e.end)} · ${e.teams.length} teams · ${e.status === "final" ? e.games.length + " games" : n + " games to play"}</div>
      ${fav ? `<div class="event-fav">${e.status === "final" ? "Winner" : "Favourite"}: <b>${esc(fav.name)}</b>${fav.p != null ? ` <span class="muted">${pctOut(fav.p)} · ${oddsOut(fav.p)}</span>` : ""}</div>`
        : e.status === "final" && !hasPlayoffs(e) ? `<div class="event-fav">Round robin only: playoff results aren't in the feed</div>`
        : !outrightsReady(e) ? `<div class="event-fav">Outrights once line-ups are published</div>` : ""}
    </a>`;
  };
  const sec = (title, list) => list.length ? `<h2>${title}</h2><div class="event-grid">${list.map(card).join("")}</div>` : "";
  app.innerHTML = `<h1>Tournaments</h1>
    <p class="hint">Pick a tournament for outright odds to win it and fair prices on every game: Grand Slam of Curling events
    and World Curling championships (men's, women's and mixed doubles). Every team is rated from its players.</p>
    ${sec("Live", evs.filter((e) => e.status === "live"))}
    ${sec("Upcoming", evs.filter((e) => e.status === "upcoming"))}
    ${sec("Recent", evs.filter((e) => e.status === "final"))}`;
}

// Favourite for the event card: champion if finished, else quick outright sim
const OUTRIGHT_CACHE = {};
function outrights(ev) {
  if (!OUTRIGHT_CACHE[ev.id]) {
    const M = modelFor(ev.format_key);
    const games = ev.games.filter((g) => !g.tbd).map((g) => ({ a: g.a.id, b: g.b.id, stage: g.code, winner: g.winner ?? null }));
    OUTRIGHT_CACHE[ev.id] = E.simulateTournament(M, { teams: ev.teams, games, format: ev.format, seeds: ev.seeds },
                                                 N_SIMS, E.mulberry32(12345));
  }
  return OUTRIGHT_CACHE[ev.id];
}
const hasPlayoffs = (ev) => ev.games.some((g) => ["qf", "sf", "f"].includes(g.code));
function champion(ev) {
  const f = ev.games.find((g) => g.code === "f" && g.done && g.winner);
  return f ? ev.teams.find((t) => t.id === f.winner) : null;
}
function favourite(ev) {
  if (ev.status === "final") { const c = champion(ev); return c ? { name: c.name, p: null } : null; }
  if (!outrightsReady(ev)) return null;
  const o = outrights(ev);
  const best = ev.teams.reduce((b, t) => (!b || o[t.id].win > o[b.id].win ? t : b), null);
  return best ? { name: best.name, p: o[best.id].win } : null;
}

// ---------------------------------------------------------------- Event page
function viewEvent(q) {
  const ev = eventById(q.get("id"));
  if (!ev) { app.innerHTML = `<p>Tournament not found. <a href="#/">All tournaments</a></p>`; return; }
  const M = modelFor(ev.format_key);
  const champ = ev.status === "final" ? champion(ev) : null;

  // ---- Outrights
  let outHtml;
  if (champ) {
    outHtml = `<div class="state-banner">Champion: ${esc(champ.name)}</div>`;
  } else if (ev.status === "final") {
    outHtml = `<div class="state-banner">Round robin complete. ${hasPlayoffs(ev) ? "" : "Playoff results aren't in the World Curling live feed for this event."}</div>`;
  } else if (!outrightsReady(ev)) {
    outHtml = `<div class="warn-banner">Outrights will appear once line-ups are known: ${missingLineups(ev)} of
      ${ev.teams.length} teams don't have a confirmed or projected line-up yet, and ratings are individual. World Curling
      usually publishes line-ups shortly before the event; the site picks them up automatically.</div>`;
  } else {
    const o = outrights(ev);
    const rec = standings(ev);
    const rows = [...ev.teams].sort((a, b) => o[b.id].win - o[a.id].win || b.rating - a.rating).map((t, i) => {
      const r = o[t.id], s = rec[t.id];
      return `<tr>
        <td class="num muted">${i + 1}</td>
        <td><a href="#/price?f=${ev.format_key}&a=${encodeURIComponent(t.id)}&e=${encodeURIComponent(ev.id)}">${esc(t.name)}</a>
          ${ev.teams.some((x) => x.group !== "all") ? `<span class="muted"> · Pool ${esc(t.group)}</span>` : ""}</td>
        <td class="num">${t.rating.toFixed(0)}</td>
        <td class="num">${s.w}–${s.l}</td>
        <td class="num win-col" data-v="${r.win}"><b>${pctOut(r.win)}</b></td>
        <td class="num odds" data-v="${r.win}">${oddsOut(r.win)}</td>
        <td class="num" data-v="${r.final}">${pctOut(r.final)}</td>
        <td class="num" data-v="${r.semi}">${pctOut(r.semi)}</td>
        <td class="num" data-v="${r.playoffs}">${pctOut(r.playoffs)}</td>
      </tr>`;
    }).join("");
    const f = ev.format;
    const nNo = ev.teams.filter((t) => !t.lineup || !t.lineup.length).length;
    const nProj = ev.teams.filter((t) => t.projected).length;
    const warn = nNo ? `<div class="warn-banner soft">${nNo} of ${ev.teams.length} teams have no line-up yet and are rated at a
      below-average default.</div>`
      : nProj ? `<div class="warn-banner soft">${nProj} of ${ev.teams.length} line-ups are projected, not yet confirmed for this event.</div>` : "";
    outHtml = warn + `<div class="to-card outright-card">
      <div class="to-card-head"><span class="to-label">Outrights: to win the ${esc(ev.division)} event</span>
        <span class="to-sub">${N_SIMS.toLocaleString()} simulations · top ${f.qualify} make the playoffs${f.byes ? `, top ${f.byes} bye to the semis` : ""}</span></div>
      <div class="table-wrap"><table class="stat-table sortable" id="ot">
        <thead><tr><th>#</th><th data-sort="str">Team</th><th data-sort="num">Rating</th><th data-sort="num">W–L</th>
          <th data-sort="num">Win</th><th data-sort="num">American</th><th data-sort="num">Final</th><th data-sort="num">Semis</th><th data-sort="num">Playoffs</th></tr></thead>
        <tbody>${rows}</tbody></table></div>
      <p class="hint notes">Round-robin games still to play are simulated with the model; finished results are locked in.
      Ties in the standings are broken at random (a stand-in for draw-shot challenge and head-to-head).</p></div>`;
  }

  // ---- Games by day
  const byDay = {};
  ev.games.forEach((g) => (byDay[g.date] = byDay[g.date] || []).push(g));
  let gamesHtml = "";
  for (const [day, games] of Object.entries(byDay).sort()) {
    gamesHtml += `<div class="day-label">${fmtDate(day)}</div><div class="game-strip">${games.map((g) => gameCard(ev, g, M)).join("")}</div>`;
  }

  app.innerHTML = `
    <div class="crumbs"><a href="#/">Tournaments</a> › ${esc(ev.name)}</div>
    <div class="page-header"><div><h1>${esc(ev.name)}</h1>
      <div class="sub">${esc(ev.division)} · ${fmtRange(ev.start, ev.end)} · ${ev.teams.length} teams</div></div>
      <span class="status-tag ${ev.status}">${{ live: "Live", upcoming: "Upcoming", final: "Final" }[ev.status]}</span></div>
    ${outHtml}
    <h2>Games</h2>
    <p class="hint">Pregame fair prices (hammer not yet decided = 50/50). Click a game for spreads, totals and live pricing by end.</p>
    ${gamesHtml}`;
  const ot = app.querySelector("#ot"); if (ot) sortable(ot);
}

function standings(ev) {
  const s = Object.fromEntries(ev.teams.map((t) => [t.id, { w: 0, l: 0 }]));
  ev.games.filter((g) => g.code === "rr" && g.done && g.winner).forEach((g) => {
    const loser = g.winner === g.a.id ? g.b.id : g.a.id;
    if (s[g.winner]) s[g.winner].w++; if (s[loser]) s[loser].l++;
  });
  return s;
}

const STAGE_LABEL = { qf: "Quarterfinal", sf: "Semifinal", f: "Final", tb: "Tiebreaker", bronze: "Bronze", po: "Playoff" };

function gameCard(ev, g, M) {
  const label = g.code === "rr" ? (g.draw || g.stage.replace(/^Round Robin /, "")) : (STAGE_LABEL[g.code] || g.stage);
  const meta = `${esc(label)}${g.time ? " · " + esc(g.time) : ""}${g.sheet ? " · Sheet " + esc(g.sheet) : ""}`;
  if (g.tbd) {
    return `<div class="game-card tbd"><div class="game-status">${meta}</div>
      <div class="game-team"><span class="full muted">${esc(g.a.name)}</span></div>
      <div class="game-team"><span class="full muted">${esc(g.b.name)}</span></div></div>`;
  }
  const ra = sideRating(g.a, M, ev), rb = sideRating(g.b, M, ev);
  const href = `#/price?e=${encodeURIComponent(ev.id)}&g=${encodeURIComponent(g.id)}`;
  if (g.done) {
    const [sa, sb] = g.score || [0, 0];
    return `<a class="game-card done" href="${href}"><div class="game-status">${meta} · <b>Final</b></div>
      ${resultRow(g.a.name, ra, sa, sa > sb)}${resultRow(g.b.name, rb, sb, sb > sa)}</a>`;
  }
  if (!hasLineup(g.a) || !hasLineup(g.b)) {
    return `<a class="game-card" href="${href}"><div class="game-status">${meta}</div>
      <div class="game-team"><span class="full">${esc(g.a.name)}</span><span class="muted ml">${hasLineup(g.a) ? ra.toFixed(0) : "line-up TBC"}</span></div>
      <div class="game-team"><span class="full">${esc(g.b.name)}</span><span class="muted ml">${hasLineup(g.b) ? rb.toFixed(0) : "line-up TBC"}</span></div>
      <div class="game-foot"><span>Priced once both line-ups are known</span></div></a>`;
  }
  const hammer = g.hammer_a === true ? "a" : g.hammer_a === false ? "b" : null;
  const pr = E.priceGame(M, { a: ra, b: rb }, { end: 1, a: 0, b: 0, hammer });
  const fav = pr.pA >= 0.5 ? "a" : "b";
  const status = /progress/i.test(g.status) ? `<span class="live-dot"></span>In progress · ${meta}` : meta;
  return `<a class="game-card" href="${href}">
    <div class="game-status">${status}</div>
    ${gameRow(g.a.name, ra, pr.pA, fav === "a")}
    ${gameRow(g.b.name, rb, 1 - pr.pA, fav === "b")}
    <div class="game-foot"><span>${esc(fav === "a" ? g.a.name : g.b.name)} −1.5:
      <b>${odds(fav === "a" ? pr.spread(-1.5) : 1 - pr.spread(1.5))}</b></span>
      <span>Exp. total <b>${pr.expTotal.toFixed(1)}</b></span></div>
  </a>`;
}

function gameRow(name, rating, p, fav) {
  return `<div class="game-team ${fav ? "fav" : ""}">
    <div class="game-team-name"><span class="full">${esc(name)}</span><span class="muted">${rating.toFixed(0)}</span></div>
    <div class="ml"><span class="ml-p">${pct(p)}</span><span class="ml-o">${odds(p)}</span></div>
  </div>`;
}
function resultRow(name, rating, score, won) {
  return `<div class="game-team ${won ? "won" : ""}">
    <div class="game-team-name"><span class="full">${esc(name)}</span><span class="muted">${rating.toFixed(0)}</span></div>
    <div class="score">${score}</div></div>`;
}

// ---------------------------------------------------------------- Price
// State lives in the URL so a priced game can be shared/bookmarked.
function viewPrice(q) {
  const ev = q.get("e") ? eventById(q.get("e")) : null;
  let fmt = q.get("f") || (ev ? ev.format_key : null);
  let A = null, B = null, game = null;
  if (ev && q.get("g")) {
    game = ev.games.find((g) => g.id === q.get("g"));
    if (game && !game.tbd) { A = game.a; B = game.b; fmt = ev.format_key; }
  }
  const pool = q.get("pool") || (ev ? poolOf(ev) : fmt === "mixed" ? "mixed" : (A && TEAM[A.id]?.pool) || "men");
  fmt = pool === "mixed" ? "mixed" : "team";
  const M = modelFor(fmt);
  if (!A) {
    const pick = (id) => { const t = TEAM[id]; return t ? { id: t.id, name: t.name, lineup: t.lineup || [] } : null; };
    A = pick(q.get("a")); B = pick(q.get("b"));
    if (q.get("custom")) {
      const ids = q.get("custom").split(",").filter((id) => DATA.players[id]);
      const sur = ids.map((id) => DATA.players[id].name.split(" ").slice(-1)[0]);
      A = { id: "custom", name: "Custom (" + sur.join(" / ") + ")", lineup: ids };
    }
  }
  const teams = DATA.teams.filter((t) => t.pool === pool && active(t)).sort((x, y) => x.name.localeCompare(y.name));
  const opt = (sel) => `<option value="">Choose team…</option>` +
    teams.map((t) => `<option value="${esc(t.id)}" ${sel && String(sel.id) === t.id ? "selected" : ""}>${esc(t.name)} (${t.rating.toFixed(0)})</option>`).join("");

  const ls = (q.get("ls") || "").split(",").filter(Boolean).map((s) => s.split("-").map(Number));
  const h1 = q.get("h") || (game && game.hammer_a != null ? (game.hammer_a ? "a" : "b") : "");

  app.innerHTML = `
    ${ev ? `<div class="crumbs"><a href="#/">Tournaments</a> › <a href="#/event?id=${encodeURIComponent(ev.id)}">${esc(ev.name)} · ${esc(ev.division)}</a></div>` : ""}
    <h1>Price a game</h1>
    <p class="hint">Pick two teams (or open a game from a tournament). Set who has hammer in the 1st end if known, then fill in the
    linescore end by end as the game is played: prices update to the state after the last completed end.</p>
    <div class="price-form">
      <div class="pill-group" id="pool">${POOLS.map(([k, l]) => `<button class="pill ${pool === k ? "active" : ""}" data-pool="${k}">${l}</button>`).join("")}</div>
      <select id="ta" class="filter-input">${opt(A)}</select>
      <span class="vs">vs</span>
      <select id="tb" class="filter-input">${opt(B)}</select>
    </div>
    <div id="pricing"></div>`;

  app.querySelectorAll("#pool .pill").forEach((b) => b.addEventListener("click", () => { location.hash = `#/price?pool=${b.dataset.pool}`; }));
  const sel = () => {
    const a = app.querySelector("#ta").value, b = app.querySelector("#tb").value;
    if (a && b) location.hash = `#/price?pool=${pool}&a=${encodeURIComponent(a)}&b=${encodeURIComponent(b)}`;
  };
  app.querySelector("#ta").addEventListener("change", sel);
  app.querySelector("#tb").addEventListener("change", sel);

  if (A && B) renderPricing({ A, B, ls, h1, ev, game, pool, M });
}

// Active = played in the current season (seasons start Sept 1), or within the last 120 days
function active(t) {
  const now = new Date(DATA.updated.slice(0, 10) + "T12:00:00");
  const seasonStart = new Date(now.getMonth() >= 8 ? now.getFullYear() : now.getFullYear() - 1, 8, 1);
  const last = new Date(t.last_game + "T12:00:00");
  return last >= seasonStart || (now - last) / 864e5 < (t.pool === "mixed" ? 400 : 120);
}

function renderPricing(ctx) {
  const { A, B, ls, h1, ev, game, pool, M } = ctx;
  const box = app.querySelector("#pricing");
  const ra = sideRating(A, M, ev), rb = sideRating(B, M, ev);
  const N = M.ends_total;
  const blankKeeps = M.blank_keeps !== false;

  // Walk the linescore to the current state
  let sa = 0, sb = 0, h = h1 || null, played = 0;
  for (const e of ls) {
    if (!e || e.length !== 2 || e.some(Number.isNaN)) break;
    sa += e[0]; sb += e[1]; played++;
    if (h) { if (e[0] > 0) h = "b"; else if (e[1] > 0) h = "a"; else if (!blankKeeps) h = h === "a" ? "b" : "a"; }
  }
  const nextEnd = played + 1;
  const tiedAfterReg = played >= N && sa === sb;
  const over = played >= N && !tiedAfterReg;

  const lsCells = (side) => {
    let row = "";
    for (let i = 0; i < N + 1; i++) {
      const v = ls[i] ? ls[i][side] : "";
      const enabled = i === played && (i < N || tiedAfterReg);
      row += `<td><input class="ls-in" inputmode="numeric" data-end="${i}" data-side="${side}" value="${v ?? ""}" ${enabled || i < played ? "" : "disabled"}></td>`;
    }
    return row;
  };

  const hdr = Array.from({ length: N }, (_, i) => `<th>${i + 1}</th>`).join("") + `<th>EE</th>`;
  let html = `
    <div class="matchup">
      ${lineupCard(A, ra, pool)}
      <div class="matchup-mid">
        <div class="hammer-pick"><div class="picker-label">1st-end hammer</div>
          <div class="pill-group" id="hammer">
            <button class="pill ${h1 === "a" ? "active" : ""}" data-h="a">${esc(A.name)}</button>
            <button class="pill ${!h1 ? "active" : ""}" data-h="">Unknown</button>
            <button class="pill ${h1 === "b" ? "active" : ""}" data-h="b">${esc(B.name)}</button>
          </div></div>
        ${!blankKeeps ? `<div class="muted md-note">Mixed doubles: a blank end passes hammer to the other team.</div>` : ""}
      </div>
      ${lineupCard(B, rb, pool)}
    </div>
    <div class="table-wrap ls-wrap"><table class="stat-table linescore">
      <thead><tr><th>Team</th>${hdr}<th>Total</th></tr></thead>
      <tbody>
        <tr><td>${hammerDot(h1 === "a")}${esc(A.name)}</td>${lsCells(0)}<td class="tot">${sa}</td></tr>
        <tr><td>${hammerDot(h1 === "b")}${esc(B.name)}</td>${lsCells(1)}<td class="tot">${sb}</td></tr>
      </tbody></table></div>
    <div class="ls-actions"><button class="pill" id="undo">Undo last end</button><button class="pill" id="clear">Clear</button>
      <span class="muted">Enter both teams' points for the next end (0 and 0 = blank). Press Enter to move on.</span></div>`;

  if (game && game.done && !ls.length) {
    html += `<div class="state-banner">Final: ${esc(A.name)} ${game.score[0]} – ${game.score[1]} ${esc(B.name)} · prices below are pregame</div>`;
  }
  if (over) {
    html += `<div class="state-banner">Final: ${esc(A.name)} ${sa} – ${sb} ${esc(B.name)}</div>`;
    box.innerHTML = html;
  } else {
    const state = { end: nextEnd, a: sa, b: sb, hammer: h };
    const stateDesc = played === 0 ? "Pregame" :
      `After ${played} end${played > 1 ? "s" : ""} · ${esc(A.name)} ${sa}–${sb} ${esc(B.name)} · ` +
      (h ? `${esc(h === "a" ? A.name : B.name)} has hammer` : "hammer unknown");
    const pr = E.priceGame(M, { a: ra, b: rb }, state);
    const pre = played > 0 ? E.priceGame(M, { a: ra, b: rb }, { end: 1, a: 0, b: 0, hammer: h1 || null }) : null;
    html += `<div class="state-banner">${stateDesc}${played === 0 && !h ? " · hammer TBD (50/50 blend)" : ""}</div>`;
    html += priceTables(A, B, pr, pre);
    box.innerHTML = html;
  }

  // --- events
  const setHash = (newLs, newH) => {
    const p = new URLSearchParams();
    if (ev && game) { p.set("e", ev.id); p.set("g", game.id); }
    else {
      p.set("pool", pool); p.set("b", B.id); if (ev) p.set("e", ev.id);
      if (A.id === "custom") p.set("custom", A.lineup.join(",")); else p.set("a", A.id);
    }
    if (newH) p.set("h", newH);
    if (newLs.length) p.set("ls", newLs.map((e) => e.join("-")).join(","));
    history.replaceState(null, "", "#/price?" + p.toString());
    renderPricing({ ...ctx, ls: newLs, h1: newH });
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
    inp.addEventListener("keydown", (ev2) => {
      if (ev2.key === "Enter") { ev2.preventDefault(); if (inp.dataset.side === "0") box.querySelector(`.ls-in[data-end="${played}"][data-side="1"]`).focus(); else commit(); }
    });
    inp.addEventListener("change", commit);
  });
}

const hammerDot = (on) => `<span class="hdot ${on ? "on" : ""}" title="${on ? "Hammer in the 1st end" : ""}"></span>`;

function lineupCard(side, rating, pool) {
  const pos = { SKIP: 0, FOURTH: 1, THIRD: 2, SECOND: 3, LEAD: 4, FEMALE: 5, MALE: 6 };
  const md = pool === "mixed";
  const ps = (side.lineup || []).map((id) => ({ id, ...(DATA.players[String(id)] || { name: "Unknown", rating: 1500, position: "" }) }))
    .sort((x, y) => (pos[x.position] ?? 9) - (pos[y.position] ?? 9));
  const r = (p) => (md ? (p.rating_md ?? p.rating) : p.rating);
  const sub = (p) => md ? `${p.games_md || 0} MD games${p.games ? ` · 4-player ${p.rating.toFixed(0)}` : ""}` : `${p.games || 0} games`;
  const body = ps.length ? `<table class="mini"><tbody>${ps.map((p) =>
      `<tr><td class="name">${esc(p.name)}<span class="block muted">${esc(sub(p))}</span></td>
        <td class="muted">${esc((p.position || "").toLowerCase())}</td><td class="num">${r(p).toFixed(0)}</td></tr>`).join("")}
    </tbody></table>${side.projected ? `<p class="muted proj-note">Projected line-up (not yet confirmed for this event).</p>` : ""}`
    : `<p class="muted">Line-up not confirmed yet: rated at a below-average default until it's published.</p>`;
  return `<div class="to-card lineup-card">
    <div class="to-card-head"><span class="to-label">${esc(side.name)}</span><span class="rating-big">${rating.toFixed(0)}</span></div>${body}</div>`;
}

function priceTables(A, B, pr, pre) {
  const mlRow = (name, p, p0) => `<tr><td class="name">${esc(name)}</td><td class="num">${pct(p)}</td><td class="num odds">${odds(p)}</td>
    ${pre ? `<td class="num muted">${pct(p0)}</td>` : ""}</tr>`;
  const ml = `<div class="to-card"><div class="to-card-head"><span class="to-label">Moneyline</span></div>
    <table class="mini"><thead><tr><th></th><th class="num">Prob</th><th class="num">American</th>${pre ? `<th class="num">Pregame</th>` : ""}</tr></thead><tbody>
    ${mlRow(A.name, pr.pA, pre && pre.pA)}${mlRow(B.name, 1 - pr.pA, pre && 1 - pre.pA)}</tbody></table>
    <div class="exp">Expected margin <b>${esc(A.name)} ${signed(pr.expMargin, 2)}</b> · Expected total <b>${pr.expTotal.toFixed(2)}</b></div></div>`;

  const spRows = SPREADS.map((s) => {
    const pa = pr.spread(s), pb = 1 - pa;
    return `<tr><td class="num">${signed(s)}</td><td class="num">${pct(pa)}</td><td class="num odds">${odds(pa)}</td>
      <td class="num sep">${signed(-s)}</td><td class="num">${pct(pb)}</td><td class="num odds">${odds(pb)}</td></tr>`;
  }).join("");
  const sp = `<div class="to-card"><div class="to-card-head"><span class="to-label">Spread</span></div>
    <table class="mini"><thead><tr><th class="num" colspan="3">${esc(A.name)}</th><th class="num sep" colspan="3">${esc(B.name)}</th></tr>
    <tr><th class="num">Line</th><th class="num">Prob</th><th class="num">American</th><th class="num sep">Line</th><th class="num">Prob</th><th class="num">American</th></tr></thead>
    <tbody>${spRows}</tbody></table></div>`;

  const lo = Math.floor(pr.expTotal) - 3.5;
  const totals = Array.from({ length: 8 }, (_, i) => lo + i).filter((t) => t > 0);
  const toRows = totals.map((t) => {
    const o = pr.over(t);
    return `<tr><td class="num">${t.toFixed(1)}</td><td class="num">${pct(o)}</td><td class="num odds">${odds(o)}</td>
      <td class="num sep">${pct(1 - o)}</td><td class="num odds">${odds(1 - o)}</td></tr>`;
  }).join("");
  const to = `<div class="to-card"><div class="to-card-head"><span class="to-label">Total points</span></div>
    <table class="mini"><thead><tr><th class="num">Line</th><th class="num">Over</th><th class="num">American</th><th class="num sep">Under</th><th class="num">American</th></tr></thead>
    <tbody>${toRows}</tbody></table></div>`;

  return `<div class="card-grid price-grid">${ml}${sp}${to}</div>${marginChart(A, B, pr)}`;
}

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
//   #/ratings?view=teams&pool=men|women|mixed
//   #/ratings?view=players&pool=...&noc=CAN&pick=id1,id2     (team builder state in the URL)
function viewRatings(q) {
  const view = q.get("view") || "teams";
  const pool = q.get("pool") || "men";
  const tabs = `<div class="subtabs">
    <a class="subtab ${view === "teams" ? "active" : ""}" href="#/ratings?view=teams&pool=${pool}">Teams</a>
    <a class="subtab ${view === "players" ? "active" : ""}" href="#/ratings?view=players&pool=${pool}">Individuals</a></div>`;
  const pills = `<div class="pill-group" id="pool">
    ${POOLS.map(([k, l]) => `<button class="pill ${pool === k ? "active" : ""}" data-pool="${k}">${l}</button>`).join("")}</div>`;
  if (view === "players") return viewIndividuals(q, pool, tabs, pills);

  const teams = DATA.teams.filter((t) => t.pool === pool && active(t)).sort((x, y) => y.rating - x.rating);
  const isMixed = pool === "mixed";
  const rows = teams.map((t, i) => `<tr>
    <td class="num">${i + 1}</td>
    <td><a href="#/price?pool=${pool}&a=${encodeURIComponent(t.id)}">${esc(t.name)}</a></td>
    <td class="num" data-v="${t.rating}"><b>${t.rating.toFixed(0)}</b></td>
    <td class="num" data-v="${t.w / Math.max(1, t.w + t.l)}">${t.w}–${t.l}</td>
    <td class="lineup-cell">${(t.lineup || []).map((id) => esc((DATA.players[id] || {}).name || "")).join(", ")}</td>
    <td class="num muted">${esc(t.last_game)}</td></tr>`).join("");
  app.innerHTML = `
    <h1>Ratings</h1>${tabs}
    <p class="hint">${isMixed
      ? "Mixed doubles pairs. Each player has their own doubles Elo, seeded from their 4-player rating; a pair's rating is the average of the two."
      : "Club teams. A team's rating is the average of its latest four players' individual Elo, so line-up changes carry over."}
      Record is the last 365 days.</p>
    <div class="filters">${pills}<input class="filter-input" id="filt" placeholder="Filter teams or players…"></div>
    <div class="table-wrap"><table class="stat-table sortable" id="rt">
      <thead><tr><th data-sort="num">#</th><th data-sort="str">Team</th><th data-sort="num">Rating</th><th data-sort="num">Record (1y)</th>
        <th>${isMixed ? "Pair" : "Line-up"}</th><th data-sort="str">Last game</th></tr></thead>
      <tbody>${rows}</tbody></table></div>`;
  app.querySelectorAll("#pool .pill").forEach((b) => b.addEventListener("click", () => { location.hash = `#/ratings?view=teams&pool=${b.dataset.pool}`; }));
  app.querySelector("#filt").addEventListener("input", (e) => {
    const s = e.target.value.toLowerCase();
    app.querySelectorAll("#rt tbody tr").forEach((r) => (r.hidden = s && !r.textContent.toLowerCase().includes(s)));
  });
  sortable(app.querySelector("#rt"));
}

// Individuals + team builder. Pool decides rating type and team size:
//   men / women: 4-player Elo, pick 4 (+ 1 alternate isn't rated)
//   mixed: doubles Elo, pick 1 woman + 1 man
const NOC_NAMES = { CAN: "Canada", SCO: "Scotland", SUI: "Switzerland", SWE: "Sweden", NOR: "Norway", USA: "United States",
  JPN: "Japan", KOR: "Korea", ITA: "Italy", GER: "Germany", CHN: "China", CZE: "Czechia", DEN: "Denmark", NED: "Netherlands",
  AUS: "Australia", NZL: "New Zealand", EST: "Estonia", LAT: "Latvia", AUT: "Austria", FIN: "Finland", ENG: "England",
  TUR: "Türkiye", HUN: "Hungary", POL: "Poland", ESP: "Spain", FRA: "France", BEL: "Belgium", SVK: "Slovakia",
  TPE: "Chinese Taipei", HKG: "Hong Kong", MEX: "Mexico", BRA: "Brazil", RUS: "Russia", LTU: "Lithuania", IRL: "Ireland",
  WAL: "Wales", SLO: "Slovenia", UKR: "Ukraine", ROU: "Romania", KAZ: "Kazakhstan", QAT: "Qatar", PHI: "Philippines",
  GBR: "Great Britain" };
const nocName = (n) => NOC_NAMES[n] || n;

function viewIndividuals(q, pool, tabs, pills) {
  const md = pool === "mixed";
  const gender = pool === "women" ? "W" : pool === "men" ? "M" : null;
  const rkey = md ? "rating_md" : "rating";
  const gkey = md ? "games_md" : "games";
  const noc = q.get("noc") || "";
  const showAll = q.get("all") === "1";
  const pick = (q.get("pick") || "").split(",").filter((id) => DATA.players[id]);
  const cutoff = new Date(DATA.updated.slice(0, 10) + "T12:00:00"); cutoff.setDate(cutoff.getDate() - 400);

  const all = Object.entries(DATA.players).map(([id, p]) => ({ id, ...p }))
    .filter((p) => (md ? (p.games_md > 0 || p.games > 0) : p.games > 0))
    .filter((p) => md || !gender || p.gender === gender);
  const list = all.filter((p) => (!noc || p.noc === noc) && (showAll || (p.last && new Date(p.last + "T12:00:00") >= cutoff)))
    .sort((a, b) => b[rkey] - a[rkey]);
  const nocs = [...new Set(all.map((p) => p.noc).filter(Boolean))].sort((a, b) => nocName(a).localeCompare(nocName(b)));

  const size = md ? 2 : 4;
  const sel = new Set(pick);
  const rows = list.slice(0, 500).map((p, i) => `<tr class="${sel.has(p.id) ? "picked" : ""}">
    <td class="num"><input type="checkbox" class="pick" data-id="${esc(p.id)}" ${sel.has(p.id) ? "checked" : ""}></td>
    <td class="num muted">${i + 1}</td>
    <td>${esc(p.name)}</td>
    <td class="muted">${p.noc ? esc(nocName(p.noc)) : "—"}</td>
    ${md ? `<td class="muted">${p.gender === "W" ? "W" : p.gender === "M" ? "M" : "—"}</td>` : ""}
    <td class="num" data-v="${p[rkey]}"><b>${p[rkey].toFixed(0)}</b></td>
    ${md ? `<td class="num muted" data-v="${p.rating}">${p.games ? p.rating.toFixed(0) : "—"}</td>` : ""}
    <td class="num" data-v="${p[gkey] || 0}">${p[gkey] || 0}</td>
    <td class="muted">${esc((p.position || "").toLowerCase())}</td>
    <td class="num muted">${esc(p.last || "")}</td></tr>`).join("");

  app.innerHTML = `
    <h1>Ratings</h1>${tabs}
    <p class="hint">Every player's individual Elo${md ? " (mixed doubles pool, seeded from 4-player)" : ""}. Tick up to ${size} players to build a
      team: its rating is the average of the picks, and you can price it against any team or another custom team.
      Showing players active in the last ~13 months${showAll ? " (all shown)" : ""}.</p>
    <div class="filters">${pills}
      <select id="noc" class="filter-input"><option value="">All countries</option>
        ${nocs.map((n) => `<option value="${n}" ${n === noc ? "selected" : ""}>${esc(nocName(n))}</option>`).join("")}</select>
      <input class="filter-input" id="filt" placeholder="Filter players…">
      <label class="muted"><input type="checkbox" id="showall" ${showAll ? "checked" : ""}> include inactive</label>
      ${noc ? `<button class="pill" id="best">Best ${size} from ${esc(nocName(noc))}</button>` : ""}</div>
    <div id="builder"></div>
    <div class="table-wrap"><table class="stat-table sortable" id="pt">
      <thead><tr><th></th><th>#</th><th data-sort="str">Player</th><th data-sort="str">Country</th>${md ? "<th>Sex</th>" : ""}
        <th data-sort="num">${md ? "MD rating" : "Rating"}</th>${md ? `<th data-sort="num">4-player</th>` : ""}
        <th data-sort="num">Games</th><th data-sort="str">Position</th><th data-sort="str">Last game</th></tr></thead>
      <tbody>${rows}</tbody></table></div>`;

  const go = (o) => {
    const p = new URLSearchParams({ view: "players", pool });
    const v = { noc, all: showAll ? "1" : "", pick: pick.join(","), ...o };
    for (const k of ["noc", "all", "pick"]) if (v[k]) p.set(k, v[k]);
    location.hash = "#/ratings?" + p.toString();
  };
  app.querySelectorAll("#pool .pill").forEach((b) => b.addEventListener("click", () => { location.hash = `#/ratings?view=players&pool=${b.dataset.pool}`; }));
  app.querySelector("#noc").addEventListener("change", (e) => go({ noc: e.target.value }));
  app.querySelector("#showall").addEventListener("change", (e) => go({ all: e.target.checked ? "1" : "" }));
  app.querySelector("#filt").addEventListener("input", (e) => {
    const s = e.target.value.toLowerCase();
    app.querySelectorAll("#pt tbody tr").forEach((r) => (r.hidden = s && !r.textContent.toLowerCase().includes(s)));
  });
  const best = app.querySelector("#best");
  if (best) best.addEventListener("click", () => go({ pick: bestFromCountry(noc, pool).join(",") }));
  app.querySelectorAll(".pick").forEach((cb) => cb.addEventListener("change", () => {
    const id = cb.dataset.id;
    let next = pick.filter((x) => x !== id);
    if (cb.checked) {
      if (md) {   // keep at most one woman and one man
        const g = DATA.players[id].gender;
        next = next.filter((x) => DATA.players[x].gender !== g || !g);
      }
      next.push(id);
      if (next.length > size) next = next.slice(next.length - size);
    }
    go({ pick: next.join(",") });
  }));
  sortable(app.querySelector("#pt"));
  renderBuilder(pick, pool);
}

// Best N from a country: same rule the site uses for international events
function bestFromCountry(noc, pool) {
  const md = pool === "mixed";
  const cutoff = new Date(DATA.updated.slice(0, 10) + "T12:00:00"); cutoff.setDate(cutoff.getDate() - 400);
  const ps = Object.entries(DATA.players).map(([id, p]) => ({ id, ...p }))
    .filter((p) => p.noc === noc && p.last && new Date(p.last + "T12:00:00") >= cutoff);
  if (md) {
    const r = (p) => p.rating_md ?? p.rating;
    const w = ps.filter((p) => p.gender === "W").sort((a, b) => r(b) - r(a))[0];
    const m = ps.filter((p) => p.gender === "M").sort((a, b) => r(b) - r(a))[0];
    return [w, m].filter(Boolean).map((p) => p.id);
  }
  const g = pool === "women" ? "W" : "M";
  return ps.filter((p) => p.gender === g && p.games > 0).sort((a, b) => b.rating - a.rating).slice(0, 4).map((p) => p.id);
}

function renderBuilder(pick, pool) {
  const box = app.querySelector("#builder");
  const md = pool === "mixed";
  const size = md ? 2 : 4;
  if (!pick.length) { box.innerHTML = `<div class="builder empty muted">Tick players below to build a team (${size} for ${md ? "mixed doubles" : "4-player"}).</div>`; return; }
  const M = modelFor(md ? "mixed" : "team");
  const key = md ? "rating_md" : "rating";
  const rating = E.teamRating(pick, DATA.players, M.init_rating, key);
  const names = pick.map((id) => DATA.players[id]);
  // Opponent: any team in this pool, or the URL's custom opponent
  const opp = DATA.teams.filter((t) => t.pool === pool && active(t)).sort((a, b) => b.rating - a.rating);
  box.innerHTML = `<div class="to-card builder">
    <div class="to-card-head"><span class="to-label">Your team${pick.length < size ? ` (${pick.length}/${size})` : ""}</span>
      <span class="rating-big">${rating.toFixed(0)}</span></div>
    <div class="builder-row">
      <div class="chips">${names.map((p, i) => `<span class="chip">${esc(p.name)} <b>${p[key].toFixed(0)}</b>
        <button class="chip-x" data-i="${i}" title="Remove">×</button></span>`).join("")}</div>
      <div class="builder-vs"><span class="muted">vs</span>
        <select id="opp" class="filter-input"><option value="">Choose opponent…</option>
          ${opp.map((t) => `<option value="${esc(t.id)}">${esc(t.name)} (${t.rating.toFixed(0)})</option>`).join("")}</select>
        <button class="pill" id="price-it" disabled>Price it</button></div>
    </div>
    <div id="builder-price"></div></div>`;
  box.querySelectorAll(".chip-x").forEach((b) => b.addEventListener("click", () => {
    const next = pick.filter((_, i) => i !== +b.dataset.i);
    const p = new URLSearchParams(location.hash.split("?")[1] || ""); p.set("pick", next.join(","));
    location.hash = "#/ratings?" + p.toString();
  }));
  const oppSel = box.querySelector("#opp"), btn = box.querySelector("#price-it");
  oppSel.addEventListener("change", () => {
    btn.disabled = !oppSel.value;
    if (!oppSel.value) { box.querySelector("#builder-price").innerHTML = ""; return; }
    const t = TEAM[oppSel.value];
    const pr = E.priceGame(M, { a: rating, b: t.rating }, { end: 1, a: 0, b: 0, hammer: null });
    box.querySelector("#builder-price").innerHTML = `<div class="builder-ml">
      <span>Your team <b>${pct(pr.pA)}</b> <span class="muted">${odds(pr.pA)}</span></span>
      <span>${esc(t.name)} <b>${pct(1 - pr.pA)}</b> <span class="muted">${odds(1 - pr.pA)}</span></span>
      <span class="muted">Exp. margin ${signed(pr.expMargin, 1)} · total ${pr.expTotal.toFixed(1)}</span></div>`;
  });
  // Full pricing (spreads, totals, live) on the Price page with the custom line-up
  btn.addEventListener("click", () => {
    location.hash = `#/price?pool=${pool}&custom=${encodeURIComponent(pick.join(","))}&b=${encodeURIComponent(oppSel.value)}`;
  });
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
  const T = DATA.models.team, X = DATA.models.mixed;
  app.innerHTML = `<div class="prose">
  <h1>How it works</h1>
  <p class="hint">Fair (no-vig) prices for curling moneylines, spreads, totals and tournament outrights, pregame and live by end.
  Built from game results only: no sportsbook lines go in. 4-player: ${T.n_games.toLocaleString()} Grand Slam games through
  <b>${esc(T.data_through)}</b>. Mixed doubles: ${X.n_games.toLocaleString()} World Curling games through <b>${esc(X.data_through)}</b>.</p>

  <h2>1. Ratings are individual</h2>
  <p>Every player has their own Elo, and a team is the average of the players in its confirmed line-up: club teams at the
  Slams, countries at World Curling events, and mixed doubles pairs alike. Players are linked across sources by name, so a
  player's rating follows them from the Slams to the Worlds. A substitute or a new national line-up moves the team rating
  automatically. Updates scale with the margin of victory, and the expected result accounts for who had hammer in the
  first end. No event counts more than another.</p>
  <p><b>Recency, in 4-year blocks.</b> History covers the last 12 years. Results from the last 4 years count in full; 5-8
  years ago count half as much; 9-12 years ago a quarter. As years pass, games move into older blocks and the oldest
  year drops out each January.</p>
  <p><b>Mixed doubles</b> is a different game, so it has its own rating: two-thirds a player's doubles results, one-third
  their 4-player rating (4-player counts half as much as doubles). A strong team curler with no doubles games starts at a
  third of their 4-player edge and has to prove it in doubles.</p>
  <p>Before an international event publishes its line-ups, each country is assumed to send its four highest-rated active
  players (best woman + best man in mixed doubles).</p>

  <h2>2. Scoring an end</h2>
  <p>For any rating gap, a fitted model gives the chance of every end result from the hammer team's side (steal 3+ … score 4+;
  5+ in mixed doubles). 4-player and mixed doubles have separate models: doubles has far fewer blanks and bigger ends.</p>

  <h2>3. Playing it out exactly</h2>
  <p>The game state is the end, both scores and who has hammer. From the current state the model pushes the probability of
  every state forward one end at a time: a team that scores gives up hammer; a blank keeps hammer in 4-player but passes it in
  mixed doubles; tied games go to extra ends. The final-score distribution is exact and takes milliseconds in your browser.</p>

  <h2>4. Concessions are priced in</h2>
  <p>Many games end in a handshake. Before each end the trailing team may concede (more likely the bigger the deficit and the
  fewer ends left; less likely with hammer), and the game ends at the current score. Spreads and totals settle on the score at
  the handshake. Check your book's rules match.</p>

  <h2>5. Outrights</h2>
  <p>Each tournament is simulated ${N_SIMS.toLocaleString()} times. Round-robin games still to play are drawn from the model's
  win probabilities; finished results are locked in. The top teams go into the playoff bracket read from the event's schedule
  (e.g. 6 qualify with byes for the top 2 at most Slams; top 3 per pool in mixed doubles worlds), and the bracket is played out.</p>

  <h2>6. Prices</h2>
  <p>Probabilities convert to fair American odds: favourite −100·p/(1−p), underdog +100·(1−p)/p. There's no margin: both
  sides add to 100%. Pregame prices before the coin toss / draw-to-the-button blend the two hammer cases 50/50.</p>

  <h2>Limits</h2>
  <ul>
    <li>4-player data is Grand Slam of Curling only, from October 2024. Olympics / Worlds / national championships aren't in
      the ratings yet.</li>
    <li>History is a rolling 12-year window (currently 2014 on): World Curling results books (Worlds, Olympics, European / Pan Continental,
      qualifiers, mixed doubles), Grand Slams from Oct 2024, and World Curling live scoring this season. Tour events
      outside the Slams aren't included.</li>
    <li>Backtested on every game since 2018, predicted before it was played: the favourite wins about 70% of 4-player games
      and 68% of mixed doubles games, and priced probabilities match actual win rates closely. The pricing engine is
      calibrated to these ratings. Outrights treat a team's strength as fixed for the whole event, so they can still lean
      slightly toward the favourites.</li>
    <li>Projected line-ups for international events take a country's four best active players literally: they can mix
      club teams or include a recently retired player until the real line-up is published.</li>
    <li>The mixed doubles power play isn't modelled separately.</li>
    <li>The end model uses the rating gap only, not the score or the end number, so pregame expected totals barely move between
      matchups. Totals respond to the game state once it's live.</li>
    <li>Outright tie-breaks are random; real events use head-to-head and draw-shot challenge.</li>
  </ul></div>`;
}
