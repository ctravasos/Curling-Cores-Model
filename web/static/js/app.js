// Curling Model: fair prices for curling bets. Tournament-first layout.
//
//   #/                     Today: every game today / next few days, priced; click to price
//   #/events               Tournaments list
//   #/event?id=ID          one tournament: outrights + games
//   #/price?...            the pricer (state in the URL so it can be bookmarked / shared)
//        fmt=men|women|mixed   a=pid,pid,..   b=pid,pid,..   na=Name  nb=Name
//        h=a|b (1st-end hammer)   ls=1-0,0-2,... (linescore)   e=EVENT g=GAME (source game)
//   #/players?fmt=..&noc=..   individual ratings (+ club teams / pairs view)
//   #/about                how it works
"use strict";

const E = window.CurlingEngine;
const app = document.getElementById("app");
let DATA = null;
let TEAM = {};               // id -> team (club teams + mixed doubles pairs)
const N_SIMS = 10000;
const FMTS = [["men", "Men"], ["women", "Women"], ["mixed", "Mixed doubles"]];
// Team slots in throwing order: the last thrower (often the skip) first; weights rise 1.04 -> 1.25 toward the back end
const SLOTS = { team: ["Fourth", "Third", "Second", "Lead"], mixed: ["Woman", "Man"] };
const POS_ORDER = { SKIP: 0, FOURTH: 0, THIRD: 1, SECOND: 2, LEAD: 3, FEMALE: 0, MALE: 1 };

// ---------------------------------------------------------------- helpers
const esc = (s) => String(s ?? "").replace(/[&<>"']/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));
const pct = (p) => (100 * p).toFixed(1) + "%";
// Every price shows fair American odds with fair decimal odds beside it
const odds = (p) => `${E.fmtAmerican(p)}<span class="dec">${E.fmtDecimal(p)}</span>`;
const MIN_OUT = 0.001;
const pctOut = (p) => (p < MIN_OUT ? "<0.1%" : pct(p));
const oddsOut = (p) => (p < MIN_OUT ? `+50000<span class="dec">501</span>` : odds(p));
const signed = (x, d = 1) => (x > 0 ? "+" : "") + x.toFixed(d);
const fmtDate = (s) => new Date(s + "T12:00:00").toLocaleDateString(undefined, { weekday: "short", month: "short", day: "numeric" });
const fmtRange = (a, b) => (a === b ? fmtDate(a) : `${fmtDate(a)} – ${fmtDate(b)}`);
const isMixed = (fmt) => fmt === "mixed";
const modelFor = (fmt) => DATA.models[isMixed(fmt) ? "mixed" : "team"];
const rKey = (fmt) => (isMixed(fmt) ? "rating_md" : "rating");
const fmtOfEvent = (ev) => (ev.format_key === "mixed" ? "mixed" : /^women/i.test(ev.division) ? "women" : "men");
const eventById = (id) => DATA.events.find((e) => e.id === id);
const player = (id) => DATA.players[String(id)];
const today = () => new Date(DATA.updated.slice(0, 10) + "T12:00:00");
const activeCutoff = () => { const d = today(); d.setDate(d.getDate() - 400); return d; };
const isActive = (p) => p.last && new Date(p.last + "T12:00:00") >= activeCutoff();
const surname = (id) => { const p = player(id); return p ? p.name.split(" ").slice(-1)[0] : "?"; };
const NOC = { CAN: "Canada", SCO: "Scotland", SUI: "Switzerland", SWE: "Sweden", NOR: "Norway", USA: "United States",
  JPN: "Japan", KOR: "Korea", ITA: "Italy", GER: "Germany", CHN: "China", CZE: "Czechia", DEN: "Denmark", NED: "Netherlands",
  AUS: "Australia", NZL: "New Zealand", EST: "Estonia", LAT: "Latvia", AUT: "Austria", FIN: "Finland", ENG: "England",
  TUR: "Türkiye", HUN: "Hungary", POL: "Poland", ESP: "Spain", FRA: "France", BEL: "Belgium", SVK: "Slovakia",
  TPE: "Chinese Taipei", HKG: "Hong Kong", MEX: "Mexico", BRA: "Brazil", RUS: "Russia", LTU: "Lithuania", IRL: "Ireland",
  WAL: "Wales", SLO: "Slovenia", UKR: "Ukraine", ROU: "Romania", KAZ: "Kazakhstan", QAT: "Qatar", PHI: "Philippines", GBR: "Great Britain" };
const nocName = (n) => NOC[n] || n || "";

function teamRating(ids, fmt) {
  const M = modelFor(fmt);
  return E.teamRating(ids, DATA.players, M.init_rating, rKey(fmt), M);
}

// ---------------------------------------------------------------- boot + routing
// Line-ups must be arrays; older data files could hold a single ID as a string
const asList = (x) => (Array.isArray(x) ? x.map(String) : x == null || typeof x === "object" ? [] : [String(x)]);
function normalise(d) {
  for (const t of d.teams || []) t.lineup = asList(t.lineup);
  for (const ev of d.events || []) {
    for (const t of ev.teams || []) t.lineup = asList(t.lineup);
    for (const g of ev.games || []) { g.a.lineup = asList(g.a.lineup); g.b.lineup = asList(g.b.lineup); }
  }
  return d;
}

fetch("data/model.json?v=" + Date.now())
  .then((r) => r.json())
  .then((d) => {
    DATA = normalise(d);
    d.teams.forEach((t) => (TEAM[t.id] = t));
    document.getElementById("updated").textContent = d.updated;
    window.addEventListener("hashchange", route);
    route();
  })
  .catch((e) => { app.innerHTML = `<p>Couldn't load model data: ${esc(e)}</p>`; });

function route() {
  const [path, qs] = location.hash.replace(/^#/, "").split("?");
  const q = new URLSearchParams(qs || "");
  const views = { "/events": ["events", viewEvents], "/event": ["events", viewEvent], "/price": ["price", viewPrice],
                  "/players": ["players", viewPlayers], "/about": ["about", viewAbout] };
  const [tab, view] = views[path] || ["today", viewToday];
  document.querySelectorAll(".nav-tab").forEach((a) => a.classList.toggle("active", a.dataset.tab === tab));
  window.scrollTo(0, 0);
  view(q);
}

// Line-up of a game side: the game's own line-up, else the team's event line-up
function sideLineup(ev, side) {
  if (side.lineup && side.lineup.length) return side.lineup.map(String);
  const t = ev.teams.find((x) => x.id === String(side.id));
  return t && t.lineup ? t.lineup.map(String) : [];
}

// Link from a game to the pricer, carrying both line-ups
function priceLink(ev, g) {
  const p = new URLSearchParams({ fmt: fmtOfEvent(ev), ends: String(ev.ends || 8), e: ev.id, g: g.id,
    a: sideLineup(ev, g.a).join(","), b: sideLineup(ev, g.b).join(","), na: g.a.name, nb: g.b.name });
  if (g.hammer_a === true) p.set("h", "a"); else if (g.hammer_a === false) p.set("h", "b");
  return "#/price?" + p.toString();
}

// ---------------------------------------------------------------- Today
function viewToday() {
  const d0 = today(); const horizon = new Date(d0); horizon.setDate(horizon.getDate() + 6);
  const ymd = (d) => d.toISOString().slice(0, 10);
  const rows = [];
  for (const ev of DATA.events) {
    for (const g of ev.games) {
      if (g.done || g.tbd) continue;
      if (g.date < ymd(new Date(d0.getTime() - 864e5)) || g.date > ymd(horizon)) continue;
      rows.push({ ev, g });
    }
  }
  const live = rows.filter((r) => /progress/i.test(r.g.status));
  const up = rows.filter((r) => !/progress/i.test(r.g.status));
  let html = `<h1>Games</h1>
    <p class="hint">Fair prices for every game in the next week. Pregame prices assume hammer isn't decided yet (50/50).
    Click a game to edit line-ups, set hammer and price it live end by end.</p>`;
  if (!rows.length) {
    const next = DATA.events.filter((e) => e.status === "upcoming").sort((a, b) => a.start.localeCompare(b.start))[0];
    html += `<div class="empty-state">No games in the next week.${next ? ` Next up: <a href="#/event?id=${encodeURIComponent(next.id)}">${esc(next.name)} · ${esc(next.division)}</a> (${fmtRange(next.start, next.end)}).` : ""}
      <br><a href="#/price">Price any matchup →</a></div>`;
  }
  if (live.length) html += `<h2><span class="live-dot"></span> Live</h2>` + gameList(live);
  const byDay = {};
  up.forEach((r) => (byDay[r.g.date] = byDay[r.g.date] || []).push(r));
  for (const day of Object.keys(byDay).sort()) html += `<h2>${fmtDate(day)}</h2>` + gameList(byDay[day]);
  app.innerHTML = html;
}

// Compact game rows grouped by event + draw
function gameList(rows) {
  const groups = {};
  rows.sort((x, y) => (x.g.time || "").localeCompare(y.g.time || "") || x.ev.name.localeCompare(y.ev.name));
  rows.forEach((r) => {
    const k = `${r.ev.name} · ${r.ev.division}`;
    (groups[k] = groups[k] || { ev: r.ev, rows: [] }).rows.push(r);
  });
  return Object.entries(groups).map(([title, grp]) => `
    <div class="glist">
      <div class="glist-head"><a href="#/event?id=${encodeURIComponent(grp.ev.id)}">${esc(title)}</a></div>
      <table class="gtable">
        <thead><tr><th>Time</th><th>Matchup</th><th class="num">Moneyline</th><th class="num">Spread</th><th class="num">Total</th><th></th></tr></thead>
        <tbody>${grp.rows.map((r) => gameRowHtml(r.ev, r.g)).join("")}</tbody></table></div>`).join("");
}

function gameRowHtml(ev, g) {
  const fmt = fmtOfEvent(ev);
  const la = sideLineup(ev, g.a), lb = sideLineup(ev, g.b);
  const when = `${esc(g.time || "")}${g.sheet ? `<span class="muted"> · ${esc(g.sheet)}</span>` : ""}`;
  const link = priceLink(ev, g);
  if (!la.length || !lb.length) {
    return `<tr><td class="muted">${when}</td><td><b>${esc(g.a.name)}</b> vs <b>${esc(g.b.name)}</b></td>
      <td colspan="3" class="muted">Line-ups not confirmed yet</td><td><a class="btn-sm" href="${link}">Price</a></td></tr>`;
  }
  const M = modelFor(fmt);
  const ra = teamRating(la, fmt), rb = teamRating(lb, fmt);
  const hammer = g.hammer_a === true ? "a" : g.hammer_a === false ? "b" : null;
  const pr = E.priceGame(M, { a: ra, b: rb }, { end: 1, a: 0, b: 0, hammer }, { endsTotal: ev.ends || 8 });
  const favA = pr.pA >= 0.5;
  const sp = favA ? pr.spread(-1.5) : 1 - pr.spread(1.5);
  const line = Math.round(pr.expTotal - 0.5) + 0.5;
  const ov = pr.over(line);
  return `<tr onclick="location.hash='${link.replace(/'/g, "%27")}'" class="clickable">
    <td class="muted">${when}</td>
    <td><div class="mu"><span class="${favA ? "fav" : ""}">${esc(g.a.name)}</span> <span class="muted">${ra.toFixed(0)}</span></div>
        <div class="mu"><span class="${!favA ? "fav" : ""}">${esc(g.b.name)}</span> <span class="muted">${rb.toFixed(0)}</span></div></td>
    <td class="num"><div>${pct(pr.pA)} <b>${odds(pr.pA)}</b></div><div>${pct(1 - pr.pA)} <b>${odds(1 - pr.pA)}</b></div></td>
    <td class="num"><div class="muted">${esc(favA ? g.a.name : g.b.name)} −1.5</div><div><b>${odds(sp)}</b></div></td>
    <td class="num"><div class="muted">O/U ${line}</div><div><b>${odds(ov)}</b> / <b>${odds(1 - ov)}</b></div></td>
    <td><a class="btn-sm" href="${link}">Price</a></td></tr>`;
}

// ---------------------------------------------------------------- Tournaments
const OUT_CACHE = {};
function outrights(ev) {
  if (!OUT_CACHE[ev.id]) {
    const games = ev.games.filter((g) => !g.tbd).map((g) => ({ a: g.a.id, b: g.b.id, stage: g.code, winner: g.winner ?? null }));
    const M = { ...modelFor(fmtOfEvent(ev)), ends_total: ev.ends || 8 };
    OUT_CACHE[ev.id] = E.simulateTournament(M, { teams: ev.teams, games, format: ev.format, seeds: ev.seeds },
                                            N_SIMS, E.mulberry32(12345));
  }
  return OUT_CACHE[ev.id];
}
const missingLineups = (ev) => ev.teams.filter((t) => !t.lineup || !t.lineup.length).length;
const outrightsReady = (ev) => missingLineups(ev) <= ev.teams.length / 4;
const hasPlayoffs = (ev) => ev.games.some((g) => ["qf", "sf", "f"].includes(g.code));
const champion = (ev) => { const f = ev.games.find((g) => g.code === "f" && g.done && g.winner); return f ? ev.teams.find((t) => t.id === f.winner) : null; };
const STATUS = { live: "Live", upcoming: "Upcoming", final: "Final" };

function viewEvents() {
  const order = { live: 0, upcoming: 1, final: 2 };
  const evs = [...DATA.events].sort((a, b) => order[a.status] - order[b.status] ||
    (a.status === "final" ? b.start.localeCompare(a.start) : a.start.localeCompare(b.start)) || a.division.localeCompare(b.division));
  const card = (e) => {
    let sub = "";
    if (e.status === "final") { const c = champion(e); sub = c ? `Winner: <b>${esc(c.name)}</b>` : "Round robin only"; }
    else if (outrightsReady(e)) {
      const o = outrights(e); const t = e.teams.reduce((b, x) => (!b || o[x.id].win > o[b.id].win ? x : b), null);
      sub = `Favourite: <b>${esc(t.name)}</b> ${pctOut(o[t.id].win)} · ${oddsOut(o[t.id].win)}`;
    } else sub = "Outrights once line-ups are published";
    return `<a class="ecard ${e.status}" href="#/event?id=${encodeURIComponent(e.id)}">
      <div class="ecard-top"><span class="tag ${e.status}">${STATUS[e.status]}</span><span class="tag">${esc(e.division)}</span></div>
      <div class="ecard-name">${esc(e.name)}</div>
      <div class="muted">${fmtRange(e.start, e.end)} · ${e.teams.length} teams</div>
      <div class="ecard-sub">${sub}</div></a>`;
  };
  const sec = (t, l) => (l.length ? `<h2>${t}</h2><div class="egrid">${l.map(card).join("")}</div>` : "");
  app.innerHTML = `<h1>Tournaments</h1>
    <p class="hint">Grand Slam of Curling events and World Curling championships. Open one for odds to win the event and every game.</p>
    ${sec("Live", evs.filter((e) => e.status === "live"))}${sec("Upcoming", evs.filter((e) => e.status === "upcoming"))}${sec("Recent", evs.filter((e) => e.status === "final"))}`;
}

function viewEvent(q) {
  const ev = eventById(q.get("id"));
  if (!ev) { app.innerHTML = `<p>Tournament not found. <a href="#/events">All tournaments</a></p>`; return; }
  const champ = ev.status === "final" ? champion(ev) : null;
  let out;
  if (champ) out = `<div class="banner">Champion: <b>${esc(champ.name)}</b></div>`;
  else if (ev.status === "final") out = `<div class="banner">Round robin complete.${hasPlayoffs(ev) ? "" : " Playoff results aren't in the World Curling live feed for this event."}</div>`;
  else if (!outrightsReady(ev)) out = `<div class="banner warn">Outrights appear once line-ups are known (${missingLineups(ev)} of ${ev.teams.length} teams still unknown).</div>`;
  else {
    const o = outrights(ev);
    const rec = Object.fromEntries(ev.teams.map((t) => [t.id, { w: 0, l: 0 }]));
    ev.games.filter((g) => g.code === "rr" && g.done && g.winner).forEach((g) => {
      const l = g.winner === g.a.id ? g.b.id : g.a.id; if (rec[g.winner]) rec[g.winner].w++; if (rec[l]) rec[l].l++;
    });
    const pools = ev.teams.some((t) => t.group && t.group !== "all");
    const proj = ev.teams.filter((t) => t.projected).length;
    const rows = [...ev.teams].sort((a, b) => o[b.id].win - o[a.id].win || b.rating - a.rating).map((t) => {
      const r = o[t.id];
      return `<tr><td><b>${esc(t.name)}</b>${pools ? `<span class="muted"> · ${esc(t.group)}</span>` : ""}
          <div class="muted small">${(t.lineup || []).map(surname).join(", ")}${t.projected ? " (projected)" : ""}</div></td>
        <td class="num">${t.rating.toFixed(0)}</td><td class="num">${rec[t.id].w}–${rec[t.id].l}</td>
        <td class="num"><b>${pctOut(r.win)}</b></td><td class="num"><b>${oddsOut(r.win)}</b></td>
        <td class="num muted">${pctOut(r.final)}</td><td class="num muted">${pctOut(r.semi)}</td><td class="num muted">${pctOut(r.playoffs)}</td></tr>`;
    }).join("");
    out = `<div class="card"><div class="card-head"><b>To win the event</b>
        <span class="muted small">${N_SIMS.toLocaleString()} simulations · top ${ev.format.qualify} make playoffs${ev.format.byes ? `, top ${ev.format.byes} bye to semis` : ""}${proj ? ` · ${proj} line-ups projected` : ""}</span></div>
      <div class="table-wrap"><table class="table"><thead><tr><th>Team</th><th class="num">Rating</th><th class="num">W–L</th>
        <th class="num">Win</th><th class="num">Fair odds</th><th class="num">Final</th><th class="num">Semis</th><th class="num">Playoffs</th></tr></thead>
        <tbody>${rows}</tbody></table></div></div>`;
  }
  // Games: upcoming first (priced), then results
  const upcoming = ev.games.filter((g) => !g.done && !g.tbd).map((g) => ({ ev, g }));
  const results = ev.games.filter((g) => g.done).sort((a, b) => b.date.localeCompare(a.date));
  let games = "";
  if (upcoming.length) {
    const byDay = {}; upcoming.forEach((r) => (byDay[r.g.date] = byDay[r.g.date] || []).push(r));
    for (const d of Object.keys(byDay).sort()) games += `<h3>${fmtDate(d)}</h3>` + gameList(byDay[d]);
  }
  if (results.length) {
    games += `<h2>Results</h2><div class="results">${results.map((g) => {
      const [a, b] = g.score || [0, 0];
      return `<div class="res"><span class="muted small">${fmtDate(g.date)}</span>
        <span class="${a > b ? "fav" : ""}">${esc(g.a.name)} ${a}</span> – <span class="${b > a ? "fav" : ""}">${b} ${esc(g.b.name)}</span></div>`;
    }).join("")}</div>`;
  }
  app.innerHTML = `<div class="crumbs"><a href="#/events">Tournaments</a> › ${esc(ev.name)}</div>
    <div class="ev-head"><div><h1>${esc(ev.name)}</h1><div class="muted">${esc(ev.division)} · ${fmtRange(ev.start, ev.end)} · ${ev.teams.length} teams</div></div>
      <span class="tag ${ev.status}">${STATUS[ev.status]}</span></div>
    ${out}${upcoming.length ? "<h2>Games</h2>" : ""}${games}`;
}

// ---------------------------------------------------------------- Pricer
// Each side is up to 4 players (2 for mixed doubles), picked one by one or loaded
// from a team. State lives in the URL.
function viewPrice(q) {
  const fmt = q.get("fmt") || "men";
  const kind = isMixed(fmt) ? "mixed" : "team";
  const n = SLOTS[kind].length;
  const ids = (s) => (q.get(s) || "").split(",").filter((x) => player(x)).slice(0, n);
  const st = {
    fmt, kind, n, a: ids("a"), b: ids("b"), na: q.get("na") || "", nb: q.get("nb") || "",
    h: q.get("h") || "", ls: (q.get("ls") || "").split(",").filter(Boolean).map((s) => s.split("-").map(Number)),
    e: q.get("e") || "", g: q.get("g") || "",
    ends: Math.min(10, Math.max(6, parseInt(q.get("ends") || (isMixed(fmt) ? "8" : "8"), 10) || 8)),
  };
  const ev = st.e ? eventById(st.e) : null;
  const M = modelFor(fmt);
  const save = (patch) => {
    const s = { ...st, ...patch };
    const p = new URLSearchParams({ fmt: s.fmt });
    if (s.a.length) p.set("a", s.a.join(",")); if (s.b.length) p.set("b", s.b.join(","));
    if (s.na) p.set("na", s.na); if (s.nb) p.set("nb", s.nb);
    if (s.h) p.set("h", s.h); if (s.ls.length) p.set("ls", s.ls.map((x) => x.join("-")).join(","));
    if (s.e) p.set("e", s.e); if (s.g) p.set("g", s.g);
    if (s.ends !== 8) p.set("ends", String(s.ends));
    location.hash = "#/price?" + p.toString();
  };
  const name = (side) => st["n" + side] || (st[side].length ? st[side].map(surname).join(" / ") : side === "a" ? "Team A" : "Team B");
  const ra = st.a.length ? teamRating(st.a, fmt) : null, rb = st.b.length ? teamRating(st.b, fmt) : null;

  app.innerHTML = `
    ${ev ? `<div class="crumbs"><a href="#/events">Tournaments</a> › <a href="#/event?id=${encodeURIComponent(ev.id)}">${esc(ev.name)} · ${esc(ev.division)}</a></div>` : ""}
    <div class="price-top"><h1>Price a game</h1>
      <div class="price-ctrls">
        <div class="seg" id="fmt">${FMTS.map(([k, l]) => `<button class="${k === fmt ? "on" : ""}" data-k="${k}">${l}</button>`).join("")}</div>
        <div class="seg small" id="ends"><span class="muted">Ends</span>${[8, 10].map((n) => `<button class="${n === st.ends ? "on" : ""}" data-n="${n}">${n}</button>`).join("")}</div>
      </div></div>
    <div class="sides">${sideCard("a", st, name("a"), ra)}<div class="vs-mid">vs</div>${sideCard("b", st, name("b"), rb)}</div>
    <div id="game"></div>`;

  // Format switch clears line-ups (different player pools / sizes)
  app.querySelectorAll("#fmt button").forEach((b) => b.addEventListener("click", () => {
    location.hash = "#/price?fmt=" + b.dataset.k;
  }));
  app.querySelectorAll("#ends button").forEach((b) => b.addEventListener("click", () => save({ ends: +b.dataset.n, ls: [] })));
  for (const side of ["a", "b"]) wireSide(side, st, save);
  if (st.a.length && st.b.length) renderGame(st, M, ra, rb, name("a"), name("b"), save);
  else app.querySelector("#game").innerHTML = `<div class="empty-state">Pick players for both sides (or load a team) to see prices.</div>`;
}

function sideCard(side, st, nm, rating) {
  const labels = SLOTS[st.kind];
  const ids = st[side];
  const slots = labels.map((lab, i) => {
    const id = ids[i]; const p = id ? player(id) : null;
    return `<div class="slot">
      <span class="slot-lab">${lab}</span>
      ${p ? `<span class="slot-name">${esc(p.name)} <span class="muted small">${esc(nocName(p.noc))}</span></span>
             <span class="slot-r">${(p[rKey(st.fmt)] ?? p.rating).toFixed(0)}</span>
             <button class="x" data-side="${side}" data-i="${i}" title="Remove">×</button>`
          : `<input class="slot-in" data-side="${side}" data-i="${i}" placeholder="Search player…" autocomplete="off">`}
      <div class="sugg" data-side="${side}" data-i="${i}" hidden></div></div>`;
  }).join("");
  return `<div class="side side-${side}">
    <div class="side-head"><input class="side-name" data-side="${side}" value="${esc(st["n" + side])}" placeholder="${esc(nm)}">
      <span class="side-r">${rating != null ? rating.toFixed(0) : "—"}</span></div>
    <div class="load"><input class="load-in" data-side="${side}" placeholder="Load a team or country…" autocomplete="off">
      <div class="sugg load-sugg" data-side="${side}" hidden></div></div>
    ${slots}</div>`;
}

// Player search: active players of the right gender first, by rating
function searchPlayers(text, st, slotIdx, exclude) {
  const t = text.trim().toLowerCase();
  if (t.length < 2) return [];
  const md = st.kind === "mixed";
  const want = md ? (slotIdx === 0 ? "W" : "M") : st.fmt === "women" ? "W" : "M";
  const key = rKey(st.fmt);
  return Object.entries(DATA.players).map(([id, p]) => ({ id, ...p }))
    .filter((p) => !exclude.includes(p.id) && p.name.toLowerCase().includes(t) && (!p.gender || p.gender === want))
    .sort((a, b) => (isActive(b) - isActive(a)) || ((b[key] ?? b.rating) - (a[key] ?? a.rating)))
    .slice(0, 8);
}

// Team / country search for "load a team"
function searchTeams(text, st) {
  const t = text.trim().toLowerCase();
  if (t.length < 2) return [];
  const pool = st.fmt;
  const clubs = DATA.teams.filter((x) => x.pool === pool && x.name.toLowerCase().includes(t) && x.lineup && x.lineup.length)
    .sort((a, b) => b.rating - a.rating).slice(0, 6)
    .map((x) => ({ label: x.name, sub: x.lineup.map(surname).join(", "), ids: x.lineup.map(String), name: x.name }));
  const nocs = [...new Set(Object.values(DATA.players).map((p) => p.noc).filter(Boolean))]
    .filter((c) => c.toLowerCase().includes(t) || nocName(c).toLowerCase().includes(t)).slice(0, 4)
    .map((c) => { const ids = bestFromCountry(c, st); return { label: `${nocName(c)}: best ${st.n}`, sub: ids.map(surname).join(", "), ids, name: nocName(c) }; })
    .filter((x) => x.ids.length);
  return [...clubs, ...nocs];
}

function bestFromCountry(noc, st) {
  const key = rKey(st.fmt);
  const ps = Object.entries(DATA.players).map(([id, p]) => ({ id, ...p })).filter((p) => p.noc === noc && isActive(p));
  const top = (g, k) => ps.filter((p) => p.gender === g).sort((a, b) => (b[key] ?? b.rating) - (a[key] ?? a.rating)).slice(0, k);
  if (st.kind === "mixed") return [...top("W", 1), ...top("M", 1)].map((p) => p.id);
  return top(st.fmt === "women" ? "W" : "M", 4).filter((p) => p.games > 0).map((p) => p.id);
}

function wireSide(side, st, save) {
  const root = app.querySelector(`.side-${side}`);
  root.querySelectorAll(".x").forEach((b) => b.addEventListener("click", () => {
    const next = st[side].filter((_, i) => i !== +b.dataset.i);
    save({ [side]: next, ls: [] });
  }));
  root.querySelector(".side-name").addEventListener("change", (e) => save({ ["n" + side]: e.target.value.trim() }));
  // player slots
  root.querySelectorAll(".slot-in").forEach((inp) => {
    const box = root.querySelector(`.sugg[data-i="${inp.dataset.i}"]`);
    inp.addEventListener("input", () => {
      const res = searchPlayers(inp.value, st, +inp.dataset.i, [...st.a, ...st.b]);
      box.hidden = !res.length;
      box.innerHTML = res.map((p) => `<div class="opt" data-id="${esc(p.id)}">${esc(p.name)}
        <span class="muted small">${esc(nocName(p.noc))}${isActive(p) ? "" : " · inactive"}</span>
        <span class="opt-r">${(p[rKey(st.fmt)] ?? p.rating).toFixed(0)}</span></div>`).join("");
      box.querySelectorAll(".opt").forEach((o) => o.addEventListener("mousedown", () => {
        const next = [...st[side]]; next[+inp.dataset.i] = o.dataset.id;
        save({ [side]: next.filter(Boolean), ls: [] });
      }));
    });
    inp.addEventListener("blur", () => setTimeout(() => (box.hidden = true), 150));
  });
  // load team / country
  const li = root.querySelector(".load-in"), lb = root.querySelector(".load-sugg");
  li.addEventListener("input", () => {
    const res = searchTeams(li.value, st);
    lb.hidden = !res.length;
    lb.innerHTML = res.map((r, i) => `<div class="opt" data-i="${i}"><b>${esc(r.label)}</b><div class="muted small">${esc(r.sub)}</div></div>`).join("");
    lb.querySelectorAll(".opt").forEach((o) => o.addEventListener("mousedown", () => {
      const r = res[+o.dataset.i];
      save({ [side]: r.ids.slice(0, st.n), ["n" + side]: r.name, ls: [] });
    }));
  });
  li.addEventListener("blur", () => setTimeout(() => (lb.hidden = true), 150));
}

function renderGame(st, M, ra, rb, A, B, save) {
  const box = app.querySelector("#game");
  const N = st.ends || M.ends_total, blankKeeps = M.blank_keeps !== false;
  let sa = 0, sb = 0, h = st.h || null, played = 0;
  for (const e of st.ls) {
    if (!e || e.length !== 2 || e.some(Number.isNaN)) break;
    sa += e[0]; sb += e[1]; played++;
    if (h) { if (e[0] > 0) h = "b"; else if (e[1] > 0) h = "a"; else if (!blankKeeps) h = h === "a" ? "b" : "a"; }
  }
  const tied = played >= N && sa === sb, over = played >= N && !tied;
  const cell = (side, i) => {
    const v = st.ls[i] ? st.ls[i][side] : "";
    const open = i === played && (i < N || tied);
    return `<td><input class="ls" inputmode="numeric" data-i="${i}" data-s="${side}" value="${v ?? ""}" ${open || i < played ? "" : "disabled"}></td>`;
  };
  const cols = Array.from({ length: N + 1 }, (_, i) => i);
  const hammerName = h ? (h === "a" ? A : B) : null;
  const state = played === 0 ? "Pregame" : `After ${played} end${played > 1 ? "s" : ""}`;
  let html = `<div class="card">
    <div class="card-head"><b>${state}</b>
      <div class="seg small" id="hm"><span class="muted">1st-end hammer</span>
        <button class="${st.h === "a" ? "on" : ""}" data-h="a">${esc(A)}</button>
        <button class="${!st.h ? "on" : ""}" data-h="">Not decided</button>
        <button class="${st.h === "b" ? "on" : ""}" data-h="b">${esc(B)}</button></div></div>
    <div class="table-wrap"><table class="ls-table"><thead><tr><th></th>${cols.map((i) => `<th>${i < N ? i + 1 : "EE"}</th>`).join("")}<th>T</th></tr></thead>
      <tbody><tr><td class="ls-team">${h === "a" ? "● " : ""}${esc(A)}</td>${cols.map((i) => cell(0, i)).join("")}<td class="tot">${sa}</td></tr>
             <tr><td class="ls-team">${h === "b" ? "● " : ""}${esc(B)}</td>${cols.map((i) => cell(1, i)).join("")}<td class="tot">${sb}</td></tr></tbody></table></div>
    <div class="ls-help muted small">Type each end's points as it finishes (0–0 = blank), then Enter.
      ${played ? `<button class="link" id="undo">Undo end</button> <button class="link" id="clear">Clear</button>` : ""}
      ${hammerName ? `· <b>${esc(hammerName)}</b> has hammer next` : ""}${!blankKeeps ? " · mixed doubles: a blank passes hammer" : ""}</div></div>`;

  if (over) html += `<div class="banner">Final: ${esc(A)} ${sa} – ${sb} ${esc(B)}</div>`;
  else {
    const opt = { endsTotal: N };
    const pr = E.priceGame(M, { a: ra, b: rb }, { end: played + 1, a: sa, b: sb, hammer: h }, opt);
    const pre = played ? E.priceGame(M, { a: ra, b: rb }, { end: 1, a: 0, b: 0, hammer: st.h || null }, opt) : null;
    html += pricePanel(A, B, pr, pre);
  }
  box.innerHTML = html;

  box.querySelectorAll("#hm button").forEach((b) => b.addEventListener("click", () => save({ h: b.dataset.h })));
  const undo = box.querySelector("#undo"); if (undo) undo.addEventListener("click", () => save({ ls: st.ls.slice(0, played - 1) }));
  const clr = box.querySelector("#clear"); if (clr) clr.addEventListener("click", () => save({ ls: [] }));
  const commit = () => {
    const a = box.querySelector(`.ls[data-i="${played}"][data-s="0"]`), b = box.querySelector(`.ls[data-i="${played}"][data-s="1"]`);
    if (!a || !b || a.value === "" || b.value === "") return;
    const x = parseInt(a.value, 10), y = parseInt(b.value, 10);
    if ([x, y].some((v) => Number.isNaN(v) || v < 0 || v > 8) || (x > 0 && y > 0)) { a.classList.add("bad"); b.classList.add("bad"); return; }
    save({ ls: [...st.ls.slice(0, played), [x, y]] });
  };
  box.querySelectorAll(`.ls[data-i="${played}"]`).forEach((inp) => {
    inp.addEventListener("keydown", (e) => { if (e.key === "Enter") { e.preventDefault(); inp.dataset.s === "0" ? box.querySelector(`.ls[data-i="${played}"][data-s="1"]`).focus() : commit(); } });
    inp.addEventListener("change", commit);
  });
  const first = box.querySelector(`.ls[data-i="${played}"][data-s="0"]`);
  if (first && played) first.focus();
}

function pricePanel(A, B, pr, pre) {
  const row = (lab, p, p0) => `<tr><td>${esc(lab)}</td><td class="num">${pct(p)}</td><td class="num big">${odds(p)}</td>${pre ? `<td class="num muted">${pct(p0)}</td>` : ""}</tr>`;
  const ml = `<div class="card"><div class="card-head"><b>Moneyline</b></div><table class="table">
    <thead><tr><th></th><th class="num">Prob</th><th class="num">Fair odds</th>${pre ? `<th class="num">Pregame</th>` : ""}</tr></thead>
    <tbody>${row(A, pr.pA, pre && pre.pA)}${row(B, 1 - pr.pA, pre && 1 - pre.pA)}</tbody></table>
    <div class="muted small pad">Expected margin ${esc(A)} ${signed(pr.expMargin, 1)} · expected total ${pr.expTotal.toFixed(1)}</div></div>`;
  // Spread: one row per line from A's side; B's side is the mirror
  const lines = [-3.5, -2.5, -1.5, 1.5, 2.5, 3.5];
  const spRows = lines.map((s) => {
    const pa = pr.spread(s), pb = 1 - pa;
    return `<tr><td class="num">${signed(s)}</td><td class="num">${pct(pa)}</td><td class="num big">${odds(pa)}</td>
      <td class="num sep">${signed(-s)}</td><td class="num">${pct(pb)}</td><td class="num big">${odds(pb)}</td></tr>`;
  }).join("");
  const sp = `<div class="card"><div class="card-head"><b>Spread</b></div><table class="table">
    <thead><tr><th class="num">${esc(A)}</th><th class="num">Prob</th><th class="num">Fair odds</th>
      <th class="num sep">${esc(B)}</th><th class="num">Prob</th><th class="num">Fair odds</th></tr></thead>
    <tbody>${spRows}</tbody></table></div>`;
  const lo = Math.max(0.5, Math.round(pr.expTotal) - 2.5);
  const toRows = Array.from({ length: 6 }, (_, i) => lo + i).map((t) => {
    const o = pr.over(t);
    return `<tr><td>${t.toFixed(1)}</td><td class="num">${pct(o)}</td><td class="num big">${odds(o)}</td>
      <td class="num sep">${pct(1 - o)}</td><td class="num big">${odds(1 - o)}</td></tr>`;
  }).join("");
  const to = `<div class="card"><div class="card-head"><b>Total points</b></div><table class="table">
    <thead><tr><th>Line</th><th class="num">Over</th><th class="num">Fair odds</th><th class="num sep">Under</th><th class="num">Fair odds</th></tr></thead>
    <tbody>${toRows}</tbody></table></div>`;
  return `<div class="pgrid">${ml}${to}</div>${sp}${marginChart(A, B, pr)}`;
}

function marginChart(A, B, pr) {
  const ms = Object.keys(pr.marginP).map(Number).filter((m) => pr.marginP[m] > 0.003).sort((x, y) => x - y);
  if (!ms.length) return "";
  const mx = Math.max(...ms.map((m) => pr.marginP[m]));
  return `<div class="card"><div class="card-head"><b>Final margin</b><span class="muted small">${esc(A)} wins (+) · ${esc(B)} wins (−)</span></div>
    <div class="mchart">${ms.map((m) => `<div class="mcol" title="${esc(m > 0 ? A + " by " + m : B + " by " + -m)}: ${pct(pr.marginP[m])}">
      <div class="mbar ${m > 0 ? "a" : "b"}" style="height:${(100 * pr.marginP[m] / mx).toFixed(1)}%"></div><div class="mlbl">${m > 0 ? "+" + m : m}</div></div>`).join("")}</div></div>`;
}

// ---------------------------------------------------------------- Players
function viewPlayers(q) {
  const fmt = q.get("fmt") || "men";
  const view = q.get("view") || "players";
  const noc = q.get("noc") || "";
  const key = rKey(fmt);
  const go = (patch) => { const p = new URLSearchParams({ fmt, view, noc, ...patch }); [...p.keys()].forEach((k) => !p.get(k) && p.delete(k)); location.hash = "#/players?" + p.toString(); };
  const head = `<div class="price-top"><h1>Ratings</h1>
      <div class="seg" id="fmt">${FMTS.map(([k, l]) => `<button class="${k === fmt ? "on" : ""}" data-k="${k}">${l}</button>`).join("")}</div></div>
    <div class="toolbar"><div class="seg small" id="view"><button class="${view === "players" ? "on" : ""}" data-v="players">Players</button>
      <button class="${view === "teams" ? "on" : ""}" data-v="teams">${isMixed(fmt) ? "Pairs" : "Club teams"}</button></div>`;
  let body;
  if (view === "teams") {
    const teams = DATA.teams.filter((t) => t.pool === fmt && new Date(t.last_game + "T12:00:00") >= activeCutoff()).sort((a, b) => b.rating - a.rating);
    body = `${head}<input class="search" id="filt" placeholder="Filter…"></div>
      <div class="table-wrap"><table class="table" id="tt"><thead><tr><th>#</th><th>Team</th><th class="num">Rating</th><th>Line-up</th><th></th></tr></thead>
      <tbody>${teams.map((t, i) => `<tr><td class="muted">${i + 1}</td><td><b>${esc(t.name)}</b></td><td class="num"><b>${t.rating.toFixed(0)}</b></td>
        <td class="muted">${t.lineup.map((id) => esc(player(id) ? player(id).name : id)).join(", ")}</td>
        <td><a class="btn-sm" href="#/price?${new URLSearchParams({ fmt, a: t.lineup.join(","), na: t.name }).toString()}">Price</a></td></tr>`).join("")}</tbody></table></div>
      <p class="hint">Ratings use every game since 2014 (Grand Slams, World Curling events, Olympics), weighted toward the last 4 years.</p>`;
  } else {
    const want = isMixed(fmt) ? null : fmt === "women" ? "W" : "M";
    const list = Object.entries(DATA.players).map(([id, p]) => ({ id, ...p }))
      .filter((p) => isActive(p) && (!want || p.gender === want) && (!noc || p.noc === noc) && (isMixed(fmt) ? (p.games_md > 0 || p.games > 0) : p.games > 0))
      .sort((a, b) => (b[key] ?? b.rating) - (a[key] ?? a.rating)).slice(0, 400);
    const nocs = [...new Set(Object.values(DATA.players).filter(isActive).map((p) => p.noc).filter(Boolean))].sort((a, b) => nocName(a).localeCompare(nocName(b)));
    body = `${head}<select class="search" id="noc"><option value="">All countries</option>${nocs.map((c) => `<option value="${c}" ${c === noc ? "selected" : ""}>${esc(nocName(c))}</option>`).join("")}</select>
      <input class="search" id="filt" placeholder="Filter…"></div>
      <div class="table-wrap"><table class="table" id="tt"><thead><tr><th>#</th><th>Player</th><th>Country</th>${isMixed(fmt) ? "<th></th>" : ""}
        <th class="num">${isMixed(fmt) ? "Doubles" : "Rating"}</th>${isMixed(fmt) ? `<th class="num">4-player</th>` : ""}<th class="num">Games</th><th>Last game</th></tr></thead>
      <tbody>${list.map((p, i) => `<tr><td class="muted">${i + 1}</td><td><b>${esc(p.name)}</b></td><td class="muted">${esc(nocName(p.noc))}</td>
        ${isMixed(fmt) ? `<td class="muted">${p.gender || ""}</td>` : ""}<td class="num"><b>${(p[key] ?? p.rating).toFixed(0)}</b></td>
        ${isMixed(fmt) ? `<td class="num muted">${p.games ? p.rating.toFixed(0) : "—"}</td>` : ""}
        <td class="num muted">${isMixed(fmt) ? p.games_md : p.games}</td><td class="muted">${esc(p.last || "")}</td></tr>`).join("")}</tbody></table></div>
      <p class="hint">Individual Elo from every game since 2014, weighted toward the last 4 years. Active players (last ~13 months).
      ${isMixed(fmt) ? "Doubles rating = 2/3 doubles results + 1/3 4-player rating." : ""} To price a custom team, use <a href="#/price?fmt=${fmt}">Price</a>.</p>`;
  }
  app.innerHTML = body;
  app.querySelectorAll("#fmt button").forEach((b) => b.addEventListener("click", () => go({ fmt: b.dataset.k, noc: "" })));
  app.querySelectorAll("#view button").forEach((b) => b.addEventListener("click", () => go({ view: b.dataset.v })));
  const nsel = app.querySelector("#noc"); if (nsel) nsel.addEventListener("change", (e) => go({ noc: e.target.value }));
  app.querySelector("#filt").addEventListener("input", (e) => {
    const s = e.target.value.toLowerCase();
    app.querySelectorAll("#tt tbody tr").forEach((r) => (r.hidden = s && !r.textContent.toLowerCase().includes(s)));
  });
}

// ---------------------------------------------------------------- About
function viewAbout() {
  const T = DATA.models.team, X = DATA.models.mixed;
  app.innerHTML = `<div class="prose">
  <h1>How it works</h1>
  <p class="hint">Fair (no-vig) prices for curling moneylines, spreads, totals and tournament outrights, pregame and live by end.
  Built from game results only: no sportsbook lines go in. ${T.n_games.toLocaleString()} 4-player and ${X.n_games.toLocaleString()} mixed doubles
  games since 2014.</p>
  <h2>Ratings are individual</h2>
  <p>Every player has their own Elo rating. A team rating is a weighted average of its four players (two in mixed doubles), so a
  substitute, a new national line-up or a custom team in the pricer is rated straight away. Each position counts a little
  more than the one before (lead 1.04, second 1.09, third 1.16, last thrower 1.25), and heavier positions take a bigger share
  of each result. Players with only a few games count less, and new players' ratings catch up faster. Results from the last 4 years count in full, 5-8 years ago
  half, 9-12 years ago a quarter. Mixed doubles rating = two-thirds doubles results + one-third 4-player rating. Until an
  international event publishes line-ups, each country is assumed to send its four best active players.</p>
  <h2>From ratings to prices</h2>
  <p>A model gives the chance of every end result (steal, blank, score 1, 2, 3...) for the rating gap and who has hammer. The game
  is then played out exactly, end by end, including extra ends and the chance the trailing team concedes, which gives the full
  distribution of final scores. Moneyline, spread and total all come from that one distribution, and update after every end.
  The end model is score-aware: a team well ahead with hammer scores bigger ends because the trailing team has to gamble,
  which is why real margins are wider than they'd be if every end were independent.</p>
  <h2>Accuracy</h2>
  <p>Tested out of sample on 3,712 games over the last five seasons, with the models refit only on earlier games each
  season. 4-player: the favourite won 71.5% and prices were calibrated; predicted totals averaged 11.7 against 11.8
  actual. Mixed doubles: the favourite won 68.5%. Live prices beat the same engine without ratings at every stage. On 48
  past 4-player tournaments simulated from the start, the eventual winner was given 27% on average (a random guess: 8%).
  Weakest market: 4-player spreads at Grand Slams and in playoffs, where favourites cover a few points less often than
  priced (elite fields are tight). Mixed doubles outrights have too few past events to judge.</p>
  <h2>Odds formats</h2>
  <p>Every price is shown as a probability, fair American odds and fair decimal odds (e.g. 67.6% = −208 · 1.48). Fair means
  no margin: decimal = 1 / probability. A book's price has its margin built in, so compare after removing it, or treat any
  book price above our fair decimal as value.</p>
  <h2>Outrights</h2>
  <p>Each tournament is simulated ${N_SIMS.toLocaleString()} times from the current standings, playing out the remaining round robin
  and the playoff bracket.</p>
  <h2>Limits</h2>
  <ul><li>Grand Slams from October 2024; World Curling events and Olympics from 2014. Other tour events aren't included.</li>
    <li>Pregame totals mostly depend on the format: about 10.7 for 8-end games and 12.6 for 10-end games (Worlds, Olympics).
      Within a format they barely move between matchups. That matches the history: neither the rating gap nor team "style"
      reliably changes how many points a game produces. Totals move a lot live, with the score, ends left and hammer.</li>
    <li>Outrights treat strength as fixed for the event, so they can lean slightly toward favourites.</li>
    <li>Check your book's rules on concessions and extra ends: prices settle on the score at the handshake, extra ends included.</li></ul></div>`;
}
