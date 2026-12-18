// Outright accuracy: simulate each past tournament from the start with the site's engine.
// node tests/outrights.js <input.json> <output.json>
"use strict";
const E = require("../web/static/js/engine.js");
const fs = require("fs");
const [inPath, outPath] = process.argv.slice(2);
const D = JSON.parse(fs.readFileSync(inPath, "utf8"));
const N = 10000;

const res = { team: [], mixed: [] };
for (const t of D.tours) {
  const M = { ...D.models[t.model], ends_total: t.ends };
  const o = E.simulateTournament(M, { teams: t.teams, games: t.games, format: t.format }, N, E.mulberry32(7));
  const ids = t.teams.map((x) => x.id);
  const pw = Math.max(o[t.winner].win, 0.5 / N);                       // floor so log score is finite
  const ranked = [...ids].sort((a, b) => o[b].win - o[a].win);
  const po = new Set(t.playoffs);
  let brier = 0, brierU = 0;
  const pU = Math.min(1, (t.format.qualify || 6) / ids.length);
  for (const id of ids) {
    const y = po.has(id) ? 1 : 0;
    brier += (o[id].playoffs - y) ** 2; brierU += (pU - y) ** 2;
  }
  // Rating-only favourite (highest pregame rating)
  const topRated = [...t.teams].sort((a, b) => b.rating - a.rating)[0].id;
  res[t.fmt].push({ key: t.key, teams: ids.length, winner: t.winner, p_winner: o[t.winner].win, p_uniform: 1 / ids.length,
    log_score: -Math.log(pw), log_uniform: Math.log(ids.length), winner_rank: ranked.indexOf(t.winner) + 1,
    favourite: ranked[0], fav_p: o[ranked[0]].win, top_rated_won: topRated === t.winner,
    playoff_brier: brier / ids.length, playoff_brier_uniform: brierU / ids.length });
}

const mean = (xs) => xs.reduce((a, b) => a + b, 0) / Math.max(1, xs.length);
const out = {};
for (const [fmt, rows] of Object.entries(res)) {
  if (!rows.length) continue;
  // Calibration: bucket every team's win probability, compare with how often such teams won
  out[fmt] = {
    tournaments: rows.length,
    mean_p_winner: mean(rows.map((r) => r.p_winner)), mean_p_uniform: mean(rows.map((r) => r.p_uniform)),
    log_score: mean(rows.map((r) => r.log_score)), log_uniform: mean(rows.map((r) => r.log_uniform)),
    favourite_won: mean(rows.map((r) => (r.winner_rank === 1 ? 1 : 0))),
    favourite_priced: mean(rows.map((r) => r.fav_p)),
    winner_in_top3: mean(rows.map((r) => (r.winner_rank <= 3 ? 1 : 0))),
    median_winner_rank: rows.map((r) => r.winner_rank).sort((a, b) => a - b)[Math.floor(rows.length / 2)],
    playoff_brier: mean(rows.map((r) => r.playoff_brier)), playoff_brier_uniform: mean(rows.map((r) => r.playoff_brier_uniform)),
    rows,
  };
}
fs.writeFileSync(outPath, JSON.stringify(out, null, 2));

const pc = (x) => (100 * x).toFixed(1) + "%";
for (const [fmt, s] of Object.entries(out)) {
  console.log(`\n================ OUTRIGHTS, ${fmt === "team" ? "4-PLAYER" : "MIXED DOUBLES"}: ${s.tournaments} tournaments`);
  console.log(`  Probability given to the eventual winner: ${pc(s.mean_p_winner)} on average (uniform guess ${pc(s.mean_p_uniform)})`);
  console.log(`  Log score (lower = better): model ${s.log_score.toFixed(3)} vs uniform ${s.log_uniform.toFixed(3)}`);
  console.log(`  Pre-event favourite won: ${pc(s.favourite_won)} (priced on average at ${pc(s.favourite_priced)})`);
  console.log(`  Winner was in the model's top 3: ${pc(s.winner_in_top3)} · median winner rank: ${s.median_winner_rank}`);
  console.log(`  Playoff qualification Brier: model ${s.playoff_brier.toFixed(3)} vs uniform ${s.playoff_brier_uniform.toFixed(3)}`);
  console.log("  Recent tournaments (winner: model probability, rank):");
  s.rows.slice(-12).forEach((r) => console.log(`    ${r.key.slice(0, 58).padEnd(58)} ${pc(r.p_winner).padStart(6)}  #${r.winner_rank}`));
}
