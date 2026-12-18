// Accuracy tests: predictions and scoring with the website's engine.
// Called by tests/accuracy.R:  node tests/accuracy.js <input.json> <output.json>
"use strict";
const E = require("../web/static/js/engine.js");
const fs = require("fs");
const [inPath, outPath] = process.argv.slice(2);
const D = JSON.parse(fs.readFileSync(inPath, "utf8"));

// ---------------------------------------------------------------- scoring helpers
const clamp = (p) => Math.min(1 - 1e-6, Math.max(1e-6, p));
const logloss = (p, y) => -(y * Math.log(clamp(p)) + (1 - y) * Math.log(1 - clamp(p)));
function score(ps, ys) {
  const n = ys.length;
  if (!n) return { n: 0 };
  let ll = 0, br = 0, acc = 0;
  for (let i = 0; i < n; i++) { ll += logloss(ps[i], ys[i]); br += (ps[i] - ys[i]) ** 2; acc += (ps[i] >= 0.5) === (ys[i] === 1) ? 1 : 0; }
  return { n, logloss: ll / n, brier: br / n, accuracy: acc / n };
}
// Calibration for win probabilities: favourite's probability vs how often it won
function calibFav(ps, ys) {
  const bins = {};
  ps.forEach((p, i) => {
    const f = Math.max(p, 1 - p), won = p >= 0.5 ? ys[i] : 1 - ys[i];
    const lo = Math.min(0.95, Math.floor(f * 20) / 20);
    const k = lo.toFixed(2);
    (bins[k] = bins[k] || { n: 0, pred: 0, act: 0 });
    bins[k].n++; bins[k].pred += f; bins[k].act += won;
  });
  return Object.keys(bins).sort().map((k) => ({ bin: `${k}-${(+k + 0.05).toFixed(2)}`, n: bins[k].n,
    predicted: bins[k].pred / bins[k].n, actual: bins[k].act / bins[k].n }));
}
// Calibration for any probability (over / cover), 10 bins
function calib(ps, ys) {
  const bins = {};
  ps.forEach((p, i) => {
    const k = Math.min(9, Math.floor(p * 10));
    (bins[k] = bins[k] || { n: 0, pred: 0, act: 0 });
    bins[k].n++; bins[k].pred += p; bins[k].act += ys[i];
  });
  return Object.keys(bins).map(Number).sort((a, b) => a - b).map((k) => ({ bin: `${k / 10}-${(k + 1) / 10}`,
    n: bins[k].n, predicted: bins[k].pred / bins[k].n, actual: bins[k].act / bins[k].n }));
}
// Ranked probability score of a pmf (array) for an observed category index
function rps(pmf, obs) {
  let F = 0, s = 0;
  for (let k = 0; k < pmf.length - 1; k++) { F += pmf[k]; const O = k >= obs ? 1 : 0; s += (F - O) ** 2; }
  return s / (pmf.length - 1);
}
const toPmf = (obj, lo, hi) => {
  const a = new Array(hi - lo + 1).fill(0);
  for (const [k, p] of Object.entries(obj)) a[Math.min(hi, Math.max(lo, Number(k))) - lo] += p;
  return a;
};
const mean = (xs) => xs.reduce((a, b) => a + b, 0) / Math.max(1, xs.length);

// ---------------------------------------------------------------- predictions
const R = { team: newAcc(), mixed: newAcc() };
function newAcc() {
  return { groups: {},
           ml: { y: [], coin: [], hammer: [], elo: [], model5050: [], modelH: [], yH: [], hammerH: [], eloH: [], modelHH: [] },
           spread: { "1.5": { p: [], b: [], y: [] }, "2.5": { p: [], b: [], y: [] } },
           total: { p: [], b: [], y: [] }, rpsT: { m: [], b: [] }, rpsM: { m: [], b: [] }, mae: { m: [], b: [] },
           totMean: { m: [], y: [] }, sp8: { p: [], y: [] }, sp10: { p: [], y: [] },
           live: {}, liveAll: { p: [], y: [], peq: [] }, n: 0, seasons: {} };
}
const liveBucket = (endsLeft) => (endsLeft <= 0 ? "extra ends" : endsLeft <= 2 ? "1-2 ends left" : endsLeft <= 5 ? "3-5 ends left" : "6+ ends left");

for (const c of D.cases) {
  const key = `${c.fmt}_${c.season}`;
  const M = D.models[key], Bs = D.base[key], B = Bs[String(c.ends)] || Bs["8"];
  if (!M || !B) continue;
  const A = R[c.fmt]; A.n++; A.seasons[c.season] = (A.seasons[c.season] || 0) + 1;
  const ratings = { a: c.ra, b: c.rb }, opt = { endsTotal: c.ends };
  const y = c.sa > c.sb ? 1 : 0;
  const hk = c.h === true ? "a" : c.h === false ? "b" : null;
  const p0 = E.priceGame(M, ratings, { end: 1, a: 0, b: 0, hammer: null }, opt);
  const ph = hk ? E.priceGame(M, ratings, { end: 1, a: 0, b: 0, hammer: hk }, opt) : p0;

  // Breakdowns: moneyline (hammer known when available), favourite -1.5, total at the usual line
  {
    const pm = hk ? ph.pA : p0.pA, fA = pm >= 0.5, fm = fA ? c.sa - c.sb : c.sb - c.sa;
    const sp = fA ? ph.spread(-1.5) : 1 - ph.spread(1.5);
    const L = Math.floor(B.mean_total) + 0.5;
    const keys = [`pool: ${c.pool}`, `source: ${c.src}`, `stage: ${c.stage}`, `season: ${c.season}-${String((c.season + 1) % 100).padStart(2, "0")}`];
    for (const k of keys) {
      const G = (A.groups[k] = A.groups[k] || { ml: [], mly: [], sp: [], spy: [], to: [], toy: [], tm: [], ty: [] });
      G.ml.push(pm); G.mly.push(y); G.sp.push(sp); G.spy.push(fm > 1.5 ? 1 : 0);
      G.to.push(ph.over(L)); G.toy.push(c.sa + c.sb > L ? 1 : 0); G.tm.push(ph.expTotal); G.ty.push(c.sa + c.sb);
    }
  }

  // Moneyline: all games (hammer unknown) and the subset with hammer known
  A.ml.y.push(y); A.ml.coin.push(0.5); A.ml.model5050.push(p0.pA);
  if (hk) {
    A.ml.yH.push(y); A.ml.modelHH.push(ph.pA); A.ml.eloH.push(c.elo);
    A.ml.hammerH.push(hk === "a" ? Bs.hammer_win : 1 - Bs.hammer_win);
  }

  // Spread: model favourite to cover -1.5 / -2.5
  const favA = ph.pA >= 0.5, favMargin = favA ? c.sa - c.sb : c.sb - c.sa;
  { const p15 = favA ? ph.spread(-1.5) : 1 - ph.spread(1.5); const bucket = c.ends >= 10 ? A.sp10 : A.sp8;
    bucket.p.push(p15); bucket.y.push(favMargin > 1.5 ? 1 : 0); }
  for (const L of [1.5, 2.5]) {
    const p = favA ? ph.spread(-L) : 1 - ph.spread(L);
    A.spread[L.toFixed(1)].p.push(p); A.spread[L.toFixed(1)].b.push(B.cover[L.toFixed(1)]);
    A.spread[L.toFixed(1)].y.push(favMargin > L ? 1 : 0);
  }

  // Totals: three lines around the usual total for this format
  const tot = c.sa + c.sb, mid = Math.floor(B.mean_total) + 0.5;
  for (const L of [mid - 1, mid, mid + 1]) {
    const bOver = B.total_hist.reduce((s, p, t) => s + (t > L ? p : 0), 0);
    A.total.p.push(ph.over(L)); A.total.b.push(bOver); A.total.y.push(tot > L ? 1 : 0);
  }

  // Full distributions
  A.rpsT.m.push(rps(toPmf(ph.totalP, 0, 30), Math.min(30, tot)));
  A.rpsT.b.push(rps(B.total_hist, Math.min(30, tot)));
  const mg = Math.max(-25, Math.min(25, c.sa - c.sb));
  A.rpsM.m.push(rps(toPmf(ph.marginP, -25, 25), mg + 25));
  A.rpsM.b.push(rps(B.margin_hist, mg + 25));
  A.mae.m.push(Math.abs(ph.expTotal - tot)); A.mae.b.push(Math.abs(B.mean_total - tot));
  A.totMean.m.push(ph.expTotal); A.totMean.y.push(tot);

  // Live: after each end (needs first-end hammer to track hammer)
  if (hk) {
    let a = 0, b = 0, h = hk;
    const blankKeeps = M.blank_keeps !== false;
    for (let k = 1; k < c.ls.length; k++) {
      const [pa, pb] = c.ls[k - 1];
      a += pa; b += pb;
      if (pa > 0) h = "b"; else if (pb > 0) h = "a"; else if (!blankKeeps) h = h === "a" ? "b" : "a";
      const st = { end: k + 1, a, b, hammer: h };
      const p = E.priceGame(M, ratings, st, opt).pA;
      const peq = E.priceGame(M, { a: 1500, b: 1500 }, st, opt).pA;
      const bk = liveBucket(c.ends - k);
      (A.live[bk] = A.live[bk] || { p: [], y: [], peq: [] });
      A.live[bk].p.push(p); A.live[bk].y.push(y); A.live[bk].peq.push(peq);
      A.liveAll.p.push(p); A.liveAll.y.push(y); A.liveAll.peq.push(peq);
    }
  }
}

// ---------------------------------------------------------------- summary
const out = {};
for (const [fmt, A] of Object.entries(R)) {
  if (!A.n) continue;
  const s = {
    games: A.n, by_season: A.seasons,
    moneyline_all: { coin: score(A.ml.coin, A.ml.y), model: score(A.ml.model5050, A.ml.y) },
    moneyline_hammer_known: { hammer_only: score(A.ml.hammerH, A.ml.yH), elo: score(A.ml.eloH, A.ml.yH), model: score(A.ml.modelHH, A.ml.yH) },
    calibration_moneyline: calibFav(A.ml.modelHH.length ? A.ml.modelHH : A.ml.model5050, A.ml.modelHH.length ? A.ml.yH : A.ml.y),
    spread: Object.fromEntries(Object.entries(A.spread).map(([L, v]) => [L, { model: score(v.p, v.y), baseline: score(v.b, v.y),
      cover_rate: mean(v.y), model_mean: mean(v.p) }])),
    calibration_spread: calib([...A.spread["1.5"].p, ...A.spread["2.5"].p], [...A.spread["1.5"].y, ...A.spread["2.5"].y]),
    totals: { model: score(A.total.p, A.total.y), baseline: score(A.total.b, A.total.y) },
    spread15_by_format: { "8": { n: A.sp8.y.length, priced: mean(A.sp8.p), covered: mean(A.sp8.y), brier: score(A.sp8.p, A.sp8.y).brier },
                          "10": { n: A.sp10.y.length, priced: mean(A.sp10.p), covered: mean(A.sp10.y), brier: score(A.sp10.p, A.sp10.y).brier } },
    calibration_totals: calib(A.total.p, A.total.y),
    distribution: { rps_total: { model: mean(A.rpsT.m), baseline: mean(A.rpsT.b) },
                    rps_margin: { model: mean(A.rpsM.m), baseline: mean(A.rpsM.b) },
                    mae_total: { model: mean(A.mae.m), baseline: mean(A.mae.b) },
                    mean_total: { predicted: mean(A.totMean.m), actual: mean(A.totMean.y) } },
    live: Object.fromEntries(Object.entries(A.live).map(([k, v]) => [k, { model: score(v.p, v.y), no_ratings: score(v.peq, v.y) }])),
    live_all: { model: score(A.liveAll.p, A.liveAll.y), no_ratings: score(A.liveAll.peq, A.liveAll.y) },
    calibration_live: calibFav(A.liveAll.p, A.liveAll.y),
    breakdown: Object.fromEntries(Object.entries(A.groups).sort().map(([k, G]) => [k, {
      n: G.mly.length, ml_logloss: score(G.ml, G.mly).logloss, fav_won: score(G.ml, G.mly).accuracy,
      fav_priced: mean(G.ml.map((p) => Math.max(p, 1 - p))),
      spread_priced: mean(G.sp), spread_covered: mean(G.spy), spread_brier: score(G.sp, G.spy).brier,
      total_pred: mean(G.tm), total_actual: mean(G.ty), total_brier: score(G.to, G.toy).brier }])),
  };
  out[fmt] = s;
}
fs.writeFileSync(outPath, JSON.stringify(out, null, 2));

// ---------------------------------------------------------------- report
const f3 = (x) => (x === undefined ? "  -  " : x.toFixed(3));
const pc = (x) => (100 * x).toFixed(1) + "%";
const d0 = (x) => x.toFixed(2);
for (const [fmt, s] of Object.entries(out)) {
  console.log(`\n================ ${fmt === "team" ? "4-PLAYER" : "MIXED DOUBLES"}: ${s.games} test games ${JSON.stringify(s.by_season)}`);
  console.log("\nMoneyline (log loss / Brier / favourite won)   lower log loss & Brier = better");
  const row = (lab, x) => console.log(`  ${lab.padEnd(28)} ${f3(x.logloss)}  ${f3(x.brier)}  ${x.accuracy !== undefined ? pc(x.accuracy) : ""}  n=${x.n}`);
  row("coin flip", s.moneyline_all.coin); row("model, hammer unknown", s.moneyline_all.model);
  row("hammer only (hammer known)", s.moneyline_hammer_known.hammer_only);
  row("Elo (hammer known)", s.moneyline_hammer_known.elo); row("model (hammer known)", s.moneyline_hammer_known.model);
  console.log("  calibration (favourite's price -> how often it won):");
  s.calibration_moneyline.forEach((b) => console.log(`    ${b.bin}  n=${String(b.n).padStart(4)}  priced ${pc(b.predicted)}  won ${pc(b.actual)}`));
  console.log("\nSpread: favourite covers   (Brier, model vs historical rate)");
  for (const [L, v] of Object.entries(s.spread)) console.log(`  -${L}:  model ${f3(v.model.brier)}  baseline ${f3(v.baseline.brier)}   priced avg ${pc(v.model_mean)}  covered ${pc(v.cover_rate)}`);
  s.calibration_spread.forEach((b) => console.log(`    ${b.bin.padEnd(8)} n=${String(b.n).padStart(4)}  priced ${pc(b.predicted)}  covered ${pc(b.actual)}`));
  console.log("\nTotals over/under   (Brier, model vs historical over rate)");
  console.log(`  model ${f3(s.totals.model.brier)}  baseline ${f3(s.totals.baseline.brier)}   n=${s.totals.model.n}`);
  s.calibration_totals.forEach((b) => console.log(`    ${b.bin.padEnd(8)} n=${String(b.n).padStart(4)}  priced ${pc(b.predicted)}  over ${pc(b.actual)}`));
  const d = s.distribution;
  console.log(`\nMean total: predicted ${d0(d.mean_total.predicted)}  actual ${d0(d.mean_total.actual)}`);
  console.log(`Distributions (lower = better):  total RPS model ${f3(d.rps_total.model)} vs ${f3(d.rps_total.baseline)} | margin RPS ${f3(d.rps_margin.model)} vs ${f3(d.rps_margin.baseline)} | total MAE ${d.mae_total.model.toFixed(2)} vs ${d.mae_total.baseline.toFixed(2)}`);
  console.log("\nLive win probability (log loss / favourite won): model vs same engine without ratings");
  for (const k of ["6+ ends left", "3-5 ends left", "1-2 ends left", "extra ends"]) {
    const v = s.live[k]; if (!v) continue;
    console.log(`  ${k.padEnd(15)} model ${f3(v.model.logloss)} ${pc(v.model.accuracy)}   no ratings ${f3(v.no_ratings.logloss)} ${pc(v.no_ratings.accuracy)}   n=${v.model.n}`);
  }
  console.log("\nBreakdown                 n   ML logloss  fav priced/won   -1.5 priced/covered   total pred/actual");
  for (const [k, b] of Object.entries(s.breakdown))
    console.log(`  ${k.padEnd(22)} ${String(b.n).padStart(4)}   ${f3(b.ml_logloss)}     ${pc(b.fav_priced)} / ${pc(b.fav_won)}    ${pc(b.spread_priced)} / ${pc(b.spread_covered)}        ${b.total_pred.toFixed(2)} / ${b.total_actual.toFixed(2)}`);
  console.log("  calibration (live):");
  s.calibration_live.forEach((b) => console.log(`    ${b.bin}  n=${String(b.n).padStart(5)}  priced ${pc(b.predicted)}  won ${pc(b.actual)}`));
}
