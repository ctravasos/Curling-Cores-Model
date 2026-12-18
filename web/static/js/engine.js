// Pricing engine: a line-by-line port of R/engine.R (simulate_final + price_from_final).
// tests/parity.R checks that this file and the R code give the same prices.
// Works in the browser (window.CurlingEngine) and in Node (module.exports).

(function (root) {
  "use strict";

  // End-result distribution from the hammer team's view for a rating edge.
  // Multinomial logit: P(level) ∝ exp(a + b * edge/100), baseline level has 0.
  // End-result distribution from the hammer team's view.
  //   edge  = hammer team rating minus opponent      level = matchup average minus 1500
  //   diffH = hammer team's lead before the end     endsLeft = ends left including this one
  // Mirrors make_end_dist() in R/models.R (state_features: lead capped at +-4, "late" = 3 or fewer ends left).
  const STATE_CAP = 4;
  function endDist(model, edge, level = 0, endsTotal = 8, diffH = 0, endsLeft = 8) {
    const sdRaw = Math.max(-STATE_CAP, Math.min(STATE_CAP, diffH));
    const late = endsLeft <= 3 ? 1 : 0;
    // Calibration scale per format: 8-end (Slams) and 10-end (World Curling) games differ
    const sc = endsTotal >= 10 ? (model.edge_scale10 ?? model.edge_scale ?? 1) : (model.edge_scale ?? 1);
    const ten = endsTotal >= 10 ? 1 : 0, e100 = (edge * sc) / 100;
    const v = { "(Intercept)": 1, edge100: e100, level100: level / 100, ten, edge_ten: ten * e100,
                sd: sdRaw / 2, sd_abs: Math.abs(sdRaw) / 2, late, sd_late: late * sdRaw / 2, sd_edge: (sdRaw / 2) * e100 };
    const levels = model.levels;
    const eta = levels.map((l) => {
      if (l === model.baseline) return 0;
      const c = model.coef[l]; let s = 0;
      for (const k in c) s += c[k] * (v[k] ?? 0);
      return s;
    });
    const tau = model.spread_tau || 0;                    // spread calibration from R
    const eta2 = eta.map((e, i) => e + tau * Math.abs(Number(levels[i])));
    const mx = Math.max(...eta2);
    const w = eta2.map((e) => Math.exp(e - mx));
    const s = w.reduce((a, b) => a + b, 0);
    return { pts: levels.map(Number), p: w.map((v) => v / s) };
  }

  function concedeProb(c, k, deficit, endsLeft, trailerHammer) {
    if (k < c.min_end || deficit < c.min_deficit) return 0;
    const tabH = c.tab[trailerHammer ? 1 : 0];
    const l = Math.min(Math.max(endsLeft, 1), tabH.length) - 1;
    const row = tabH[l];
    return row[Math.min(deficit, row.length) - 1];
  }

  // Distribution over final (scoreA, scoreB). Returns a flat Float64Array of S*S, index a*S + b.
  // start = {end, a, b, hammerA}; distA/distB = endDist() for when A / B has hammer.
  // blankKeeps: true = 4-player (blank keeps hammer); false = mixed doubles (blank passes it)
  // distA / distB: either a fixed distribution {pts, p} or a function (k, diffH) -> {pts, p}
  function simulateFinal(endsTotal, start, distA, distB, concede, maxScore, maxExtra = 3, blankKeeps = true) {
    const getD = (d, k, dh) => (typeof d === "function" ? d(k, dh) : d);
    const S = maxScore + 1;
    const idx = (a, b, h) => (h * S + a) * S + b;   // h: 0 = A has hammer, 1 = B
    let P = new Float64Array(2 * S * S);
    P[idx(start.a, start.b, start.hammerA ? 0 : 1)] = 1;
    const final = new Float64Array(S * S);
    const lastEnd = endsTotal + maxExtra;

    for (let k = start.end; k <= lastEnd; k++) {
      if (k > endsTotal) {          // regulation over: absorb non-tied states
        let left = 0;
        for (let a = 0; a < S; a++) for (let b = 0; b < S; b++) {
          const m = P[idx(a, b, 0)] + P[idx(a, b, 1)];
          if (a !== b) { final[a * S + b] += m; P[idx(a, b, 0)] = 0; P[idx(a, b, 1)] = 0; }
          else left += m;
        }
        if (left < 1e-12) break;
      }
      if (concede && k <= endsTotal && k > 1) {   // concession before end k
        for (let a = 0; a < S; a++) for (let b = 0; b < S; b++) {
          if (a === b) continue;
          for (let h = 0; h < 2; h++) {
            const i = idx(a, b, h), m = P[i];
            if (m === 0) continue;
            const trailerHammer = (a < b && h === 0) || (b < a && h === 1);
            const pc = concedeProb(concede, k, Math.abs(a - b), endsTotal - k + 1, trailerHammer);
            if (pc > 0) { final[a * S + b] += m * pc; P[i] = m * (1 - pc); }
          }
        }
      }
      const Pn = new Float64Array(2 * S * S);    // play end k
      for (let h = 0; h < 2; h++) {
        for (let a = 0; a < S; a++) for (let b = 0; b < S; b++) {
          const m = P[idx(a, b, h)];
          if (m === 0) continue;
          const dist = getD(h === 0 ? distA : distB, k, h === 0 ? a - b : b - a);
          for (let j = 0; j < dist.p.length; j++) {
            const p = dist.p[j];
            if (p === 0) continue;
            const x = dist.pts[j];
            let na, nb;
            if (h === 0) { na = a + Math.max(x, 0); nb = b + Math.max(-x, 0); }
            else { nb = b + Math.max(x, 0); na = a + Math.max(-x, 0); }
            na = Math.min(na, maxScore); nb = Math.min(nb, maxScore);
            // scorer gives up hammer; a blank keeps it (4-player) or passes it (doubles)
            const nh = x === 0 ? (blankKeeps ? h : 1 - h) : x > 0 ? 1 - h : h;
            Pn[idx(na, nb, nh)] += m * p;
          }
        }
      }
      P = Pn;
    }
    // Tied mass left after maxExtra: split the win 50/50
    for (let a = 0; a < S - 1; a++) {
      const m = P[idx(a, a, 0)] + P[idx(a, a, 1)];
      if (m > 0) { final[(a + 1) * S + a] += m / 2; final[a * S + a + 1] += m / 2; }
    }
    return final;
  }

  // Team rating = mean of the line-up's individual ratings. key = "rating" (4-player)
  // or "rating_md" (mixed doubles).
  // Optional model M: weights as in R team_rating(). A 4-player line-up is ordered
  // fourth (last thrower) / third / second / lead and weighted M.pos_w (lead..fourth);
  // each player is also weighted by experience (games + 1) / (games + 1 + M.shrink_k).
  function teamRating(lineup, players, init, key = "rating", M = null) {
    if (!lineup || !lineup.length) return init;
    const gkey = key === "rating_md" ? "games_md" : "games";
    let s = 0, ws = 0;
    lineup.forEach((id, i) => {
      const p = players[String(id)];
      const r = p ? (p[key] ?? p.rating) : init;
      let w = 1;
      if (M) {
        const pw = M.pos_w || [1, 1, 1, 1];
        w = lineup.length === 4 ? pw[3 - i] : pw.reduce((a, b) => a + b, 0) / pw.length;
        const g = p ? (p[gkey] || 0) : 0, k = M.shrink_k || 0;
        if (k > 0) w *= (g + 1) / (g + 1 + k);
      }
      s += w * r; ws += w;
    });
    return s / ws;
  }

  // Main entry. M = one format's model (data.models.team or data.models.mixed).
  // state = {end, a, b, hammer: "a" | "b" | null}; ratings = {a, b}.
  // hammer null -> 50/50 blend (before the coin toss / draw-to-the-button).
  function priceGame(M, ratings, state, opts = {}) {
    const endsTotal = opts.endsTotal || M.ends_total;
    const level = (ratings.a + ratings.b) / 2 - (M.init_rating || 1500);
    // Distribution depends on the lead and how late it is: cache per (lead, late)
    const stateDist = (edge) => {
      const cache = {};
      return (k, dh) => {
        const left = endsTotal - k + 1;
        const key = Math.max(-STATE_CAP, Math.min(STATE_CAP, dh)) + "|" + (left <= 3 ? 1 : 0);
        return cache[key] || (cache[key] = endDist(M, edge, level, endsTotal, dh, left));
      };
    };
    const distA = stateDist(ratings.a - ratings.b);
    const distB = stateDist(ratings.b - ratings.a);
    const run = (hA) => simulateFinal(endsTotal, { end: state.end, a: state.a, b: state.b, hammerA: hA },
                                      distA, distB, M.concede, M.max_score, 3, M.blank_keeps !== false);
    let final;
    if (state.hammer === "a") final = run(true);
    else if (state.hammer === "b") final = run(false);
    else {
      const f1 = run(true), f2 = run(false);
      final = f1.map((v, i) => 0.5 * v + 0.5 * f2[i]);
    }
    // Pregame margin calibration per game length (fitted in R; see compress_margins)
    const S = M.max_score + 1;
    const pregame = state.end === 1 && state.a === 0 && state.b === 0;
    const w = endsTotal >= 10 ? (M.margin_shrink10 || 0) : (M.margin_shrink || 0);
    return summarise(pregame && w ? compressMargins(final, S, w) : final, S);
  }

  // Move a share w of every final score decided by 2+ to the same total, same winner,
  // smallest-margin score. Moneyline and totals unchanged; mirrors compress_margins() in R.
  function compressMargins(final, S, w) {
    const out = Float64Array.from(final);
    for (let a = 0; a < S; a++) for (let b = 0; b < S; b++) {
      const p = final[a * S + b], m = a - b, t = a + b;
      if (!p || Math.abs(m) <= 1) continue;
      const tm = t % 2 === 1 ? 1 : 2;
      const na = m > 0 ? (t + tm) / 2 : (t - tm) / 2, nb = t - na;
      out[a * S + b] -= w * p; out[na * S + nb] += w * p;
    }
    return out;
  }

  function summarise(final, S) {
    const marginP = {}, totalP = {};
    let pA = 0, expM = 0, expT = 0;
    for (let a = 0; a < S; a++) for (let b = 0; b < S; b++) {
      const p = final[a * S + b];
      if (!p) continue;
      const m = a - b, t = a + b;
      marginP[m] = (marginP[m] || 0) + p;
      totalP[t] = (totalP[t] || 0) + p;
      if (m > 0) pA += p;
      expM += p * m; expT += p * t;
    }
    // P(A margin + line > 0), e.g. line -1.5 -> A wins by 2+
    const spread = (line) => Object.entries(marginP).reduce((s, [m, p]) => s + (Number(m) + line > 0 ? p : 0), 0);
    const over = (line) => Object.entries(totalP).reduce((s, [t, p]) => s + (Number(t) > line ? p : 0), 0);
    return { pA, expMargin: expM, expTotal: expT, marginP, totalP, spread, over };
  }

  function american(p) {
    if (!(p > 0 && p < 1)) return null;
    return p >= 0.5 ? -100 * p / (1 - p) : 100 * (1 - p) / p;
  }

  // Fair decimal odds (European books): 1 / p. Two decimals; whole numbers above 100.
  function fmtDecimal(p) {
    if (!(p > 0 && p < 1)) return "—";
    const d = 1 / p;
    return d >= 100 ? d.toFixed(0) : d.toFixed(2);
  }

  function fmtAmerican(p) {
    const o = american(p);
    if (o === null) return "—";
    const r = Math.round(o);
    return r > 0 ? "+" + r : String(r);
  }

  // ------------------------------------------------------------------ Outrights
  // Monte Carlo of a whole tournament. Each game's win probability comes from the exact
  // engine (pregame, hammer 50/50), cached per pair, so the simulation itself is cheap.
  //
  // ev = {
  //   teams: [{id, name, rating}],
  //   games: [{a, b, stage: "rr" | "qf" | "sf" | "f", winner: id | null, group?}],  // known RR + finished playoff results
  //   format: {qualify: 6, byes: 2}   // top `qualify` from the round robin; seeds 1..byes skip the QF
  // }
  // Returns {id: {win, final, semi, playoffs}} as probabilities.
  function simulateTournament(M, ev, nSims = 10000, rng = Math.random) {
    const ids = ev.teams.map((t) => t.id);
    const rating = Object.fromEntries(ev.teams.map((t) => [t.id, t.rating]));
    const pCache = {};
    const pWin = (a, b) => {      // P(a beats b)
      const k = a + "|" + b;
      if (pCache[k] === undefined) {
        const p = priceGame(M, { a: rating[a], b: rating[b] }, { end: 1, a: 0, b: 0, hammer: null }).pA;
        pCache[k] = p; pCache[b + "|" + a] = 1 - p;
      }
      return pCache[k];
    };
    const play = (a, b) => (rng() < pWin(a, b) ? a : b);
    const fmt = ev.format || { qualify: 6, byes: 2 };
    const groups = [...new Set(ev.teams.map((t) => t.group || "all"))];
    const groupOf = Object.fromEntries(ev.teams.map((t) => [t.id, t.group || "all"]));

    // Known playoff results by stage (if the playoffs have started)
    const known = { qf: [], sf: [], f: [] };
    ev.games.filter((g) => g.stage !== "rr" && g.winner != null).forEach((g) => known[g.stage] && known[g.stage].push(g));
    const rrGames = ev.games.filter((g) => g.stage === "rr");
    const rrDone = rrGames.every((g) => g.winner != null);
    const seedsKnown = ev.seeds && ev.seeds.length ? ev.seeds : null;   // fixed seeding once the RR is over

    const out = Object.fromEntries(ids.map((id) => [id, { win: 0, final: 0, semi: 0, playoffs: 0 }]));
    for (let s = 0; s < nSims; s++) {
      let seeds;
      if (seedsKnown) seeds = seedsKnown;
      else {
        const w = Object.fromEntries(ids.map((id) => [id, 0]));
        for (const g of rrGames) w[g.winner != null ? g.winner : play(g.a, g.b)]++;
        // Rank by wins; ties broken at random (stand-in for draw-shot challenge / head-to-head)
        const tieKey = Object.fromEntries(ids.map((id) => [id, rng()]));
        const rank = (arr) => arr.sort((x, y) => w[y] - w[x] || tieKey[y] - tieKey[x]);
        if (groups.length > 1) {
          // Pools: interleave pool standings so pool winners seed first
          const per = groups.map((g) => rank(ids.filter((id) => groupOf[id] === g)));
          seeds = [];
          for (let i = 0; seeds.length < ids.length; i++) per.forEach((p) => p[i] !== undefined && seeds.push(p[i]));
        } else seeds = rank([...ids]);
      }
      const q = seeds.slice(0, fmt.qualify);
      q.forEach((id) => out[id].playoffs++);
      const byes = q.slice(0, fmt.byes), rest = q.slice(fmt.byes);
      // Quarterfinals: best remaining vs worst remaining
      const qfWinners = [];
      for (let i = 0; i < rest.length / 2; i++) {
        const a = rest[i], b = rest[rest.length - 1 - i];
        const k = known.qf.find((g) => (g.a === a && g.b === b) || (g.a === b && g.b === a));
        qfWinners.push(k ? k.winner : play(a, b));
      }
      // Semis: re-seed so the top seed plays the lowest remaining
      const semis = [...byes, ...qfWinners];
      semis.sort((x, y) => q.indexOf(x) - q.indexOf(y));
      semis.forEach((id) => out[id].semi++);
      const fin = [];
      for (let i = 0; i < semis.length / 2; i++) {
        const a = semis[i], b = semis[semis.length - 1 - i];
        const k = known.sf.find((g) => (g.a === a && g.b === b) || (g.a === b && g.b === a));
        fin.push(k ? k.winner : play(a, b));
      }
      fin.forEach((id) => out[id].final++);
      let champ;
      if (fin.length === 2) {
        const k = known.f.find((g) => (g.a === fin[0] && g.b === fin[1]) || (g.a === fin[1] && g.b === fin[0]));
        champ = k ? k.winner : play(fin[0], fin[1]);
      } else champ = fin[0];
      out[champ].win++;
    }
    for (const id of ids) for (const k in out[id]) out[id][k] /= nSims;
    return out;
  }

  // Small seeded RNG so outrights don't jump around on every page load
  function mulberry32(seed) {
    return function () {
      seed |= 0; seed = (seed + 0x6d2b79f5) | 0;
      let t = Math.imul(seed ^ (seed >>> 15), 1 | seed);
      t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
      return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
    };
  }

  const api = { endDist, simulateFinal, priceGame, teamRating, american, fmtAmerican, fmtDecimal, summarise,
                simulateTournament, mulberry32 };
  if (typeof module !== "undefined" && module.exports) module.exports = api;
  else root.CurlingEngine = api;
})(typeof window !== "undefined" ? window : globalThis);
