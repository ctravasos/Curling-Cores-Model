// Pricing engine: a line-by-line port of R/engine.R (simulate_final + price_from_final).
// tests/parity.R checks that this file and the R code give the same prices.
// Works in the browser (window.CurlingEngine) and in Node (module.exports).

(function (root) {
  "use strict";

  // End-result distribution from the hammer team's view for a rating edge.
  // Multinomial logit: P(level) ∝ exp(a + b * edge/100), baseline level has 0.
  function endDist(model, edge) {
    const x = edge / 100;
    const levels = model.levels;
    const eta = levels.map((l) => (l === model.baseline ? 0 : model.coef[l][0] + model.coef[l][1] * x));
    const mx = Math.max(...eta);
    const w = eta.map((e) => Math.exp(e - mx));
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
  function simulateFinal(endsTotal, start, distA, distB, concede, maxScore, maxExtra = 3) {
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
        const dist = h === 0 ? distA : distB;
        for (let a = 0; a < S; a++) for (let b = 0; b < S; b++) {
          const m = P[idx(a, b, h)];
          if (m === 0) continue;
          for (let j = 0; j < dist.p.length; j++) {
            const p = dist.p[j];
            if (p === 0) continue;
            const x = dist.pts[j];
            let na, nb;
            if (h === 0) { na = a + Math.max(x, 0); nb = b + Math.max(-x, 0); }
            else { nb = b + Math.max(x, 0); na = a + Math.max(-x, 0); }
            na = Math.min(na, maxScore); nb = Math.min(nb, maxScore);
            const nh = x === 0 ? h : x > 0 ? 1 - h : h;   // scorer gives up hammer; blank keeps it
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

  function teamRating(lineup, players, init) {
    if (!lineup || !lineup.length) return init;
    let s = 0;
    for (const id of lineup) { const p = players[String(id)]; s += p ? p.rating : init; }
    return s / lineup.length;
  }

  // Main entry. state = {end, a, b, hammer: "a" | "b" | null}; ratings = {a, b}.
  // hammer null -> 50/50 blend (before the coin toss / draw-to-the-button).
  function priceGame(data, ratings, state, opts = {}) {
    const M = data.model;
    const endsTotal = opts.endsTotal || M.ends_total;
    const distA = endDist(M, ratings.a - ratings.b);
    const distB = endDist(M, ratings.b - ratings.a);
    const run = (hA) => simulateFinal(endsTotal, { end: state.end, a: state.a, b: state.b, hammerA: hA },
                                      distA, distB, M.concede, M.max_score);
    let final;
    if (state.hammer === "a") final = run(true);
    else if (state.hammer === "b") final = run(false);
    else {
      const f1 = run(true), f2 = run(false);
      final = f1.map((v, i) => 0.5 * v + 0.5 * f2[i]);
    }
    return summarise(final, M.max_score + 1);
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

  function fmtAmerican(p) {
    const o = american(p);
    if (o === null) return "—";
    const r = Math.round(o);
    return r > 0 ? "+" + r : String(r);
  }

  const api = { endDist, simulateFinal, priceGame, teamRating, american, fmtAmerican, summarise };
  if (typeof module !== "undefined" && module.exports) module.exports = api;
  else root.CurlingEngine = api;
})(typeof window !== "undefined" ? window : globalThis);
