/*
 * Akamedika Learn: paired versus independent groups.
 *
 * The same people are measured twice (before and after, correlation rho between
 * the two measurements, true mean change delta). Every experiment is analysed
 * with the paired t-test and with an independent-samples t-test (Welch or
 * Student): the same mean difference, but different standard errors, intervals
 * and power. The panels show the population, the latest experiment, the
 * intervals of recent experiments, the power (or the false alarm rate when
 * delta = 0) and the standard error ratio sqrt(1 - rho).
 *
 *     AkmLearn.paired(element, config)        (needs stats.js and ui.js)
 */
(function (root) {
    "use strict";

    var A = root.AkmLearn = root.AkmLearn || {};

    A.paired = function (rootEl, cfg) {
        if (typeof rootEl === "string") rootEl = document.getElementById(rootEl);
        if (!rootEl) return;
        var S = A.stats, U = A.ui, T = cfg.T, COL = U.COL, loc = cfg.locale || "tr-TR";
        var C = { before: COL.dark, after: COL.purple, paired: COL.primary, indep: COL.grey,
                  truth: COL.orange, zero: "#9aa3ad" };
        var student = cfg.indepTest === "student";
        var TESTS = [
            { id: "paired", name: T.pairedT, col: C.paired, run: function (e) { return S.pairedT(e.x, e.y); } },
            { id: "indep", name: student ? T.studentT : T.welchT, col: C.indep,
              run: function (e) { return student ? S.studentT(e.y, e.x) : S.welchT(e.y, e.x); } }];
        var KEEP = 20;          // experiments shown in the interval panel
        var d = cfg.digits;     // decimals of the measurements; differences and SEs get one more

        var P = { rho: cfg.rho, delta: cfg.delta, n: cfg.n, scenario: "settings" };
        var st = { total: 0, rej: [0, 0], seSum: [0, 0], hist: [], last: null, anim: null,
                   busy: false, auto: false, rhoObs: {} };

        // ---------------- layout ----------------
        rootEl.innerHTML = "";
        rootEl.className = "akml";
        var style = U.el("style");
        style.textContent = U.CSS;
        rootEl.appendChild(style);

        var bar = U.el("div", "akml-bar");
        var bOne = U.el("button", "akml-main", "▶ " + T.one);
        var adds = [10, 100, 1000, 5000];
        var bAdd = adds.map(function (m) { return U.el("button", "", "+" + m.toLocaleString(loc)); });
        var bAuto = U.el("button", "", "⟳ " + T.auto);
        var bReset = U.el("button", "", T.reset);
        [bOne].concat(bAdd, [bAuto, bReset]).forEach(function (b) { bar.appendChild(b); });
        rootEl.appendChild(bar);

        var sbar = U.el("div", "akml-bar");
        sbar.appendChild(U.el("span", "akml-lbl", T.scenarios));
        var sBtns = cfg.presets.map(function (ps) {
            var b = U.el("button", "", ps.name);
            b.title = ps.desc;
            b.addEventListener("click", function () { applyPreset(ps); });
            sbar.appendChild(b);
            return b;
        });
        rootEl.appendChild(sbar);
        var scen = U.el("div", "akml-note", "");
        rootEl.appendChild(scen);

        var pPop = U.panel(rootEl, "", 130);
        var pLast = U.panel(rootEl, "", 190);
        var say = U.el("div", "akml-say", T.start);
        rootEl.appendChild(say);
        var pCI = cfg.showCI ? U.panel(rootEl, "", 28 + 9 * KEEP) : null;
        var pRate = U.panel(rootEl, "", 40 + 34 * TESTS.length);
        var pRho = cfg.showRho ? U.panel(rootEl, T.rhoTitle, 160) : null;
        // an empty R list arrives as [], whose .pop is a function: U.help takes text only
        var HELP = cfg.help || {};
        U.help(pPop, HELP.pop, T.helpSummary);
        U.help(pLast, HELP.last, T.helpSummary);
        U.help(pCI, HELP.ci, T.helpSummary);
        U.help(pRate, HELP.rate, T.helpSummary);
        U.help(pRho, HELP.rho, T.helpSummary);
        var panels = [pPop, pLast, pCI, pRate, pRho].filter(Boolean);
        var W = 680;
        function setup() { panels.forEach(function (pn) { W = U.setupCanvas(pn, rootEl); }); }
        setup();

        // ---------------- model ----------------
        function h0() { return Math.abs(P.delta) < 1e-12; }
        function sdDiff() { return cfg.sigma * Math.sqrt(2 * (1 - P.rho)); }
        function fmtV(v) { return U.fmt(v, d); }
        function fmtD(v) { return U.fmt(v, d + 1); }
        // percentages with as many decimals as needed (alpha = 0.001: 0.05%-0.15%)
        function pctExact(p) {
            var v = 100 * p;
            for (var k = 1; k < 4; k++) if (Math.abs(Number(U.fmt(v, k)) - v) < 1e-9) return U.fmt(v, k);
            return U.fmt(v, 4);
        }
        var levelPct = pctExact(1 - cfg.alpha).replace(/\.0$/, "");
        var dR = cfg.alpha < 0.01 ? 2 : 1;
        function bradley() { return [cfg.alpha * 0.5, cfg.alpha * 1.5]; }
        // experiments needed before the tests are judged (see robust.js)
        function minExp() { return h0() ? Math.max(200, Math.ceil(10 / cfg.alpha - 1e-9)) : 200; }
        function needMoreText() { return U.tpl(T.needMore, { n: minExp().toLocaleString(loc) }); }
        function verdict(j) {
            var b = bradley(), r = st.rej[j] / st.total, ci = U.wilson(st.rej[j], st.total);
            if (r >= b[0] && r <= b[1]) return "ok";
            if (ci[0] > b[1]) return "liberal";
            if (ci[1] < b[0]) return "conservative";
            return "borderline";
        }
        // confidence interval at level 1 - alpha (so that it excludes 0 exactly when p < alpha),
        // computed only for the experiments that are drawn
        var critCache = {};
        function crit(df) {
            var key = df.toFixed(4);
            if (!(key in critCache)) critCache[key] = S.qt2(cfg.alpha, df);
            return critCache[key];
        }
        function ci(o) {
            if (o.lo === undefined) {
                var c = crit(o.df);
                o.lo = o.est - c * o.se;
                o.hi = o.est + c * o.se;
            }
            return o;
        }
        function experiment() {
            var n = P.n, x = new Array(n), y = new Array(n), r = P.rho, q = Math.sqrt(1 - r * r);
            for (var i = 0; i < n; i++) {
                var z1 = S.randn(), z2 = S.randn();
                x[i] = cfg.mu + cfg.sigma * z1;
                y[i] = cfg.mu + P.delta + cfg.sigma * (r * z1 + q * z2);
            }
            var e = { x: x, y: y, res: [] };
            TESTS.forEach(function (t) { e.res.push(t.run(e)); });
            return e;
        }
        function record(e) {
            st.total++;
            for (var j = 0; j < TESTS.length; j++) {
                if (e.res[j].p < cfg.alpha) st.rej[j]++;
                st.seSum[j] += e.res[j].se;
            }
            var key = P.rho.toFixed(2);
            var ob = st.rhoObs[key] || (st.rhoObs[key] = { rho: P.rho, sum: 0, k: 0 });
            ob.sum += e.res[0].se / e.res[1].se;
            ob.k++;
            st.hist.push(e);
            if (st.hist.length > KEEP) st.hist.shift();
            st.last = e;
        }
        // all = true also forgets the standard error ratios seen at other correlations
        function clear(all) {
            st.total = 0;
            st.rej = [0, 0];
            st.seSum = [0, 0];
            st.hist = [];
            st.last = null;
            if (all) st.rhoObs = {};
        }

        // ---------------- drawing ----------------
        var LEFT = 34, RIGHT = 16;
        function valRange() {
            return [cfg.mu + Math.min(0, P.delta) - 3.3 * cfg.sigma, cfg.mu + Math.max(0, P.delta) + 3.3 * cfg.sigma];
        }
        // one scale for the differences in every panel: wide enough for the independent interval
        function diffRange() {
            var half = 3.2 * Math.max(sdDiff(), cfg.sigma * Math.SQRT2);
            return [Math.min(P.delta - half, -0.2 * half), Math.max(P.delta + half, 0.2 * half)];
        }
        // scale of the interval panel: the intervals shown, 0 and the true change
        function ciRange() {
            var lo = Math.min(0, P.delta), hi = Math.max(0, P.delta);
            if (!st.hist.length) {
                var half = 2.5 * cfg.sigma * Math.sqrt(2 / P.n);
                lo -= half;
                hi += half;
            }
            st.hist.forEach(function (e) {
                e.res.forEach(function (o) { ci(o); lo = Math.min(lo, o.lo); hi = Math.max(hi, o.hi); });
            });
            var pad = 0.06 * (hi - lo);
            return [lo - pad, hi + pad];
        }
        function scaler(lo, hi, x0, x1) {
            return function (v) { return Math.max(x0 - 2, Math.min(x1 + 2, x0 + (v - lo) / (hi - lo) * (x1 - x0))); };
        }
        function npdf(m, s) { return function (v) { return S.npdf((v - m) / s) / s; }; }
        function curve(ctx, f, lo, hi, x0, x1, base, top, ymax, col, fillA, dash) {
            var N = 200, pts = [], i;
            for (i = 0; i <= N; i++) {
                var v = lo + (hi - lo) * i / N;
                pts.push([x0 + (x1 - x0) * i / N, base - (base - top) * Math.min(1, f(v) / ymax)]);
            }
            ctx.save();
            if (fillA) {
                ctx.globalAlpha = fillA;
                ctx.fillStyle = col;
                ctx.beginPath();
                ctx.moveTo(x0, base);
                for (i = 0; i <= N; i++) ctx.lineTo(pts[i][0], pts[i][1]);
                ctx.lineTo(x1, base);
                ctx.fill();
                ctx.globalAlpha = 1;
            }
            ctx.strokeStyle = col;
            ctx.lineWidth = 1.8;
            if (dash) ctx.setLineDash(dash);
            ctx.beginPath();
            for (i = 0; i <= N; i++) { if (i) ctx.lineTo(pts[i][0], pts[i][1]); else ctx.moveTo(pts[i][0], pts[i][1]); }
            ctx.stroke();
            ctx.restore();
        }
        // a row of colour keys: [[text, colour, dashed], ...] starting at x
        function legend(ctx, items, x, y) {
            ctx.font = "11px Segoe UI,Roboto,Arial,sans-serif";
            items.forEach(function (it) {
                U.line(ctx, x, y, x + 16, y, it[1], 2.2, it[2] ? [4, 3] : null);
                U.text(ctx, it[0], x + 20, y, COL.dark, "left", "middle", 11);
                x += 20 + ctx.measureText(it[0]).width + 16;
            });
        }

        function drawPop() {
            var ctx = pPop.ctx, H = pPop.h, base = H - 20, top = 18;
            ctx.clearRect(0, 0, W, H);
            var mid = LEFT + (W - LEFT - RIGHT) * 0.5, ax0 = LEFT, ax1 = mid - 18, bx0 = mid + 18, bx1 = W - RIGHT;
            var vr = valRange(), m1 = cfg.mu, m2 = cfg.mu + P.delta, s = cfg.sigma;
            var ym = S.npdf(0) / s * 1.05;
            curve(ctx, npdf(m1, s), vr[0], vr[1], ax0, ax1, base, top, ym, C.before, 0.10);
            curve(ctx, npdf(m2, s), vr[0], vr[1], ax0, ax1, base, top, ym, C.after, 0.10);
            var xa = scaler(vr[0], vr[1], ax0, ax1);
            U.line(ctx, xa(m1), top, xa(m1), base, C.before, 1.2, [4, 3]);
            U.line(ctx, xa(m2), top, xa(m2), base, C.after, 1.2, [4, 3]);
            U.axis(ctx, vr[0], vr[1], ax0, ax1, base, { count: 5 });
            legend(ctx, [[T.before, C.before], [T.after, C.after]], ax0, 7);

            var dr = diffRange(), sd = sdDiff(), sI = s * Math.SQRT2, xb = scaler(dr[0], dr[1], bx0, bx1);
            var ym2 = S.npdf(0) / Math.min(sd, sI) * 1.05;
            curve(ctx, npdf(P.delta, sI), dr[0], dr[1], bx0, bx1, base, top, ym2, C.indep, 0, [4, 3]);
            curve(ctx, npdf(P.delta, sd), dr[0], dr[1], bx0, bx1, base, top, ym2, C.paired, 0.18);
            U.line(ctx, xb(0), top, xb(0), base, C.zero, 1.2);
            U.line(ctx, xb(P.delta), top, xb(P.delta), base, C.truth, 1.5, [5, 4]);
            U.axis(ctx, dr[0], dr[1], bx0, bx1, base, { count: 5 });
            legend(ctx, [[T.diffAxis, C.paired], [T.diffIndep, C.indep, true]], bx0, 7);

            pPop.head.textContent = U.tpl(T.popTitle, { rho: U.fmt(P.rho, 2) }) + (cfg.varName || "");
            pPop.st.textContent = U.tpl(T.popStats, {
                mu: fmtV(m1), mu2: fmtV(m2), s: fmtV(s), rho: U.fmt(P.rho, 2), sd: fmtD(sd) });
        }

        function drawLast() {
            var ctx = pLast.ctx, H = pLast.h, top = 12, base = H - 24;
            ctx.clearRect(0, 0, W, H);
            var e = st.anim ? st.anim.e : st.last, prog = st.anim ? st.anim.prog : 1;
            pLast.head.textContent = U.tpl(T.lastTitle, { n: P.n });

            // left: one line per person, from before to after
            var sw = Math.min(250, Math.max(180, 0.34 * W)), sx0 = LEFT + 6, xa = sx0 + 32, xb = sx0 + sw - 28;
            var vr = valRange();
            var y = function (v) { return Math.max(top, Math.min(base, top + (vr[1] - v) / (vr[1] - vr[0]) * (base - top))); };
            var ticks = U.niceTicks(vr[0], vr[1], 4), dg = U.tickDigits(ticks);
            U.line(ctx, sx0 + 0.5, top, sx0 + 0.5, base, "#9aa3ad", 1);
            ticks.forEach(function (t) {
                var py = top + (vr[1] - t) / (vr[1] - vr[0]) * (base - top);
                if (py < top - 1 || py > base + 1) return;
                U.line(ctx, sx0 - 4, py, sx0, py, "#9aa3ad", 1);
                U.text(ctx, U.fmt(t, dg), sx0 - 6, py, "#555", "right", "middle", 10.5);
            });
            U.text(ctx, T.before, xa, base + 13, C.before, "center", "middle", 11.5);
            U.text(ctx, T.after, xb, base + 13, C.after, "center", "middle", 11.5);
            var nShow = e ? Math.ceil(prog * e.x.length) : 0, i;
            if (e) {
                ctx.save();
                ctx.globalAlpha = 0.45;
                for (i = 0; i < nShow; i++) U.line(ctx, xa, y(e.x[i]), xb, y(e.y[i]), C.paired, 1.3);
                ctx.restore();
                for (i = 0; i < nShow; i++) {
                    ctx.fillStyle = C.before;
                    ctx.beginPath(); ctx.arc(xa, y(e.x[i]), 2.6, 0, 2 * Math.PI); ctx.fill();
                    ctx.fillStyle = C.after;
                    ctx.beginPath(); ctx.arc(xb, y(e.y[i]), 2.6, 0, 2 * Math.PI); ctx.fill();
                }
                if (prog >= 1) U.line(ctx, xa, y(S.mean(e.x)), xb, y(S.mean(e.y)), COL.dark, 3);
            }

            // right: the same data analysed in two ways, on the scale of the differences
            var rx0 = sx0 + sw + 34, rx1 = W - RIGHT, dr = diffRange(), xd = scaler(dr[0], dr[1], rx0, rx1);
            var r1 = top + 44, r2 = top + 120;
            U.line(ctx, xd(0), top + 14, xd(0), base, C.zero, 1.2);
            U.line(ctx, xd(P.delta), top + 14, xd(P.delta), base, C.truth, 1.5, [5, 4]);
            [[T.rowPaired, top + 2, C.paired], [T.rowIndep, r2 - 22, COL.grey]].forEach(function (a) {
                ctx.font = "11.5px Segoe UI,Roboto,Arial,sans-serif";
                ctx.fillStyle = "#fff";
                ctx.fillRect(rx0 - 2, a[1] - 8, ctx.measureText("■ " + a[0]).width + 6, 16);
                U.text(ctx, "■ " + a[0], rx0, a[1], a[2], "left", "middle", 11.5);
            });
            if (e) {
                ctx.save();
                ctx.globalAlpha = 0.6;
                ctx.fillStyle = C.paired;
                for (i = 0; i < nShow; i++) {
                    var jit = ((i * 37) % 13 - 6) / 6 * 9;
                    ctx.beginPath(); ctx.arc(xd(e.y[i] - e.x[i]), r1 - 6 + jit, 2.6, 0, 2 * Math.PI); ctx.fill();
                }
                ctx.restore();
                if (prog >= 1) {
                    [[0, r1 + 18], [1, r2]].forEach(function (a) {
                        var o = ci(e.res[a[0]]), col = TESTS[a[0]].col;
                        U.line(ctx, xd(o.lo), a[1], xd(o.hi), a[1], col, 4);
                        U.line(ctx, xd(o.lo), a[1] - 6, xd(o.lo), a[1] + 6, col, 2);
                        U.line(ctx, xd(o.hi), a[1] - 6, xd(o.hi), a[1] + 6, col, 2);
                        ctx.fillStyle = COL.dark;
                        ctx.beginPath(); ctx.arc(xd(o.est), a[1], 3.5, 0, 2 * Math.PI); ctx.fill();
                    });
                }
            }
            U.axis(ctx, dr[0], dr[1], rx0, rx1, base, { count: 6 });

            // table of the latest experiment
            pLast.st.innerHTML = "";
            if (!e || prog < 1) return;
            var tab = U.el("table", "akml-tab"), tr = U.el("tr");
            [T.test, T.diff, T.se, U.tpl(T.ci, { level: levelPct }), "p", T.decision].forEach(function (h) {
                tr.appendChild(U.el("th", "", h));
            });
            tab.appendChild(tr);
            TESTS.forEach(function (t, j) {
                var o = ci(e.res[j]), sig = o.p < cfg.alpha, row = U.el("tr"), td = U.el("td");
                var key = U.el("span", "", "■ ");
                key.style.color = t.col;
                td.appendChild(key);
                td.appendChild(document.createTextNode(t.name));
                row.appendChild(td);
                row.appendChild(U.el("td", "num", fmtD(o.est)));
                row.appendChild(U.el("td", "num", fmtD(o.se)));
                row.appendChild(U.el("td", "num", fmtD(o.lo) + " – " + fmtD(o.hi)));
                row.appendChild(U.el("td", "num", U.fmtP(o.p)));
                var lab = h0() ? (sig ? T.falseAlarm : T.correctNs) : (sig ? T.hit : T.miss);
                row.appendChild(U.el("td", (h0() ? !sig : sig) ? "akml-ok" : "akml-no", lab));
                tab.appendChild(row);
            });
            pLast.st.appendChild(tab);
        }

        function drawCI() {
            if (!pCI) return;
            var ctx = pCI.ctx, H = pCI.h, top = 4, base = H - 22;
            ctx.clearRect(0, 0, W, H);
            pCI.head.textContent = U.tpl(T.ciTitle, { level: levelPct, k: KEEP });
            var dr = ciRange(), x = scaler(dr[0], dr[1], LEFT, W - RIGHT);
            U.line(ctx, x(0), top, x(0), base, C.zero, 1.2);
            U.line(ctx, x(P.delta), top, x(P.delta), base, C.truth, 1.5, [5, 4]);
            var rowH = (base - top) / KEEP, hist = st.hist.slice().reverse();
            var w = [0, 0], sig = [0, 0];
            hist.forEach(function (e, i) {
                var yc = top + rowH * (i + 0.5);
                TESTS.forEach(function (t, j) {
                    var o = ci(e.res[j]), yy = yc + (j ? 2.2 : -2.2), s = o.lo > 0 || o.hi < 0;
                    w[j] += o.hi - o.lo;
                    if (s) sig[j]++;
                    ctx.save();
                    ctx.globalAlpha = s ? 1 : 0.35;
                    U.line(ctx, x(o.lo), yy, x(o.hi), yy, t.col, 3);
                    ctx.restore();
                });
            });
            U.axis(ctx, dr[0], dr[1], LEFT, W - RIGHT, base);
            var k = hist.length;
            pCI.st.textContent = k ? U.tpl(T.ciStats, {
                wp: fmtD(w[0] / k), wi: fmtD(w[1] / k), sp: sig[0], si: sig[1], k: k }) : T.ciEmpty;
        }

        function drawRate() {
            var ctx = pRate.ctx, H = pRate.h, top = 6, base = H - 22, lab = 170;
            ctx.clearRect(0, 0, W, H);
            var under = h0(), x0 = lab, x1 = W - RIGHT - 70, maxRate = 0;
            st.rej.forEach(function (r) { if (st.total) maxRate = Math.max(maxRate, r / st.total); });
            var hiX = under ? Math.max(3 * cfg.alpha, Math.min(1, maxRate * 1.25)) : 1;
            var x = function (v) { return x0 + v / hiX * (x1 - x0); };
            pRate.head.textContent = U.tpl(under ? T.rateTitleH0 : T.rateTitleH1,
                { alpha: U.fmt(cfg.alpha, 3).replace(/0+$/, "").replace(/\.$/, "") });
            if (under) {
                var b = bradley();
                ctx.fillStyle = "rgba(46,158,91,0.12)";
                ctx.fillRect(x(b[0]), top, x(b[1]) - x(b[0]), base - top);
                U.line(ctx, x(cfg.alpha), top, x(cfg.alpha), base, COL.green, 2, [5, 3]);
                U.text(ctx, "α", x(cfg.alpha) + 4, top + 7, COL.green);
            }
            var rowH = (base - top) / TESTS.length;
            TESTS.forEach(function (t, j) {
                var yc = top + rowH * (j + 0.5), r = st.total ? st.rej[j] / st.total : 0;
                U.text(ctx, t.name, 4, yc, COL.dark, "left", "middle", 12);
                if (!st.total) return;
                var judged = under && st.total >= minExp(), vd = judged ? verdict(j) : null;
                ctx.fillStyle = !under ? t.col : !judged ? t.col
                    : vd === "ok" ? COL.green : vd === "borderline" ? COL.orange : COL.red;
                ctx.globalAlpha = under && !judged ? 0.35 : 0.85;
                ctx.fillRect(x0, yc - rowH * 0.28, Math.max(1, x(r) - x0), rowH * 0.56);
                ctx.globalAlpha = 1;
                var w = U.wilson(st.rej[j], st.total);
                U.line(ctx, x(w[0]), yc, x(w[1]), yc, COL.dark, 1.5);
                U.line(ctx, x(w[0]), yc - 4, x(w[0]), yc + 4, COL.dark, 1.5);
                U.line(ctx, x(w[1]), yc - 4, x(w[1]), yc + 4, COL.dark, 1.5);
                U.text(ctx, U.tpl(T.pct, { v: U.fmt(100 * r, under ? dR + 1 : 1) }), x1 + 8, yc, COL.dark, "left", "middle", 12.5);
            });
            U.axis(ctx, 0, hiX, x0, x1, base, { format: function (v) { return U.fmt(100 * v, hiX < 0.02 ? 2 : hiX < 0.2 ? 1 : 0); } });
            pRate.st.textContent = st.total
                ? U.tpl(under ? T.rateStatsH0 : T.rateStatsH1, {
                    k: st.total.toLocaleString(loc), lo: pctExact(bradley()[0]), hi: pctExact(bradley()[1]) })
                : T.rateEmpty;
        }

        function drawRho() {
            if (!pRho) return;
            var ctx = pRho.ctx, H = pRho.h, top = 14, base = H - 22, x0 = LEFT + 8, x1 = W - RIGHT - 26, YM = 1.5;
            ctx.clearRect(0, 0, W, H);
            var x = function (r) { return x0 + (r + 1) / 2 * (x1 - x0); };
            var y = function (v) { return base - v / YM * (base - top); };
            U.line(ctx, x0 + 0.5, top, x0 + 0.5, base, "#9aa3ad", 1);
            [0, 0.5, 1, 1.5].forEach(function (t) {
                U.line(ctx, x0 - 4, y(t), x0, y(t), "#9aa3ad", 1);
                U.text(ctx, U.fmt(t, 1), x0 - 6, y(t), "#555", "right", "middle", 10.5);
            });
            U.text(ctx, T.rhoAxisY, x0 + 8, top - 6, "#555", "left", "middle", 10.5);
            U.line(ctx, x0, y(1), x1, y(1), C.indep, 1.5, [5, 3]);
            U.text(ctx, T.indepLine, x1, y(1) - 9, COL.grey, "right", "middle", 11);
            ctx.save();
            ctx.strokeStyle = C.paired;
            ctx.lineWidth = 2;
            ctx.beginPath();
            for (var i = 0; i <= 200; i++) {
                var r = -1 + 2 * i / 200, py = y(Math.sqrt(1 - r));
                if (i) ctx.lineTo(x(r), py); else ctx.moveTo(x(r), py);
            }
            ctx.stroke();
            ctx.restore();
            Object.keys(st.rhoObs).forEach(function (key) {
                var ob = st.rhoObs[key];
                ctx.fillStyle = C.paired;
                ctx.strokeStyle = "#fff";
                ctx.lineWidth = 1.5;
                ctx.beginPath(); ctx.arc(x(ob.rho), y(ob.sum / ob.k), 4.5, 0, 2 * Math.PI); ctx.fill(); ctx.stroke();
            });
            var cur = Math.sqrt(1 - P.rho);
            U.line(ctx, x(P.rho), y(cur), x(P.rho), base, C.truth, 1.2, [3, 3]);
            ctx.strokeStyle = C.truth;
            ctx.lineWidth = 2.5;
            ctx.beginPath(); ctx.arc(x(P.rho), y(cur), 6, 0, 2 * Math.PI); ctx.stroke();
            U.axis(ctx, -1, 1, x0, x1, base, { ticks: [-1, -0.5, 0, 0.5, 1], digits: 1 });
            U.text(ctx, "ρ", x1 + 16, base + 10, "#555", "left", "middle", 12);
            pRho.st.textContent = U.tpl(P.rho >= 0 ? T.rhoSmaller : T.rhoLarger, {
                rho: U.fmt(P.rho, 2), r: U.fmt(cur, 2), pct: Math.round(Math.abs(1 - cur) * 100) }) + " " + T.rhoStats;
        }

        function oneText(e) {
            return U.tpl(T.oneExp, { d: fmtD(e.res[0].est), sp: fmtD(e.res[0].se), si: fmtD(e.res[1].se) });
        }
        function explain() {
            if (st.total < minExp()) {
                if (st.total > 0) say.textContent = needMoreText();
                return;
            }
            say.innerHTML = "";
            var rates = st.rej.map(function (r) { return r / st.total; });
            if (h0()) {
                say.appendChild(document.createTextNode(U.tpl(T.sumH0, { k: st.total.toLocaleString(loc), alpha: pctExact(cfg.alpha) }) + " "));
                TESTS.forEach(function (t, j) {
                    var key = verdict(j), w = U.wilson(st.rej[j], st.total);
                    say.appendChild(U.el("div", key === "ok" ? "akml-ok" : key === "borderline" ? "" : "akml-no",
                        U.tpl(T[key], { test: t.name, pct: U.fmt(100 * rates[j], dR + 1),
                                        lo: U.fmt(100 * w[0], dR + 1), hi: U.fmt(100 * w[1], dR + 1) })));
                });
                if (P.rho > 0.05 && verdict(1) === "conservative") say.appendChild(U.el("div", "", T.indepCons));
            } else {
                say.appendChild(document.createTextNode(U.tpl(T.sumH1, { k: st.total.toLocaleString(loc), d: fmtD(P.delta) }) + " "));
                var best = rates[0] >= rates[1] ? 0 : 1;
                TESTS.forEach(function (t, j) {
                    say.appendChild(U.el("div", j === best ? "akml-ok" : "", U.tpl(T.powerLine, { test: t.name, pct: U.fmt(100 * rates[j], 1) })));
                });
            }
            var sp = st.seSum[0] / st.total, si = st.seSum[1] / st.total;
            say.appendChild(U.el("div", "", U.tpl(T.seLine, {
                sp: fmtD(sp), si: fmtD(si), r: U.fmt(sp / si, 2), re: U.fmt(Math.sqrt(1 - P.rho), 2) })));
            if (P.rho <= 0.05) say.appendChild(U.el("div", "", T.noGain));
        }

        function drawAll() { drawPop(); drawLast(); drawCI(); drawRate(); drawRho(); }

        // ---------------- actions ----------------
        function setButtons() {
            bOne.disabled = st.busy || st.auto;
            bAdd.forEach(function (b) { b.disabled = st.busy || st.auto; });
            bReset.disabled = st.busy;
            sBtns.forEach(function (b, i) {
                b.disabled = st.busy || st.auto;
                b.className = P.scenario === cfg.presets[i].id ? "akml-on" : "";
            });
            bAuto.className = st.auto ? "akml-on" : "";
            bAuto.textContent = st.auto ? "■ " + T.stop : "⟳ " + T.auto;
        }
        function animateOne(done) {
            if (st.busy) return;
            st.busy = true;
            setButtons();
            var e = experiment(), t0 = performance.now();
            st.anim = { e: e, prog: 0 };
            function frame(t) {
                if (!U.alive(rootEl)) return;
                st.anim.prog = Math.min(1, (t - t0) / cfg.speed);
                drawLast();
                if (st.anim.prog < 1) { window.requestAnimationFrame(frame); return; }
                st.anim = null;
                record(e);
                drawAll();
                explain();
                if (st.total < minExp()) say.textContent = oneText(e) + " " + needMoreText();
                st.busy = false;
                setButtons();
                if (done) done();
            }
            window.requestAnimationFrame(frame);
        }
        function addMany(m) {
            if (st.busy) return;
            st.busy = true;
            setButtons();
            var left = m;
            function step() {
                if (!U.alive(rootEl)) return;
                var c = Math.min(500, left);
                for (var i = 0; i < c; i++) record(experiment());
                left -= c;
                drawRate();
                if (left > 0) { window.setTimeout(step, 0); return; }
                drawAll();
                explain();
                st.busy = false;
                setButtons();
            }
            step();
        }
        function autoLoop() {
            if (!st.auto || !U.alive(rootEl)) return;
            animateOne(function () { window.setTimeout(autoLoop, Math.max(120, cfg.speed * 0.3)); });
        }
        function restart(all) {
            clear(all);
            say.textContent = T.start;
            drawAll();
        }
        function applyPreset(ps) {
            if (st.busy || st.auto) return;
            P.rho = ps.rho === null || ps.rho === undefined ? cfg.rho : ps.rho;
            P.delta = ps.delta === null || ps.delta === undefined ? cfg.delta : ps.delta;
            P.scenario = ps.id;
            scen.textContent = ps.name + ": " + ps.desc;
            restart(false);
            setButtons();
        }

        bOne.addEventListener("click", function () { animateOne(); });
        adds.forEach(function (m, i) { bAdd[i].addEventListener("click", function () { addMany(m); }); });
        bAuto.addEventListener("click", function () {
            st.auto = !st.auto;
            setButtons();
            if (st.auto) autoLoop();
        });
        bReset.addEventListener("click", function () { restart(true); });
        window.addEventListener("resize", function () {
            if (!U.alive(rootEl)) return;
            setup();
            drawAll();
        });

        setButtons();
        drawAll();
    };
})(typeof window !== "undefined" ? window : globalThis);
