/*
 * Akamedika Learn: robustness of the t-test and ANOVA.
 *
 * Experiments are simulated from two or three populations (shape, n and SD per
 * group, optional true difference). Every experiment is analysed with the
 * classic test, Welch's test and the rank test; the share of significant
 * results is the type I error rate when the means are equal (H0 true) and the
 * power otherwise. Inspired by the RVLS / onlinestatbook "Robustness" applet.
 *
 *     AkmLearn.robust(element, config)        (needs stats.js and ui.js)
 */
(function (root) {
    "use strict";

    var A = root.AkmLearn = root.AkmLearn || {};

    A.robust = function (rootEl, cfg) {
        if (typeof rootEl === "string") rootEl = document.getElementById(rootEl);
        if (!rootEl) return;
        var S = A.stats, U = A.ui, T = cfg.T, COL = U.COL, loc = cfg.locale || "tr-TR";
        var k = cfg.k;
        var TESTS = k === 2
            ? [{ id: "student", name: T.student, run: function (g) { return S.studentT(g[0], g[1]).p; } },
               { id: "welch", name: T.welch, run: function (g) { return S.welchT(g[0], g[1]).p; } },
               { id: "mwu", name: T.mwu, rank: true, run: function (g) { return S.mannWhitney(g[0], g[1]).p; } }]
            : [{ id: "anova", name: T.anova, run: function (g) { return S.anova(g).p; } },
               { id: "welchAnova", name: T.welchAnova, run: function (g) { return S.welchAnova(g).p; } },
               { id: "kruskal", name: T.kruskal, rank: true, run: function (g) { return S.kruskal(g).p; } }];
        var NB = 20;          // bins of the p-value histograms

        var P = { shape: cfg.shape, n: cfg.n.slice(), sd: cfg.sd.slice(), diff: cfg.diff, scenario: null };
        var st = { total: 0, rej: [], bins: [], last: null, anim: null, busy: false, auto: false };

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

        var pPop = U.panel(rootEl, "", 120);
        var pLast = U.panel(rootEl, T.lastTitle, 30 + 34 * k);
        var say = U.el("div", "akml-say", T.start);
        rootEl.appendChild(say);
        var pRate = U.panel(rootEl, "", 40 + 34 * TESTS.length);
        var pHist = cfg.showPHist ? U.panel(rootEl, T.pTitle, 120) : null;
        // an empty R list arrives as [], whose .pop is a function: U.help takes text only
        var HELP = cfg.help || {};
        U.help(pPop, HELP.pop, T.helpSummary);
        U.help(pLast, HELP.last, T.helpSummary);
        U.help(pRate, HELP.rate, T.helpSummary);
        U.help(pHist, HELP.pHist, T.helpSummary);
        var panels = [pPop, pLast, pRate, pHist].filter(Boolean);
        var W = 680;
        function setup() { panels.forEach(function (pn) { W = U.setupCanvas(pn, rootEl); }); }
        setup();

        // ---------------- model ----------------
        function means() {
            var m = [];
            for (var g = 0; g < k; g++) m.push(k === 1 ? 0 : P.diff * g / (k - 1));
            return m;
        }
        function h0() { return Math.abs(P.diff) < 1e-12; }
        function medians() {
            var sh = S.shapes[P.shape], m = means(), md = [];
            for (var g = 0; g < k; g++) md.push(m[g] + P.sd[g] * (sh.median || 0));
            return md;
        }
        // skewed shapes with different SDs: the means are equal but the medians are
        // not, so a significant rank test detects a real difference, not a false alarm
        function medDiff() {
            if (!h0()) return false;
            var md = medians(), lo = Math.min.apply(null, md), hi = Math.max.apply(null, md);
            return hi - lo > 1e-6 * Math.max.apply(null, P.sd);
        }
        // does the test's own null hypothesis hold (judged by Bradley's criterion)?
        function nullTrue(t) { return h0() && !(t.rank && medDiff()); }
        // experiments needed before the tests are judged: under H0 at least 10 expected
        // significant results (alpha = 0.001 needs 10 000), and never fewer than 200
        function minExp() { return h0() ? Math.max(200, Math.ceil(10 / cfg.alpha - 1e-9)) : 200; }
        function needMoreText() { return U.tpl(T.needMore, { n: minExp().toLocaleString(loc), alpha: pctExact(cfg.alpha) }); }
        // decimals of simulated rates: more when alpha is small (0.15%, not 0.2%)
        var dR = cfg.alpha < 0.01 ? 2 : 1;
        // Bradley verdict of test j: outside the band only when the 95% CI of the
        // simulated rate is outside as well, otherwise "borderline" (simulation noise)
        function verdict(j) {
            var b = bradley(), r = st.rej[j] / st.total, ci = U.wilson(st.rej[j], st.total);
            if (r >= b[0] && r <= b[1]) return "ok";
            if (ci[0] > b[1]) return "liberal";
            if (ci[1] < b[0]) return "conservative";
            return "borderline";
        }
        // percentages with as many decimals as needed (alpha = 0.001: 0.05%-0.15%)
        function pctExact(p) {
            var v = 100 * p;
            for (var d = 1; d < 4; d++) if (Math.abs(Number(U.fmt(v, d)) - v) < 1e-9) return U.fmt(v, d);
            return U.fmt(v, 4);
        }
        function experiment() {
            var sh = S.shapes[P.shape], m = means(), groups = [];
            for (var g = 0; g < k; g++) {
                var x = new Array(P.n[g]);
                for (var i = 0; i < P.n[g]; i++) x[i] = m[g] + P.sd[g] * sh.draw();
                groups.push(x);
            }
            var p = TESTS.map(function (t) { return t.run(groups); });
            return { groups: groups, p: p };
        }
        function record(e) {
            st.total++;
            for (var j = 0; j < TESTS.length; j++) {
                if (e.p[j] < cfg.alpha) st.rej[j]++;
                st.bins[j][Math.min(NB - 1, Math.floor(e.p[j] * NB))]++;
            }
            st.last = e;
        }
        function clear() {
            st.total = 0;
            st.rej = TESTS.map(function () { return 0; });
            st.bins = TESTS.map(function () { return new Array(NB).fill(0); });
            st.last = null;
        }
        clear();

        // ---------------- drawing ----------------
        var LEFT = 34, RIGHT = 16;
        function popRange() {
            var sh = S.shapes[P.shape], m = means(), lo = Infinity, hi = -Infinity;
            for (var g = 0; g < k; g++) {
                lo = Math.min(lo, m[g] + sh.range[0] * P.sd[g]);
                hi = Math.max(hi, m[g] + sh.range[1] * P.sd[g]);
            }
            return [lo, hi];
        }
        function drawPop() {
            var ctx = pPop.ctx, H = pPop.h, base = H - 20, top = 8;
            ctx.clearRect(0, 0, W, H);
            var rg = popRange(), lo = rg[0], hi = rg[1], sh = S.shapes[P.shape], m = means();
            var x = function (v) { return LEFT + (v - lo) / (hi - lo) * (W - LEFT - RIGHT); };
            var ymax = 0, curves = [], g, i;
            for (g = 0; g < k; g++) {
                var ys = [];
                for (i = 0; i <= 240; i++) {
                    var v = lo + (hi - lo) * i / 240, d = sh.pdf((v - m[g]) / P.sd[g]) / P.sd[g];
                    ys.push(d);
                    if (d > ymax) ymax = d;
                }
                curves.push(ys);
            }
            for (g = 0; g < k; g++) {
                ctx.save();
                ctx.globalAlpha = 0.18;
                ctx.fillStyle = U.SERIES[g];
                ctx.beginPath();
                ctx.moveTo(x(lo), base);
                for (i = 0; i <= 240; i++) ctx.lineTo(x(lo + (hi - lo) * i / 240), base - (base - top) * curves[g][i] / ymax);
                ctx.lineTo(x(hi), base);
                ctx.fill();
                ctx.restore();
                ctx.save();
                ctx.strokeStyle = U.SERIES[g];
                ctx.lineWidth = 1.8;
                ctx.beginPath();
                for (i = 0; i <= 240; i++) {
                    var yy = base - (base - top) * curves[g][i] / ymax;
                    if (i === 0) ctx.moveTo(x(lo), yy); else ctx.lineTo(x(lo + (hi - lo) * i / 240), yy);
                }
                ctx.stroke();
                ctx.restore();
                U.line(ctx, x(m[g]), top, x(m[g]), base, U.SERIES[g], 1.5, [4, 3]);
            }
            U.axis(ctx, lo, hi, LEFT, W - RIGHT, base);
            pPop.head.textContent = h0() ? T.popTitleH0 : U.tpl(T.popTitleH1, { d: U.fmt(P.diff, 2) });
            var parts = [];
            for (g = 0; g < k; g++)
                parts.push(U.tpl(T.groupLegend, { g: g + 1, n: P.n[g], sd: U.fmt(P.sd[g], 2), m: U.fmt(m[g], 2) }));
            pPop.st.textContent = cfg.shapeNames[P.shape] + " · " + parts.join(" · ");
            if (medDiff() && T.medDiffPop)
                pPop.st.appendChild(U.el("div", "", U.tpl(T.medDiffPop, {
                    md: medians().map(function (v) { return U.fmt(v, 2); }).join(" / ") })));
        }

        function drawLast() {
            var ctx = pLast.ctx, H = pLast.h, base = H - 20;
            ctx.clearRect(0, 0, W, H);
            var rg = popRange(), lo = rg[0], hi = rg[1];
            var x = function (v) { return LEFT + (v - lo) / (hi - lo) * (W - LEFT - RIGHT); };
            var e = st.anim ? st.anim.e : st.last, prog = st.anim ? st.anim.prog : 1, rowH = (base - 6) / k;
            for (var g = 0; g < k; g++) {
                var yc = 6 + rowH * (g + 0.5);
                U.text(ctx, String(g + 1), 12, yc, U.SERIES[g], "center", "middle", 12);
                if (!e) continue;
                var xs = e.groups[g], nShow = Math.ceil(prog * xs.length);
                ctx.fillStyle = U.SERIES[g];
                ctx.globalAlpha = 0.55;
                for (var i = 0; i < nShow; i++) {
                    var jit = ((i * 37) % 13 - 6) / 6 * rowH * 0.28;
                    ctx.beginPath();
                    ctx.arc(x(xs[i]), yc + jit, 2.4, 0, 2 * Math.PI);
                    ctx.fill();
                }
                ctx.globalAlpha = 1;
                if (prog >= 1) {
                    var m = S.mean(xs), sd = Math.sqrt(S.variance(xs, m));
                    U.line(ctx, x(m - sd), yc, x(m + sd), yc, COL.dark, 2);
                    U.line(ctx, x(m), yc - rowH * 0.38, x(m), yc + rowH * 0.38, COL.dark, 2.5);
                }
            }
            U.axis(ctx, lo, hi, LEFT, W - RIGHT, base);
            // p values of the latest experiment
            pLast.st.innerHTML = "";
            if (!e || prog < 1) return;
            var tab = U.el("table", "akml-tab"), tr = U.el("tr");
            [T.test, "p", T.decision].forEach(function (h) { tr.appendChild(U.el("th", "", h)); });
            tab.appendChild(tr);
            TESTS.forEach(function (t, j) {
                var row = U.el("tr"), sig = e.p[j] < cfg.alpha;
                row.appendChild(U.el("td", "", t.name));
                row.appendChild(U.el("td", "num", U.fmtP(e.p[j])));
                var nt = nullTrue(t), lab = nt ? (sig ? T.falseAlarm : T.correctNs)
                    : h0() ? (sig ? T.hitMedian : T.missMedian) : (sig ? T.hit : T.miss);
                row.appendChild(U.el("td", (nt ? !sig : sig) ? "akml-ok" : "akml-no", lab));
                tab.appendChild(row);
            });
            pLast.st.appendChild(tab);
            pLast.st.appendChild(U.el("div", "", T.meanSd));
        }

        function bradley() { return [cfg.alpha * 0.5, cfg.alpha * 1.5]; }
        function drawRate() {
            var ctx = pRate.ctx, H = pRate.h, top = 6, base = H - 22, lab = 150;
            ctx.clearRect(0, 0, W, H);
            var under = h0(), x0 = lab, x1 = W - RIGHT - 70;
            var maxRate = 0;
            st.rej.forEach(function (r) { if (st.total) maxRate = Math.max(maxRate, r / st.total); });
            var hiX = under ? Math.max(3 * cfg.alpha, Math.min(1, maxRate * 1.25)) : 1;
            var x = function (v) { return x0 + v / hiX * (x1 - x0); };
            pRate.head.textContent = U.tpl(under ? T.rateTitleH0 : T.rateTitleH1, { alpha: U.fmt(cfg.alpha, 3).replace(/0+$/, "").replace(/\.$/, "") });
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
                var judged = nullTrue(t) && st.total >= minExp(), vd = judged ? verdict(j) : null;
                ctx.fillStyle = !judged ? (nullTrue(t) ? COL.grey : COL.primary)
                    : vd === "ok" ? COL.green : vd === "borderline" ? COL.orange : COL.red;
                ctx.globalAlpha = 0.85;
                ctx.fillRect(x0, yc - rowH * 0.28, Math.max(1, x(r) - x0), rowH * 0.56);
                ctx.globalAlpha = 1;
                var ci = U.wilson(st.rej[j], st.total);
                U.line(ctx, x(ci[0]), yc, x(ci[1]), yc, COL.dark, 1.5);
                U.line(ctx, x(ci[0]), yc - 4, x(ci[0]), yc + 4, COL.dark, 1.5);
                U.line(ctx, x(ci[1]), yc - 4, x(ci[1]), yc + 4, COL.dark, 1.5);
                U.text(ctx, U.tpl(T.pct, { v: U.fmt(100 * r, dR) }), x1 + 8, yc, COL.dark, "left", "middle", 12.5);
            });
            U.axis(ctx, 0, hiX, x0, x1, base, { format: function (v) { return U.fmt(100 * v, hiX < 0.02 ? 2 : hiX < 0.2 ? 1 : 0); } });
            pRate.st.textContent = st.total
                ? U.tpl(under ? T.rateStatsH0 : T.rateStatsH1, {
                    k: st.total.toLocaleString(loc), lo: pctExact(bradley()[0]), hi: pctExact(bradley()[1]) })
                : T.rateEmpty;
        }

        function drawHist() {
            if (!pHist) return;
            var ctx = pHist.ctx, H = pHist.h, top = 18, base = H - 20;
            ctx.clearRect(0, 0, W, H);
            var gap = 34, wEach = (W - LEFT - RIGHT - gap * (TESTS.length - 1)) / TESTS.length;
            TESTS.forEach(function (t, j) {
                var x0 = LEFT + j * (wEach + gap), cmax = 1, bins = st.bins[j];
                bins.forEach(function (c) { if (c > cmax) cmax = c; });
                var expected = st.total / NB, ymax = Math.max(cmax, expected) * 1.1;
                U.text(ctx, t.name, x0 + wEach / 2, 7, COL.dark, "center", "middle", 11.5);
                for (var b = 0; b < NB; b++) {
                    var h = (base - top) * bins[b] / ymax;
                    ctx.fillStyle = b === 0 ? COL.orange : COL.primary;
                    ctx.fillRect(x0 + b * wEach / NB + 0.5, base - h, wEach / NB - 1, h);
                }
                if (st.total && h0())
                    U.line(ctx, x0, base - (base - top) * expected / ymax, x0 + wEach, base - (base - top) * expected / ymax,
                           COL.dark, 1.2, [4, 3]);
                U.axis(ctx, 0, 1, x0, x0 + wEach, base, { ticks: [0, 0.5, 1], digits: 1 });
            });
            pHist.st.textContent = T.pStats;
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
                    if (!nullTrue(t)) {
                        say.appendChild(U.el("div", "", U.tpl(T.rankMedian, { test: t.name, pct: U.fmt(100 * rates[j], dR) })));
                        return;
                    }
                    var key = verdict(j), ci = U.wilson(st.rej[j], st.total);
                    var line = U.el("div", key === "ok" ? "akml-ok" : key === "borderline" ? "" : "akml-no",
                        U.tpl(T[key], { test: t.name, pct: U.fmt(100 * rates[j], dR),
                                        lo: U.fmt(100 * ci[0], dR), hi: U.fmt(100 * ci[1], dR) }));
                    say.appendChild(line);
                });
            } else {
                say.appendChild(document.createTextNode(U.tpl(T.sumH1, { k: st.total.toLocaleString(loc) }) + " "));
                var best = 0;
                rates.forEach(function (r, j) { if (r > rates[best]) best = j; });
                TESTS.forEach(function (t, j) {
                    say.appendChild(U.el("div", j === best ? "akml-ok" : "", U.tpl(T.powerLine, { test: t.name, pct: U.fmt(100 * rates[j], 1) })));
                });
                say.appendChild(U.el("div", "", T.powerNote));
            }
        }

        function drawAll() { drawPop(); drawLast(); drawRate(); drawHist(); }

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
                if (st.total < minExp())
                    say.textContent = T.oneExp + " " + needMoreText();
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
                drawHist();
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
        function reset() {
            clear();
            say.textContent = T.start;
            drawAll();
        }
        function applyPreset(ps) {
            if (st.busy || st.auto) return;
            P.shape = ps.shape;
            P.n = ps.n.slice();
            P.sd = ps.sd.slice();
            P.diff = ps.diff;
            P.scenario = ps.id;
            scen.textContent = ps.name + ": " + ps.desc;
            reset();
            setButtons();
        }

        bOne.addEventListener("click", function () { animateOne(); });
        adds.forEach(function (m, i) { bAdd[i].addEventListener("click", function () { addMany(m); }); });
        bAuto.addEventListener("click", function () {
            st.auto = !st.auto;
            setButtons();
            if (st.auto) autoLoop();
        });
        bReset.addEventListener("click", reset);
        window.addEventListener("resize", function () {
            if (!U.alive(rootEl)) return;
            setup();
            drawAll();
        });

        setButtons();
        drawAll();
    };
})(typeof window !== "undefined" ? window : globalThis);
