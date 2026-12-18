/*
 * Akamedika Learn: sampling distribution, standard error and confidence intervals.
 *
 * A self-contained teaching simulation in the spirit of the RVLS / onlinestatbook
 * "Sampling Distributions" applet. It renders into a container element:
 *
 *     AkmLearn.sampling(element, config)
 *
 * The jamovi analysis builds `config` in R (population, n, statistic, CI level,
 * critical values, translated texts) and inlines this file in an Html result,
 * but the component has no jamovi dependency and can be used on any web page.
 */
(function () {
    "use strict";

    var A = window.AkmLearn = window.AkmLearn || {};

    var COL = {
        primary: "#29ABE2", dark: "#1B1F3B", light: "#EAF7FD", pale: "#CFEAF7",
        red: "#E8505B", green: "#2E9E5B", grey: "#8A8FA3", orange: "#F2A541", purple: "#7B61FF"
    };

    var CSS = [
        ".akml{font-family:Segoe UI,Roboto,Helvetica,Arial,sans-serif;color:#1B1F3B;max-width:900px}",
        ".akml-bar{display:flex;flex-wrap:wrap;gap:6px;align-items:center;margin:4px 0 10px}",
        ".akml button{font:inherit;font-size:13px;padding:5px 10px;border:1px solid #29ABE2;border-radius:4px;",
        "background:#fff;color:#1B1F3B;cursor:pointer}",
        ".akml button:hover{background:#EAF7FD}",
        ".akml button.akml-main{background:#29ABE2;color:#fff;font-weight:600}",
        ".akml button.akml-main:hover{background:#1f95c8}",
        ".akml button.akml-on{background:#1B1F3B;color:#fff;border-color:#1B1F3B}",
        ".akml button:disabled{opacity:.45;cursor:default}",
        ".akml-sep{width:1px;height:22px;background:#d0d6dc;margin:0 4px}",
        ".akml-lbl{font-size:13px;color:#555;margin-left:2px}",
        ".akml-n button{padding:4px 8px;min-width:34px}",
        ".akml-panel{border:1px solid #e3e8ee;border-radius:6px;padding:6px 8px 4px;margin-bottom:8px;background:#fff}",
        ".akml-h{font-size:13px;font-weight:600;margin:0 0 2px}",
        ".akml-help{margin:0 0 4px;font-size:12.5px;color:#3c4354;line-height:1.5}",
        ".akml-help summary{cursor:pointer;color:#1f7fae;font-size:12px;margin:0 0 2px}",
        ".akml-help>div{background:#f4f7fa;border-radius:4px;padding:5px 8px;margin:2px 0 4px}",
        ".akml canvas{display:block;width:100%}",
        ".akml-st{font-size:12.5px;color:#333;line-height:1.5;margin:2px 0}",
        ".akml-st b{color:#1B1F3B}",
        ".akml-say{border-left:4px solid #29ABE2;background:#EAF7FD;padding:8px 10px;font-size:13.5px;line-height:1.55;",
        "margin:0 0 8px;border-radius:0 6px 6px 0}",
        ".akml-ok{color:#2E9E5B;font-weight:600}.akml-no{color:#E8505B;font-weight:600}",
        ".akml-zoom{font-size:13px;display:flex;align-items:center;gap:4px;cursor:pointer}"
    ].join("");

    // ------------------------------------------------------------------
    // helpers
    // ------------------------------------------------------------------
    function randn() {
        var u = 0, v = 0;
        while (u === 0) u = Math.random();
        while (v === 0) v = Math.random();
        return Math.sqrt(-2 * Math.log(u)) * Math.cos(2 * Math.PI * v);
    }
    function npdf(x) { return Math.exp(-0.5 * x * x) / Math.sqrt(2 * Math.PI); }
    function sum(a) { var s = 0; for (var i = 0; i < a.length; i++) s += a[i]; return s; }
    function fmt(x, d) {
        if (x === null || x === undefined || !isFinite(x)) return "—";
        var s = x.toFixed(d);
        return s === "-" + (0).toFixed(d) ? (0).toFixed(d) : s;
    }
    function assign(t, a, b) {
        [a, b].forEach(function (o) { for (var key in o) if (Object.prototype.hasOwnProperty.call(o, key)) t[key] = o[key]; });
        return t;
    }
    function tpl(s, v) {
        return String(s).replace(/\{(\w+)\}/g, function (m, k) { return v[k] === undefined ? m : v[k]; });
    }
    function el(tag, cls, text) {
        var e = document.createElement(tag);
        if (cls) e.className = cls;
        if (text !== undefined) e.textContent = text;
        return e;
    }
    function niceTicks(lo, hi, count) {
        var span = hi - lo;
        if (!(span > 0)) return [lo];
        var step = Math.pow(10, Math.floor(Math.log10(span / count)));
        var err = span / count / step;
        if (err >= 7.5) step *= 10; else if (err >= 3.5) step *= 5; else if (err >= 1.5) step *= 2;
        var out = [], v = Math.ceil(lo / step) * step;
        for (; v <= hi + step * 1e-9; v += step) out.push(Math.abs(v) < step * 1e-9 ? 0 : v);
        return out;
    }
    function tickDigits(ticks) {
        if (ticks.length < 2) return 0;
        var step = Math.abs(ticks[1] - ticks[0]);
        return Math.max(0, -Math.floor(Math.log10(step) + 1e-9));
    }

    // ------------------------------------------------------------------
    // population: every shape has the requested mean and SD
    // ------------------------------------------------------------------
    function makePopulation(cfg) {
        var mu = cfg.mu, sd = cfg.sigma, P = { shape: cfg.shape, binary: cfg.shape === "binary" };
        var s = 0.6, E = Math.exp(s * s / 2), sV = Math.sqrt((Math.exp(s * s) - 1) * Math.exp(s * s));
        if (cfg.shape === "uniform") {
            var h = sd * Math.sqrt(3);
            P.draw = function () { return mu + h * (2 * Math.random() - 1); };
            P.pdf = function (x) { return Math.abs(x - mu) <= h ? 1 / (2 * h) : 0; };
            P.range = [mu - 2.3 * sd, mu + 2.3 * sd];
            P.median = mu;
        } else if (cfg.shape === "right" || cfg.shape === "left") {
            var g = cfg.shape === "right" ? 1 : -1;
            P.draw = function () { return mu + g * sd * (Math.exp(s * randn()) - E) / sV; };
            P.pdf = function (x) {
                var X = E + g * (x - mu) * sV / sd;
                return X <= 0 ? 0 : npdf(Math.log(X) / s) / (X * s) * sV / sd;
            };
            var bound = mu - g * sd * E / sV, tail = mu + g * sd * (Math.exp(s * 2.9) - E) / sV;
            P.range = g > 0 ? [bound - 0.25 * sd, tail] : [tail, bound + 0.25 * sd];
            P.median = mu + g * sd * (1 - E) / sV;
        } else if (cfg.shape === "bimodal") {
            P.draw = function () { return mu + sd * ((Math.random() < 0.5 ? -0.8 : 0.8) + 0.6 * randn()); };
            P.pdf = function (x) {
                var a = (x - mu) / sd;
                return 0.5 * (npdf((a + 0.8) / 0.6) + npdf((a - 0.8) / 0.6)) / (0.6 * sd);
            };
            P.range = [mu - 3.6 * sd, mu + 3.6 * sd];
            P.median = mu;
        } else if (P.binary) {
            var p = cfg.p;
            P.draw = function () { return Math.random() < p ? 1 : 0; };
            P.range = [-0.35, 1.35];
            P.mu = p;
            P.sigma = Math.sqrt(p * (1 - p));
            P.median = NaN;
        } else {
            P.draw = function () { return mu + sd * randn(); };
            P.pdf = function (x) { return npdf((x - mu) / sd) / sd; };
            P.range = [mu - 4 * sd, mu + 4 * sd];
            P.median = mu;
        }
        if (!P.binary) {
            P.mu = mu;
            P.sigma = sd;
        }
        return P;
    }

    // ------------------------------------------------------------------
    // the component
    // ------------------------------------------------------------------
    A.sampling = function (root, cfg) {
        if (typeof root === "string") root = document.getElementById(root);
        if (!root) return;
        var T = cfg.T || {};
        var P = makePopulation(cfg);
        var stat = P.binary ? "prop" : (cfg.stat === "median" ? "median" : "mean");
        var target = stat === "median" ? P.median : P.mu;
        var d = cfg.digits;                       // decimals for values on the data scale
        var dS = P.binary ? 3 : d;                // decimals for statistics
        // percentages with one decimal only when needed (57% stays "57", not "57.0")
        function pctLabel(p) { var v = Math.round(p * 1000) / 10; return fmt(v, v % 1 ? 1 : 0); }
        var level = cfg.level, levelPct = pctLabel(level);
        // share of intervals expected to contain the true value at sample size n: the
        // level, or for the median the exact (binomial) coverage of its interval
        function expCov(n) {
            var c = stat === "median" && cfg.medCov ? cfg.medCov[String(n)] : null;
            return c === null || c === undefined ? level : c;
        }
        var KEEP = 40;                            // intervals shown in the CI panel

        var S = {
            n: cfg.n, vals: [], cis: [], last: null, total: 0, covered: 0,
            byN: {}, anim: null, auto: false, zoom: !!cfg.zoom, flash: null, busy: false
        };

        // ---------------- layout ----------------
        root.innerHTML = "";
        root.className = "akml";
        var style = el("style");
        style.textContent = CSS;
        root.appendChild(style);

        var bar = el("div", "akml-bar");
        var bOne = el("button", "akml-main", "▶ " + T.one);
        var bAdd = [5, 100, 1000, 10000].map(function (k) {
            return el("button", "", "+" + k.toLocaleString(cfg.locale || "tr-TR"));
        });
        var bAuto = el("button", "", "⟳ " + T.auto);
        var bReset = el("button", "", T.reset);
        bar.appendChild(bOne);
        bAdd.forEach(function (b) { bar.appendChild(b); });
        bar.appendChild(bAuto);
        bar.appendChild(bReset);
        bar.appendChild(el("span", "akml-sep"));
        var nBox = el("span", "akml-n");
        nBox.appendChild(el("span", "akml-lbl", "n ="));
        var nBtns = cfg.nChoices.map(function (k) {
            var b = el("button", "", String(k));
            b.addEventListener("click", function () { setN(k); });
            nBox.appendChild(b);
            return b;
        });
        bar.appendChild(nBox);
        bar.appendChild(el("span", "akml-sep"));
        var zl = el("label", "akml-zoom");
        var zc = document.createElement("input");
        zc.type = "checkbox";
        zc.checked = S.zoom;
        zl.appendChild(zc);
        zl.appendChild(document.createTextNode(T.zoom));
        bar.appendChild(zl);
        root.appendChild(bar);

        var say = el("div", "akml-say", T.start);
        function panel(title, h) {
            var p = el("div", "akml-panel");
            var head = el("div", "akml-h", title);
            var cv = document.createElement("canvas");
            var st = el("div", "akml-st");
            p.appendChild(head);
            p.appendChild(cv);
            p.appendChild(st);
            root.appendChild(p);
            return { box: p, head: head, cv: cv, st: st, h: h };
        }
        var pPop = panel(T.popTitle, 120);
        var pSam = panel("", 96);
        root.appendChild(say);
        var pDist = panel(T.distTitle, 170);
        var pCI = cfg.showCI ? panel(tpl(T.ciTitle, { level: levelPct, k: KEEP }), 210) : null;
        var pSEN = cfg.showSEN ? panel(T.senTitle, 150) : null;
        // collapsible plain-language explanation of each panel (open at start)
        // an empty R list arrives as [], whose .pop is a function: help() takes text only
        var HELP = cfg.help || {};
        function help(pn, text) {
            if (!pn || typeof text !== "string" || !text) return;
            var d = document.createElement("details"), s = document.createElement("summary");
            d.className = "akml-help";
            d.open = true;
            s.textContent = T.helpSummary;
            d.appendChild(s);
            d.appendChild(el("div", "", text));
            pn.box.insertBefore(d, pn.cv);
        }
        help(pPop, HELP.pop);
        help(pSam, HELP.sample);
        help(pDist, HELP.dist);
        help(pCI, HELP.ci);
        help(pSEN, HELP.sen);

        var W = 680;
        function setupCanvas(pn) {
            var w = Math.max(420, Math.min(900, root.clientWidth || 680));
            W = w;
            var r = window.devicePixelRatio || 1;
            pn.cv.width = Math.round(w * r);
            pn.cv.height = Math.round(pn.h * r);
            pn.cv.style.height = pn.h + "px";
            var ctx = pn.cv.getContext("2d");
            ctx.setTransform(r, 0, 0, r, 0, 0);
            pn.ctx = ctx;
        }
        var panels = [pPop, pSam, pDist, pCI, pSEN].filter(Boolean);
        panels.forEach(setupCanvas);

        // ---------------- scales ----------------
        var PAD = 34;
        function scale(lo, hi) {
            return function (v) { return PAD + (v - lo) / (hi - lo) * (W - 2 * PAD); };
        }
        function seTheory(n) {
            if (stat === "prop") return Math.sqrt(P.mu * (1 - P.mu) / n);
            if (stat === "median") {
                var f = P.pdf(P.median);
                return f > 0 ? 1 / (2 * f * Math.sqrt(n)) : NaN;
            }
            return P.sigma / Math.sqrt(n);
        }
        function distRange() {
            if (!S.zoom) return P.binary ? [-0.05, 1.05] : P.range;
            var se = seTheory(S.n), lo = target - 4.5 * se, hi = target + 4.5 * se;
            if (P.binary) { lo = Math.max(-0.05, lo); hi = Math.min(1.05, hi); }
            return [lo, hi];
        }
        function axis(ctx, lo, hi, y, digits, fixedTicks) {
            var x = scale(lo, hi), ticks = fixedTicks || niceTicks(lo, hi, 7);
            var dg = digits === undefined ? tickDigits(ticks) : digits;
            ctx.strokeStyle = "#9aa3ad";
            ctx.lineWidth = 1;
            ctx.beginPath();
            ctx.moveTo(PAD, y + 0.5);
            ctx.lineTo(W - PAD, y + 0.5);
            ctx.stroke();
            ctx.fillStyle = "#555";
            ctx.font = "11px Segoe UI,Roboto,Arial,sans-serif";
            ctx.textAlign = "center";
            ctx.textBaseline = "top";
            ticks.forEach(function (t) {
                var px = x(t);
                if (px < PAD - 1 || px > W - PAD + 1) return;
                ctx.beginPath();
                ctx.moveTo(px + 0.5, y);
                ctx.lineTo(px + 0.5, y + 4);
                ctx.stroke();
                ctx.fillText(fmt(t, dg), px, y + 6);
            });
        }
        function vline(ctx, px, y0, y1, color, dash, width) {
            ctx.save();
            ctx.strokeStyle = color;
            ctx.lineWidth = width || 2;
            if (dash) ctx.setLineDash(dash);
            ctx.beginPath();
            ctx.moveTo(px, y0);
            ctx.lineTo(px, y1);
            ctx.stroke();
            ctx.restore();
        }
        function label(ctx, text, px, py, color, align) {
            ctx.fillStyle = color || COL.dark;
            ctx.font = "11.5px Segoe UI,Roboto,Arial,sans-serif";
            ctx.textAlign = align || "left";
            ctx.textBaseline = "middle";
            ctx.fillText(text, px, py);
        }

        // ---------------- population ----------------
        function drawPop() {
            var ctx = pPop.ctx, H = pPop.h, base = H - 20, top = 10;
            ctx.clearRect(0, 0, W, H);
            var lo = P.range[0], hi = P.range[1], x = scale(lo, hi);
            if (P.binary) {
                var bw = (x(1) - x(0)) * 0.35;
                [[0, 1 - P.mu], [1, P.mu]].forEach(function (b) {
                    var h = (base - top) * b[1];
                    ctx.fillStyle = COL.pale;
                    ctx.fillRect(x(b[0]) - bw / 2, base - h, bw, h);
                    ctx.strokeStyle = COL.primary;
                    ctx.strokeRect(x(b[0]) - bw / 2 + 0.5, base - h + 0.5, bw, h);
                    label(ctx, fmt(100 * b[1], 1) + "%", x(b[0]), base - h - 8, COL.dark, "center");
                });
                axis(ctx, lo, hi, base, 0, [0, 1]);
            } else {
                var steps = 240, ymax = 0, i, v, ys = [];
                for (i = 0; i <= steps; i++) {
                    v = P.pdf(lo + (hi - lo) * i / steps);
                    ys.push(v);
                    if (v > ymax) ymax = v;
                }
                ctx.beginPath();
                ctx.moveTo(x(lo), base);
                for (i = 0; i <= steps; i++)
                    ctx.lineTo(x(lo + (hi - lo) * i / steps), base - (base - top) * ys[i] / ymax);
                ctx.lineTo(x(hi), base);
                ctx.closePath();
                ctx.fillStyle = COL.pale;
                ctx.fill();
                ctx.strokeStyle = COL.primary;
                ctx.lineWidth = 1.5;
                ctx.stroke();
                // mean, median and the mean +/- 1 SD bracket
                var yb = top + 10;
                ctx.save();
                ctx.strokeStyle = COL.red;
                ctx.lineWidth = 2;
                ctx.beginPath();
                ctx.moveTo(x(P.mu - P.sigma), yb);
                ctx.lineTo(x(P.mu + P.sigma), yb);
                ctx.stroke();
                ctx.restore();
                label(ctx, "± σ", x(P.mu + P.sigma) + 4, yb, COL.red);
                vline(ctx, x(P.mu), top, base, COL.dark, null, 2);
                label(ctx, "μ", x(P.mu) - 4, top + 24, COL.dark, "right");
                if (Math.abs(P.median - P.mu) > 0.02 * P.sigma) {
                    vline(ctx, x(P.median), top + 16, base, COL.purple, [4, 3], 1.5);
                    label(ctx, T.medShort, x(P.median) + 4, top + 34, COL.purple);
                }
                axis(ctx, lo, hi, base);
            }
            // where the latest sample came from
            var sx = S.anim ? S.anim.r.x : (S.last ? S.last.x : null);
            if (sx) {
                ctx.fillStyle = COL.orange;
                var shown = S.anim ? Math.min(sx.length, Math.ceil(S.anim.prog * sx.length / 0.7)) : sx.length;
                for (var j = 0; j < shown; j++) {
                    var px = x(sx[j]) + (P.binary ? ((j * 37) % 17 - 8) : 0);
                    ctx.fillRect(px - 1, base - 7, 2, 7);
                }
            }
        }

        // ---------------- latest sample ----------------
        function dotLayout(xs, x, r) {
            var cols = {}, out = [];
            for (var i = 0; i < xs.length; i++) {
                var c = Math.round(x(xs[i]) / (2 * r));
                cols[c] = (cols[c] || 0) + 1;
                out.push({ px: c * 2 * r, k: cols[c] });
            }
            return out;
        }
        function drawSample() {
            var ctx = pSam.ctx, H = pSam.h, base = H - 20;
            ctx.clearRect(0, 0, W, H);
            var lo = P.range[0], hi = P.range[1], x = scale(lo, hi);
            var cur = S.anim ? S.anim.r : S.last;
            pSam.head.textContent = tpl(T.sampleTitle, { n: S.n });
            if (!cur) {
                axis(ctx, lo, hi, base, P.binary ? 0 : undefined, P.binary ? [0, 1] : null);
                return;
            }
            var xs = cur.x, n = xs.length;
            var r = Math.max(1.6, Math.min(5, 150 / n)), lay, maxK = 1, stepY;
            if (P.binary) {
                var perRow = Math.max(5, Math.ceil(Math.sqrt(n) * 1.6)), cnt = [0, 0];
                r = Math.max(2, Math.min(5, (x(1) - x(0)) * 0.4 / perRow));
                lay = xs.map(function (v) {
                    var j = cnt[v]++;
                    return { px: x(v) + ((j % perRow) - (perRow - 1) / 2) * 2.3 * r, k: Math.floor(j / perRow) + 1 };
                });
            } else {
                lay = dotLayout(xs, x, r);
            }
            lay.forEach(function (q) { if (q.k > maxK) maxK = q.k; });
            stepY = Math.min(2.3 * r, (base - 18) / maxK);
            var prog = S.anim ? S.anim.prog : 1;
            ctx.fillStyle = COL.primary;
            for (var i = 0; i < n; i++) {
                var start = 0.7 * i / n, f = (prog - start) / 0.3;
                if (f <= 0) continue;
                f = Math.min(1, f);
                var e = 1 - Math.pow(1 - f, 3);
                var yT = base - r - (lay[i].k - 1) * stepY;
                var y = -r + (yT + r) * e;
                ctx.beginPath();
                ctx.arc(lay[i].px, y, r, 0, 2 * Math.PI);
                ctx.fill();
            }
            if (prog >= 1) {
                // statistic, the CI of this sample and the true value
                var yc = 9;
                ctx.save();
                ctx.strokeStyle = cur.cover ? COL.green : COL.red;
                ctx.lineWidth = 3;
                ctx.beginPath();
                ctx.moveTo(x(cur.lo), yc);
                ctx.lineTo(x(cur.hi), yc);
                ctx.stroke();
                ctx.restore();
                vline(ctx, x(cur.stat), 3, base, COL.dark, null, 2);
                vline(ctx, x(target), 3, base, COL.orange, [5, 4], 1.5);
                label(ctx, tpl(T.ciShort, { level: stat === "median" && cur.small ? pctLabel(expCov(cur.n)) : levelPct }),
                      x(cur.hi) + 5, yc, cur.cover ? COL.green : COL.red);
            }
            axis(ctx, lo, hi, base, P.binary ? 0 : undefined, P.binary ? [0, 1] : null);
        }

        // ---------------- sampling distribution ----------------
        function drawDist() {
            var ctx = pDist.ctx, H = pDist.h, base = H - 20, top = 12;
            ctx.clearRect(0, 0, W, H);
            var rg = distRange(), lo = rg[0], hi = rg[1], x = scale(lo, hi);
            var vals = S.vals, k = vals.length, se = seTheory(S.n), i;
            var nb, bw, counts, edges0;
            if (P.binary) {
                // one bar for every possible proportion j/n
                counts = new Array(S.n + 1).fill(0);
                for (i = 0; i < k; i++) counts[Math.round(vals[i] * S.n)]++;
                nb = S.n + 1;
            } else {
                nb = S.zoom ? 50 : 80;
                bw = (hi - lo) / nb;
                edges0 = lo;
                counts = new Array(nb).fill(0);
                for (i = 0; i < k; i++) {
                    var b = Math.floor((vals[i] - lo) / bw);
                    if (b >= 0 && b < nb) counts[b]++;
                }
            }
            var cmax = 1;
            counts.forEach(function (c) { if (c > cmax) cmax = c; });
            // theoretical normal curve, scaled to the counts
            var curve = null, peak = 0;
            if (cfg.showTheory && isFinite(se) && se > 0 && k > 0) {
                var width = P.binary ? 1 / S.n : bw;
                curve = function (v) { return k * width * npdf((v - target) / se) / se; };
                peak = curve(target);
            }
            var ymax = Math.max(cmax, peak) * 1.08;
            var flashBin = S.flash && performance.now() - S.flash.t < 700 ? S.flash.v : null;
            for (i = 0; i < nb; i++) {
                if (!counts[i]) continue;
                var x0, x1;
                if (P.binary) {
                    var v = i / S.n, half = Math.max(1, (x(1) - x(0)) / S.n * 0.4);
                    x0 = x(v) - half; x1 = x(v) + half;
                } else {
                    x0 = x(edges0 + i * bw); x1 = x(edges0 + (i + 1) * bw);
                }
                var h = (base - top) * counts[i] / ymax;
                var isFlash = flashBin !== null && (P.binary ? Math.round(flashBin * S.n) === i :
                    Math.floor((flashBin - lo) / bw) === i);
                ctx.fillStyle = isFlash ? COL.orange : COL.primary;
                ctx.fillRect(x0, base - h, Math.max(1, x1 - x0 - 0.5), h);
            }
            if (curve) {
                ctx.save();
                ctx.strokeStyle = COL.dark;
                ctx.lineWidth = 1.8;
                ctx.beginPath();
                for (i = 0; i <= 200; i++) {
                    var vv = lo + (hi - lo) * i / 200;
                    var yy = base - (base - top) * curve(vv) / ymax;
                    if (i === 0) ctx.moveTo(x(vv), yy); else ctx.lineTo(x(vv), yy);
                }
                ctx.stroke();
                ctx.restore();
            }
            vline(ctx, x(target), top, base, COL.orange, [5, 4], 1.5);
            if (isFinite(se)) {
                var zl = target - cfg.z * se, zh = target + cfg.z * se;
                vline(ctx, x(zl), top + 14, base, COL.grey, [3, 3], 1);
                vline(ctx, x(zh), top + 14, base, COL.grey, [3, 3], 1);
                ctx.save();
                ctx.strokeStyle = COL.grey;
                ctx.beginPath();
                ctx.moveTo(x(zl), top + 16);
                ctx.lineTo(x(zh), top + 16);
                ctx.stroke();
                ctx.restore();
                label(ctx, tpl(T.band, { z: fmt(cfg.z, 2) }), x(zh) + 5, top + 16, COL.grey);
            }
            axis(ctx, lo, hi, base, P.binary && !S.zoom ? 1 : undefined);

            // statistics under the panel
            if (k === 0) {
                pDist.st.textContent = T.distEmpty;
                return;
            }
            var m = sum(vals) / k, ss = 0, inBand = 0;
            for (i = 0; i < k; i++) {
                ss += (vals[i] - m) * (vals[i] - m);
                if (Math.abs(vals[i] - target) <= cfg.z * se) inBand++;
            }
            var sdObs = k > 1 ? Math.sqrt(ss / (k - 1)) : NaN;
            pDist.st.innerHTML = "";
            pDist.st.appendChild(document.createTextNode(tpl(T.distStats, {
                k: k.toLocaleString(cfg.locale || "tr-TR"), mean: fmt(m, dS + 1), sd: fmt(sdObs, dS + 1),
                se: fmt(se, dS + 1), formula: T.seFormula, n: S.n
            })));
            pDist.st.appendChild(el("br"));
            pDist.st.appendChild(document.createTextNode(tpl(T.bandStats, {
                pct: fmt(100 * inBand / k, 1), z: fmt(cfg.z, 2), level: levelPct
            })));
            if (stat === "median" && S.n < 10 && T.bandApprox)
                pDist.st.appendChild(document.createTextNode(" " + tpl(T.bandApprox, { level: levelPct })));
        }

        // ---------------- confidence intervals ----------------
        function drawCI() {
            if (!pCI) return;
            var ctx = pCI.ctx, H = pCI.h, base = H - 20, top = 6;
            ctx.clearRect(0, 0, W, H);
            var rg = distRange(), lo = rg[0], hi = rg[1], x = scale(lo, hi);
            var rows = S.cis, slot = (base - top) / KEEP;
            for (var i = 0; i < rows.length; i++) {
                var c = rows[rows.length - 1 - i], y = top + slot * (i + 0.5);
                var x0 = Math.max(PAD - 6, x(c.lo)), x1 = Math.min(W - PAD + 6, x(c.hi));
                ctx.strokeStyle = c.cover ? COL.green : COL.red;
                ctx.lineWidth = i === 0 && S.flash ? 3 : 1.8;
                ctx.beginPath();
                ctx.moveTo(x0, y);
                ctx.lineTo(x1, y);
                ctx.stroke();
                ctx.fillStyle = c.cover ? COL.green : COL.red;
                ctx.beginPath();
                ctx.arc(x(c.stat), y, 2.2, 0, 2 * Math.PI);
                ctx.fill();
            }
            vline(ctx, x(target), top, base, COL.orange, [5, 4], 2);
            axis(ctx, lo, hi, base, P.binary && !S.zoom ? 1 : undefined);
            if (S.total === 0) {
                pCI.st.textContent = T.ciEmpty;
                return;
            }
            var w = 0;
            S.cis.forEach(function (c) { w += c.hi - c.lo; });
            pCI.st.textContent = tpl(T.ciStats, {
                c: S.covered.toLocaleString(cfg.locale || "tr-TR"), k: S.total.toLocaleString(cfg.locale || "tr-TR"),
                pct: fmt(100 * S.covered / S.total, 1), level: pctLabel(expCov(S.n)), w: fmt(w / S.cis.length, dS)
            });
        }

        // ---------------- SE versus n ----------------
        function drawSEN() {
            if (!pSEN) return;
            var ctx = pSEN.ctx, H = pSEN.h, base = H - 22, top = 10, left = PAD + 18;
            ctx.clearRect(0, 0, W, H);
            var nMax = Math.max.apply(null, cfg.nChoices.concat([S.n]));
            var seMax = seTheory(Math.max(2, Math.min.apply(null, cfg.nChoices))) * 1.1;
            Object.keys(S.byN).forEach(function (key) {
                var q = S.byN[key];
                if (q.k > 1) seMax = Math.max(seMax, Math.sqrt(q.m2 / (q.k - 1)) * 1.05);
            });
            var X = function (n) { return left + (n / nMax) * (W - left - PAD); };
            var Y = function (v) { return base - (base - top) * v / seMax; };
            // axes
            ctx.strokeStyle = "#9aa3ad";
            ctx.lineWidth = 1;
            ctx.beginPath();
            ctx.moveTo(left, top);
            ctx.lineTo(left, base);
            ctx.lineTo(W - PAD, base);
            ctx.stroke();
            ctx.fillStyle = "#555";
            ctx.font = "11px Segoe UI,Roboto,Arial,sans-serif";
            ctx.textAlign = "center";
            ctx.textBaseline = "top";
            niceTicks(0, nMax, 8).forEach(function (t) { ctx.fillText(String(t), X(t), base + 5); });
            ctx.textAlign = "right";
            ctx.textBaseline = "middle";
            var yt = niceTicks(0, seMax, 4), dg = tickDigits(yt);
            yt.forEach(function (t) { ctx.fillText(fmt(t, dg), left - 5, Y(t)); });
            ctx.save();
            ctx.translate(12, (top + base) / 2);
            ctx.rotate(-Math.PI / 2);
            ctx.textAlign = "center";
            ctx.fillText(T.seAxis, 0, 0);
            ctx.restore();
            ctx.textAlign = "right";
            ctx.textBaseline = "bottom";
            ctx.fillText("n", W - PAD, base - 2);
            // theoretical curve
            ctx.save();
            ctx.strokeStyle = COL.dark;
            ctx.lineWidth = 1.8;
            ctx.beginPath();
            for (var n = 2; n <= nMax; n += Math.max(1, nMax / 200)) {
                var v = seTheory(n);
                if (!isFinite(v)) continue;
                if (n === 2) ctx.moveTo(X(n), Y(Math.min(v, seMax))); else ctx.lineTo(X(n), Y(Math.min(v, seMax)));
            }
            ctx.stroke();
            ctx.restore();
            // observed SD of the statistic at every n that was sampled
            Object.keys(S.byN).forEach(function (key) {
                var q = S.byN[key], nn = +key;
                if (q.k < 20) return;
                var sdv = Math.sqrt(q.m2 / (q.k - 1));
                ctx.fillStyle = nn === S.n ? COL.orange : COL.primary;
                ctx.beginPath();
                ctx.arc(X(nn), Y(sdv), nn === S.n ? 5.5 : 4.5, 0, 2 * Math.PI);
                ctx.fill();
            });
            var cur = seTheory(S.n);
            vline(ctx, X(S.n), Y(cur) - 6, base, COL.orange, [3, 3], 1);
            pSEN.st.textContent = tpl(T.senStats, { formula: T.seFormula });
        }

        function drawAll() {
            drawPop();
            drawSample();
            drawDist();
            drawCI();
            drawSEN();
            pPop.st.textContent = P.binary
                ? tpl(T.popStatsProp, { p: fmt(P.mu, 3), sd: fmt(P.sigma, 3) })
                : tpl(T.popStats, { mu: fmt(P.mu, d), sigma: fmt(P.sigma, d), median: fmt(P.median, d), shape: T.shapeName });
        }

        // ---------------- sampling ----------------
        function drawSampleValues(n) {
            var x = new Array(n);
            for (var i = 0; i < n; i++) x[i] = P.draw();
            return x;
        }
        function summarize(x) {
            var n = x.length, m = sum(x) / n, ss = 0, i;
            for (i = 0; i < n; i++) ss += (x[i] - m) * (x[i] - m);
            var r = { x: x, n: n, m: m, s: n > 1 ? Math.sqrt(ss / (n - 1)) : NaN, target: target };
            if (stat === "prop") {
                var z = cfg.z, ph = m;
                r.stat = ph;
                r.count = Math.round(ph * n);
                r.se = Math.sqrt(ph * (1 - ph) / n);
                r.crit = z;
                if (cfg.propCI === "wilson") {
                    var den = 1 + z * z / n, cen = (ph + z * z / (2 * n)) / den;
                    var half = z * Math.sqrt(ph * (1 - ph) / n + z * z / (4 * n * n)) / den;
                    r.lo = cen - half;
                    r.hi = cen + half;
                } else {
                    r.lo = ph - z * r.se;
                    r.hi = ph + z * r.se;
                }
            } else if (stat === "median") {
                var y = x.slice().sort(function (a, b) { return a - b; });
                r.stat = n % 2 ? y[(n - 1) / 2] : (y[n / 2 - 1] + y[n / 2]) / 2;
                // order statistics x(k) and x(n - k + 1); when n is too small for the
                // requested level, the range (k = 1) is used and its coverage reported
                var k = cfg.medR[String(n)] || 0;
                r.small = k < 1;
                r.k = Math.max(1, k);
                r.lo = y[r.k - 1];
                r.hi = y[n - r.k];
            } else {
                r.stat = m;
                if (cfg.ciMethod === "z") {
                    r.se = P.sigma / Math.sqrt(n);
                    r.crit = cfg.z;
                } else {
                    r.se = r.s / Math.sqrt(n);
                    r.crit = cfg.tq[n - 1];
                }
                r.lo = m - r.crit * r.se;
                r.hi = m + r.crit * r.se;
            }
            r.cover = r.lo <= target && target <= r.hi;
            return r;
        }
        function commit(r) {
            S.vals.push(r.stat);
            S.cis.push(r);
            if (S.cis.length > KEEP) S.cis.shift();
            S.total++;
            if (r.cover) S.covered++;
            var q = S.byN[S.n] || (S.byN[S.n] = { k: 0, mean: 0, m2: 0 });
            q.k++;
            var dlt = r.stat - q.mean;
            q.mean += dlt / q.k;
            q.m2 += dlt * (r.stat - q.mean);
            S.last = r;
        }
        function explain(r) {
            var v = {
                n: r.n, df: r.n - 1, m: fmt(r.m, dS), s: fmt(r.s, dS), se: fmt(r.se, dS + 1),
                crit: fmt(r.crit, 3), lo: fmt(r.lo, dS), hi: fmt(r.hi, dS), level: levelPct,
                mu: fmt(target, dS), sigma: fmt(P.sigma, d), sqrtn: fmt(Math.sqrt(r.n), 2),
                md: fmt(r.stat, dS), k: r.k, k2: r.n - r.k + 1, count: r.count, ph: fmt(r.stat, 3),
                p: fmt(P.mu, 3), miss: pctLabel(1 - expCov(r.n)), cov: pctLabel(expCov(r.n))
            };
            // the median interval is labelled with the level it really has when n is too small
            if (stat === "median" && r.small) v.level = v.cov;
            var key = stat === "prop" ? (cfg.propCI === "wilson" ? "sayPropWilson" : "sayPropWald")
                : stat === "median" ? "sayMedian" : (cfg.ciMethod === "z" ? "sayMeanZ" : "sayMeanT");
            say.innerHTML = "";
            say.appendChild(document.createTextNode(tpl(T[key], v) + " "));
            var c = el("span", r.cover ? "akml-ok" : "akml-no", tpl(r.cover ? T.covYes : T.covNo, v));
            say.appendChild(c);
            if (stat === "median" && r.small)
                say.appendChild(el("div", "", tpl(T.medSmall, assign({}, v, { level: levelPct }))));
            else if (stat === "median" && Math.abs(expCov(r.n) - level) > 5e-4 && T.medExact)
                say.appendChild(el("div", "", tpl(T.medExact, assign({}, v, { level: levelPct }))));
            if (stat === "prop" && cfg.propCI !== "wilson" && (r.count === 0 || r.count === r.n))
                say.appendChild(el("div", "", T.waldZero));
        }

        function alive() { return document.body.contains(root); }

        function animateOne(done) {
            if (S.busy) return;
            S.busy = true;
            setButtons();
            var r = summarize(drawSampleValues(S.n));
            var t0 = performance.now(), dur = cfg.speed;
            S.anim = { r: r, prog: 0 };
            function frame(t) {
                if (!alive()) return;
                S.anim.prog = Math.min(1, (t - t0) / dur);
                drawPop();
                drawSample();
                if (S.anim.prog < 1) {
                    window.requestAnimationFrame(frame);
                    return;
                }
                S.anim = null;
                commit(r);
                S.flash = { v: r.stat, t: performance.now() };
                explain(r);
                drawAll();
                S.busy = false;
                setButtons();
                window.setTimeout(function () { if (alive() && !S.busy) { S.flash = null; drawDist(); drawCI(); } }, 750);
                if (done) done();
            }
            window.requestAnimationFrame(frame);
        }

        function addMany(k) {
            if (S.busy) return;
            S.busy = true;
            setButtons();
            var left = k, chunk = 2000;
            function step() {
                if (!alive()) return;
                var m = Math.min(chunk, left), r = null;
                for (var i = 0; i < m; i++) {
                    r = summarize(drawSampleValues(S.n));
                    commit(r);
                }
                left -= m;
                if (left > 0) {
                    drawDist();
                    window.setTimeout(step, 0);
                    return;
                }
                S.flash = null;
                if (r) explain(r);
                drawAll();
                S.busy = false;
                setButtons();
            }
            step();
        }

        function autoLoop() {
            if (!S.auto || !alive()) return;
            animateOne(function () { window.setTimeout(autoLoop, Math.max(150, cfg.speed * 0.4)); });
        }

        function reset() {
            S.vals = [];
            S.cis = [];
            S.total = 0;
            S.covered = 0;
            S.last = null;
            S.flash = null;
            say.textContent = T.start;
            drawAll();
        }

        function setN(k) {
            if (S.busy || k === S.n) return;
            S.n = k;
            reset();
            setButtons();
        }

        function setButtons() {
            bOne.disabled = S.busy || S.auto;
            bAdd.forEach(function (b) { b.disabled = S.busy || S.auto; });
            bReset.disabled = S.busy;
            nBtns.forEach(function (b, i) {
                b.disabled = S.busy;
                b.className = cfg.nChoices[i] === S.n ? "akml-on" : "";
            });
            bAuto.className = S.auto ? "akml-on" : "";
            bAuto.textContent = S.auto ? "■ " + T.stop : "⟳ " + T.auto;
        }

        bOne.addEventListener("click", function () { animateOne(); });
        [5, 100, 1000, 10000].forEach(function (k, i) {
            bAdd[i].addEventListener("click", function () { addMany(k); });
        });
        bAuto.addEventListener("click", function () {
            S.auto = !S.auto;
            setButtons();
            if (S.auto) autoLoop();
        });
        bReset.addEventListener("click", function () {
            S.byN = {};
            reset();
        });
        zc.addEventListener("change", function () {
            S.zoom = zc.checked;
            drawDist();
            drawCI();
        });
        window.addEventListener("resize", function () {
            if (!alive()) return;
            panels.forEach(setupCanvas);
            drawAll();
        });

        pDist.head.textContent = T.distTitle;
        setButtons();
        drawAll();
    };
})();
