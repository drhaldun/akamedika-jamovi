/*
 * Akamedika Learn: small UI helpers shared by the simulations (styles, DOM,
 * canvases, axes, number formatting). Attaches AkmLearn.ui.
 */
(function (root) {
    "use strict";

    var A = root.AkmLearn = root.AkmLearn || {};
    var U = A.ui = {};

    U.COL = {
        primary: "#29ABE2", dark: "#1B1F3B", light: "#EAF7FD", pale: "#CFEAF7",
        red: "#E8505B", green: "#2E9E5B", grey: "#8A8FA3", orange: "#F2A541", purple: "#7B61FF"
    };
    U.SERIES = ["#29ABE2", "#E8505B", "#2E9E5B", "#F2A541", "#7B61FF"];

    U.CSS = [
        ".akml{font-family:Segoe UI,Roboto,Helvetica,Arial,sans-serif;color:#1B1F3B;max-width:900px}",
        ".akml-bar{display:flex;flex-wrap:wrap;gap:6px;align-items:center;margin:4px 0 8px}",
        ".akml button{font:inherit;font-size:13px;padding:5px 10px;border:1px solid #29ABE2;border-radius:4px;",
        "background:#fff;color:#1B1F3B;cursor:pointer}",
        ".akml button:hover{background:#EAF7FD}",
        ".akml button.akml-main{background:#29ABE2;color:#fff;font-weight:600}",
        ".akml button.akml-main:hover{background:#1f95c8}",
        ".akml button.akml-on{background:#1B1F3B;color:#fff;border-color:#1B1F3B}",
        ".akml button:disabled{opacity:.45;cursor:default}",
        ".akml-sep{width:1px;height:22px;background:#d0d6dc;margin:0 4px}",
        ".akml-lbl{font-size:13px;color:#555;margin-right:2px}",
        ".akml-panel{border:1px solid #e3e8ee;border-radius:6px;padding:6px 8px 4px;margin-bottom:8px;background:#fff}",
        ".akml-h{font-size:13px;font-weight:600;margin:0 0 2px}",
        ".akml-help{margin:0 0 4px;font-size:12.5px;color:#3c4354;line-height:1.5}",
        ".akml-help summary{cursor:pointer;color:#1f7fae;font-size:12px;margin:0 0 2px}",
        ".akml-help>div{background:#f4f7fa;border-radius:4px;padding:5px 8px;margin:2px 0 4px}",
        ".akml canvas{display:block;width:100%}",
        ".akml-st{font-size:12.5px;color:#333;line-height:1.5;margin:2px 0}",
        ".akml-say{border-left:4px solid #29ABE2;background:#EAF7FD;padding:8px 10px;font-size:13.5px;line-height:1.55;",
        "margin:0 0 8px;border-radius:0 6px 6px 0}",
        ".akml-note{font-size:12.5px;color:#555;margin:0 0 8px;line-height:1.45}",
        ".akml-ok{color:#2E9E5B;font-weight:600}.akml-no{color:#E8505B;font-weight:600}",
        ".akml-tab{border-collapse:collapse;font-size:12.5px;margin:4px 0}",
        ".akml-tab td,.akml-tab th{padding:2px 10px 2px 0;text-align:left}",
        ".akml-tab th{font-weight:600;border-bottom:1px solid #d0d6dc}",
        ".akml-tab td.num{text-align:right;font-variant-numeric:tabular-nums}"
    ].join("");

    U.fmt = function (x, d) {
        if (x === null || x === undefined || !isFinite(x)) return "—";
        var s = x.toFixed(d);
        return s === "-" + (0).toFixed(d) ? (0).toFixed(d) : s;
    };
    U.fmtP = function (p) { return p < 0.001 ? "<0.001" : p.toFixed(3); };
    U.tpl = function (s, v) {
        return String(s).replace(/\{(\w+)\}/g, function (m, k) { return v[k] === undefined ? m : v[k]; });
    };
    U.el = function (tag, cls, text) {
        var e = document.createElement(tag);
        if (cls) e.className = cls;
        if (text !== undefined) e.textContent = text;
        return e;
    };
    U.niceTicks = function (lo, hi, count) {
        var span = hi - lo;
        if (!(span > 0)) return [lo];
        var step = Math.pow(10, Math.floor(Math.log10(span / count)));
        var err = span / count / step;
        if (err >= 7.5) step *= 10; else if (err >= 3.5) step *= 5; else if (err >= 1.5) step *= 2;
        var out = [], v = Math.ceil(lo / step) * step;
        for (; v <= hi + step * 1e-9; v += step) out.push(Math.abs(v) < step * 1e-9 ? 0 : v);
        return out;
    };
    U.tickDigits = function (ticks) {
        if (ticks.length < 2) return 0;
        return Math.max(0, -Math.floor(Math.log10(Math.abs(ticks[1] - ticks[0])) + 1e-9));
    };
    // Wilson interval of a proportion
    U.wilson = function (x, n, z) {
        if (!n) return [NaN, NaN];
        z = z || 1.96;
        var p = x / n, den = 1 + z * z / n, cen = (p + z * z / (2 * n)) / den;
        var half = z * Math.sqrt(p * (1 - p) / n + z * z / (4 * n * n)) / den;
        return [Math.max(0, cen - half), Math.min(1, cen + half)];
    };

    // A panel: title, canvas (CSS height h) and a statistics line
    U.panel = function (parent, title, h) {
        var p = U.el("div", "akml-panel"), head = U.el("div", "akml-h", title);
        var cv = document.createElement("canvas"), st = U.el("div", "akml-st");
        p.appendChild(head);
        p.appendChild(cv);
        p.appendChild(st);
        parent.appendChild(p);
        return { box: p, head: head, cv: cv, st: st, h: h };
    };
    // collapsible plain-language explanation under the title of a panel (open at start)
    U.help = function (pn, text, summary) {
        if (!pn || typeof text !== "string" || !text) return;
        var d = document.createElement("details"), s = document.createElement("summary");
        d.className = "akml-help";
        d.open = true;
        s.textContent = summary;
        d.appendChild(s);
        d.appendChild(U.el("div", "", text));
        pn.box.insertBefore(d, pn.cv);
    };
    // sizes the canvas to the container width (device-pixel sharp); returns the width
    U.setupCanvas = function (pn, container) {
        var w = Math.max(420, Math.min(900, container.clientWidth || 680));
        var r = window.devicePixelRatio || 1;
        pn.cv.width = Math.round(w * r);
        pn.cv.height = Math.round(pn.h * r);
        pn.cv.style.height = pn.h + "px";
        pn.ctx = pn.cv.getContext("2d");
        pn.ctx.setTransform(r, 0, 0, r, 0, 0);
        pn.w = w;
        return w;
    };
    U.text = function (ctx, s, x, y, color, align, base, size) {
        ctx.fillStyle = color || U.COL.dark;
        ctx.font = (size || 11.5) + "px Segoe UI,Roboto,Arial,sans-serif";
        ctx.textAlign = align || "left";
        ctx.textBaseline = base || "middle";
        ctx.fillText(s, x, y);
    };
    U.line = function (ctx, x0, y0, x1, y1, color, width, dash) {
        ctx.save();
        ctx.strokeStyle = color;
        ctx.lineWidth = width || 1;
        if (dash) ctx.setLineDash(dash);
        ctx.beginPath();
        ctx.moveTo(x0, y0);
        ctx.lineTo(x1, y1);
        ctx.stroke();
        ctx.restore();
    };
    // horizontal axis from px0 to px1 for values lo..hi at height y
    U.axis = function (ctx, lo, hi, px0, px1, y, opts) {
        opts = opts || {};
        var ticks = opts.ticks || U.niceTicks(lo, hi, opts.count || 7);
        var dg = opts.digits === undefined ? U.tickDigits(ticks) : opts.digits;
        U.line(ctx, px0, y + 0.5, px1, y + 0.5, "#9aa3ad", 1);
        ticks.forEach(function (t) {
            var px = px0 + (t - lo) / (hi - lo) * (px1 - px0);
            if (px < px0 - 1 || px > px1 + 1) return;
            U.line(ctx, px + 0.5, y, px + 0.5, y + 4, "#9aa3ad", 1);
            U.text(ctx, (opts.format ? opts.format(t) : U.fmt(t, dg)), px, y + 6, "#555", "center", "top", 11);
        });
    };
    U.alive = function (el) { return document.body.contains(el); };
})(typeof window !== "undefined" ? window : globalThis);
