/*
 * Akamedika Learn: numerical helpers shared by the simulations.
 *
 * Distribution functions (t, F, chi-square, normal) through the regularized
 * incomplete beta and gamma functions, random generators for the population
 * shapes, and the two- and k-sample tests used in the simulations. The p values
 * match R (t.test, wilcox.test with exact = FALSE, oneway.test, kruskal.test);
 * see tests/stats_check.R.
 */
(function (root) {
    "use strict";

    var A = root.AkmLearn = root.AkmLearn || {};
    var S = A.stats = {};

    // ---------------- special functions ----------------
    var LG = [76.18009172947146, -86.50532032941677, 24.01409824083091,
              -1.231739572450155, 0.1208650973866179e-2, -0.5395239384953e-5];
    function lgamma(x) {
        var y = x, tmp = x + 5.5, ser = 1.000000000190015;
        tmp -= (x + 0.5) * Math.log(tmp);
        for (var j = 0; j < 6; j++) ser += LG[j] / ++y;
        return -tmp + Math.log(2.5066282746310005 * ser / x);
    }

    // continued fraction for the incomplete beta function (Numerical Recipes)
    function betacf(a, b, x) {
        var MAXIT = 300, EPS = 3e-14, FPMIN = 1e-300;
        var qab = a + b, qap = a + 1, qam = a - 1, c = 1, d = 1 - qab * x / qap;
        if (Math.abs(d) < FPMIN) d = FPMIN;
        d = 1 / d;
        var h = d;
        for (var m = 1; m <= MAXIT; m++) {
            var m2 = 2 * m, aa = m * (b - m) * x / ((qam + m2) * (a + m2));
            d = 1 + aa * d; if (Math.abs(d) < FPMIN) d = FPMIN;
            c = 1 + aa / c; if (Math.abs(c) < FPMIN) c = FPMIN;
            d = 1 / d; h *= d * c;
            aa = -(a + m) * (qab + m) * x / ((a + m2) * (qap + m2));
            d = 1 + aa * d; if (Math.abs(d) < FPMIN) d = FPMIN;
            c = 1 + aa / c; if (Math.abs(c) < FPMIN) c = FPMIN;
            d = 1 / d;
            var del = d * c;
            h *= del;
            if (Math.abs(del - 1) < EPS) break;
        }
        return h;
    }
    // regularized incomplete beta I_x(a, b)
    function ibeta(x, a, b) {
        if (x <= 0) return 0;
        if (x >= 1) return 1;
        var bt = Math.exp(lgamma(a + b) - lgamma(a) - lgamma(b) + a * Math.log(x) + b * Math.log(1 - x));
        return x < (a + 1) / (a + b + 2) ? bt * betacf(a, b, x) / a : 1 - bt * betacf(b, a, 1 - x) / b;
    }
    // regularized upper incomplete gamma Q(a, x)
    function gammaQ(a, x) {
        if (x <= 0) return 1;
        var gln = lgamma(a), n, sum, del, ap;
        if (x < a + 1) {
            ap = a; sum = del = 1 / a;
            for (n = 0; n < 500; n++) {
                ap += 1; del *= x / ap; sum += del;
                if (Math.abs(del) < Math.abs(sum) * 3e-15) break;
            }
            return 1 - sum * Math.exp(-x + a * Math.log(x) - gln);
        }
        var b = x + 1 - a, c = 1 / 1e-300, d = 1 / b, h = d;
        for (n = 1; n < 500; n++) {
            var an = -n * (n - a);
            b += 2;
            d = an * d + b; if (Math.abs(d) < 1e-300) d = 1e-300;
            c = b + an / c; if (Math.abs(c) < 1e-300) c = 1e-300;
            d = 1 / d;
            var dl = d * c;
            h *= dl;
            if (Math.abs(dl - 1) < 3e-15) break;
        }
        return Math.exp(-x + a * Math.log(x) - gln) * h;
    }

    // two-sided p of t, upper-tail p of F and chi-square, two-sided normal p
    S.pt2 = function (t, df) { return ibeta(df / (df + t * t), df / 2, 0.5); };
    S.pf = function (F, d1, d2) { return F <= 0 ? 1 : ibeta(d2 / (d2 + d1 * F), d2 / 2, d1 / 2); };
    S.pchisq = function (x, df) { return gammaQ(df / 2, x / 2); };
    S.pz2 = function (z) { return gammaQ(0.5, z * z / 2); };
    // critical t with a two-sided tail area alpha (qt(1 - alpha / 2, df)), by bisection
    S.qt2 = function (alpha, df) {
        var lo = 0, hi = 2;
        while (S.pt2(hi, df) > alpha && hi < 1e6) hi *= 2;
        for (var i = 0; i < 80; i++) {
            var mid = (lo + hi) / 2;
            if (S.pt2(mid, df) > alpha) lo = mid; else hi = mid;
        }
        return (lo + hi) / 2;
    };
    S.lgamma = lgamma;
    S.ibeta = ibeta;

    // ---------------- random numbers ----------------
    S.randn = function () {
        var u = 0, v = 0;
        while (u === 0) u = Math.random();
        while (v === 0) v = Math.random();
        return Math.sqrt(-2 * Math.log(u)) * Math.cos(2 * Math.PI * v);
    };
    S.npdf = function (x) { return Math.exp(-0.5 * x * x) / Math.sqrt(2 * Math.PI); };
    function rchisq(df) { var s = 0; for (var i = 0; i < df; i++) { var z = S.randn(); s += z * z; } return s; }

    // Standardized population shapes: a draw with mean 0 and SD 1, its density,
    // its median (in SD units; not 0 for the skewed shapes, so two skewed groups with
    // equal means but different SDs have different medians) and a plotting range.
    S.shapes = {
        normal: {
            draw: function () { return S.randn(); },
            pdf: function (z) { return S.npdf(z); }, median: 0, range: [-4, 4]
        },
        uniform: {
            draw: function () { return Math.sqrt(3) * (2 * Math.random() - 1); },
            pdf: function (z) { return Math.abs(z) <= Math.sqrt(3) ? 1 / (2 * Math.sqrt(3)) : 0; }, median: 0, range: [-2.4, 2.4]
        },
        skewMild: lognormal(0.5),
        skewStrong: lognormal(1.0),
        heavy: {
            // t with 3 df scaled to SD 1 (variance of t3 is 3)
            draw: function () { return S.randn() / Math.sqrt(rchisq(3) / 3) / Math.sqrt(3); },
            pdf: function (z) {
                var t = z * Math.sqrt(3);
                return Math.sqrt(3) * Math.exp(lgamma(2) - lgamma(1.5)) / Math.sqrt(3 * Math.PI) * Math.pow(1 + t * t / 3, -2);
            }, median: 0, range: [-4.5, 4.5]
        },
        outliers: {
            // 95% N(0, 1) and 5% N(0, 5^2), scaled to SD 1
            draw: function () { var k = Math.sqrt(0.95 + 0.05 * 25); return (Math.random() < 0.05 ? 5 : 1) * S.randn() / k; },
            pdf: function (z) {
                var k = Math.sqrt(0.95 + 0.05 * 25), x = z * k;
                return k * (0.95 * S.npdf(x) + 0.05 * S.npdf(x / 5) / 5);
            }, median: 0, range: [-4.5, 4.5]
        }
    };
    function lognormal(s) {
        var E = Math.exp(s * s / 2), sV = Math.sqrt((Math.exp(s * s) - 1) * Math.exp(s * s));
        return {
            draw: function () { return (Math.exp(s * S.randn()) - E) / sV; },
            pdf: function (z) {
                var X = E + z * sV;
                return X <= 0 ? 0 : S.npdf(Math.log(X) / s) / (X * s) * sV;
            },
            median: (1 - E) / sV,
            range: [-E / sV - 0.3, (Math.exp(s * 2.6) - E) / sV]
        };
    }

    // ---------------- summaries ----------------
    function mean(a) { var s = 0; for (var i = 0; i < a.length; i++) s += a[i]; return s / a.length; }
    function variance(a, m) { var s = 0; for (var i = 0; i < a.length; i++) s += (a[i] - m) * (a[i] - m); return s / (a.length - 1); }
    S.mean = mean;
    S.variance = variance;

    // average ranks of the pooled groups (ties get their mean rank);
    // returns the rank sums per group and the tie correction term sum(t^3 - t)
    function rankSums(groups) {
        var all = [], g, i;
        for (g = 0; g < groups.length; g++)
            for (i = 0; i < groups[g].length; i++) all.push([groups[g][i], g]);
        all.sort(function (a, b) { return a[0] - b[0]; });
        var R = new Array(groups.length).fill(0), ties = 0, N = all.length;
        i = 0;
        while (i < N) {
            var j = i;
            while (j + 1 < N && all[j + 1][0] === all[i][0]) j++;
            var r = (i + j + 2) / 2, t = j - i + 1;
            if (t > 1) ties += t * t * t - t;
            for (var k = i; k <= j; k++) R[all[k][1]] += r;
            i = j + 1;
        }
        return { R: R, ties: ties, N: N };
    }

    // ---------------- tests ----------------
    S.studentT = function (x, y) {
        var n1 = x.length, n2 = y.length, m1 = mean(x), m2 = mean(y);
        var sp = ((n1 - 1) * variance(x, m1) + (n2 - 1) * variance(y, m2)) / (n1 + n2 - 2);
        var se = Math.sqrt(sp * (1 / n1 + 1 / n2)), t = (m1 - m2) / se, df = n1 + n2 - 2;
        return { est: m1 - m2, se: se, stat: t, df: df, p: S.pt2(t, df) };
    };
    S.welchT = function (x, y) {
        var n1 = x.length, n2 = y.length, m1 = mean(x), m2 = mean(y);
        var a = variance(x, m1) / n1, b = variance(y, m2) / n2;
        var t = (m1 - m2) / Math.sqrt(a + b), df = (a + b) * (a + b) / (a * a / (n1 - 1) + b * b / (n2 - 1));
        return { est: m1 - m2, se: Math.sqrt(a + b), stat: t, df: df, p: S.pt2(t, df) };
    };
    // paired t-test of y - x (t.test(y, x, paired = TRUE))
    S.pairedT = function (x, y) {
        var n = x.length, d = new Array(n);
        for (var i = 0; i < n; i++) d[i] = y[i] - x[i];
        var m = mean(d), se = Math.sqrt(variance(d, m) / n), t = m / se, df = n - 1;
        return { est: m, se: se, stat: t, df: df, p: S.pt2(t, df) };
    };
    // normal approximation with continuity and tie corrections (wilcox.test, exact = FALSE)
    S.mannWhitney = function (x, y) {
        var n1 = x.length, n2 = y.length, rs = rankSums([x, y]), N = n1 + n2;
        var W = rs.R[0] - n1 * (n1 + 1) / 2, mu = n1 * n2 / 2;
        var sd = Math.sqrt(n1 * n2 / 12 * ((N + 1) - rs.ties / (N * (N - 1))));
        var d = W - mu, z = (d - (d > 0 ? 0.5 : d < 0 ? -0.5 : 0)) / sd;
        return { stat: W, z: z, p: sd > 0 ? S.pz2(z) : 1 };
    };
    S.anova = function (groups) {
        var k = groups.length, N = 0, grand = 0, ssb = 0, ssw = 0, g;
        for (g = 0; g < k; g++) { N += groups[g].length; grand += mean(groups[g]) * groups[g].length; }
        grand /= N;
        for (g = 0; g < k; g++) {
            var m = mean(groups[g]);
            ssb += groups[g].length * (m - grand) * (m - grand);
            ssw += variance(groups[g], m) * (groups[g].length - 1);
        }
        var F = (ssb / (k - 1)) / (ssw / (N - k));
        return { stat: F, df1: k - 1, df2: N - k, p: S.pf(F, k - 1, N - k) };
    };
    // Welch's ANOVA (oneway.test, var.equal = FALSE)
    S.welchAnova = function (groups) {
        var k = groups.length, w = [], m = [], sw = 0, g;
        for (g = 0; g < k; g++) {
            m[g] = mean(groups[g]);
            w[g] = groups[g].length / variance(groups[g], m[g]);
            sw += w[g];
        }
        var mw = 0;
        for (g = 0; g < k; g++) mw += w[g] * m[g];
        mw /= sw;
        var A = 0, tmp = 0;
        for (g = 0; g < k; g++) {
            A += w[g] * (m[g] - mw) * (m[g] - mw);
            tmp += Math.pow(1 - w[g] / sw, 2) / (groups[g].length - 1);
        }
        A /= (k - 1);
        tmp /= (k * k - 1);
        var F = A / (1 + 2 * (k - 2) * tmp), df2 = 1 / (3 * tmp);
        return { stat: F, df1: k - 1, df2: df2, p: S.pf(F, k - 1, df2) };
    };
    S.kruskal = function (groups) {
        var rs = rankSums(groups), N = rs.N, H = 0;
        for (var g = 0; g < groups.length; g++) H += rs.R[g] * rs.R[g] / groups[g].length;
        H = 12 / (N * (N + 1)) * H - 3 * (N + 1);
        H /= 1 - rs.ties / (N * N * N - N);
        return { stat: H, df: groups.length - 1, p: S.pchisq(H, groups.length - 1) };
    };
})(typeof window !== "undefined" ? window : globalThis);
