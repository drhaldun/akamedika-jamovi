// Compares the JavaScript statistics with R's reference values (see learn_stats_check.R).
require("../inst/learn/stats.js");
const fs = require("fs"), S = globalThis.AkmLearn.stats;
const cases = JSON.parse(fs.readFileSync("tests/out/learn_stats_ref.json", "utf8"));
const d = JSON.parse(fs.readFileSync("tests/out/learn_dist_ref.json", "utf8"));
let ok = 0, bad = 0;
function check(label, a, b) {
    const pass = Math.abs(a - b) <= 1e-8 * Math.max(1, Math.abs(b)) || Math.abs(a - b) < 1e-10;
    if (pass) ok++; else { bad++; console.log("FAIL", label, a, b); }
}
check("pt", S.pt2(d.pt[0], d.pt[1]), d.pt[2]);
check("pf", S.pf(d.pf[0], d.pf[1], d.pf[2]), d.pf[3]);
check("pchisq", S.pchisq(d.pchisq[0], d.pchisq[1]), d.pchisq[2]);
check("pz", S.pz2(d.pz[0]), d.pz[1]);
cases.forEach((c, i) => {
    const g = c.groups;
    if (g.length === 2) {
        check(`student ${i}`, S.studentT(g[0], g[1]).p, c.ref.student);
        check(`welch ${i}`, S.welchT(g[0], g[1]).p, c.ref.welch);
        check(`mwu ${i}`, S.mannWhitney(g[0], g[1]).p, c.ref.mwu);
    } else {
        check(`anova ${i}`, S.anova(g).p, c.ref.anova);
        check(`welchAnova ${i}`, S.welchAnova(g).p, c.ref.welchAnova);
        check(`kruskal ${i}`, S.kruskal(g).p, c.ref.kruskal);
    }
});
// paired t-test and the intervals est ± qt2(alpha, df) · se (learneslestirme)
const paired = JSON.parse(fs.readFileSync("tests/out/learn_paired_ref.json", "utf8"));
paired.forEach((c, i) => {
    [["paired", S.pairedT(c.x, c.y)], ["welch", S.welchT(c.y, c.x)], ["student", S.studentT(c.y, c.x)]].forEach(([k, o]) => {
        const q = S.qt2(c.alpha, o.df);
        check(`${k} p ${i}`, o.p, c[k][0]);
        check(`${k} est ${i}`, o.est, c[k][1]);
        check(`${k} lo ${i}`, o.est - q * o.se, c[k][2]);
        check(`${k} hi ${i}`, o.est + q * o.se, c[k][3]);
    });
});
console.log(`stats.js vs R: ${ok} OK, ${bad} FAIL`);
