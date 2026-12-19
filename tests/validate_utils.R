
# Compares the module's own implementations with reference packages.
# Run from the module root:  Rscript tests/validate_utils.R
source("R/utils.R"); source("R/00-missing.R"); source("R/00-polish.R")
set.seed(2026)

ok <- function(label, a, b, tol = 1e-6) {
    pass <- isTRUE(all.equal(unname(as.numeric(a)), unname(as.numeric(b)), tolerance = tol))
    cat(sprintf("[%s] %s  (module=%s ref=%s)\n", if (pass) "OK " else "FAIL", label,
                paste(signif(a, 6), collapse = ","), paste(signif(b, 6), collapse = ",")))
    invisible(pass)
}

# --- Games-Howell vs rstatix --------------------------------------------------
g <- factor(rep(c("A", "B", "C"), c(20, 25, 18)))
y <- c(rnorm(20, 10, 2), rnorm(25, 12, 4), rnorm(18, 11, 1))
gh <- akmGamesHowell(y, g)
ref <- rstatix::games_howell_test(data.frame(y, g), y ~ g)
ok("Games-Howell p (ref rounded to 3 dp)", round(gh$p, 3), ref$p.adj, 1e-9)   # rstatix rounds to 3 decimals

# --- Dunn (KW) vs dunn.test ----------------------------------------------------
yr <- round(y)  # ties
dn <- akmDunnKW(yr, g, "bonferroni")
ref <- invisible(capture.output(dt <- dunn.test::dunn.test(yr, g, method = "bonferroni", altp = TRUE)))
# dunn.test orders comparisons A-B, A-C, B-C and reports Z = mean rank(row) - mean rank(col)
ok("Dunn |z|", abs(dn$stat), abs(dt$Z), 1e-6)
ok("Dunn p adj", dn$padj, dt$altP.adjusted, 1e-6)

# --- Robust ANOVA vs WRS2 ------------------------------------------------------
t1 <- akmT1way(y, g)
ref <- WRS2::t1way(y ~ g, data = data.frame(y, g), tr = 0.2)
ok("t1way F", t1$F, ref$test)
ok("t1way df2", t1$df2, ref$df2)
ok("t1way p", t1$p, ref$p.value)
yp <- akmYuenPairs(y, g, adjust = "none")
ref <- WRS2::lincon(y ~ g, data = data.frame(y, g), tr = 0.2, method = "none")
ok("lincon psihat", abs(yp$diff), abs(ref$comp[, "psihat"]))
ok("lincon p (unadjusted)", yp$p, ref$comp[, "p.value"], 1e-6)

# --- rmANOVA (GG) vs car-free univariate check via aov ---------------------------
Y <- cbind(t1 = rnorm(15, 5), t2 = rnorm(15, 5.5), t3 = rnorm(15, 6.2))
Y[, 2] <- Y[, 2] + Y[, 1] * 0.5
rm <- akmRmAnova(Y)
long <- data.frame(v = c(Y), time = factor(rep(colnames(Y), each = 15)), id = factor(rep(1:15, 3)))
av <- summary(aov(v ~ time + Error(id / time), data = long))
Fref <- av[["Error: id:time"]][[1]][["F value"]][1]
ok("rmANOVA F", rm$F, Fref)
ref <- rstatix::anova_test(long, dv = v, wid = id, within = time)
ok("GG epsilon", rm$eps, ref$`Sphericity Corrections`$GGe, 1e-2)
ok("HF epsilon (car via rstatix)", rm$epsHF, min(1, ref$`Sphericity Corrections`$HFe), 1e-2)
# strong sphericity violation (GG epsilon < 0.75): the module uses GG, and HF agrees with car
set.seed(21)
b <- rnorm(20)
Ys <- cbind(b + rnorm(20, 0, 0.3), b + rnorm(20, 0, 0.3), rnorm(20, 1, 3), rnorm(20, 1.5, 6))
rms <- akmRmAnova(Ys)
longs <- data.frame(v = c(Ys), time = factor(rep(paste0("t", 1:4), each = 20)), id = factor(rep(1:20, 4)))
refs <- rstatix::anova_test(longs, dv = v, wid = id, within = time)$`Sphericity Corrections`
ok("Sphericity violated: GG epsilon < 0.75 -> Greenhouse-Geisser used", rms$eps < 0.75 && isTRUE(rms$useGG), TRUE)
ok("GG epsilon (violated)", rms$eps, refs$GGe, 1e-2)
ok("HF epsilon (violated, car via rstatix)", rms$epsHF, min(1, refs$HFe), 1e-2)
ok("rmANOVA tiny n: HF falls back to GG instead of NaN", is.finite(akmRmAnova(cbind(c(1, 2), c(2, 4)))$epsHF), TRUE)

# --- Cochran Q vs hand example (Sheskin) ------------------------------------------
X <- matrix(c(1,1,1, 1,1,0, 0,1,0, 0,0,0, 1,1,1, 0,1,1, 0,1,0, 1,1,0, 0,0,0, 1,1,1, 0,1,0, 0,1,1), ncol = 3, byrow = TRUE)
cq <- akmCochranQ(X)
ref <- rstatix::cochran_qtest(data.frame(y = c(X), t = factor(rep(1:3, each = 12)), id = factor(rep(1:12, 3))), y ~ t | id)
ok("Cochran Q", cq$Q, ref$statistic)

# --- DeLong vs pROC -----------------------------------------------------------
d <- c(rep(TRUE, 40), rep(FALSE, 60))
x1 <- c(rnorm(40, 1.2), rnorm(60, 0))
x2 <- c(rnorm(40, 0.6), rnorm(60, 0)) + 0.3 * x1
x1 <- round(x1, 1)  # ties
a1 <- akmDelongAUC(x1[d], x1[!d])
a2 <- akmDelongAUC(x2[d], x2[!d])
r1 <- pROC::roc(d, x1, direction = "<", quiet = TRUE)
r2 <- pROC::roc(d, x2, direction = "<", quiet = TRUE)
ok("AUC", a1$auc, as.numeric(pROC::auc(r1)))
ok("AUC CI (DeLong)", c(a1$lower, a1$upper), as.numeric(pROC::ci.auc(r1, method = "delong"))[c(1, 3)])
dt <- akmDelongTest(a1$pl, a2$pl)
ref <- pROC::roc.test(r1, r2, method = "delong")
ok("DeLong z", dt$z, ref$statistic)
ok("DeLong p", dt$p, ref$p.value)
co <- akmRocCoords(x1, d, "higher")
best <- akmOptimalCut(co, "youden")
pc <- pROC::coords(r1, "best", best.method = "youden", ret = c("sensitivity", "specificity"))
ok("Youden sens/spec", c(best$sens, best$spec), c(pc$sensitivity[1], pc$specificity[1]))

# --- Diagnostic metrics vs epiR -------------------------------------------------
dm <- akmDiagMetrics(90, 70, 10, 30)
ref <- epiR::epi.tests(as.table(matrix(c(90, 10, 70, 30), 2, dimnames = list(c("T+", "T-"), c("D+", "D-")))), method = "exact")
dd <- ref$detail
ok("Sens + exact CI", dm$sens, unlist(dd[dd$statistic == "se", 2:4]))
ok("Spec + exact CI", dm$spec, unlist(dd[dd$statistic == "sp", 2:4]))
ok("PPV + exact CI", dm$ppv, unlist(dd[dd$statistic == "pv.pos", 2:4]))
ok("LR+ + CI", dm$lrp, unlist(dd[dd$statistic == "lr.pos", 2:4]))
ok("LR- + CI", dm$lrn, unlist(dd[dd$statistic == "lr.neg", 2:4]))
ok("DOR + CI", dm$dor, unlist(dd[dd$statistic == "diag.or", 2:4]))

# --- Sample size ------------------------------------------------------------------
n <- akmSolveN(function(n) akmPowT2(n, 1, 5, 10, 0.05, 2), 0.8)
ok("two means n/group (ref 64)", n, ceiling(power.t.test(delta = 5, sd = 10, power = 0.8)$n))
n <- akmSolveN(function(n) akmPowTpaired(n, 3, 6, 0.05, 2), 0.9)
ok("paired n (ref)", n, ceiling(power.t.test(delta = 3, sd = 6, power = 0.9, type = "paired")$n))
n <- akmSolveN(function(n) akmPowAnova(n, 3, 0.25, 0.05), 0.8)
ok("ANOVA n/group f=.25 k=3 (ref)", n, ceiling(pwr::pwr.anova.test(k = 3, f = 0.25, power = 0.8)$n))
n <- akmSolveN(function(N) akmPowChisq(N, 0.3, 1, 0.05), 0.8)
ok("chisq N w=.3 df=1 (ref)", n, ceiling(pwr::pwr.chisq.test(w = 0.3, df = 1, power = 0.8)$N))
ok("two props p=.2/.4 CC (ref 91)", ceiling(akmNTwoProps(0.2, 0.4, 1, 0.05, 0.8, 2, TRUE)), 91)
ok("two props no CC (ref 82)", ceiling(akmNTwoProps(0.2, 0.4, 1, 0.05, 0.8, 2, FALSE)), 82)
ok("events HR=.7 (ref 247)", ceiling(akmEventsLogrank(0.7, 1, 0.05, 0.8, 2)), 247)
# rounding up must ignore floating-point noise (21 / 0.7 = 30.000000000000004)
ok("Dropout 30%: n = 21 -> 30 (not 31)", akmCeil(21 / (1 - 30 / 100)), 30)
ok("Dropout 10%: n = 64 -> 72 (71.1 rounds up)", akmCeil(64 / (1 - 10 / 100)), 72)
ok("Allocation ratio 0.7 x 10 -> 7 (not 8)", akmCeil(0.7 * 10), 7)
ok("NNT for risks 30% vs 20% is 10 (not 11)", akmCeil(akmNNT(akmRiskMeasures(3, 7, 2, 8)$rd)$nnt), 10)
nA <- akmSolveN(function(n) akmPowAuc(n, 1, 0.7, 0.5, 0.05, 2), 0.8)
cat("AUC 0.70 vs 0.50, ratio 1: n positives =", nA, "(check by simulation below)\n")
nA <- akmSolveN(function(n) akmPowAuc(n, 1, 0.8, 0.5, 0.05, 2), 0.8)
cat("AUC 0.80 vs 0.50, ratio 1: n positives =", nA, "(check by simulation below)\n")

# Simulated power of the DeLong z-test (binormal model) at the computed n
simPower <- function(A, n, reps = 3000) {
    mu <- sqrt(2) * qnorm(A)
    mean(replicate(reps, {
        r <- akmDelongAUC(rnorm(n, mu), rnorm(n, 0))
        r$p < 0.05 && r$auc > 0.5
    }))
}
cat("Simulated power, AUC 0.70, n=32/32:", simPower(0.70, 32), "\n")
cat("Simulated power, AUC 0.80, n=14/14:", simPower(0.80, 14), "\n")

# --- Normality tests vs nortest / moments ------------------------------------------
for (n in c(25, 60, 150, 40)) {
    xx <- if (n == 40) rnorm(n) else rexp(n) + rnorm(n, 0, 0.3)
    l <- nortest::lillie.test(xx); a <- nortest::ad.test(xx)
    ok(sprintf("Lilliefors n=%d", n), akmLillie(xx), c(l$statistic, l$p.value))
    ok(sprintf("Anderson-Darling n=%d", n), akmAD(xx), c(a$statistic, a$p.value))
    sk <- moments::agostino.test(xx); ku <- moments::anscombe.test(xx)
    K2 <- unname(sk$statistic[2]^2 + ku$statistic[2]^2)
    ok(sprintf("D'Agostino K2 n=%d", n), akmDagostino(xx), c(K2, pchisq(K2, 2, lower.tail = FALSE)))
}

# --- Risk measures vs epiR / DescTools -----------------------------------------------
rm1 <- akmRiskMeasures(30, 160, 2, 198, rdMethod = "wald")
ep <- epiR::epi.2by2(as.table(matrix(c(30, 2, 160, 198), 2)), method = "cohort.count")
ok("RR + CI", rm1$rr, unlist(ep$massoc.detail$RR.strata.wald[1, 1:3]))
ok("OR + CI", rm1$or, unlist(ep$massoc.detail$OR.strata.wald[1, 1:3]))
ok("RD (Wald, %)", 100 * rm1$rd, unlist(ep$massoc.detail$ARisk.strata.wald[1, 1:3]))
rmN <- akmRiskMeasures(56, 14, 48, 32)
dt <- DescTools::BinomDiffCI(56, 70, 48, 80, method = "score")
ok("RD Newcombe score", rmN$rd, dt[1, 1:3])
nt <- akmNNT(rmN$rd, harmful = FALSE)
cat("NNT example (beneficial event):", nt$type, round(nt$nnt, 2), round(nt$lower, 2), round(nt$upper, 2), "\n")

# --- Kappa vs irr / psych ---------------------------------------------------------------
r1 <- sample(1:4, 80, TRUE); r2 <- ifelse(runif(80) < 0.6, r1, sample(1:4, 80, TRUE))
for (wt in c("none", "linear", "quadratic")) {
    kk <- akmCohenKappa(r1, r2, 1:4, wt)
    ref <- irr::kappa2(cbind(r1, r2), weight = switch(wt, none = "unweighted", linear = "equal", quadratic = "squared"))
    ok(paste("Cohen kappa", wt), kk$kappa, ref$value)
    ok(paste("Cohen kappa z", wt), kk$z, ref$statistic, 1e-4)
}
ps <- psych::cohen.kappa(cbind(r1, r2))
kk <- akmCohenKappa(r1, r2, 1:4, "none")
ok("Cohen kappa CI (psych)", c(kk$lower, kk$upper), ps$confid[1, c(1, 3)], 1e-4)
R3 <- cbind(r1, r2, ifelse(runif(80) < 0.5, r1, sample(1:4, 80, TRUE)))
fk <- akmFleissKappa(R3, 1:4)
ref <- irr::kappam.fleiss(R3, detail = TRUE)
ok("Fleiss kappa", fk$kappa, ref$value)
ok("Fleiss z", fk$z, ref$statistic)
ok("Fleiss category kappas", fk$cat$kappa, as.numeric(ref$detail[, "Kappa"]), 1e-3)

# --- ICC vs psych --------------------------------------------------------------------------
Yi <- cbind(a = rnorm(30, 50, 10)); Yi <- cbind(Yi, b = Yi[, 1] + rnorm(30, 2, 4), c = Yi[, 1] + rnorm(30, -1, 5))
ic <- akmICC(Yi)
ref <- psych::ICC(Yi, lmer = FALSE)$results
ok("ICC values", ic$icc, ref$ICC)
ok("ICC lower", ic$lower, ref$`lower bound`, 1e-4)
ok("ICC upper", ic$upper, ref$`upper bound`, 1e-4)
ok("ICC F", ic$F, ref$F)

# --- Little's MCAR test vs published naniar result (airquality) --------------------
lm1 <- akmLittleMCAR(airquality)
ok("Little MCAR statistic (naniar docs: 35.1)", round(lm1$statistic, 1), 35.1)
ok("Little MCAR df (naniar docs: 14)", lm1$df, 14)
ok("Little MCAR p (naniar docs: 0.00142)", round(lm1$p, 5), 0.00142)
ok("Little MCAR patterns (naniar docs: 4)", lm1$patterns, 4)
# EM = maximum likelihood: direct optimisation of the observed-data likelihood
# starting from the EM estimates must not improve it
aq <- as.matrix(airquality[, 1:4])
obsLL <- function(mu, S) {
    sum(apply(aq, 1, function(r) {
        o <- !is.na(r)
        mvtnorm_ld <- function(x, m, V) -0.5 * (length(x) * log(2 * pi) + determinant(V)$modulus + drop(t(x - m) %*% solve(V) %*% (x - m)))
        mvtnorm_ld(r[o], mu[o], S[o, o, drop = FALSE])
    }))
}
em <- akmEMNorm(aq)
par0 <- c(em$mu, chol(em$sigma)[upper.tri(diag(4), diag = TRUE)])
negLL <- function(par) {
    U <- matrix(0, 4, 4); U[upper.tri(U, diag = TRUE)] <- par[5:14]
    -obsLL(par[1:4], crossprod(U))
}
opt <- optim(par0, negLL, method = "BFGS", control = list(reltol = 1e-12))
ok("EM log-likelihood is the maximum (optim gains < 1e-6)", -negLL(par0) - (-opt$value) > -1e-6, TRUE)

# --- differences with confidence intervals ------------------------------------------
rmx <- akmRiskMeasures(30, 160, 2, 198)
ok("Newcombe difference = risk-measure RD (Newcombe)", akmNewcombeDiff(30, 190, 2, 200), rmx$rd)
ok("Median CI n = 20: 6th and 15th order statistics (Altman, Statistics with Confidence)", akmMedianCI(1:20)[2:3], c(6, 15))
ok("Median CI n = 10: 2nd and 9th order statistics", akmMedianCI(1:10)[2:3], c(2, 9))
xc <- rnorm(40); yc <- xc + rnorm(40)
ok("Pearson CI (Fisher z) = cor.test", akmCorCI(cor(xc, yc), 40), cor.test(xc, yc)$conf.int)
ok("Bonett-Price: equal samples give difference 0", akmMedianDiffBP(1:15, 1:15)[1], 0)

# --- rank-biserial r (Kerby 2014 simple difference): positive when group 1 is larger --
xr <- c(80, 77, 79, 75, 82); yr <- c(70, 73, 72, 74, 71)
Ur <- unname(wilcox.test(xr, yr)$statistic)
ok("Rank-biserial r = +1 when every value of group 1 is larger", 2 * Ur / 25 - 1, 1)

# --- Table 1 helpers ------------------------------------------------------------------
xa <- c(5.1, 6.2, 7.3, 5.8, 6.9); xb <- c(4.2, 5.0, 4.8, 5.5, 4.1)
ok("SMD continuous = |mean diff| / sqrt((var1 + var2)/2)", akmSMDcont(xa, xb),
   abs(mean(xa) - mean(xb)) / sqrt((var(xa) + var(xb)) / 2))
fa <- c(rep("y", 30), rep("n", 70)); fb <- c(rep("y", 45), rep("n", 55))
ok("SMD categorical (binary) = Austin's formula", akmSMDcat(fa, fb, c("n", "y")),
   abs(0.30 - 0.45) / sqrt((0.30 * 0.70 + 0.45 * 0.55) / 2))
ok("SMD categorical: complete separation (100% vs 0%) is infinite, not 0", akmSMDcat(rep("y", 10), rep("n", 12), c("n", "y")), Inf)
ok("SMD categorical: 3 levels, one group all in one level", akmSMDcat(rep("a", 10), c(rep("b", 6), rep("c", 6)), c("a", "b", "c")), Inf)
ok("SMD categorical: 100% vs 50% stays finite", is.finite(akmSMDcat(rep("y", 10), c(rep("y", 5), rep("n", 5)), c("n", "y"))), TRUE)
ok("SMD continuous: constant groups with different values -> Inf", akmSMDcont(c(1, 1, 1), c(2, 2)), Inf)
ok("SMD continuous: identical constant groups -> 0", akmSMDcont(c(1, 1, 1), c(1, 1)), 0)
set.seed(4); xj <- round(rnorm(60, 10, 3)); gj <- factor(rep(c("low", "mid", "high"), each = 20), levels = c("low", "mid", "high"), ordered = TRUE)
xj[gj == "high"] <- xj[gj == "high"] + 2
jt <- akmJT(xj, gj)
kt <- suppressWarnings(cor.test(xj, as.numeric(gj), method = "kendall", exact = FALSE))
ok("Jonckheere-Terpstra z (ties) = Kendall S z between outcome and group", jt$z, unname(kt$statistic))
ok("Jonckheere-Terpstra p = Kendall p", jt$p, kt$p.value)
gb <- factor(rep(1:4, each = 50)); yb <- factor(c(rbinom(50, 1, .2), rbinom(50, 1, .3), rbinom(50, 1, .35), rbinom(50, 1, .5)))
cnt <- tapply(yb == "1", gb, sum); nn <- tapply(yb, gb, length)
ca <- suppressWarnings(prop.trend.test(cnt, nn))
ok("Linear-by-linear M2 = Cochran-Armitage chi2 * (N-1)/N", akmLinLin(yb, gb)$M2, unname(ca$statistic) * 199 / 200)

# --- Detailed descriptives (phase B) -------------------------------------------------
set.seed(11); xd <- rlnorm(45, 1, 0.6)
ok("Quantile CI p = 0.5 equals the median CI ranks (n = 20)", akmQuantileCI(1:20, 0.5), c(6, 15))
ok("Quantile CI p = 0.25, n = 100: ranks from qbinom (17th and 35th)", akmQuantileCI(1:100, 0.25),
   c(qbinom(0.025, 100, 0.25), qbinom(0.975, 100, 0.25) + 1))
if (requireNamespace("DescTools", quietly = TRUE)) {
    ok("SD CI = sqrt(DescTools::VarCI classic)", akmSDCI(xd), sqrt(unname(DescTools::VarCI(xd, method = "classic")[2:3])))
    ok("Geometric mean CI = DescTools::Gmean", akmGeoCI(xd), unname(DescTools::Gmean(xd, conf.level = 0.95)))
}
if (requireNamespace("WRS2", quietly = TRUE))
    ok("Winsorized mean 20% = WRS2::winmean", akmWinsorMean(xd, 0.2), WRS2::winmean(xd, 0.2))
ok("Huber M-estimator = MASS::huber (k = 1.339)", akmHuber(xd), MASS::huber(xd, k = 1.339)$mu)
ok("Biweight on symmetric data = centre", akmBiweight(c(-3:3, 0)), 0)
if (requireNamespace("nortest", quietly = TRUE)) {
    ok("Shapiro-Francia p = nortest::sf.test", akmShapiroFrancia(xd)[["p"]], nortest::sf.test(xd)$p.value)
    ok("Cramer-von Mises p = nortest::cvm.test", akmCvM(xd)[["p"]], nortest::cvm.test(xd)$p.value)
}
if (requireNamespace("moments", quietly = TRUE))
    ok("Jarque-Bera p = moments::jarque.test", akmJarqueBera(xd)[["p"]], moments::jarque.test(xd)$p.value)
gd <- factor(rep(c("a", "b", "c"), 15))
if (requireNamespace("car", quietly = TRUE))
    ok("Brown-Forsythe = car::leveneTest(center = median)", akmBrownForsythe(xd, gd)[["p"]],
       car::leveneTest(xd, gd, center = median)[["Pr(>F)"]][1])

# --- Dataset Analysis: missing-value structure ------------------------------------------
set.seed(9)
ent <- rbinom(60, 1, 0.3)
dm <- data.frame(ent = ent, dk = ifelse(ent == 1, round(rnorm(60, 30, 5)), NA), yas = rnorm(60, 60, 8),
                 snl_a = NA_real_, snl_b = NA_real_)
dm$snl_a[1:40] <- 1; dm$snl_b[1:40] <- 0
st <- akmStructural(is.na(dm$dk), dm, exclude = "dk")
ok("Missing by design found: dk missing exactly when ent = 0", as.numeric(identical(c(st$var, st$levels), c("ent", "0"))), 1)
ok("No design rule for random missingness", as.numeric(is.null(akmStructural(c(rep(TRUE, 5), rep(FALSE, 55))[sample(60)], dm[c("ent", "yas")]))), 1)
bl <- akmMissBlocks(dm[c("snl_a", "snl_b", "dk")])
ok("Variables missing in the same cases form one block", vapply(bl, function(b) length(b$vars), 1L), c(2L, 1L))
ok("Block label from the common prefix", as.numeric(akmBlockLabel(c("snl_a", "snl_b", "snl_c")) == "snl_*"), 1)
ok("Block label from the common suffix", as.numeric(akmBlockLabel(c("skb_t0", "dkb_t0")) == "*_t0"), 1)

# --- numbers stored as text sort numerically --------------------------------------------
ok("Natural order of numeric text levels", as.numeric(identical(levels(akmReorder(factor(c("10", "7", "*", "9", "11")))), c("7", "9", "10", "11", "*"))), 1)
ok("Ordinary text levels keep their order", as.numeric(identical(levels(akmReorder(factor(c("b", "a", "c")))), c("a", "b", "c"))), 1)
ok("Data decimals: recorded values", akmDataDecimals(c(1.25, 3.5, 2)), 2)
ok("Data decimals: calculated hours (minutes / 60) -> 1", as.numeric(akmDataDecimals(c(400, 310, 125) / 60)), 1)
ok("Data decimals: calculated ratio around 0.16 -> 2", as.numeric(akmDataDecimals(c(1, 2, 5) / c(7, 13, 31))), 2)
ok("Data decimals: unrounded salaries around 3250 -> derived 0", as.numeric(akmDataDecimals(c(3230.91639097, 3270.36503771, 3229.76388836))), 0)
ok("Data decimals: integers mixed with unrounded values -> derived", isTRUE(attr(akmDataDecimals(c(4150, 3550, 8163.12615224, 6922.46959568)), "derived")), TRUE)
ok("Data decimals: large recorded values with 2 decimals", akmDataDecimals(c(123456.25, 98765.5, 100000.75)), 2)
ok("Data decimals: floating point noise ignored", akmDataDecimals(c(0.1 * 3, 0.7, 1.2)), 1)


# --- 2026-11-01 method revision: R7 quartiles, Tukey-only extremes, Yates 2x2, Altman-Bland --
xq <- c(2, 4, 4, 5, 7, 9, 10, 15, 21, 40)
ok("Quartiles: linear interpolation (type 7)", akmQuartiles(xq), quantile(xq, c(.25, .5, .75), type = 7, names = FALSE))
xe <- c(xq, 80)   # 80 lies beyond Q3 + 3 x IQR, 40 only beyond 1.5 x IQR
ok("Extremes: Tukey 3 x IQR only", which(akmExtremeFlags(xe)), 11)
ok("Extremes: legacy method 'both' treated as Tukey", akmExtremeFlags(xq, "both"), akmExtremeFlags(xq, "iqr"))
z0 <- c(rep(0, 20), 3, 8)
ot0 <- akmOutlierTable(z0, seq_along(z0))
ok("Outlier list, IQR = 0: values outside the box are extreme", sort(ot0$row), c(21, 22))
ok("Outlier list, IQR = 0: distance blank (NA), not Inf", all(is.na(ot0$dist)), TRUE)
ot1 <- akmOutlierTable(xq, seq_along(xq))
ok("Outlier list: distance from the nearer box edge in IQR units", ot1$dist[ot1$row == 10], (40 - quantile(xq, .75, type = 7)) / IQR(xq, type = 7))
m22 <- matrix(c(12, 5, 7, 16), 2)
gq <- factor(rep(c("A", "B", "A", "B"), c(12, 5, 7, 16))); yq <- factor(rep(c("y", "y", "n", "n"), c(12, 5, 7, 16)))
ok("Group p (2 x 2 chi-square) uses Yates", akmGroupP("chisq", yq, gq), suppressWarnings(chisq.test(table(gq, yq), correct = TRUE))$p.value)
set.seed(11); los <- rexp(120, 1 / 4)
ok("Altman-Bland: non-negative, mean < 2 SD -> not normal", isTRUE(mean(los) < 2 * sd(los)) && identical(akmShapeOK(los), FALSE), TRUE)
set.seed(12); hb <- rnorm(200, 13, 1.5)
ok("Altman-Bland: mean >= 2 SD leaves the decision to skewness/kurtosis", akmShapeOK(hb), TRUE)


# --- 2026-12-17 audit fixes (DENETIM_20261217.md) -------------------------------------
source("R/00-estim.R")
ha <- c(3, 5, 2, 8, 6, 7, 4, 5, 9, 12, 3, 4, 40); hb <- c(3, 4, 2, 5, 7, 3, 4, 1, 6, 5, 3, 2, 4)
ok("A5 Hodges-Lehmann (paired) = DescTools::HodgesLehmann", akmHL(ha - hb), DescTools::HodgesLehmann(ha - hb))
hx <- c(5, 5, 5, 5, 5, 5, 5, 5); hy <- c(4, 5, 6, 7, 5, 6, 4, 8)
ok("A6 Hodges-Lehmann (two samples) = DescTools::HodgesLehmann", akmHL(hx, hy), DescTools::HodgesLehmann(hx, hy))
ya <- c(1, 2, 3, 3, 3, 4, 9); yb <- c(2, 2, 3, 3, 3, 4, 5)
yu <- WRS2::yuen(y ~ g, data.frame(y = c(ya, yb), g = factor(rep(c("A", "B"), each = 7))))
ok("A7 Yuen SE when trimmed means are equal (WRS2 CI half-width / t)", akmYuenSE(ya, yb) * qt(.975, yu$df), diff(yu$conf.int) / 2)
tb <- matrix(c(10, 3, 0, 6, 12, 4, 0, 7, 9), 3, byrow = TRUE)
bw <- akmBowker(tb)
ok("B2 McNemar-Bowker over non-empty pairs (DescTools::BowkerTest drops none here)", c(bw$stat, bw$df),
   c(sum((tb[upper.tri(tb)] - t(tb)[upper.tri(tb)])^2 / (tb[upper.tri(tb)] + t(tb)[upper.tri(tb)]), na.rm = TRUE), 2))
ok("B11 Cochran Q, no change between measurements -> Q = 0, p = 1", unlist(akmCochranQ(cbind(c(1, 1, 0, 0), c(1, 1, 0, 0), c(1, 1, 0, 0)))[c("Q", "p")]), c(0, 1))
ok("B6 exact rule: 2 x 2 with expected < 5 -> Fisher", akmNeedsExact(matrix(c(8, 2, 1, 5), 2)), TRUE)
ok("C5 limits of agreement always mean ± 1.96 SD (CI level 90%)",
   { set.seed(9); a1 <- rnorm(30); a2 <- a1 + rnorm(30, .2, .5); ba <- akmBlandAltman(a1, a2, level = .90); c(ba$loa_lo[1], ba$loa_hi[1]) },
   { d <- a1 - a2; mean(d) + c(-1, 1) * qnorm(.975) * sd(d) })
cc <- data.frame(cut = 1:4, sens = c(1, .9, .9, .5), spec = c(.2, .6, .7, .9))
ok("C4 cut-off for sensitivity >= 0.9: highest specificity, ties broken by sensitivity", akmOptimalCut(cc, "sens", .9)$cut, 3)
ok("C4 target not reachable is flagged", isFALSE(attr(akmOptimalCut(cc, "spec", .95), "reached")), TRUE)
ok("C8 cut-off shown with all its digits", as.numeric(akmFmtCut(241293)), 241293)
set.seed(5); xt <- rbinom(90, 1, .4); gt <- rep(1:3, each = 30)
ok("D8 Cochran-Armitage (N r^2) = DescTools::CochranArmitageTest",
   akmLinLin(xt, gt, ca = TRUE)$p, DescTools::CochranArmitageTest(table(xt, gt))$p.value)
ok("C2 merged category order keeps the ordinal order",
   as.numeric(akmMergeOrder(list(factor(c("low", "high"), levels = c("low", "high"), ordered = TRUE),
                      factor(c("low", "mid", "high"), levels = c("low", "mid", "high"), ordered = TRUE))) == c("low", "mid", "high")), rep(1, 3))
ok("B11 Wilson interval for x = 0 starts exactly at 0, for x = n ends at 1 (DescTools)",
   c(akmPropCI(0, 40, "wilson")[2], akmPropCI(10, 10, "wilson")[3]),
   c(DescTools::BinomCI(0, 40, method = "wilson")[2], DescTools::BinomCI(10, 10, method = "wilson")[3]))
ok("B5 no events at all: RR and OR not estimable (NA), risk difference 0",
   { rmz <- akmRiskMeasures(0, 40, 0, 10); c(is.na(rmz$rr[1]), is.na(rmz$or[1]), rmz$rd[1]) }, c(1, 1, 0))
yd <- function(a, b) { lev <- sort(unique(c(a, b))); pa <- prop.table(table(factor(a, lev)))[-1]; pb <- prop.table(table(factor(b, lev)))[-1]
    S <- (diag(pa, length(pa)) - outer(pa, pa) + diag(pb, length(pb)) - outer(pb, pb)) / 2; sqrt(drop(t(pa - pb) %*% MASS::ginv(S) %*% (pa - pb))) }
set.seed(8); so <- sample(c("I", "II", "III"), 60, TRUE, prob = c(.5, .3, .2)); sg <- rep(c("A", "B"), each = 30)
ok("D9 ordinal SMD = Yang-Dalton over categories (tableone formula)", akmSMD(so, sg, categorical = TRUE), yd(so[sg == "A"], so[sg == "B"]))

# ---- 2026-12-19: sign test for two paired ordinal measurements with < 5 categories ----
source("R/00-sign.R")
set.seed(19); sa <- sample(1:3, 50, TRUE); sb <- pmin(3, pmax(1, sa - sample(c(-1, 0, 0, 1, 1), 50, TRUE)))
st <- akmSignTest(sa, sb)
ok("Sign test p = binom.test (ties left out)", st$p, binom.test(sum(sa > sb), sum(sa != sb))$p.value)
ok("Sign test p = DescTools::SignTest", st$p, DescTools::SignTest(sa, sb)$p.value)
ok("Sign test counts add up to N", st$pos + st$neg + st$ties, 50)
ok("Sign test: no change gives NA p", as.numeric(is.na(akmSignTest(1:5, 1:5)$p)), 1)
ok("Number of categories: defined factor levels", akmNCat(list(factor("a", levels = c("a", "b", "c")))), 3)
source("R/decision.R"); .self <- NULL; . <- function(x) x
dcode <- function(nc) akmDecide(.self, list(aim = "compare", level = "ordinal", design = "paired", k = 2, nCat = nc))$code
ok("Decision: 3 categories -> sign test", as.numeric(dcode(3) == "sign"), 1)
ok("Decision: 4 categories -> sign test", as.numeric(dcode(4) == "sign"), 1)
ok("Decision: 5 categories -> Wilcoxon", as.numeric(dcode(5) == "wilcoxon"), 1)
ok("Number of categories counts unused defined levels (5-step scale, 4 used)",
   akmNCat(list(factor(c("s1", "s2", "s3", "s4"), levels = paste0("s", 1:5)))), 5)
