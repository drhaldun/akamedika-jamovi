
# Runs every analysis outside jamovi with simulated data and prints the
# results. Run from the module root after `tools/jmc.sh --prepare .`:
#     Rscript tests/run_analyses.R
suppressPackageStartupMessages(library(jmvcore))
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE)))
    if (!grepl("\\.(b|h)\\.R$", f)) source(f)
for (f in list.files("R", pattern = "\\.h\\.R$", full.names = TRUE)) source(f)
for (f in list.files("R", pattern = "\\.b\\.R$", full.names = TRUE)) source(f)

set.seed(42)
show <- function(title, ...) {
    cat("\n=====", title, "=====\n")
    for (x in list(...)) print(x)
}
html <- function(x) gsub("<[^>]+>", " ", x$content)
picked <- function(r) cat("  -> chosen:", r$test$title, "\n")
# first outcome / pair of the analyses that take several
one <- function(r) {
    arr <- tryCatch(r$deps, error = function(e) NULL)
    if (is.null(arr)) arr <- tryCatch(r$pairs, error = function(e) NULL)
    if (is.null(arr)) r else arr$items[[1]]
}

# ---- Comparison: independent groups --------------------------------------------
d <- data.frame(diyet = factor(rep(c("Standart", "DusukKH", "Akdeniz"), each = 55)),
                kilo = c(qnorm(ppoints(55), 3, 0.9), qnorm(ppoints(55), 6, 0.9), qnorm(ppoints(55), 8.5, 0.7)))
d$kilo2 <- d$kilo + rnorm(nrow(d)); d$bos <- ifelse(d$diyet == "Akdeniz", d$kilo, NA)
rm <- sayisalbagimsiz(d, deps = c("kilo", "kilo2", "bos"), group = "diyet")
show("Several outcomes (one has data in a single group)", rm$summary)
r <- one(sayisalbagimsiz(d, deps = "kilo", group = "diyet"))
show("3 groups, normal -> Welch ANOVA", r$checks, r$test, r$posthoc); picked(r)
cat(html(r$report), "\n")

d2 <- data.frame(g = factor(rep(c("A", "B", "C"), c(12, 14, 11))),
                 y = c(rexp(12, 1), rexp(14, 0.5), c(rexp(10, 0.8), 25)))
r <- one(sayisalbagimsiz(d2, deps = "y", group = "g"))
show("3 groups, skewed -> Kruskal-Wallis (default)", r$checks, r$test, r$posthoc); picked(r)
r <- one(sayisalbagimsiz(d2, deps = "y", group = "g", multiNonpar = "robust"))
show("3 groups, skewed, robust option", r$test); picked(r)

d3 <- data.frame(g = factor(rep(c("Kontrol", "Tedavi"), each = 25)),
                 y = c(qnorm(ppoints(25), 10, 2), qnorm(ppoints(25), 12, 3)))
r <- one(sayisalbagimsiz(d3, deps = "y", group = "g"))
show("2 groups -> Welch t by default", r$checks, r$test); picked(r)
r <- one(sayisalbagimsiz(d3, deps = "y", group = "g", twoGroupTest = "levene"))
show("2 groups, Levene option", r$checks); picked(r)

d4 <- data.frame(g = factor(rep(c("A", "B"), each = 20)),
                 nrs = factor(sample(0:10, 40, TRUE), levels = 0:10, ordered = TRUE))
r <- one(kategorikbagimsiz(d4, deps = "nrs", group = "g", depLevel = ""))
show("Ordinal outcome -> Mann-Whitney", r$test); picked(r)

d5 <- data.frame(g = factor(sample(c("A", "B", "C"), 120, TRUE)),
                 mort = factor(sample(c("Yasiyor", "Exitus"), 120, TRUE, prob = c(.7, .3))))
r <- one(kategorikbagimsiz(d5, deps = "mort", group = "g", depLevel = ""))
show("3x2 -> chi-square", r$checks, r$crosstab, r$test, r$posthoc); picked(r)
d6 <- data.frame(g = factor(rep(c("A", "B"), c(8, 9))), y = factor(c(rep("+", 6), rep("-", 2), rep("+", 1), rep("-", 8))))
r <- one(kategorikbagimsiz(d6, deps = "y", group = "g", depLevel = ""))
show("2x2 sparse -> Fisher", r$checks, r$test); picked(r)
d7 <- data.frame(g = factor(sample(c("A", "B", "C"), 30, TRUE)),
                 y = factor(sample(c("x", "y", "z"), 30, TRUE, prob = c(.8, .15, .05))))
r <- one(kategorikbagimsiz(d7, deps = "y", group = "g", depLevel = ""))
show("3x3 sparse -> Fisher-Freeman-Halton", r$checks, r$test); picked(r)

# ---- Comparison: dependent groups --------------------------------------------------
w <- data.frame(t0 = qnorm(ppoints(40), 100, 15))
w$t1 <- w$t0 - 5 + qnorm(ppoints(40), 0, 6)[sample(40)]
w$t2 <- w$t1 - 3 + qnorm(ppoints(40), 0, 6)[sample(40)]
r <- sayisalbagimli(w, measures = c("t0", "t1"))
show("Paired t", r$checks, r$test); picked(r)
r <- sayisalbagimli(w, measures = c("t0", "t1", "t2"))
show("rmANOVA", r$test, r$posthoc); picked(r)
w2 <- data.frame(a = rexp(15), b = rexp(15, 0.5), c = rexp(15, 0.3))
r <- sayisalbagimli(w2, measures = c("a", "b", "c"))
show("Friedman", r$test, r$posthoc); picked(r)
b <- data.frame(t1 = factor(sample(c("Var", "Yok"), 30, TRUE)), t2 = factor(sample(c("Var", "Yok"), 30, TRUE)),
                t3 = factor(sample(c("Var", "Yok"), 30, TRUE)))
r <- kategorikbagimli(b, measures = c("t1", "t2")); show("McNemar", r$test); picked(r)
r <- kategorikbagimli(b, measures = c("t1", "t2", "t3")); show("Cochran Q", r$test, r$posthoc); picked(r)

# ---- Relationship -------------------------------------------------------------------
rel <- data.frame(yas = qnorm(ppoints(60), 50, 10)[sample(60)])
rel$hb <- 14 - 0.03 * rel$yas + qnorm(ppoints(60), 0, 1)[sample(60)]
rel$crp <- rexp(60, 0.1)
rel$cins <- factor(sample(c("E", "K"), 60, TRUE)); rel$grup <- factor(sample(c("A", "B", "C"), 60, TRUE))
rel$gks <- factor(sample(3:15, 60, TRUE), levels = 3:15, ordered = TRUE)
r <- one(iliski(rel, var1 = "yas", var2 = "hb")); show("Pearson", r$test); picked(r); cat(html(r$report), "\n")
r <- one(iliski(rel, var1 = "yas", var2 = "crp")); show("Spearman (non-normal)", r$test); picked(r)
r <- one(iliski(rel, var1 = "yas", var2 = "cins")); show("Point-biserial", r$test); picked(r)
r <- one(iliski(rel, var1 = "crp", var2 = "cins")); show("Cont+binary, non-normal -> Spearman", r$test); picked(r)
r <- one(iliski(rel, var1 = "yas", var2 = "gks")); show("Ordinal with ties -> Kendall", r$test); picked(r)
r <- one(iliski(rel, var1 = "cins", var2 = "grup")); show("Cramer", r$test); picked(r)
r <- iliski(rel, var1 = c("yas", "hb", "crp", "cins"))
show("Several variables: all pairs", r$summary)
r <- iliski(rel, var1 = c("yas", "hb"), var2 = c("crp", "gks"))
show("Variables x With", r$summary)

# ---- wizard -------------------------------------------------------------------------
r <- testsihirbaz(aim = "compare", level = "continuous", groups = "multi", design = "paired",
                  normal = FALSE, large = FALSE)
show("Wizard -> Friedman", html(r$decision))

# ---- Table 1 ---------------------------------------------------------------------------
t1 <- data.frame(grup = factor(sample(c("Ilac", "Plasebo"), 120, TRUE)),
                 yas = round(qnorm(ppoints(120), 55, 12)[sample(120)]),
                 crp = round(rexp(120, 0.05), 1),
                 cins = factor(sample(c("Erkek", "Kadin"), 120, TRUE)),
                 evre = factor(sample(c("I", "II", "III"), 120, TRUE), levels = c("I", "II", "III"), ordered = TRUE),
                 dm = sample(0:1, 120, TRUE))
t1$crp[c(3, 9)] <- NA
r <- tanimlayici(t1, vars = c("yas", "crp", "cins", "evre", "dm"), group = "grup")
show("Table 1 by group", r$table1, r$detail); cat(html(r$report), "\n")
r <- tanimlayici(t1, vars = c("yas", "crp", "cins"), contFormat = "both")
r2 <- tanimlayici(t1, vars = c("yas", "crp", "evre")); show("Detail, variables down rows", r2$detail)
show("Table 1 without group, both formats", r$table1)
t1$merkez <- factor(sample(c("Ankara", "Izmir"), 120, TRUE))
t1$doz <- factor(sample(c("Dusuk", "Orta", "Yuksek"), 120, TRUE), levels = c("Dusuk", "Orta", "Yuksek"), ordered = TRUE)
attr(t1$yas, "jmv-desc") <- "Age (years)"
r <- tanimlayici(t1, vars = c("yas", "crp", "cins", "evre", "dm"), group = "grup", showN = TRUE, showQ = TRUE,
                 showStat = TRUE, showSMD = TRUE, showDiff = TRUE, showOR = TRUE, binaryOneRow = TRUE,
                 meanFormat = "pm", medFormat = "bracket", forceNonpar = "yas", forceExact = "cins",
                 strata = "merkez", table1Html = TRUE, showDetail = FALSE)
show("Table 1: all columns, strata", r$table1, r$table1s); cat(html(r$report), "\n")
stopifnot(grepl("<table", r$t1Html$content))
r <- tanimlayici(t1, vars = c("yas", "crp", "cins", "evre"), group = "doz", design = "rct", showTrend = TRUE,
                 pctType = "row", medFormat = "range", showDetail = FALSE)
show("Table 1: RCT design, ordered groups (trend hidden), row %", r$table1); cat(html(r$report), "\n")
r <- tanimlayici(t1, vars = c("yas", "crp", "cins", "evre"), group = "doz", design = "obs", showTrend = TRUE,
                 pcMethod = "r7", medFormat = "iqr", showDetail = FALSE)
show("Table 1: observational design, p for trend", r$table1); cat(html(r$report), "\n")
r <- tanimlayici(t1, vars = c("yas", "crp", "cins", "evre"), group = "grup", detHarm = TRUE, detWins = TRUE, detMest = TRUE,
                 detSDCI = TRUE, detRobSD = TRUE, detSS = TRUE, detQCI = TRUE, detSF = TRUE, detCvM = TRUE, detJB = TRUE,
                 detOneT = TRUE, refValue = 50, detSkew = TRUE, detKurt = TRUE, detGeo = TRUE, detCI = TRUE,
                 showHomog = TRUE, showFreq = TRUE, freqTotal = TRUE, freqCI = TRUE, freqCum = TRUE)
show("Descriptives: robust, extra normality tests, homogeneity, frequencies with total % and CI", r$detail, r$homog, r$freq)

# ---- sample size -----------------------------------------------------------------------
for (tp in c("twomeans", "paired", "anova", "twoprops", "chisq", "corr", "oneprop", "onemean", "diag", "auc", "survival")) {
    r <- orneklem(type = tp, dropout = 10)
    show(paste("Sample size:", tp), r$result)
    cat(html(r$report), "\n")
}
# n = 21 with 30% dropout: 21 / 0.7 = 30.000000000000004 must give 30, not 31
r <- orneklem(type = "paired", meanDiff = 0.65, sdDiff = 1, dropout = 30)
show("Sample size: dropout rounding (n = 21, 30% -> 30)", r$result)
stopifnot(r$result$getCell(rowNo = 1, "n")$value == 21, r$result$getCell(rowNo = 1, "nAdj")$value == 30)

# ---- diagnostic 2x2 ----------------------------------------------------------------------
r <- tanisalhesap(tp = 90, fp = 70, fn = 10, tn = 30)
show("2x2 counts", r$table2x2, r$metrics, r$posttest); cat(html(r$report), "\n")

# ---- ROC ------------------------------------------------------------------------------------
roc_d <- data.frame(mort = factor(rep(c("Exitus", "Sag"), c(40, 80))))
roc_d$proadm <- c(rnorm(40, 2.5, 1), rnorm(80, 1.2, 0.8))
roc_d$pct <- c(rlnorm(40, 1, 1), rlnorm(80, 0.5, 1))
roc_d$alb <- c(rnorm(40, 2.8, 0.5), rnorm(80, 3.6, 0.5))
r <- roc(roc_d, ref = "mort", refPos = "Exitus", tests = c("proadm", "pct", "alb"))
show("ROC", r$aucTable, r$cutoff, r$delong)

# ---- new output options on every analysis ---------------------------------------------
r <- sayisalbagimli(w, measures = c("t0", "t1"), showNormality = TRUE, showExtremes = TRUE, plotDiff = TRUE)
show("Paired: normality + outliers", r$normality, r$outliers)
r <- sayisalbagimli(w2, measures = c("a", "b", "c"), showNormality = TRUE, showExtremes = TRUE)
show("Repeated 3: outliers", r$outliers)
r <- one(iliski(rel, var1 = "yas", var2 = "crp", showNormality = TRUE, showExtremes = TRUE))
show("Relationship: normality + outliers", r$normality, r$outliers)
r <- one(kategorikbagimsiz(d5, deps = "mort", group = "g", pct = "col", depLevel = ""))
show("Nominal: column percentages", r$crosstab)


# ---- ordinal outcome in the categorical panel ----------------------------------------
r <- one(kategorikbagimsiz(d4, deps = "nrs", group = "g", ordinalTest = "nominal", depLevel = ""))
show("Ordinal treated as nominal", r$test)
o2 <- data.frame(t1 = factor(sample(c("Hafif", "Orta", "Agir"), 40, TRUE), levels = c("Hafif", "Orta", "Agir"), ordered = TRUE))
o2$t2 <- factor(sample(c("Hafif", "Orta", "Agir"), 40, TRUE), levels = c("Hafif", "Orta", "Agir"), ordered = TRUE)
r <- kategorikbagimli(o2, measures = c("t1", "t2")); show("Paired ordinal -> Wilcoxon", r$crosstab, r$test); picked(r)

# ---- risk ------------------------------------------------------------------------------
r <- riskhesap(a = 30, b = 160, c = 2, d = 198); show("Risk calculator (course tPA)", r$measures)
r <- riskhesap(a = 30, b = 10, c = 70, d = 90, design = "casecontrol"); show("Case-control (course COPD)", r$measures)
dd <- data.frame(tedavi = factor(sample(c("Ilac", "Plasebo"), 300, TRUE)))
dd$olum <- factor(ifelse(runif(300) < ifelse(dd$tedavi == "Ilac", 0.12, 0.2), "Exitus", "Sag"))
dd$sigara <- factor(sample(c("Hayir", "Evet"), 300, TRUE)); dd$dm <- factor(sample(c("Yok", "Var"), 300, TRUE))
r <- risk(dd, exposures = c("tedavi", "sigara", "dm"), exposurePos = "Ilac", outcome = "olum", outcomePos = "Exitus")
show("Risk from data: several exposures", r$summary)
r1 <- r$exposures$items[[1]]
show("Risk from data: first exposure", r1$table2x2, r1$measures, r1$tests)
r <- risk(dd, exposures = c("tedavi", "dm"), outcome = "olum", outcomePos = "Exitus", design = "casecontrol")
show("Risk, case-control, several exposures", r$summary)

# ---- agreement -------------------------------------------------------------------------------
ag <- data.frame(r1 = factor(sample(c("Var", "Yok"), 60, TRUE)))
ag$r2 <- factor(ifelse(runif(60) < 0.8, as.character(ag$r1), sample(c("Var", "Yok"), 60, TRUE)))
ag$r3 <- factor(ifelse(runif(60) < 0.7, as.character(ag$r1), sample(c("Var", "Yok"), 60, TRUE)))
r <- uyumkategorik(ag, raters = c("r1", "r2")); show("Cohen kappa", r$agreeTable, r$kappaTable); cat(html(r$report), "\n")
r <- uyumkategorik(ag, raters = c("r1", "r2", "r3"), showCategories = TRUE); show("Fleiss kappa", r$kappaTable, r$pairwise, r$categories)
og <- data.frame(a = factor(sample(1:4, 50, TRUE), levels = 1:4, ordered = TRUE))
og$b <- factor(pmin(4, pmax(1, as.integer(og$a) + sample(-1:1, 50, TRUE))), levels = 1:4, ordered = TRUE)
r <- uyumkategorik(og, raters = c("a", "b")); show("Weighted kappa (ordinal)", r$kappaTable)
hb <- data.frame(cihazA = rnorm(40, 12, 2)); hb$cihazB <- hb$cihazA + rnorm(40, 0.3, 0.5); hb$cihazC <- hb$cihazA + rnorm(40, -0.2, 0.6)
r <- uyumsayisal(hb, measures = c("cihazA", "cihazB", "cihazC"), baLimit = 1.5)
show("ICC + Bland-Altman", r$iccTable, r$baTable); cat(html(r$report), "\n")
r <- tanisalhesap(tp = 90, fp = 70, fn = 10, tn = 30); show("Diagnostic calculator", r$table2x2)
set.seed(21)
dg <- data.frame(ref = factor(sample(c("Hasta", "Saglam"), 200, TRUE, prob = c(0.3, 0.7))))
dis <- dg$ref == "Hasta"
dg$bt <- factor(ifelse(runif(200) < ifelse(dis, 0.85, 0.2), "Pozitif", "Negatif"))
dg$usg <- factor(ifelse(runif(200) < ifelse(dis, 0.7, 0.1), "Var", "Yok"))
dg$lab <- factor(ifelse(runif(200) < ifelse(dis, 0.6, 0.3), "1", "0"))
r <- tanisal(dg, tests = c("bt", "usg", "lab"), ref = "ref", refPos = "Hasta")
show("Diagnostic test from data: several index tests", r$summary, r$tests$items[[1]]$metrics)

# ---- dataset analysis ----------------------------------------------------------------------
# column attributes as jamovi supplies them: "values" (integer codes of a nominal integer
# variable), "jmv-desc" (variable label), "jmv-id" (ID measure type)
set.seed(7)
ds <- data.frame(hasta_no = factor(sprintf("P%03d", c(1:58, 5, 9))))
attr(ds$hasta_no, "jmv-id") <- TRUE
ds$yas <- as.integer(round(rnorm(60, 55, 12)))
attr(ds$yas, "jmv-desc") <- "Age (years)"
ds$crp <- round(rlnorm(60, 2.5, 0.8), 1); ds$crp[c(3, 17)] <- NA; ds$crp[40] <- 999
ds$sigara <- as.integer(sample(0:1, 60, TRUE))
ds$agri <- as.integer(sample(0:4, 60, TRUE))
ds$cins <- factor(sample(c("Erkek", "Kadin"), 60, TRUE)); attr(ds$cins, "values") <- c(1L, 2L)
attr(ds$cins, "jmv-desc") <- "Sex"
ds$evre <- factor(sample(c("I", "II", "III", "IV"), 60, TRUE), levels = c("I", "II", "III", "IV"))
ds$siddet <- factor(sample(c("Hafif", "Orta", "Agir"), 60, TRUE), levels = c("Hafif", "Orta", "Agir", "Cok agir"), ordered = TRUE)
ds$sehir <- factor(sample(c("Ankara", "ankara ", "Izmir", "Bursa", "Van"), 60, TRUE, prob = c(.4, .03, .3, .25, .02)))
ds$hb_txt <- factor(c(sprintf("%.1f", rnorm(57, 13, 1.5)), "yok", "hemoliz", NA))
ds$not <- factor(paste("Hasta notu", sample(1:1000, 60)))
ds$ilac <- factor(sample(c("A", "B"), 60, TRUE)); ds$ilac[1:20] <- NA
ds$hb <- round(rnorm(60, 13, 1.5), 1); ds$hb[ds$yas > 65] <- NA      # MAR: missing in the older patients
r <- veriseti(ds, vars = names(ds), missAnalysis = TRUE)
show("Dataset analysis", r$summary, r$types, r$missing, r$little, r$patterns, r$values, r$warnings, r$text)
cat(html(r$report), "\n")
r <- veriseti(ds, vars = names(ds), split = "cins", freqOrder = "freq", missAnalysis = TRUE)
show("Dataset analysis split by cins", r$summary, r$missing, r$values)
cat(html(r$report), "\n")
ds$grp <- factor(sample(c("A", "B"), 60, TRUE))
r <- tanimlayici(ds, vars = c("yas", "crp", "hb", "agri", "cins", "siddet"), group = "grp", detSE = TRUE, detCV = TRUE,
                 detZeros = TRUE, showFreq = TRUE, showOutliers = TRUE)
show("Descriptives: detailed (columns), frequencies, outliers", r$detail, r$freq, r$outliers)
r <- tanimlayici(ds, vars = c("yas", "crp"), showOutliers = TRUE)
show("Descriptives: detailed (rows), outliers without group", r$detail, r$outliers)

# ---- Descriptives: every statistic switched on (compare with jmv::descriptives) ---------------
allStats <- list(detMode = TRUE, detSum = TRUE, detGeo = TRUE, detTrim = TRUE, detVar = TRUE, detSE = TRUE,
                 detCI = TRUE, detMedCI = TRUE, detRange = TRUE, detIQR = TRUE, detMAD = TRUE, detCV = TRUE,
                 detPcEq = TRUE, pcNEqGr = 5, detPc = TRUE, pcValues = "10,90", detZeros = TRUE,
                 detSkew = TRUE, detKurt = TRUE, detSW = TRUE, detKS = TRUE, detAD = TRUE, detDA = TRUE, detNormal = TRUE, detMinMax = TRUE, detExt = TRUE, detSummary = TRUE,
                 showFreq = TRUE, showOutliers = TRUE, showExtremeN = TRUE, extremeN = 3,
                 plotHist = TRUE, plotDens = TRUE, plotNorm = TRUE, plotQQ = TRUE, plotBox = TRUE, plotBar = TRUE)
r <- do.call(tanimlayici, c(list(data = ds, vars = c("yas", "crp", "cins")), allStats))
show("Descriptives: all statistics (columns)", r$detail, r$freq, r$outliers, r$extremeN)
r <- do.call(tanimlayici, c(list(data = ds, vars = c("yas", "crp"), group = "grp"), allStats))
show("Descriptives: all statistics (rows, by group)", r$detail, r$extremeN)
