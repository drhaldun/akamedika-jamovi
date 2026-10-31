# Renders every plot of the module to tests/out/*.png for visual review.
suppressPackageStartupMessages(library(jmvcore))
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE)))
    if (!grepl("\\.(b|h)\\.R$", f)) source(f)
for (f in list.files("R", pattern = "\\.h\\.R$", full.names = TRUE)) source(f)
for (f in list.files("R", pattern = "\\.b\\.R$", full.names = TRUE)) source(f)
dir.create("tests/out", showWarnings = FALSE)
set.seed(7)
gtheme <- jmvcore:::getGlobalTheme("default", "jmv")$ggtheme

render <- function(cls, opts, data, items, file) {
    o <- do.call(get(paste0(cls, "Options"))$new, opts)
    a <- get(paste0(cls, "Class"))$new(options = o, data = data)
    a$init(); a$run()
    for (it in items) {
        res <- a$results
        arr <- tryCatch(res$deps, error = function(e) NULL)
        if (is.null(arr)) arr <- tryCatch(res$pairs, error = function(e) NULL)
        if (!is.null(arr) && length(arr$items) > 0) res <- arr$items[[1]]   # first outcome / pair
        img <- res[[it]]
        png(sprintf("tests/out/%s_%s.png", file, it), width = img$width * 1.6, height = img$height * 1.6, res = 110)
        priv <- a$.__enclos_env__$private
        f <- priv[[img$.__enclos_env__$private$.renderFun]]
        f(img, ggtheme = gtheme, theme = list())
        dev.off()
    }
    invisible(a)
}
`%||%` <- function(a, b) if (is.null(a)) b else a

d <- data.frame(g = factor(rep(c("Standart", "DusukKH", "Akdeniz"), each = 40)),
                y = c(rnorm(40, 3, 0.9), rnorm(40, 6, 0.9), rnorm(40, 8.5, 0.7)))
render("sayisalbagimsiz", list(deps = "y", group = "g", outlierMethod = "none", showNormality = TRUE,
                            plotXTitle = "Diyet grubu", plotYTitle = "Kilo kaybı (kg)", plotXAngle = "a45", plotZero = TRUE),
       d, c("plot", "hist", "qq"), "secim_anova")
d2 <- data.frame(g = factor(rep(c("A", "B"), c(25, 30))), y = c(rexp(25, 1), rexp(30, 0.4)))
render("sayisalbagimsiz", list(deps = "y", group = "g", plotDiff = TRUE), d2, "plot", "secim_mwu")
d3 <- data.frame(g = factor(rep(c("Kontrol", "Tedavi"), each = 30)), y = c(rnorm(30, 10, 2), rnorm(30, 12, 2)))
render("sayisalbagimsiz", list(deps = "y", group = "g", plotDiff = TRUE, plotPoints = FALSE), d3, "plot", "secim_welch")
w <- data.frame(t0 = rnorm(30, 100, 15)); w$t1 <- w$t0 - rnorm(30, 5, 6); w$t2 <- w$t1 - rnorm(30, 3, 6)
render("sayisalbagimli", list(measures = c("t0", "t1", "t2"), outlierMethod = "none"), w, "plot", "secim_rm")
n <- data.frame(g = factor(sample(c("A", "B"), 120, TRUE)), m = factor(sample(c("Yasiyor", "Exitus"), 120, TRUE)))
render("kategorikbagimsiz", list(deps = "m", group = "g", plotDiff = TRUE), n, "plot", "secim_chisq")
rel <- data.frame(x = qnorm(ppoints(50)) * 10 + 50); rel$y <- 0.5 * rel$x + rnorm(50, 0, 3)
a <- render("iliski", list(var1 = "x", var2 = "y", plotZero = TRUE), rel, "plot", "secim_corr")
cat("corr test chosen:", a$results$pairs$items[[1]]$test$title, "\n")
render("orneklem", list(type = "twomeans"), data.frame(), "plot", "orneklem_twomeans")
render("orneklem", list(type = "diag"), data.frame(), "plot", "orneklem_diag")
render("orneklem", list(type = "oneprop"), data.frame(), "plot", "orneklem_oneprop")
render("tanisalhesap", list(), data.frame(), "faganPlot", "tanisal")
rd <- data.frame(mort = factor(rep(c("Exitus", "Sag"), c(40, 80))))
rd$proadm <- c(rnorm(40, 2.5, 1), rnorm(80, 1.2, 0.8)); rd$alb <- c(rnorm(40, 2.8, 0.5), rnorm(80, 3.6, 0.5))
render("roc", list(ref = "mort", refPos = "Exitus", tests = c("proadm", "alb")), rd, "rocPlot", "roc")
cat("done\n")
render("riskhesap", list(), data.frame(), "forest", "risk")
rk <- data.frame(t = factor(sample(c("Ilac", "Plasebo"), 200, TRUE)), s = factor(sample(c("Evet", "Hayir"), 200, TRUE)))
rk$o <- factor(ifelse(runif(200) < ifelse(rk$t == "Ilac", 0.1, 0.25), "Exitus", "Sag"))
render("risk", list(exposures = c("t", "s"), exposurePos = "Ilac", outcome = "o", outcomePos = "Exitus"), rk, "forestAll", "risk_all")
ag <- data.frame(r1 = factor(sample(c("Hafif", "Orta", "Agir"), 60, TRUE), levels = c("Hafif", "Orta", "Agir")))
ag$r2 <- factor(ifelse(runif(60) < 0.75, as.character(ag$r1), sample(c("Hafif", "Orta", "Agir"), 60, TRUE)), levels = c("Hafif", "Orta", "Agir"))
render("uyumkategorik", list(raters = c("r1", "r2")), ag, "plot", "kappa")
hb <- data.frame(cihazA = rnorm(40, 12, 2)); hb$cihazB <- hb$cihazA + rnorm(40, 0.3, 0.5)
render("uyumsayisal", list(measures = c("cihazA", "cihazB"), baLimit = 1.5), hb, "baPlot", "ba")
cat("done2\n")

ds <- data.frame(yas = as.integer(round(rnorm(80, 55, 12))), crp = round(rlnorm(80, 2.5, 0.8), 1),
                 hb = round(rnorm(80, 13, 1.5), 1), agri = as.integer(sample(0:4, 80, TRUE)),
                 cins = factor(sample(c("Erkek", "Kadin"), 80, TRUE)),
                 evre = factor(sample(c("I", "II", "III", "IV"), 80, TRUE)),
                 siddet = factor(sample(c("Hafif", "Orta", "Agir"), 80, TRUE), levels = c("Hafif", "Orta", "Agir"), ordered = TRUE))
ds$crp[sample(80, 12)] <- NA; ds$hb[ds$yas > 62] <- NA; ds$evre[sample(80, 5)] <- NA
render("veriseti", list(vars = names(ds), missAnalysis = TRUE), ds, c("missPlot"), "veriseti")

# ---- Descriptives plots (array of plot groups, one per variable) -----------------------------
renderArray <- function(a, file) {
    priv <- a$.__enclos_env__$private
    for (key in a$results$plots$itemKeys) {
        grp <- a$results$plots$get(key = key)
        for (img in grp$items) {
            if (!img$visible || is.null(img$state)) next
            png(sprintf("tests/out/%s_%s_%s.png", file, key, img$name), width = img$width * 1.6, height = img$height * 1.6, res = 110)
            priv[[img$.__enclos_env__$private$.renderFun]](img, ggtheme = gtheme, theme = list())
            dev.off()
        }
    }
}
set.seed(11)
dp <- data.frame(PROADM = as.integer(round(rlnorm(154, 7, 0.8))), grp = factor(sample(c("A", "B", "C"), 154, TRUE)),
                 cinsiyet = factor(sample(c("Kadin", "Erkek"), 154, TRUE)))
dp$PROADM[3] <- 9500L
allPlots <- list(plotHist = TRUE, plotDens = TRUE, plotNorm = TRUE, plotQQ = TRUE, plotBox = TRUE, plotViolin = TRUE,
                 plotDot = TRUE, plotBoxMean = TRUE, plotBar = TRUE, plotBarCounts = TRUE)
o <- do.call(tanimlayiciOptions$new, c(list(vars = c("PROADM", "cinsiyet")), allPlots))
a <- tanimlayiciClass$new(options = o, data = dp); a$init(); a$run(); renderArray(a, "desc1")
o <- do.call(tanimlayiciOptions$new, c(list(vars = c("PROADM", "cinsiyet"), group = "grp", plotDotType = "stack"), allPlots))
a <- tanimlayiciClass$new(options = o, data = dp); a$init(); a$run(); renderArray(a, "desc2")
o <- tanimlayiciOptions$new(vars = "PROADM", plotBox = TRUE, plotHist = TRUE)
a <- tanimlayiciClass$new(options = o, data = dp); a$init(); a$run(); renderArray(a, "desc3")
newPlots <- list(plotDQQ = TRUE, plotPP = TRUE, plotECDF = TRUE, plotErr = TRUE, plotSL = TRUE, plotStem = TRUE,
                 plotPie = TRUE, plotPareto = TRUE, plotBar = TRUE, plotBarCounts = TRUE, plotLog = TRUE, plotBox = TRUE, plotHist = TRUE, plotBins = 12)
o <- do.call(tanimlayiciOptions$new, c(list(vars = c("PROADM", "cinsiyet"), group = "grp", plotBarType = "stack"), newPlots))
a <- tanimlayiciClass$new(options = o, data = dp); a$init(); a$run(); renderArray(a, "desc4")
cat(a$results$plots$get(key = "PROADM")$stem$content, "\n")
o <- do.call(tanimlayiciOptions$new, c(list(vars = c("PROADM", "cinsiyet"), plotBarType = "pct", plotErrType = "mediqr"), newPlots))
a <- tanimlayiciClass$new(options = o, data = dp); a$init(); a$run(); renderArray(a, "desc5")
