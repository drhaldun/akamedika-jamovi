
tanimlayiciClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "tanimlayiciClass",
    inherit = tanimlayiciBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = c(akmT1Private(), akmDescSkelPrivate(), list(

        .derived = FALSE,   # a calculated variable got the two-significant-digit precision

        .init = function() {
            if (length(self$options$vars) == 0) {
                self$results$instructions$setVisible(TRUE)
                self$results$instructions$setContent(paste0(
                    "<ul style='line-height:1.5'><li>",
                    akmEsc(.('Variables: all variables to be described (continuous, ordinal or nominal).')), "</li><li>",
                    akmEsc(.('Grouping variable (optional): Table 1 is split by its groups and the groups are compared.')), "</li><li>",
                    akmEsc(.('Strata (optional): a separate Table 1 for each level of this variable.')), "</li><li>",
                    akmEsc(.('Always median (IQR) + rank test: numeric variables shown as median (IQR) and compared with the Mann-Whitney U or Kruskal-Wallis test, whatever the normality check says (e.g. CRP, length of stay).')), "</li><li>",
                    akmEsc(.("Always Fisher's exact test: categorical variables compared with Fisher's exact test even when the expected counts allow the chi-square test.")), "</li></ul><p>",
                    akmEsc(.('Variables in the last two boxes must also be in Variables; leave them empty to let the module choose.')), "</p><p>",
                    akmEsc(.('Continuous variables are shown as mean (SD) when normally distributed, otherwise as median (IQR); categorical variables as n (%). Normality: Shapiro-Wilk p > 0.05; with n ≥ 30 and p ≤ 0.05 it is judged on skewness and kurtosis (Kim 2013) and, for variables that cannot be negative, on whether the mean was at least twice the standard deviation (Altman and Bland 1996).')),
                    "</p>"))
                for (nm in c("table1", "table1s", "t1Html", "detail", "homog", "freq",
                             "outliers", "extremeN", "report"))
                    self$results[[nm]]$setVisible(FALSE)
            }
            if (!self$options$showTable1)
                self$results$table1s$setVisible(FALSE)
            private$.skeleton()
        },

        .typeOf = function(x) {
            if (is.numeric(x))
                return(if (length(unique(stats::na.omit(x))) <= 2) "nominal" else "continuous")
            if (is.ordered(x)) "ordinal" else "nominal"
        },

        .toNum = function(x) {
            if (is.numeric(x))
                return(x)
            v <- suppressWarnings(as.numeric(as.character(x)))
            if (all(is.na(v) == is.na(x)))
                return(v)
            as.numeric(x)
        },

        # decimals of a summary statistic: one more than the data, or fixed
        .digits = function(x, extra = 1) {
            o <- self$options
            if (!o$autoDecimals)
                return(o$decimals)
            dd <- akmDataDecimals(x)
            if (isTRUE(attr(dd, "derived")))
                private$.derived <- TRUE
            as.numeric(dd) + extra
        },

        .pctDigits = function() if (self$options$autoDecimals) 1 else max(0, self$options$decimals),

        .shortTest = function(code) {
            switch(code,
                ttest_welch = .("Welch's t-test"),
                ttest_student = .("Student's t-test"),
                mwu = .('Mann-Whitney U test'),
                anova_welch = .("Welch's ANOVA"),
                kw = .('Kruskal-Wallis test'),
                robust = .('Robust ANOVA'),
                chisq = .('Chi-square test (Yates correction in 2 × 2 tables)'),
                fisher = .("Fisher's exact test"),
                fisher_rxc = .('Fisher-Freeman-Halton exact test'),
                "")
        },

        # mean (SD) / median (IQR) decision for one continuous variable
        .contDecision = function(x, g) {
            o <- self$options
            parts <- if (is.null(g)) list(x) else split(x, g)
            parts <- parts[vapply(parts, length, 1L) > 0]
            ps <- vapply(parts, function(v) akmShapiro(v)["p"], numeric(1))
            normal <- all(!is.na(ps)) && all(ps > o$swAlpha)
            large <- min(vapply(parts, length, 1L)) >= o$largeN
            ext <- if (o$outlierMethod == "none") 0 else
                sum(vapply(parts, function(v) sum(akmExtremeFlags(v, o$outlierMethod, type = private$.qtype())), numeric(1)))
            # presentation (Akamedika flowchart): normal in every group, where n >= largeN with
            # a significant Shapiro-Wilk test is judged on skewness and kurtosis
            dn <- lapply(parts, akmDescNormal, alpha = o$swAlpha, largeN = o$largeN, nonneg = all(x[is.finite(x)] >= 0))
            list(param = (normal || large) && ext == 0, normal = normal, large = large, extremes = ext > 0,
                 desc = all(vapply(dn, function(d) d$normal, logical(1))),
                 visual = any(vapply(dn, function(d) d$status == "visual", logical(1))))
        },

        .cellCont = function(v, fmt, d) {
            v <- v[is.finite(v)]
            if (length(v) == 0)
                return("—")
            o <- self$options
            f <- function(x) akmFmt(x, d)
            if (fmt == "meansd")
                return(if (o$meanFormat == "pm") paste0(f(mean(v)), " ± ", f(stats::sd(v)))
                       else paste0(f(mean(v)), " (", f(stats::sd(v)), ")"))
            q <- private$.quart(v)
            d0 <- if (o$autoDecimals) max(0, d - 1) else d
            switch(o$medFormat,
                bracket = paste0(f(q[2]), " [", f(q[1]), ", ", f(q[3]), "]"),
                iqr = paste0(f(q[2]), " (", f(q[3] - q[1]), ")"),
                range = paste0(f(q[2]), " (", akmFmt(min(v), d0), "–", akmFmt(max(v), d0), ")"),
                paste0(f(q[2]), " (", f(q[1]), "–", f(q[3]), ")"))
        },

        .run = function() {
            o <- self$options
            private$.derived <- FALSE
            if (length(o$vars) == 0)
                return()
            hasG <- !is.null(o$group)
            gAll <- if (hasG) self$data[[o$group]] else NULL
            keep <- if (hasG) !is.na(gAll) else rep(TRUE, nrow(self$data))
            g <- if (hasG) akmReorder(droplevels(as.factor(gAll[keep])), o$groupOrder) else NULL
            glev <- if (hasG) levels(g) else character()
            if (hasG && length(glev) < 2)
                jmvcore::reject(.('The grouping variable must have at least two groups with data.'))

            m <- private$.table1(if (o$showTable1) self$results$table1 else NULL, rep(TRUE, nrow(self$data)))
            models <- list(m)
            if (!is.null(o$strata) && o$showTable1) {
                sAll <- self$data[[o$strata]]
                for (lv in self$results$table1s$itemKeys) {
                    tb <- self$results$table1s$get(key = lv)
                    idx <- !is.na(sAll) & as.character(sAll) == lv
                    if (sum(idx & keep) == 0) {
                        tb$setVisible(FALSE)
                        next
                    }
                    ms <- tryCatch(private$.table1(tb, idx, lv), error = function(e) {
                        tb$setError(conditionMessage(e))
                        NULL
                    })
                    if (!is.null(ms))
                        models <- c(models, list(ms))
                }
            }
            if (o$table1Html && o$showTable1)
                self$results$t1Html$setContent(private$.t1Html(models))

            # detailed statistics, outliers and plots use the cases with a group
            det <- list()
            outl <- list()
            rid <- private$.rowIds()[keep]
            for (v in o$vars) {
                fm <- m$fmtsOf[[v]]
                if (is.null(fm))
                    next
                x <- self$data[[v]][keep]
                isOrd <- private$.typeOf(x) == "ordinal"
                xn <- if (isOrd) private$.toNum(x) else x
                xv <- xn[!is.na(x)]
                if (o$showDetail)
                    det <- c(det, private$.detailCont(v, xn, g, glev,
                        if (length(fm) == 2) .('Both') else private$.statLabel(fm),
                        private$.digits(xv), private$.digits(xv, extra = 0), fm))
                if ((o$showOutliers || o$showExtremeN) && !isOrd)
                    outl <- c(outl, list(list(v = v, x = xn, rows = rid)))
            }
            if (o$showDetail)
                private$.fillDetail(det, hasG)
            if (o$showHomog && hasG)
                private$.fillHomog(keep, g)
            if (o$zOut || o$flagOut)
                private$.fillOutputs()
            if (o$showFreq)
                private$.fillFreq(keep)
            if (o$showOutliers)
                private$.fillOutliers(outl, g, glev, hasG)
            if (o$showExtremeN)
                private$.fillExtremeN(outl, g, glev, hasG)
            if (o$plotHist || o$plotDens || o$plotNorm || o$plotQQ || o$plotBox || o$plotViolin || o$plotDot || o$plotBar ||
                o$plotDQQ || o$plotPP || o$plotECDF || o$plotErr || o$plotSL || o$plotStem || o$plotPie || o$plotPareto)
                private$.plotStates(keep, g, glev, hasG)
            if (o$showReport)
                self$results$report$setContent(private$.report(m))
        },

        # detailed statistics of one variable (per group and in total); means and
        # quartiles as text with `d` decimals, min/max with the data's `d0`
        .detailCont = function(v, xn, g, glev, shown, d, d0, fmts = "meansd") {
            o <- self$options
            om <- o$outlierMethod
            lvl <- o$ciWidth / 100
            pcs <- private$.percentiles()
            nonneg <- all(xn[is.finite(xn)] >= 0)   # Altman-Bland rule: decided on the whole variable
            one <- function(label, xx) {
                miss <- sum(is.na(xx))
                xx <- xx[is.finite(xx)]
                n <- length(xx)
                if (n == 0)
                    return(NULL)
                f <- function(x) akmFmt(x, d)
                q <- private$.quart(xx)
                sk <- akmSkewKurt(xx)
                sdv <- if (n > 1) stats::sd(xx) else NA
                ci <- if (n > 1) mean(xx) + c(-1, 1) * stats::qt(1 - (1 - lvl) / 2, n - 1) * sdv / sqrt(n) else c(NA, NA)
                mci <- akmMedianCI(xx, lvl)
                tab <- table(xx)
                modes <- as.numeric(names(tab)[tab == max(tab)])
                pos <- all(xx > 0)
                ses <- if (n > 3) sqrt(6 * n * (n - 1) / ((n - 2) * (n + 1) * (n + 3))) else NA
                sek <- if (n > 3) 2 * ses * sqrt((n^2 - 1) / ((n - 3) * (n + 5))) else NA
                dn <- akmDescNormal(xx, o$swAlpha, o$largeN, nonneg = nonneg)
                gci <- if (pos) akmGeoCI(xx, lvl) else c(NA, NA, NA)
                sdci <- akmSDCI(xx, lvl)
                q1ci <- akmQuantileCI(xx, 0.25, lvl)
                q3ci <- akmQuantileCI(xx, 0.75, lvl)
                one1 <- if (o$detOneT && n > 1) tryCatch(c(stats::t.test(xx, mu = o$refValue)$p.value,
                    suppressWarnings(stats::wilcox.test(xx, mu = o$refValue, exact = FALSE))$p.value),
                    error = function(e) c(NA, NA)) else c(NA, NA)
                e <- list(var = v, group = label, n = n, miss = miss,
                     mean = f(mean(xx)), ciLo = f(ci[1]), ciHi = f(ci[2]),
                     geo = if (pos) f(exp(mean(log(xx)))) else "—",
                     gsd = if (pos && n > 1) akmFmt(exp(stats::sd(log(xx))), 3) else "—",
                     geoLo = if (pos) f(gci[2]) else "—", geoHi = if (pos) f(gci[3]) else "—",
                     harm = if (pos) f(n / sum(1 / xx)) else "—",
                     trim = f(mean(xx, trim = o$trimPct / 100)),
                     wins = f(akmWinsorMean(xx, o$trimPct / 100)),
                     huber = f(akmHuber(xx)), biw = f(akmBiweight(xx)),
                     mode = akmFmt(min(modes), d0), modeMulti = length(modes) > 1,
                     sum = akmFmt(sum(xx), d0),
                     sd = f(sdv), sdLo = f(sdci[1]), sdHi = f(sdci[2]),
                     madn = f(stats::mad(xx)), iqrsd = f((q[3] - q[1]) / 1.349),
                     variance = f(if (n > 1) stats::var(xx) else NA), se = f(sdv / sqrt(n)),
                     ss = f(sum((xx - mean(xx))^2)),
                     q1 = f(q[1]), median = f(q[2]), q3 = f(q[3]),
                     q1Lo = f(q1ci[1]), q1Hi = f(q1ci[2]), q3Lo = f(q3ci[1]), q3Hi = f(q3ci[2]),
                     mciLo = f(mci[2]), mciHi = f(mci[3]),
                     iqr = f(q[3] - q[1]), mad = f(stats::median(abs(xx - stats::median(xx)))),
                     cv = if (!is.na(sdv) && mean(xx) != 0) akmFmtPct(sdv / abs(mean(xx)), .('{}%')) else "—",
                     range = akmFmt(max(xx) - min(xx), d0), min = akmFmt(min(xx), d0), max = akmFmt(max(xx), d0),
                     skew = unname(sk["skew"]), seSkew = ses, zSkew = unname(sk["skew"]) / ses,
                     kurt = unname(sk["kurt"]), seKurt = sek, zKurt = unname(sk["kurt"]) / sek,
                     swp = unname(akmShapiro(xx)["p"]), ksp = unname(akmLillie(xx)["p"]),
                     adp = unname(akmAD(xx)["p"]), dap = unname(akmDagostino(xx)["p"]),
                     sfp = unname(akmShapiroFrancia(xx)["p"]), cvmp = unname(akmCvM(xx)["p"]),
                     jbp = unname(akmJarqueBera(xx)["p"]),
                     normal = switch(dn$status, normal = .('Yes'), notnormal = .('No'),
                                     if (dn$normal) .('Visual check: likely yes') else .('Visual check: likely no')),
                     nst = if (dn$status == "notnormal") "no" else if (dn$status == "visual" && !dn$normal) "vno" else "",
                     ext = if (om == "none") NA else sum(akmExtremeFlags(xx, om, type = private$.qtype())),
                     zeros = sum(xx == 0), neg = sum(xx < 0), oneTp = one1[1], oneWp = one1[2], show = shown,
                     value = paste(vapply(fmts, function(fm) private$.cellCont(xx, fm, d), ""), collapse = "; "))
                for (p in pcs)
                    e[[paste0("pc", p)]] <- f(private$.quart(xx, p / 100))
                e
            }
            out <- list()
            if (!is.null(g))
                for (lv in glev)
                    out <- c(out, list(one(lv, xn[g == lv])))
            out <- c(out, list(one(.('Total'), xn)))
            Filter(Negate(is.null), out)
        },

        # requested percentiles: cut points for equal groups and the listed values
        .percentiles = function() {
            o <- self$options
            p <- numeric()
            if (o$detPcEq && o$pcNEqGr >= 2)
                p <- c(p, 100 * seq_len(o$pcNEqGr - 1) / o$pcNEqGr)
            if (o$detPc) {
                v <- suppressWarnings(as.numeric(trimws(strsplit(o$pcValues, "[,;[:space:]]+")[[1]])))
                p <- c(p, v[is.finite(v) & v > 0 & v < 100])
            }
            sort(unique(round(p, 2)))
        },

        # rows of the detailed table: key, label, shown
        .detailSpec = function() {
            o <- self$options
            ci <- round(o$ciWidth, 1)
            pcs <- private$.percentiles()
            spec <- list(
                n = list("N", o$detN), miss = list(.('Missing'), o$detMissing),
                mean = list(.('Mean'), o$detMean),
                ciLo = list(jmvcore::format(.('Mean {ci}% CI lower'), ci = ci), o$detCI),
                ciHi = list(jmvcore::format(.('Mean {ci}% CI upper'), ci = ci), o$detCI),
                geo = list(.('Geometric mean'), o$detGeo), gsd = list(.('Geometric SD'), o$detGeo),
                geoLo = list(jmvcore::format(.('Geometric mean {ci}% CI lower'), ci = ci), o$detGeo && o$detCI),
                geoHi = list(jmvcore::format(.('Geometric mean {ci}% CI upper'), ci = ci), o$detGeo && o$detCI),
                harm = list(.('Harmonic mean'), o$detHarm),
                trim = list(jmvcore::format(.('{p}% trimmed mean'), p = o$trimPct), o$detTrim),
                wins = list(jmvcore::format(.('{p}% winsorized mean'), p = o$trimPct), o$detWins),
                huber = list(.('Huber M-estimator'), o$detMest), biw = list(.('Tukey biweight'), o$detMest),
                mode = list(.('Mode'), o$detMode), sum = list(.('Sum'), o$detSum),
                sd = list(.('SD'), o$detSD),
                sdLo = list(jmvcore::format(.('SD {ci}% CI lower'), ci = ci), o$detSDCI),
                sdHi = list(jmvcore::format(.('SD {ci}% CI upper'), ci = ci), o$detSDCI),
                madn = list(.('MAD × 1.4826'), o$detRobSD), iqrsd = list(.('IQR / 1.349'), o$detRobSD),
                variance = list(.('Variance'), o$detVar), se = list(.('SE'), o$detSE),
                ss = list(.('Sum of squares'), o$detSS),
                q1 = list(.('IQR 25p'), o$detQuart), median = list(.('Median 50p'), o$detMedian),
                q3 = list(.('IQR 75p'), o$detQuart),
                q1Lo = list(jmvcore::format(.('25p {ci}% CI lower'), ci = ci), o$detQCI),
                q1Hi = list(jmvcore::format(.('25p {ci}% CI upper'), ci = ci), o$detQCI),
                q3Lo = list(jmvcore::format(.('75p {ci}% CI lower'), ci = ci), o$detQCI),
                q3Hi = list(jmvcore::format(.('75p {ci}% CI upper'), ci = ci), o$detQCI),
                mciLo = list(jmvcore::format(.('Median {ci}% CI lower'), ci = ci), o$detMedCI),
                mciHi = list(jmvcore::format(.('Median {ci}% CI upper'), ci = ci), o$detMedCI),
                iqr = list(.('IQR'), o$detIQR), mad = list(.('MAD'), o$detMAD), cv = list(.('CV'), o$detCV),
                range = list(.('Range'), o$detRange), min = list(.('Min'), o$detMinMax), max = list(.('Max'), o$detMinMax))
            for (p in pcs)
                spec[[paste0("pc", p)]] <- list(jmvcore::format(.('Percentile {p}'), p = format(p)), TRUE)
            spec <- c(spec, list(
                skew = list(.('Skewness'), o$detSkew), seSkew = list(.('SE skewness'), o$detSkew),
                zSkew = list(.('Skewness z'), o$detSkew),
                kurt = list(.('Kurtosis'), o$detKurt), seKurt = list(.('SE kurtosis'), o$detKurt),
                zKurt = list(.('Kurtosis z'), o$detKurt),
                swp = list(.('Shapiro-Wilk p'), o$detSW), ksp = list(.('Kolmogorov-Smirnov p'), o$detKS),
                adp = list(.('Anderson-Darling p'), o$detAD), dap = list(.("D'Agostino-Pearson p"), o$detDA),
                sfp = list(.('Shapiro-Francia p'), o$detSF), cvmp = list(.('Cramér-von Mises p'), o$detCvM),
                jbp = list(.('Jarque-Bera p'), o$detJB),
                normal = list(.('Is it normal?'), o$detNormal),
                ext = list(.('Extreme values'), o$detExt && o$outlierMethod != "none"),
                zeros = list(.('Zeros'), o$detZeros), neg = list(.('Negative'), o$detZeros),
                oneTp = list(jmvcore::format(.('One-sample t p (vs {v})'), v = format(o$refValue)), o$detOneT),
                oneWp = list(jmvcore::format(.('Wilcoxon p (vs {v})'), v = format(o$refValue)), o$detOneT),
                show = list(.('Presented as'), o$detSummary), value = list(.('Value'), o$detSummary)))
            Filter(function(x) isTRUE(x[[2]]), spec)
        },

        # variables down the rows (one row per variable and group) or across the
        # columns (one row per statistic and group, as in jamovi's Descriptives)
        # varsRows table: percentile columns and the titles that follow the options
        .detailRowsCols = function(tb) {
            o <- self$options
            ci <- round(o$ciWidth, 1)
            at <- match("max", names(tb$columns)) + 1
            for (p in private$.percentiles()) {
                private$.ensureCol(tb, paste0("pc", p), jmvcore::format(.('Percentile {p}'), p = format(p)), index = at)
                at <- at + 1
            }
            for (k in c("ciLo", "ciHi"))
                tb$getColumn(k)$setSuperTitle(jmvcore::format(.('{ci}% CI for the mean'), ci = ci))
            for (k in c("mciLo", "mciHi"))
                tb$getColumn(k)$setSuperTitle(jmvcore::format(.('{ci}% CI for the median'), ci = ci))
            tb$getColumn("trim")$setTitle(jmvcore::format(.('{p}% trimmed mean'), p = o$trimPct))
            tb$getColumn("wins")$setTitle(jmvcore::format(.('{p}% winsorized mean'), p = o$trimPct))
            for (k in c("geoLo", "geoHi"))
                tb$getColumn(k)$setSuperTitle(jmvcore::format(.('{ci}% CI for the geometric mean'), ci = ci))
            for (k in c("sdLo", "sdHi"))
                tb$getColumn(k)$setSuperTitle(jmvcore::format(.('{ci}% CI for the SD'), ci = ci))
            for (k in c("q1Lo", "q1Hi", "q3Lo", "q3Hi"))
                tb$getColumn(k)$setSuperTitle(jmvcore::format(.('{ci}% CI for the quartiles'), ci = ci))
            for (k in c("oneTp", "oneWp"))
                tb$getColumn(k)$setSuperTitle(jmvcore::format(.('Test vs {v}'), v = format(o$refValue)))
            if (o$outlierMethod == "none")
                tb$getColumn("ext")$setVisible(FALSE)
        },

        # "Is it normal?" cells: No = NEGATIVE + INDENTED (dark pink), visual check
        # likely no = INDENTED (light pink); significant normality tests = NEGATIVE
        # (pink). akmCSS gives these formats their colours in the detailed tables only.
        .normFormat = function(tb, key, col, nst) {
            if (identical(nst, "no")) {
                tb$addFormat(rowKey = key, col = col, jmvcore::Cell.NEGATIVE)
                tb$addFormat(rowKey = key, col = col, jmvcore::Cell.INDENTED)
            } else if (identical(nst, "vno")) {
                tb$addFormat(rowKey = key, col = col, jmvcore::Cell.INDENTED)
            }
        },

        # one row per variable (and group); statistics across the columns
        .fillDetail = function(entries, hasG) {
            o <- self$options
            rowsT <- self$results$detail
            rowsT$deleteRows()
            if (length(entries) == 0) {
                rowsT$setVisible(FALSE)
                return()
            }
            modeNote <- .('More than one mode exists; the smallest is shown.')
            cell <- function(s, x) {
                if (is.null(x) || length(x) == 0 || (!is.character(x) && is.na(x)))
                    return("")
                switch(s,
                    skew = , kurt = , seSkew = , seKurt = akmFmt(x, 3),
                    zSkew = , zKurt = akmFmt(x, 2),
                    swp = , ksp = , adp = , dap = , sfp = , cvmp = , jbp = , oneTp = , oneWp =
                        if (x < 0.001) "<0.001" else formatC(x, format = "f", digits = 3),
                    as.character(x))
            }
            # normality tests (pink when significant); the one-sample tests are not coloured
            pkeys <- c("swp", "ksp", "adp", "dap", "sfp", "cvmp", "jbp")
            private$.detailRowsCols(rowsT)
            if (!hasG)
                rowsT$getColumn("group")$setVisible(FALSE)
            for (e in entries) {
                key <- paste(e$var, e$group)
                vals <- list(var = e$var, group = e$group)
                for (s in setdiff(names(e), c("var", "group", "modeMulti", "nst")))
                    vals[[s]] <- if (s %in% pkeys) (if (is.na(e[[s]])) "" else e[[s]]) else cell(s, e[[s]])
                akmAddRow(rowsT, rowKey = key, values = vals)
                if (hasG && e$group == entries[[1]]$group)
                    rowsT$addFormat(rowKey = key, col = 1, jmvcore::Cell.BEGIN_GROUP)
                if (isTRUE(e$modeMulti) && o$detMode)
                    rowsT$addFootnote(rowKey = key, col = "mode", modeNote)
                if (o$detNormal)
                    private$.normFormat(rowsT, key, "normal", e$nst)
            }
            private$.detailNotes(rowsT)
        },

        .detailNotes = function(tb) {
            o <- self$options
            tb$setNote("dec", if (o$detMinMax) .('Mean, SD and quartiles are given with one more decimal place than the data; min and max as recorded.')
                              else .('Mean, SD and quartiles are given with one more decimal place than the data.'))
            if (o$autoDecimals && private$.derived)
                tb$setNote("derived", .('For calculated values without a recorded precision (e.g. ratios, hours from minutes), two significant digits of the typical value are taken as the data precision.'))
            if (o$detNormal)
                tb$setNote("norm", jmvcore::format(
                    .('Is it normal? (Akamedika flowchart): Shapiro-Wilk p > {a} → yes; p ≤ {a} with n < {n} → no; p ≤ {a} with n ≥ {n} → skewness and kurtosis (Kim 2013) and, if the variable cannot be negative, mean ≥ 2 SD (Altman and Bland 1996); the histogram and Q-Q plot show the shape. Suggested summary: mean (SD) if normal, otherwise median (IQR).'),
                    a = o$swAlpha, n = o$largeN))
            if (o$detSummary)
                tb$setNote("pres", .('Presented as: the format used for the variable in Table 1, with its value in each group.'))
            if (o$detGeo)
                tb$setNote("geo", .('Geometric mean and SD: only for variables with all values above 0; suited to right-skewed laboratory values.'))
            if (o$detKS || o$detAD || o$detDA)
                tb$setNote("ntests", .('Minimum n: Shapiro-Wilk 3, Kolmogorov-Smirnov 5, Anderson-Darling 8, D’Agostino-Pearson 20. In large samples small deviations become significant; judge with the histogram and Q-Q plot.'))
            if (o$detMAD)
                tb$setNote("mad", .('MAD: median of the absolute deviations from the median (unscaled).'))
            if (o$detMedCI)
                tb$setNote("mci", .('CI for the median: distribution-free, from the binomial distribution (order statistics).'))
            if (o$detSkew || o$detKurt)
                tb$setNote("z", .('z = statistic / SE; |z| > 1.96 (n < 50) or > 3.29 (n 50–300) suggests departure from normality (Kim 2013).'))
            if (o$detMest)
                tb$setNote("mest", .('M-estimators: Huber (k = 1.339) and Tukey biweight (c = 4.685), scale = MAD × 1.4826; values can differ slightly from SPSS.'))
            if (o$detWins)
                tb$setNote("wins", .('Winsorized mean: the given percentage of the lowest and highest values is replaced by the nearest remaining value.'))
            if (o$detSDCI)
                tb$setNote("sdci", .('CI for the SD: chi-square method, valid for normally distributed data.'))
            if (o$detQCI)
                tb$setNote("qci", .('CI for the quartiles: distribution-free, from the binomial distribution (order statistics).'))
            if (o$detGeo && o$detCI)
                tb$setNote("gci", .('CI for the geometric mean: back-transformed t interval of the log values.'))
            if (o$detSF || o$detCvM || o$detJB)
                tb$setNote("ntests2", .('Minimum n: Shapiro-Francia 5, Cramér-von Mises 8, Jarque-Bera 3 (Jarque-Bera is reliable only in large samples).'))
            if (o$detOneT)
                tb$setNote("one", jmvcore::format(.('One-sample tests against {v}: t-test (mean) and Wilcoxon signed-rank test (median, normal approximation).'), v = format(o$refValue)))
            if (o$detPc || o$detPcEq || o$pcMethod == "r7")
                tb$setNote("pc", if (o$pcMethod == "r7") .('Percentiles and quartiles: linear interpolation (as in jamovi and R).')
                              else .('Percentiles and quartiles: weighted average method (as in SPSS).'))
        },

        # Levene (mean) and Brown-Forsythe (median) for every numeric variable
        .fillHomog = function(keep, g) {
            tb <- self$results$homog
            tb$deleteRows()
            for (v in self$options$vars) {
                x <- self$data[[v]][keep]
                if (private$.typeOf(x) != "continuous")
                    next
                ok <- is.finite(x)
                y <- x[ok]
                gv <- droplevels(g[ok])
                if (length(levels(gv)) < 2 || min(table(gv)) < 2)
                    next
                lv <- akmLevene(y, gv)
                bf <- akmBrownForsythe(y, gv)
                vr <- tapply(y, gv, stats::var)
                akmAddRow(tb, rowKey = v, values = list(var = v, lF = lv[["F"]], ldf1 = lv[["df1"]], ldf2 = lv[["df2"]],
                    lp = lv[["p"]], bF = bf[["F"]], bp = bf[["p"]],
                    # a group without spread next to one with spread: ratio infinite (audit D10)
                    ratio = if (min(vr) > 0) max(vr) / min(vr) else if (max(vr) > 0) "∞" else NA_real_))
            }
            if (tb$rowCount == 0) {
                tb$setVisible(FALSE)
                return()
            }
            tb$setNote("h", .('p < 0.05: the group variances differ, prefer Welch tests. Brown-Forsythe (deviations from the median) is robust to non-normal data. A variance ratio above 4 (SD ratio above 2) indicates clearly unequal spread.'))
        },

        # new data columns: Z-scores (whole sample) and outlier flags (within groups)
        .fillOutputs = function() {
            o <- self$options
            nums <- Filter(function(v) private$.typeOf(self$data[[v]]) == "continuous", o$vars)
            if (length(nums) == 0)
                return()
            rn <- private$.rowIds()
            if (o$zOut && self$results$zOut$isNotFilled()) {
                out <- self$results$zOut
                out$set(keys = nums, titles = paste0("Z_", nums),
                        descriptions = vapply(nums, function(v) jmvcore::format(.('Z-score of {v}'), v = v), ""),
                        measureTypes = rep("continuous", length(nums)))
                out$setRowNums(rn)
                for (v in nums) {
                    x <- self$data[[v]]
                    out$setValues(key = v, values = (x - mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE))
                }
            }
            if (o$flagOut && o$outlierMethod != "none" && self$results$flagOut$isNotFilled()) {
                out <- self$results$flagOut
                out$set(keys = nums, titles = paste0(.('Outlier'), "_", nums),
                        descriptions = vapply(nums, function(v) jmvcore::format(.('Extreme value of {v} ({m})'), v = v,
                            m = o$outlierMethod), ""),
                        measureTypes = rep("nominal", length(nums)))
                out$setRowNums(rn)
                gAll <- if (is.null(o$group)) factor(rep("all", nrow(self$data))) else self$data[[o$group]]
                for (v in nums) {
                    x <- self$data[[v]]
                    fl <- rep(NA, length(x))
                    for (lv in unique(stats::na.omit(as.character(gAll)))) {
                        idx <- which(!is.na(gAll) & as.character(gAll) == lv & is.finite(x))
                        fl[idx] <- akmExtremeFlags(x[idx], o$outlierMethod, type = private$.qtype())
                    }
                    out$setValues(key = v, values = factor(ifelse(fl, .('Yes'), .('No')), levels = c(.('No'), .('Yes'))))
                }
            }
        },

        .rowIds = function() {
            rn <- suppressWarnings(as.integer(rownames(self$data)))
            if (length(rn) == 0 || any(is.na(rn))) seq_len(nrow(self$data)) else rn
        },

        # frequency table of every categorical variable (and of numeric variables
        # with up to 7 integer values); order of the categories: option catOrder
        .fillFreq = function(keep) {
            o <- self$options
            tb <- self$results$freq
            tb$deleteRows()
            pc <- function(x) akmFmtPct(x, .('{}%'), private$.pctDigits())
            rows <- 0
            anyCode <- FALSE
            anyCum <- FALSE
            skipped <- character()
            for (v in o$vars) {
                x0 <- self$data[[v]]
                x <- x0[keep]
                codes <- NULL
                ordinal <- FALSE
                if (is.factor(x)) {
                    lv <- levels(x)
                    cnt <- as.vector(table(factor(as.character(x), levels = lv)))
                    cd <- attr(x0, "values")
                    if (!is.null(cd) && length(cd) == length(lv) && !all(is.na(cd)))
                        codes <- cd
                    ordinal <- is.ordered(x)
                } else if (is.numeric(x)) {
                    xv <- x[is.finite(x)]
                    if (length(xv) == 0 || any(xv != round(xv)) || length(unique(xv)) > 7)
                        next
                    u <- sort(unique(xv))
                    lv <- as.character(u)
                    cnt <- as.vector(table(factor(xv, levels = u)))
                } else {
                    next
                }
                if (length(lv) > akmMaxCat) {
                    skipped <- c(skipped, v)
                    next
                }
                if (!ordinal && is.null(codes)) {  # numbers stored as text: numeric order
                    no <- akmNaturalOrder(lv)
                    lv <- lv[no]
                    cnt <- cnt[no]
                }
                ord <- switch(o$catOrder, reverse = rev(seq_along(cnt)), freq = order(-cnt), seq_along(cnt))
                lv <- lv[ord]; cnt <- cnt[ord]
                if (!is.null(codes))
                    codes <- codes[ord]
                anyCode <- anyCode || !is.null(codes)
                n <- sum(cnt)
                miss <- sum(is.na(x))
                cum <- if (n > 0) cumsum(cnt) / n else rep(NA, length(cnt))
                anyCum <- anyCum || (ordinal && o$catOrder == "data")
                for (j in seq_along(lv)) {
                    key <- paste0(v, "|", j)
                    ci <- akmPropCI(cnt[j], n, "wilson")
                    akmAddRow(tb, rowKey = key, values = list(
                        var = v, code = if (is.null(codes)) "" else as.character(codes[j]), level = lv[j],
                        n = cnt[j], pct = pc(if (n > 0) cnt[j] / n else NA),
                        cum = if (ordinal && o$catOrder == "data") pc(cum[j]) else "",
                        pctTot = pc(cnt[j] / (n + miss)), ciLo = pc(ci[2]), ciHi = pc(ci[3])))
                    if (j == 1)
                        tb$addFormat(rowKey = key, col = 1, jmvcore::Cell.BEGIN_GROUP)
                    rows <- rows + 1
                }
                if (miss > 0) {
                    key <- paste0(v, "|miss")
                    akmAddRow(tb, rowKey = key, values = list(var = v, code = "", level = .('Missing'), n = miss, pct = "", cum = "",
                                                          pctTot = pc(miss / (n + miss)), ciLo = "", ciHi = ""))
                    tb$addFormat(rowKey = key, col = 3, jmvcore::Cell.INDENTED)
                }
                if (o$freqTotal) {
                    key <- paste0(v, "|total")
                    akmAddRow(tb, rowKey = key, values = list(var = v, code = "", level = .('Total'), n = n + miss,
                                                          pct = if (n > 0) pc(1) else "", cum = "", pctTot = pc(1), ciLo = "", ciHi = ""))
                    tb$addFormat(rowKey = key, col = 3, jmvcore::Cell.INDENTED)
                }
            }
            if (rows == 0) {
                tb$setVisible(FALSE)
                return()
            }
            if (!anyCode)
                tb$getColumn("code")$setVisible(FALSE)
            if (!anyCum)
                tb$getColumn("cum")$setVisible(FALSE)
            if (o$freqTotal) {
                tb$getColumn("pct")$setTitle(.('Valid %'))
                tb$getColumn("cum")$setTitle(.('Cumulative valid %'))
            }
            tb$setNote("pct", if (o$freqTotal) .('Valid %: of the non-missing values; % of total: of all cases including missing. Numeric variables with up to 7 integer values are included.')
                              else .('Percentages are of the non-missing values; numeric variables with up to 7 integer values are included.'))
            if (o$freqCI)
                tb$setNote("ci", .('95% CI: Wilson score interval for the valid percentage.'))
            if (o$freqCum && o$catOrder != "data")
                tb$setNote("cum", .('Cumulative percentages are shown only in the order of the data.'))
            if (length(skipped) > 0)
                tb$setNote("skip", jmvcore::format(.('Not listed (more than {k} categories: free text, identifiers or dates): {v}.'),
                                                 k = akmMaxCat, v = paste(skipped, collapse = ", ")))
        },

        .fillExtremeN = function(items, g, glev, hasG) {
            tb <- self$results$extremeN
            tb$deleteRows()
            k <- self$options$extremeN
            r <- 0
            for (it in items) {
                parts <- if (hasG) lapply(glev, function(l) list(lab = l, sel = !is.na(g) & g == l))
                         else list(list(lab = "", sel = rep(TRUE, length(it$x))))
                for (pt in parts) {
                    x <- it$x[pt$sel]
                    rows <- it$rows[pt$sel]
                    ok <- is.finite(x)
                    x <- x[ok]
                    rows <- rows[ok]
                    if (length(x) == 0)
                        next
                    m <- min(k, length(x))
                    hi <- order(-x, rows)[seq_len(m)]
                    lo <- order(x, rows)[seq_len(m)]
                    for (side in c("hi", "lo")) {
                        idx <- if (side == "hi") hi else lo
                        for (i in seq_along(idx)) {
                            r <- r + 1
                            akmAddRow(tb, rowKey = r, values = list(var = it$v, group = pt$lab,
                                type = if (side == "hi") .('Highest') else .('Lowest'), rank = i,
                                row = rows[idx[i]], value = akmFmt(x[idx[i]], akmDataDecimals(it$x))))
                            if (i == 1 && side == "hi")
                                tb$addFormat(rowKey = r, col = 1, jmvcore::Cell.BEGIN_GROUP)
                        }
                    }
                }
            }
            if (!hasG)
                tb$getColumn("group")$setVisible(FALSE)
            if (r == 0)
                tb$setVisible(FALSE)
        },

        # ---- plots: histogram, Q-Q and box plot for numeric variables, bar plot for categorical ones
        .plotStates = function(keep, g, glev, hasG) {
            o <- self$options
            arr <- self$results$plots
            rid <- private$.rowIds()[keep]
            k <- if (hasG) length(glev) else 1
            nc <- min(3, k)
            for (v in o$vars) {
                item <- arr$get(key = v)
                x <- self$data[[v]][keep]
                if (is.numeric(x) && private$.typeOf(x) == "continuous") {
                    st <- list(x = x, g = if (hasG) as.character(g) else NULL, glev = glev, rows = rid,
                               name = v, gname = if (hasG) o$group else "")
                    for (nm in c("hist", "qq", "box", "dqq", "pp", "ecdf", "err"))
                        item[[nm]]$setState(st)
                    for (nm in c("hist", "qq", "dqq", "pp"))
                        item[[nm]]$setSize(max(420, 230 * nc + 60), 90 + 230 * ceiling(k / nc))
                    item$box$setSize(max(420, 170 + 110 * k), 400)
                    item$err$setSize(max(420, 170 + 100 * k), 380)
                    if (hasG && k >= 2)
                        item$sl$setState(st)
                    else
                        item$sl$setVisible(FALSE)
                    if (o$plotStem)
                        item$stem$setContent(private$.stemText(x, if (hasG) g else NULL, glev))
                    for (nm in c("bar", "pie", "pareto"))
                        item[[nm]]$setVisible(FALSE)
                } else if (nlevels(droplevels(as.factor(x))) > akmMaxCat) {
                    for (nm in c("hist", "qq", "box", "dqq", "pp", "ecdf", "err", "sl", "stem", "bar", "pie", "pareto"))
                        item[[nm]]$setVisible(FALSE)
                } else {
                    xf <- akmReorder(droplevels(as.factor(x)), o$catOrder)
                    item$bar$setState(list(x = as.character(xf), lev = levels(xf), g = if (hasG) as.character(g) else NULL,
                                           glev = glev, name = v, gname = if (hasG) o$group else ""))
                    item$bar$setSize(if (o$plotBarType == "stack") max(420, 200 + 90 * k) else max(420, 140 + 55 * nlevels(xf) * k), 360)
                    bst <- list(x = as.character(xf), lev = levels(xf), g = if (hasG) as.character(g) else NULL,
                                glev = glev, name = v, gname = if (hasG) o$group else "")
                    item$pie$setState(bst)
                    item$pie$setSize(max(420, 60 + 300 * min(3, k)), 60 + 300 * ceiling(k / 3))
                    item$pareto$setState(bst)
                    item$pareto$setSize(max(420, 160 + 55 * nlevels(xf)), 360)
                    for (nm in c("hist", "qq", "box", "dqq", "pp", "ecdf", "err", "sl", "stem"))
                        item[[nm]]$setVisible(FALSE)
                }
            }
        },

        .plotData = function(st) {
            d <- data.frame(y = st$x, g = if (is.null(st$g)) "" else st$g, row = st$rows, stringsAsFactors = FALSE)
            d <- d[is.finite(d$y) & !is.na(d$g), ]
            d$g <- if (is.null(st$g)) factor("") else factor(d$g, levels = st$glev)
            d
        },

        # counts on the y axis; the density and normal curves are scaled to counts (n × bin width)
        .histPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            o <- self$options
            d <- private$.plotData(st)
            if (nrow(d) < 2)
                return(FALSE)
            nb <- suppressWarnings(grDevices::nclass.FD(d$y))
            nb <- if (o$plotBins > 0) o$plotBins else if (!is.finite(nb)) 10 else max(5, min(50, nb))
            bw <- diff(range(d$y)) / nb
            if (!is.finite(bw) || bw <= 0)
                bw <- 1
            ng <- table(d$g)
            p <- ggplot2::ggplot(d, ggplot2::aes(x = y))
            if (o$plotHist)
                p <- p + ggplot2::geom_histogram(binwidth = bw, boundary = min(d$y), fill = akmCol$light, colour = akmCol$primary)
            if (o$plotDens)
                p <- p + ggplot2::geom_density(ggplot2::aes(y = ggplot2::after_stat(count) * bw), colour = akmCol$dark, linewidth = 0.9)
            if (o$plotNorm) {
                cv <- do.call(rbind, lapply(levels(d$g), function(gl) {
                    v <- d$y[d$g == gl]
                    if (length(v) < 2 || stats::sd(v) == 0)
                        return(NULL)
                    xs <- seq(min(v), max(v), length.out = 200)
                    data.frame(y = xs, dn = stats::dnorm(xs, mean(v), stats::sd(v)) * length(v) * bw, g = gl)
                }))
                if (!is.null(cv)) {
                    cv$g <- factor(cv$g, levels = levels(d$g))
                    p <- p + ggplot2::geom_line(data = cv, ggplot2::aes(x = y, y = dn), colour = akmCol$red,
                                                linetype = "dashed", linewidth = 0.9)
                }
            }
            if (nlevels(d$g) > 1)
                p <- p + ggplot2::facet_wrap(~g, ncol = min(3, nlevels(d$g)))
            p <- p + ggplot2::scale_x_continuous(guide = ggplot2::guide_axis(check.overlap = TRUE)) +
                ggplot2::labs(x = st$name, y = .('Count'))
            cap <- c(if (o$plotDens) .('Solid line: density.'), if (o$plotNorm) .('Dashed line: normal curve with the same mean and SD.'))
            if (length(cap) > 0)
                p <- p + ggplot2::labs(caption = paste(cap, collapse = " "))
            print(p + akmTheme(ggtheme))
            TRUE
        },

        .qqPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            d <- private$.plotData(st)
            if (nrow(d) < 3)
                return(FALSE)
            p <- ggplot2::ggplot(d, ggplot2::aes(sample = y)) +
                ggplot2::stat_qq(colour = akmCol$primary, alpha = 0.7) +
                ggplot2::stat_qq_line(colour = akmCol$dark) +
                ggplot2::labs(x = .('Theoretical quantiles'), y = jmvcore::format(.('Sample quantiles: {v}'), v = st$name))
            if (nlevels(d$g) > 1)
                p <- p + ggplot2::facet_wrap(~g, ncol = min(3, nlevels(d$g)), scales = "free")
            print(p + akmTheme(ggtheme))
            TRUE
        },

        # box drawn from the module's own quartiles (as in the tables), so the
        # flagged points are the Tukey outliers of the outlier list
        .boxPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            o <- self$options
            d <- private$.plotData(st)
            if (nrow(d) < 2)
                return(FALSE)
            bs <- do.call(rbind, lapply(levels(d$g), function(gl) {
                v <- d$y[d$g == gl]
                if (length(v) == 0)
                    return(NULL)
                q <- private$.quart(v)
                iq <- q[3] - q[1]
                inside <- v[v >= q[1] - 1.5 * iq & v <= q[3] + 1.5 * iq]
                data.frame(g = gl, lo = min(inside), q1 = q[1], med = q[2], q3 = q[3], hi = max(inside),
                           f1 = q[1] - 1.5 * iq, f3 = q[3] + 1.5 * iq)
            }))
            bs$g <- factor(bs$g, levels = levels(d$g))
            d <- merge(d, bs[, c("g", "f1", "f3")], by = "g")
            d$out <- d$y < d$f1 | d$y > d$f3
            p <- ggplot2::ggplot(d, ggplot2::aes(x = g, y = y))
            if (o$plotViolin)
                p <- p + ggplot2::geom_violin(fill = akmCol$light, colour = akmCol$primary, alpha = 0.7)
            if (o$plotDot) {
                if (o$plotDotType == "stack") {
                    bw <- diff(range(d$y)) / 40
                    if (!is.finite(bw) || bw <= 0) bw <- 1
                    p <- p + ggplot2::geom_dotplot(binaxis = "y", stackdir = "center", binwidth = bw, dotsize = 0.6,
                                                   fill = akmCol$primary, colour = NA, alpha = 0.6)
                } else {
                    p <- p + ggplot2::geom_jitter(width = 0.1, height = 0, alpha = 0.4, size = 1.6, colour = akmCol$primary)
                }
            }
            if (o$plotBox) {
                p <- p + ggplot2::geom_boxplot(data = bs, inherit.aes = FALSE, stat = "identity",
                        ggplot2::aes(x = g, ymin = lo, lower = q1, middle = med, upper = q3, ymax = hi),
                        width = if (o$plotViolin) 0.2 else 0.5, fill = if (o$plotViolin) "white" else akmCol$light,
                        colour = akmCol$dark)
                if (!o$plotDot && any(d$out))
                    p <- p + ggplot2::geom_point(data = d[d$out, ], colour = akmCol$red, size = 2)
                if (o$plotBoxLabel && any(d$out))
                    p <- p + ggplot2::geom_text(data = d[d$out, ], ggplot2::aes(label = row), nudge_x = 0.12,
                                                hjust = 0, size = 3.2, colour = akmCol$dark, check_overlap = TRUE)
            }
            if (o$plotBoxMean)
                p <- p + ggplot2::stat_summary(fun = mean, geom = "point", shape = 23, size = 3.2,
                                               fill = akmCol$red, colour = "white")
            p <- p + ggplot2::labs(x = st$gname, y = st$name)
            cap <- c(if (o$plotBox && o$plotBoxLabel && any(d$out)) .('Labels: row numbers of Tukey outliers.'),
                     private$.logNote(d$y))
            if (o$plotLog && all(d$y > 0))
                p <- p + ggplot2::scale_y_log10()
            if (length(cap) > 0)
                p <- p + ggplot2::labs(caption = paste(cap, collapse = " "))
            if (nlevels(d$g) == 1)
                p <- p + ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank())
            print(p + akmTheme(ggtheme))
            TRUE
        },

        .barData = function(st) {
            d <- data.frame(x = st$x, g = if (is.null(st$g)) "" else st$g, stringsAsFactors = FALSE)
            d <- d[!is.na(d$x) & !is.na(d$g), ]
            d$x <- factor(d$x, levels = st$lev)
            d$g <- if (is.null(st$g)) factor("") else factor(d$g, levels = st$glev)
            d
        },

        .barPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            o <- self$options
            d <- private$.barData(st)
            if (nrow(d) == 0)
                return(FALSE)
            grouped <- !is.null(st$g)
            tb <- as.data.frame(table(x = d$x, g = d$g))
            tot <- stats::ave(tb$Freq, tb$g, FUN = sum)  # group totals (names would fail for the unnamed group "")
            tb$pct <- ifelse(tot > 0, 100 * tb$Freq / tot, 0)
            pctLab <- function(v) akmFmtPct(v / 100, .('{}%'), 0)
            if (o$plotBarType == "stack") {
                p <- ggplot2::ggplot(tb, ggplot2::aes(x = g, y = pct, fill = x)) +
                    ggplot2::geom_col(width = 0.6, colour = "white") +
                    ggplot2::scale_fill_manual(values = rep(akmSeries, length.out = nlevels(d$x)), name = st$name) +
                    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.02))) +
                    ggplot2::labs(x = if (grouped) st$gname else "", y = "%")
                if (o$plotBarCounts)
                    p <- p + ggplot2::geom_text(data = tb[tb$pct >= 4, ], ggplot2::aes(label = vapply(pct, pctLab, "")),
                                                position = ggplot2::position_stack(vjust = 0.5), size = 3.4, colour = "white")
                if (!grouped)
                    p <- p + ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank())
                print(p + akmTheme(ggtheme))
                return(TRUE)
            }
            yv <- if (o$plotBarType == "pct") "pct" else "Freq"
            pos <- ggplot2::position_dodge(width = 0.85)
            p <- if (grouped) {
                ggplot2::ggplot(tb, ggplot2::aes(x = x, y = .data[[yv]], fill = g)) +
                    ggplot2::geom_col(position = pos, width = 0.8) +
                    ggplot2::scale_fill_manual(values = rep(akmSeries, length.out = nlevels(d$g)), name = st$gname)
            } else {
                ggplot2::ggplot(tb, ggplot2::aes(x = x, y = .data[[yv]])) +
                    ggplot2::geom_col(width = 0.7, fill = akmCol$primary)
            }
            if (o$plotBarCounts)
                p <- p + ggplot2::geom_text(ggplot2::aes(label = if (yv == "pct") vapply(pct, pctLab, "") else Freq, group = g),
                                            position = pos, vjust = -0.4, size = 3.6, colour = akmCol$dark)
            p <- p + ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.1))) +
                ggplot2::labs(x = st$name, y = if (yv == "pct") (if (grouped) .('% within group') else "%") else .('Count'))
            print(p + akmTheme(ggtheme))
            TRUE
        },

        .piePlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            d <- private$.barData(st)
            if (nrow(d) == 0)
                return(FALSE)
            tb <- as.data.frame(table(x = d$x, g = d$g))
            tot <- stats::ave(tb$Freq, tb$g, FUN = sum)
            tb$pct <- ifelse(tot > 0, tb$Freq / tot, 0)
            tb <- tb[tb$Freq > 0, ]
            tb$lab <- vapply(tb$pct, function(v) if (v >= 0.04) akmFmtPct(v, .('{}%'), 0) else "", "")
            p <- ggplot2::ggplot(tb, ggplot2::aes(x = "", y = Freq, fill = x)) +
                ggplot2::geom_col(width = 1, colour = "white", position = ggplot2::position_fill()) +
                ggplot2::geom_text(ggplot2::aes(label = lab), position = ggplot2::position_fill(vjust = 0.5),
                                   colour = "white", size = 3.8) +
                ggplot2::coord_polar(theta = "y") +
                ggplot2::scale_y_continuous(breaks = NULL) +
                ggplot2::scale_fill_manual(values = rep(akmSeries, length.out = nlevels(d$x)), name = st$name) +
                ggplot2::labs(x = NULL, y = NULL)
            if (nlevels(d$g) > 1)
                p <- p + ggplot2::facet_wrap(~g, ncol = min(3, nlevels(d$g)))
            p <- p + akmTheme(ggtheme) + ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.text.y = ggplot2::element_blank(),
                                                        axis.ticks = ggplot2::element_blank(), axis.line.x = ggplot2::element_blank(),
                                                        axis.line.y = ggplot2::element_blank(), panel.grid = ggplot2::element_blank())
            print(p)
            TRUE
        },

        # bars sorted by frequency and the cumulative percentage (whole sample)
        .paretoPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            d <- private$.barData(st)
            if (nrow(d) == 0)
                return(FALSE)
            tb <- as.data.frame(table(x = d$x))
            tb <- tb[order(-tb$Freq), ]
            tb$x <- factor(tb$x, levels = tb$x)
            N <- sum(tb$Freq)
            tb$cum <- cumsum(tb$Freq)
            p <- ggplot2::ggplot(tb, ggplot2::aes(x = x)) +
                ggplot2::geom_col(ggplot2::aes(y = Freq), width = 0.7, fill = akmCol$primary) +
                # a single category has no cumulative line, only its point
                (if (nrow(tb) > 1) ggplot2::geom_line(ggplot2::aes(y = cum, group = 1), colour = akmCol$red, linewidth = 0.9)) +
                ggplot2::geom_point(ggplot2::aes(y = cum), colour = akmCol$red, size = 2.2) +
                ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.05)), limits = c(0, N),
                    sec.axis = ggplot2::sec_axis(~ . / N * 100, name = .('Cumulative %'))) +
                ggplot2::labs(x = st$name, y = .('Count'))
            if (!is.null(st$g))
                p <- p + ggplot2::labs(caption = .('All groups together.'))
            print(p + akmTheme(ggtheme))
            TRUE
        },

        .logNote = function(y) {
            if (self$options$plotLog && any(y <= 0)) .('Log scale not used: the variable has values ≤ 0.') else NULL
        },

        .errPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            o <- self$options
            d <- private$.plotData(st)
            if (nrow(d) < 2)
                return(FALSE)
            lvl <- o$ciWidth / 100
            s <- do.call(rbind, lapply(levels(d$g), function(gl) {
                v <- d$y[d$g == gl]
                n <- length(v)
                if (n == 0)
                    return(NULL)
                sdv <- if (n > 1) stats::sd(v) else NA
                r <- switch(o$plotErrType,
                    mediqr = private$.quart(v)[c(2, 1, 3)],
                    sd = mean(v) + c(0, -1, 1) * sdv,
                    se = mean(v) + c(0, -1, 1) * sdv / sqrt(n),
                    mean(v) + c(0, -1, 1) * (if (n > 1) stats::qt(1 - (1 - lvl) / 2, n - 1) * sdv / sqrt(n) else NA))
                data.frame(g = gl, c = r[1], lo = r[2], hi = r[3], n = n)
            }))
            s$g <- factor(s$g, levels = levels(d$g))
            p <- ggplot2::ggplot(s, ggplot2::aes(x = g, y = c)) +
                ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0.15, colour = akmCol$dark, linewidth = 0.8) +
                ggplot2::geom_point(size = 3.4, colour = akmCol$primary) +
                ggplot2::labs(x = st$gname, y = st$name)
            cap <- c(switch(o$plotErrType,
                mediqr = .('Point: median; bars: 25th–75th percentile.'),
                sd = .('Point: mean; bars: ± 1 SD.'),
                se = .('Point: mean; bars: ± 1 standard error.'),
                jmvcore::format(.('Point: mean; bars: {ci}% confidence interval.'), ci = o$ciWidth)),
                private$.logNote(d$y))
            if (o$plotLog && all(d$y > 0) && all(s$lo > 0, na.rm = TRUE))
                p <- p + ggplot2::scale_y_log10()
            p <- p + ggplot2::labs(caption = paste(cap, collapse = " "))
            if (nlevels(d$g) == 1)
                p <- p + ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank())
            print(p + akmTheme(ggtheme))
            TRUE
        },

        # detrended normal Q-Q: deviation of each standardized value from its expected normal score
        .dqqPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            d <- private$.plotData(st)
            if (nrow(d) < 3)
                return(FALSE)
            dd <- do.call(rbind, lapply(levels(d$g), function(gl) {
                v <- sort(d$y[d$g == gl])
                if (length(v) < 3 || stats::sd(v) == 0)
                    return(NULL)
                z <- (v - mean(v)) / stats::sd(v)
                data.frame(g = gl, x = v, dev = z - stats::qnorm(stats::ppoints(length(v))))
            }))
            if (is.null(dd))
                return(FALSE)
            dd$g <- factor(dd$g, levels = levels(d$g))
            p <- ggplot2::ggplot(dd, ggplot2::aes(x = x, y = dev)) +
                ggplot2::geom_hline(yintercept = 0, colour = akmCol$dark) +
                ggplot2::geom_point(colour = akmCol$primary, alpha = 0.7) +
                ggplot2::labs(x = st$name, y = .('Deviation from normal'))
            if (nlevels(d$g) > 1)
                p <- p + ggplot2::facet_wrap(~g, ncol = min(3, nlevels(d$g)), scales = "free")
            print(p + akmTheme(ggtheme))
            TRUE
        },

        .ppPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            d <- private$.plotData(st)
            if (nrow(d) < 3)
                return(FALSE)
            dd <- do.call(rbind, lapply(levels(d$g), function(gl) {
                v <- sort(d$y[d$g == gl])
                if (length(v) < 3 || stats::sd(v) == 0)
                    return(NULL)
                data.frame(g = gl, obs = stats::ppoints(length(v)), exp = stats::pnorm(v, mean(v), stats::sd(v)))
            }))
            if (is.null(dd))
                return(FALSE)
            dd$g <- factor(dd$g, levels = levels(d$g))
            p <- ggplot2::ggplot(dd, ggplot2::aes(x = obs, y = exp)) +
                ggplot2::geom_abline(slope = 1, intercept = 0, colour = akmCol$dark) +
                ggplot2::geom_point(colour = akmCol$primary, alpha = 0.7) +
                ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
                ggplot2::labs(x = .('Observed cumulative probability'), y = .('Expected cumulative probability'))
            if (nlevels(d$g) > 1)
                p <- p + ggplot2::facet_wrap(~g, ncol = min(3, nlevels(d$g)))
            print(p + akmTheme(ggtheme))
            TRUE
        },

        .ecdfPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            d <- private$.plotData(st)
            if (nrow(d) < 2)
                return(FALSE)
            grouped <- nlevels(d$g) > 1
            p <- if (grouped) {
                ggplot2::ggplot(d, ggplot2::aes(x = y, colour = g)) +
                    ggplot2::stat_ecdf(geom = "step", linewidth = 0.9) +
                    ggplot2::scale_colour_manual(values = rep(akmSeries, length.out = nlevels(d$g)), name = st$gname)
            } else {
                ggplot2::ggplot(d, ggplot2::aes(x = y)) +
                    ggplot2::stat_ecdf(geom = "step", linewidth = 0.9, colour = akmCol$primary)
            }
            p <- p + ggplot2::labs(x = st$name, y = .('Cumulative proportion'))
            print(p + akmTheme(ggtheme))
            TRUE
        },

        # spread vs level (SPSS Explore): log IQR against log median of the groups;
        # suggested power transformation = 1 - slope
        .slPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            d <- private$.plotData(st)
            s <- do.call(rbind, lapply(levels(d$g), function(gl) {
                v <- d$y[d$g == gl]
                if (length(v) < 2)
                    return(NULL)
                q <- private$.quart(v)
                data.frame(g = gl, med = q[2], iqr = q[3] - q[1])
            }))
            if (is.null(s) || nrow(s) < 2)
                return(FALSE)
            if (any(s$med <= 0) || any(s$iqr <= 0)) {
                p <- ggplot2::ggplot() + ggplot2::annotate("text", x = 0, y = 0, size = 4.5,
                        label = .('Spread vs level needs positive medians and interquartile ranges.')) +
                    ggplot2::theme_void()
                print(p)
                return(TRUE)
            }
            s$lm <- log10(s$med)
            s$li <- log10(s$iqr)
            b <- if (nrow(s) >= 2 && stats::sd(s$lm) > 0) unname(stats::coef(stats::lm(li ~ lm, data = s))[2]) else NA
            p <- ggplot2::ggplot(s, ggplot2::aes(x = lm, y = li)) +
                ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = akmCol$dark, linewidth = 0.8) +
                ggplot2::geom_point(size = 3.2, colour = akmCol$primary) +
                ggplot2::geom_text(ggplot2::aes(label = g), vjust = -1, size = 3.4, colour = akmCol$dark) +
                ggplot2::labs(x = .('Level: log10 median'), y = .('Spread: log10 IQR'),
                              caption = paste0(jmvcore::format(.('Slope = {b}; suggested power transformation = {p}'),
                                                               b = akmFmt(b, 2), p = akmFmt(1 - b, 2)),
                                               "\n", .('(1 = none, 0.5 = square root, 0 = log)')))
            print(p + akmTheme(ggtheme))
            TRUE
        },

        .stemText = function(x, g, glev) {
            one <- function(v) paste(utils::capture.output(graphics::stem(v[is.finite(v)])), collapse = "\n")
            if (is.null(g))
                return(one(x))
            paste(vapply(glev, function(l) {
                v <- x[!is.na(g) & g == l]
                paste0("── ", l, " (n = ", sum(is.finite(v)), ") ──\n", if (sum(is.finite(v)) > 1) one(v) else "")
            }, ""), collapse = "\n\n")
        },

        # outliers and extreme values of every continuous variable (within groups)
        .fillOutliers = function(items, g, glev, hasG) {
            tb <- self$results$outliers
            found <- 0
            iqr0 <- FALSE
            clean <- character()
            for (it in items) {
                parts <- if (hasG) lapply(glev, function(l) list(lab = l, sel = !is.na(g) & g == l))
                         else list(list(lab = "", sel = rep(TRUE, length(it$x))))
                first <- TRUE
                for (pt in parts) {
                    ot <- akmOutlierTable(it$x[pt$sel], it$rows[pt$sel], type = private$.qtype())
                    if (is.null(ot) || nrow(ot) == 0)
                        next
                    iqr0 <- iqr0 || anyNA(ot$dist)
                    for (r in seq_len(nrow(ot))) {
                        found <- found + 1
                        akmAddRow(tb, rowKey = found, values = list(
                            var = it$v, group = pt$lab, row = ot$row[r], value = akmFmt(ot$value[r], akmDataDecimals(it$x)),
                            side = if (ot$side[r] == "above") .('above') else .('below'),
                            tukey = switch(ot$tukey[r], extreme = .('Extreme (>3×IQR)'),
                                           outlier = .('Outlier (1.5–3×IQR)'), "—"),
                            dist = ot$dist[r]))
                        if (first)
                            tb$addFormat(rowKey = found, col = 1, jmvcore::Cell.BEGIN_GROUP)
                        first <- FALSE
                    }
                }
                if (first)
                    clean <- c(clean, it$v)
            }
            if (!hasG)
                tb$getColumn("group")$setVisible(FALSE)
            if (found == 0)
                akmAddRow(tb, rowKey = "none", values = list(var = .('None'), group = "", row = "", value = "", side = "",
                                                         tukey = .('No outliers or extreme values'), dist = ""))
            else if (length(clean) > 0)
                tb$setNote("clean", jmvcore::format(.('No outliers or extreme values: {v}'), v = paste(clean, collapse = ", ")))
            tb$setNote("def", .('Listed: values beyond 1.5×IQR (outlier) or 3×IQR (extreme) from the box edges (Tukey box plot). Distance: from the nearer box edge, in IQR units.'))
            if (iqr0)
                tb$setNote("iqr0", .('IQR = 0 (at least half of the values are equal): every value outside the box counts as extreme, and its distance cannot be given in IQR units.'))
            if (hasG)
                tb$setNote("grp", .('Outliers are identified within each group.'))
        },


        .report = function(m) {
            o <- self$options
            if (!o$showTable1)
                m$showP <- m$showSMD <- m$showQ <- m$showTrend <- m$showDiff <- m$showOR <- m$multi <- FALSE
            used <- unique(m$used)
            s <- character()
            meanTxt <- if (o$meanFormat == "pm") .('mean ± standard deviation') else .('mean (standard deviation)')
            medTxt <- switch(o$medFormat, iqr = .('median (interquartile range)'), range = .('median (minimum–maximum)'),
                             .('median (25th–75th percentile)'))
            if (m$anyCont)
                s <- c(s, if (o$contFormat == "auto") c(
                    jmvcore::format(.('Continuous variables are presented as {mean} when normally distributed and otherwise as {median}.'),
                                    mean = meanTxt, median = medTxt),
                    jmvcore::format(.('Normality was assessed with the Shapiro-Wilk test; in groups with at least {n} cases and a significant Shapiro-Wilk test it was judged on skewness and kurtosis (Kim 2013) and, for variables that cannot be negative, on whether the mean was at least twice the standard deviation (Altman and Bland 1996).'), n = o$largeN))
                    else jmvcore::format(.('Continuous variables are presented as {mean} and/or {median}.'), mean = meanTxt, median = medTxt))
            if (m$anyCont && o$showDetail) {
                other <- c(if (o$detKS) "Kolmogorov-Smirnov (Lilliefors)", if (o$detAD) "Anderson-Darling",
                           if (o$detDA) "D'Agostino-Pearson", if (o$detSF) "Shapiro-Francia",
                           if (o$detCvM) "Cramér-von Mises", if (o$detJB) "Jarque-Bera")
                if (length(other) > 0)
                    s <- c(s, jmvcore::format(.('Additional normality tests: {tests}.'), tests = paste(other, collapse = ", ")))
                if (o$detExt || o$showOutliers)
                    s <- c(s, .('Outliers and extreme values were identified with the Tukey box plot (1.5 and 3 × IQR).'))
                if (o$detMest)
                    s <- c(s, .('Robust estimates of location were obtained with the Huber (k = 1.339) and Tukey biweight (c = 4.685) M-estimators.'))
                if (o$detOneT)
                    s <- c(s, jmvcore::format(.('Values were compared with the reference value {v} using the one-sample t-test and the Wilcoxon signed-rank test.'), v = format(o$refValue)))
            }
            if (m$anyCont && o$showHomog && m$multi)
                s <- c(s, .("Homogeneity of variances was assessed with Levene's test and its median-based Brown-Forsythe version."))
            if (m$anyOrd)
                s <- c(s, switch(o$ordFormat,
                    both = jmvcore::format(.('Ordinal variables are presented as {median} and as number (percentage).'), median = medTxt),
                    mediqr = jmvcore::format(.('Ordinal variables are presented as {median}.'), median = medTxt),
                    .('Ordinal variables are presented as number (percentage).')))
            s <- c(s, .('Categorical variables are presented as number (percentage).'))
            if (o$design == "rct" && m$multi)
                s <- c(s, if (m$showP) .('Baseline characteristics of the randomised groups are shown with P values for information only; following CONSORT, imbalance was judged by the standardized mean difference.')
                          else .('Following the CONSORT statement, baseline characteristics of the randomised groups were not compared with significance tests.'))
            if (m$multi && length(used) > 0) {
                tests <- paste(vapply(used, private$.shortTest, character(1)), collapse = ", ")
                s <- c(s, jmvcore::format(.('Groups were compared with the following tests, as appropriate: {tests}.'), tests = tests))
                if (length(o$forceNonpar) > 0 || length(o$forceExact) > 0)
                    s <- c(s, .('For some variables the summary and the test were fixed in advance (see the table notes).'))
            }
            if (m$showTrend)
                s <- c(s, .('Trends across the ordered groups were tested with the Jonckheere-Terpstra test (numeric variables), the Cochran-Armitage test (categories) and the linear-by-linear association test (ordinal variables).'))
            if (m$showDiff)
                s <- c(s, .('Differences between the two groups are given with 95% confidence intervals: mean difference (Welch), Hodges-Lehmann median difference and difference in percentage points (Newcombe).'))
            if (m$showOR)
                s <- c(s, .('Univariable odds ratios with 95% confidence intervals were estimated with logistic regression.'))
            if (m$showSMD)
                s <- c(s, .('Balance between the groups was assessed with the standardized mean difference (SMD; categorical variables: Yang and Dalton); an absolute SMD above 0.1 was taken to indicate imbalance.'))
            if (m$showQ)
                s <- c(s, .('p values were adjusted for multiple testing with the Benjamini-Hochberg false discovery rate (q values).'))
            if (m$showP && length(used) > 0 && o$design != "rct")
                s <- c(s, .('A p value below 0.05 was considered statistically significant.'))
            if (!is.null(o$strata))
                s <- c(s, jmvcore::format(.('Table 1 is also given separately for each level of {v}.'), v = o$strata))
            res <- private$.t1Sentence(m)
            paste0("<div style='line-height:1.5;border:1px solid #d7ecf7;border-radius:6px;padding:10px 14px'><p>",
                   akmEsc(paste(s, collapse = " ")), "</p>",
                   if (length(res) > 0) paste0("<p><b>", akmEsc(.('Results')), ":</b> ", akmEsc(paste(res, collapse = " ")), "</p>") else "",
                   "<p style='font-size:80%;color:#8A8FA3;margin-bottom:0'>",
                   akmEsc(.('Template text: check it against your study and edit before use.')), "</p></div>")
        }))
)
