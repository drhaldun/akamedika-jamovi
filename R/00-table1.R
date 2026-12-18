
# ---------------------------------------------------------------------------
# Table 1 of "Descriptives and Table 1": the rows are first collected in a
# model (cells, p, q, SMD, difference, OR, trend), then written to a jamovi
# table, to the reporting sentence and to the Word-ready HTML table.
# Used as `private = c(akmT1Private(), list(...))` in tanimlayiciClass.
# ---------------------------------------------------------------------------

# imbalance is judged on the SMD as shown (two decimals), so 0.104 ("0.10") is balanced
akmSMDHigh <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && round(x, 2) > 0.1

# categorical variables with more categories are not listed (free text, IDs, dates):
# they would fill the tables with one row per value
akmMaxCat <- 20

akmT1Private <- function() list(

    # variable description from the dataset (jamovi "description") or the name
    .label = function(v) {
        if (!isTRUE(self$options$useLabels))
            return(v)
        d <- attr(self$data[[v]], "jmv-desc")
        if (is.null(d) || length(d) == 0 || is.na(d[1]) || !nzchar(trimws(d[1]))) v else as.character(d[1])
    },

    .statLabel = function(fmt) {
        o <- self$options
        if (fmt == "meansd")
            return(if (o$meanFormat == "pm") .('Mean ± SD') else .('Mean (SD)'))
        # no translatable text ends in [...]: jamovi reads that as a translation context
        switch(o$medFormat, bracket = paste0(.('Median'), " [", .('Q1'), ", ", .('Q3'), "]"), iqr = .('Median (IQR width)'),
               range = .('Median (min–max)'), .('Median (IQR)'))
    },

    # quantile type of the chosen definition: R / jamovi linear interpolation (7, default)
    # or SPSS weighted average (6); used for the tables, box plots and the outlier rules
    .qtype = function() if (self$options$pcMethod == "r7") 7 else 6,

    .quart = function(v, probs = c(0.25, 0.5, 0.75))
        stats::quantile(v, probs, type = private$.qtype(), names = FALSE),

    # p value and the test statistic as text for one group comparison
    .groupTest = function(code, y, g) {
        g <- droplevels(as.factor(g))
        tryCatch(switch(code,
            ttest_welch = , ttest_student = {
                t <- stats::t.test(y ~ g, var.equal = code == "ttest_student")
                list(p = t$p.value, txt = paste0("t(", akmFmt(t$parameter, if (code == "ttest_welch") 1 else 0),
                                                 ") = ", akmFmt(t$statistic, 2)))
            },
            mwu = {
                w <- suppressWarnings(stats::wilcox.test(y ~ g))
                list(p = w$p.value, txt = paste0("U = ", format(unname(w$statistic))))
            },
            anova_welch = {
                w <- stats::oneway.test(y ~ g, var.equal = FALSE)
                list(p = w$p.value, txt = paste0("F(", akmFmt(w$parameter[1], 0), ", ", akmFmt(w$parameter[2], 1),
                                                 ") = ", akmFmt(w$statistic, 2)))
            },
            kw = {
                w <- stats::kruskal.test(y ~ g)
                list(p = w$p.value, txt = paste0("H(", w$parameter, ") = ", akmFmt(w$statistic, 2)))
            },
            robust = {
                w <- akmT1way(y, g)
                if (w$noSpread) list(p = NA_real_, txt = "") else
                list(p = w$p, txt = paste0("F(", akmFmt(w$df1, 0), ", ", akmFmt(w$df2, 1), ") = ", akmFmt(w$F, 2)))
            },
            chisq = {
                w <- suppressWarnings(stats::chisq.test(table(g, y), correct = TRUE))   # Yates correction applies to 2×2 tables only
                list(p = w$p.value, txt = paste0("χ²(", w$parameter, ") = ", akmFmt(w$statistic, 2)))
            },
            fisher = , fisher_rxc = list(p = akmGroupP(code, y, g), txt = .('exact test')),
            list(p = NA_real_, txt = "")), error = function(e) list(p = NA_real_, txt = ""))
    },

    # difference between two groups (first minus second) with its 95% CI
    .contDiff = function(x, g, fmt, d) {
        lv <- levels(droplevels(as.factor(g)))
        a <- x[g == lv[1]]
        b <- x[g == lv[2]]
        f <- function(v) akmFmt(v, d)
        r <- tryCatch(if (fmt == "meansd") {
            t <- stats::t.test(a, b)
            c(mean(a) - mean(b), t$conf.int)
        } else {
            w <- akmWilcox(a, b)
            c(akmHL(a, b), w$conf.int)
        }, error = function(e) NULL)
        if (is.null(r)) return("—")
        if (any(!is.finite(r[2:3]))) return(f(r[1]))     # CI not computable (all values tied)
        paste0(f(r[1]), " (", f(r[2]), " to ", f(r[3]), ")")
    },

    .catDiff = function(f, g, lev) {
        lv <- levels(droplevels(as.factor(g)))
        a <- f[g == lv[1]]
        b <- f[g == lv[2]]
        nd <- akmNewcombeDiff(sum(a == lev), length(a), sum(b == lev), length(b))
        pc <- function(v) akmFmtPct(v, .('{}%'))
        paste0(pc(nd[1]), " (", pc(nd[2]), " to ", pc(nd[3]), ")")
    },

    # odds ratio of belonging to the second group (univariable logistic regression)
    .orText = function(b, se) {
        if (!is.finite(b) || !is.finite(se) || se > 50)
            return("—")
        z <- stats::qnorm(0.975)
        paste0(akmFmt(exp(b), 2), " (", akmFmt(exp(b - z * se), 2), "–", akmFmt(exp(b + z * se), 2), ")")
    },

    .orCont = function(x, g) {
        lv <- levels(droplevels(as.factor(g)))
        y <- as.integer(g == lv[2])
        m <- tryCatch(suppressWarnings(stats::glm(y ~ x, family = stats::binomial())), error = function(e) NULL)
        if (is.null(m))
            return("—")
        cf <- summary(m)$coefficients
        if (!("x" %in% rownames(cf)))
            return("—")
        private$.orText(cf["x", 1], cf["x", 2])
    },

    .orCat = function(f, g) {
        lv <- levels(droplevels(as.factor(g)))
        y <- as.integer(g == lv[2])
        f <- droplevels(as.factor(f))
        f <- factor(as.character(f), levels = levels(f))  # treatment contrasts also for ordinal
        out <- list()
        out[[levels(f)[1]]] <- .('1 (reference)')
        fit <- tryCatch(suppressWarnings(stats::glm(y ~ f, family = stats::binomial(),
                                                     contrasts = list(f = "contr.treatment"))), error = function(e) NULL)
        b <- if (is.null(fit)) NULL else stats::coef(fit)
        se <- if (is.null(fit)) NULL else sqrt(diag(stats::vcov(fit, complete = TRUE)))
        for (i in seq_along(levels(f))[-1])
            out[[levels(f)[i]]] <- if (!is.null(b) && length(b) >= i) private$.orText(b[i], se[i]) else "—"
        out
    },

    # columns and switches of one Table 1 (also used for the shape built in .init)
    .t1Flags = function(glev, ordered, gn, N, stratum) {
        o <- self$options
        hasG <- !is.null(o$group)
        k <- length(glev)
        multi <- hasG && k >= 2
        rct <- o$design == "rct"
        m <- list(hasG = hasG, multi = multi, k = k, rct = rct, glev = glev, gcols = if (multi) paste0("g", seq_len(k)) else character(),
                  showTotal = !multi || o$showTotal, showN = o$showN,
                  showP = multi && o$showP, showSMD = multi && (o$showSMD || o$design != "general"),
                  showDiff = multi && k == 2 && o$showDiff, showOR = multi && k == 2 && o$showOR,
                  ordG = multi && isTRUE(ordered) && k >= 3, N = N, gn = gn, stratum = stratum,
                  rows = list(), fmtsOf = list(), used = character(), manyCat = character(),
                  anyCont = FALSE, anyVisual = FALSE, anyOrd = FALSE)
        m$showQ <- m$showP && o$showQ
        m$showStat <- m$showP && o$showStat
        m$showTrend <- o$showTrend && m$ordG && !rct
        m
    },

    # ---- build (and optionally write) one Table 1 for the cases in `idx`
    # rows of Table 1: the grouping and strata variables are the columns / sub-tables, not rows
    .t1Vars = function() {
        o <- self$options
        setdiff(o$vars, c(o$group, o$strata))
    },

    .table1 = function(tab, idx, stratum = NULL) {
        o <- self$options
        hasG <- !is.null(o$group)
        gAll <- if (hasG) self$data[[o$group]] else NULL
        sel <- idx & (if (hasG) !is.na(gAll) else TRUE)
        g <- if (hasG) akmReorder(droplevels(as.factor(gAll[sel])), o$groupOrder) else NULL
        natG <- if (hasG) levels(akmReorder(droplevels(as.factor(gAll[sel])), "data")) else character()
        glev <- if (hasG) levels(g) else character()
        k <- length(glev)
        multi <- hasG && k >= 2
        rct <- o$design == "rct"
        m <- private$.t1Flags(glev, is.ordered(gAll), if (multi) vapply(glev, function(l) sum(g == l), 1L) else integer(),
                              sum(sel), stratum)
        gcols <- m$gcols
        pc <- function(x) akmFmtPct(x, .('{}%'), private$.pctDigits())
        add <- function(r) m$rows[[length(m$rows) + 1]] <<- r
        newRow <- function(key, var, stat, style = "") list(key = key, var = var, stat = stat, style = style, cells = list())
        catCells <- function(xf, lv) {
            out <- list()
            lt <- sum(xf == lv, na.rm = TRUE)
            nn <- sum(!is.na(xf))
            cellTxt <- function(n, d) paste0(n, " (", pc(if (d > 0) n / d else NA), ")")
            for (i in seq_len(k * multi)) {
                s <- g == glev[i]
                n <- sum(xf[s] == lv, na.rm = TRUE)
                out[[gcols[i]]] <- cellTxt(n, switch(o$pctType, row = lt, total = nn, sum(!is.na(xf[s]))))
            }
            if (m$showTotal)
                out$total <- cellTxt(lt, if (o$pctType == "row") lt else nn)
            out
        }
        testFacts <- function(level, k2, dec = NULL, is2 = FALSE, low = FALSE) {
            f <- list(aim = "compare", design = "independent", level = level, k = k2, largeN = o$largeN,
                      twoGroupTest = "welch", multiNonpar = "kw")
            if (!is.null(dec))
                f <- c(f, list(normal = dec$normal, large = dec$large, extremes = dec$extremes))
            if (level == "nominal")
                f <- c(f, list(is2x2 = is2, lowExpected = low))
            f
        }

        for (v in private$.t1Vars()) {
            x <- self$data[[v]][sel]
            lab <- private$.label(v)
            type <- private$.typeOf(x)
            if (type != "continuous" && length(unique(stats::na.omit(as.character(x)))) > akmMaxCat) {
                nd <- length(unique(stats::na.omit(as.character(x))))
                r <- newRow(paste0(v, "|many"), lab, jmvcore::format(.('{n} categories (not listed)'), n = nd), "group")
                r$n <- sum(!is.na(x))
                r$varName <- v
                r$lab <- lab
                m$rows[[length(m$rows) + 1]] <- r
                m$manyCat <- c(m$manyCat, v)
                next
            }
            if (type == "ordinal")
                m$anyOrd <- TRUE
            parts <- if (type == "continuous") "cont" else if (type == "ordinal")
                switch(o$ordFormat, mediqr = "ord", both = c("ord", "cat"), "cat") else "cat"
            both <- length(parts) == 2
            miss <- sum(is.na(x))
            ok <- !is.na(x)
            nonpar <- v %in% o$forceNonpar
            exact <- v %in% o$forceExact
            gv <- if (multi) droplevels(g[ok]) else NULL
            canTest <- multi && length(levels(gv)) >= 2
            # trend tests use the natural order of the groups, not the display order
            # (reverse / by frequency) chosen for the columns
            gT <- if (multi) factor(as.character(gv), levels = intersect(natG, levels(gv))) else NULL

            for (part in parts) {
                if (part %in% c("cont", "ord")) {
                    m$anyCont <- TRUE
                    isOrd <- part == "ord"
                    xn <- if (isOrd) private$.toNum(x) else x
                    xv <- xn[ok]
                    dec <- private$.contDecision(xv, gv)
                    if (nonpar) {
                        dec$normal <- FALSE
                        dec$large <- FALSE
                        dec$desc <- FALSE
                    }
                    dg <- private$.digits(xv)
                    if (!isOrd && !nonpar && isTRUE(dec$visual) && o$contFormat == "auto")
                        m$anyVisual <- TRUE
                    fmts <- switch(o$contFormat,
                        auto = if (isOrd || !dec$desc) "mediqr" else "meansd",
                        meansd = if (nonpar) "mediqr" else "meansd", mediqr = "mediqr", both = c("meansd", "mediqr"))
                    if (isOrd)
                        fmts <- "mediqr"
                    m$fmtsOf[[v]] <- fmts
                    tst <- NULL
                    if (m$showP && canTest) {
                        code <- akmDecide(self, testFacts(if (isOrd) "ordinal" else "continuous", k, dec))$code
                        tst <- private$.groupTest(code, xv, gv)
                        tst$code <- code
                    }
                    for (j in seq_along(fmts)) {
                        r <- newRow(paste0(v, "|", fmts[j]), if (j == 1) lab else "", private$.statLabel(fmts[j]),
                                    if (j == 1) "group" else "")
                        for (i in seq_len(k * multi))
                            r$cells[[gcols[i]]] <- private$.cellCont(xv[gv == glev[i]], fmts[j], dg)
                        if (m$showTotal)
                            r$cells$total <- private$.cellCont(xv, fmts[j], dg)
                        if (j == 1) {
                            r$n <- length(xv)
                            r$varName <- v
                            r$lab <- lab
                            if (!is.null(tst)) {
                                r$p <- tst$p
                                r$test <- tst$code
                                r$tstat <- tst$txt
                                m$used <- c(m$used, tst$code)
                            }
                            # ordinal variables: Yang-Dalton over the categories, as the
                            # note says (and as tableone treats ordered factors), not the
                            # mean difference of the codes (audit D9)
                            if (m$showSMD && canTest)
                                r$smd <- if (isOrd) akmSMD(as.character(x[ok]), gv, categorical = TRUE) else akmSMD(xv, gv)
                            if (m$showTrend && canTest)
                                r$trend <- akmJT(xv, gT)$p
                            if (m$showDiff && canTest)
                                r$diff <- private$.contDiff(xv, gv, fmts[1], dg)
                            if (m$showOR && canTest)
                                r$or <- private$.orCont(xv, gv)
                        }
                        add(r)
                    }
                } else {
                    xf <- akmReorder(droplevels(as.factor(x)), o$catOrder)
                    levs <- levels(xf)
                    natX <- levels(akmReorder(droplevels(as.factor(x)), "data"))
                    xT <- function(z) factor(as.character(z), levels = intersect(natX, levels(z)))
                    binary <- isTRUE(o$binaryOneRow) && length(levs) == 2 && !both
                    tst <- NULL
                    if (m$showP && canTest && !both) {
                        if (type == "ordinal") {
                            code <- akmDecide(self, testFacts("ordinal", k))$code
                            tst <- private$.groupTest(code, as.numeric(droplevels(as.factor(x))[ok]), gv)
                            tst$code <- code
                        } else {
                            tb <- table(gv, xf[ok])
                            if (all(dim(tb) >= 2)) {
                                ex <- suppressWarnings(stats::chisq.test(tb, correct = FALSE)$expected)
                                is2 <- all(dim(tb) == 2)
                                low <- if (is2) any(ex < 5) else (mean(ex < 5) > 0.2 || any(ex < 1))
                                code <- if (exact) (if (is2) "fisher" else "fisher_rxc")
                                        else akmDecide(self, testFacts("nominal", k, is2 = is2, low = low))$code
                                tst <- private$.groupTest(code, xf[ok], gv)
                                tst$code <- code
                            }
                        }
                    }
                    setTest <- function(r) {
                        if (!is.null(tst)) {
                            r$p <- tst$p
                            r$test <- tst$code
                            r$tstat <- tst$txt
                        }
                        r
                    }
                    if (!is.null(tst))
                        m$used <- c(m$used, tst$code)
                    smd <- if (m$showSMD && canTest && !both) akmSMD(as.character(xf[ok]), gv, categorical = TRUE) else NULL
                    ors <- if (m$showOR && canTest) private$.orCat(xf[ok], gv) else NULL
                    if (binary) {
                        lv2 <- levs[2]
                        r <- setTest(newRow(paste0(v, "|bin"), paste0(lab, " (", lv2, ")"), .('n (%)'), "group"))
                        r$cells <- catCells(xf, lv2)
                        r$n <- sum(ok)
                        r$varName <- v
                        r$lab <- lab
                        r$smd <- smd
                        if (m$showTrend && canTest)
                            r$trend <- akmLinLin(xf[ok] == lv2, gT, ca = TRUE)$p
                        if (m$showDiff && canTest)
                            r$diff <- private$.catDiff(xf[ok], gv, lv2)
                        if (!is.null(ors))
                            r$or <- ors[[lv2]]
                        add(r)
                    } else {
                        r <- setTest(newRow(paste0(v, "|head"), if (both) "" else lab, .('n (%)'), if (both) "" else "group"))
                        if (!both) {
                            r$n <- sum(ok)
                            r$varName <- v
                            r$lab <- lab
                        }
                        r$smd <- smd
                        if (m$showTrend && canTest && !both && (type == "ordinal" || length(levs) == 2))
                            r$trend <- if (type == "ordinal") akmLinLin(xT(xf[ok]), gT)$p
                                       else akmLinLin(xf[ok] == levs[2], gT, ca = TRUE)$p
                        add(r)
                        for (lv in levs) {
                            r <- newRow(paste0(v, "|", lv), lv, "", "indent")
                            r$cells <- catCells(xf, lv)
                            if (m$showDiff && canTest)
                                r$diff <- private$.catDiff(xf[ok], gv, lv)
                            if (!is.null(ors))
                                r$or <- ors[[lv]]
                            if (m$showTrend && canTest && type != "ordinal" && length(levs) > 2)
                                r$trend <- akmLinLin(xf[ok] == lv, gT, ca = TRUE)$p
                            add(r)
                        }
                    }
                }
            }
            if (o$showMissing && miss > 0) {
                r <- newRow(paste0(v, "|missing"), .('Missing'), "n", "indent")
                for (i in seq_len(k * multi))
                    r$cells[[gcols[i]]] <- as.character(sum(is.na(x[g == glev[i]])))
                if (m$showTotal)
                    r$cells$total <- as.character(miss)
                add(r)
            }
        }

        # q values: Benjamini-Hochberg over the p values of the table
        if (m$showQ) {
            ip <- which(vapply(m$rows, function(r) !is.null(r$p) && !is.na(r$p), logical(1)))
            if (length(ip) > 0) {
                q <- stats::p.adjust(vapply(m$rows[ip], function(r) r$p, numeric(1)), "BH")
                for (j in seq_along(ip))
                    m$rows[[ip[j]]]$q <- q[j]
            }
        }
        if (!is.null(tab))
            private$.t1Write(tab, m)
        m
    },

    # ---- columns of the model (also used by the HTML version)
    .t1Cols = function(m) {
        o <- self$options
        cols <- list(list(name = "var", title = "", type = "text"), list(name = "stat", title = .('Statistic'), type = "text"))
        if (m$showN)
            cols <- c(cols, list(list(name = "n", title = "N", type = "integer")))
        for (i in seq_len(m$k * m$multi))
            cols <- c(cols, list(list(name = m$gcols[i], type = "text", superTitle = o$group,
                title = if (is.na(m$gn[i])) m$glev[i] else jmvcore::format(.('{g} (n = {n})'), g = m$glev[i], n = m$gn[i]))))
        if (m$showTotal)
            cols <- c(cols, list(list(name = "total", type = "text",
                title = if (is.na(m$N)) .('Total') else jmvcore::format(.('Total (n = {n})'), n = m$N))))
        if (m$showP)
            cols <- c(cols, list(list(name = "p", title = "p", type = "number", format = "zto,pvalue")))
        if (m$showQ)
            cols <- c(cols, list(list(name = "q", title = "q", type = "number", format = "zto,pvalue")))
        if (m$showStat)
            cols <- c(cols, list(list(name = "tstat", title = .('Test statistic'), type = "text")))
        if (m$showTrend)
            cols <- c(cols, list(list(name = "trend", title = .('p for trend'), type = "number", format = "zto,pvalue")))
        if (m$showSMD)
            cols <- c(cols, list(list(name = "smd", title = "SMD", type = "number")))
        if (m$showDiff)
            cols <- c(cols, list(list(name = "diff", title = .('Difference (95% CI)'), type = "text")))
        if (m$showOR)
            cols <- c(cols, list(list(name = "or", title = .('OR (95% CI)'), type = "text")))
        cols
    },

    .t1Title = function(m) {
        o <- self$options
        t <- if (m$hasG) jmvcore::format(.('Table 1. Characteristics by {g}'), g = o$group)
             else .('Table 1. Characteristics of the study population')
        if (!is.null(m$stratum))
            t <- paste0(t, " — ", o$strata, ": ", m$stratum)
        t
    },

    .t1Notes = function(m) {
        o <- self$options
        nt <- list()
        pctTxt <- switch(o$pctType, row = .('within rows'), total = .('of the total'), .('within columns'))
        nt$fmt <- jmvcore::format(.('Data are {mean}, {median} or n (%); percentages are {pct}.'),
                                  mean = private$.statLabel("meansd"), median = private$.statLabel("mediqr"), pct = pctTxt)
        if (m$anyVisual)
            nt$vis <- .('For groups with n ≥ 30 and Shapiro-Wilk p ≤ 0.05 the format was chosen on skewness and kurtosis (Kim 2013) and, for variables that cannot be negative, on whether the mean was at least twice the standard deviation (Altman and Bland 1996).')
        if (m$anyCont && o$autoDecimals)
            nt$dec <- if (isTRUE(private$.derived))
                .('Continuous summaries are given with one more decimal place than the data (calculated values: two significant digits taken as the data precision).')
                else .('Continuous summaries are given with one more decimal place than the data.')
        if (o$design == "rct" && m$multi)
            nt$design <- if (m$showP)
                .('Randomised trial: baseline differences between the groups arise by chance; P values are shown for information only and do not test the success of randomisation (CONSORT does not recommend significance testing of baseline differences). Judge clinically important imbalance by the standardized mean difference (SMD).')
            else .('Randomised trial: following CONSORT, baseline differences are not tested for significance; standardized mean differences (SMD) are shown instead.')
        if (o$design == "obs" && m$multi)
            nt$design <- .('Observational study: following STROBE, imbalance between the groups is judged on the standardized mean difference (SMD) rather than on p values.')
        if (m$showSMD)
            nt$smd <- .('SMD: standardized mean difference (categorical variables: Yang-Dalton); |SMD| > 0.1 (highlighted) suggests imbalance. With more than two groups, the mean of the pairwise SMDs.')
        if (m$showQ)
            nt$q <- .('q: p values adjusted for multiple testing (Benjamini-Hochberg false discovery rate).')
        if (m$showDiff)
            nt$diff <- jmvcore::format(.('Difference: {a} minus {b}; mean difference (Welch), Hodges-Lehmann difference (Mann-Whitney) or difference in percentage points (Newcombe).'),
                                       a = m$glev[1], b = m$glev[2])
        if (m$showOR)
            nt$or <- jmvcore::format(.('OR: odds of belonging to {b} rather than {a} (univariable logistic regression); continuous variables per 1 unit.'),
                                     a = m$glev[1], b = m$glev[2])
        if (m$showTrend)
            nt$trend <- .('p for trend across the ordered groups: Jonckheere-Terpstra (numeric), Cochran-Armitage (each category) or linear-by-linear association (ordinal).')
        if (o$showTrend && m$multi && !m$ordG && o$design != "rct")
            nt$trendNo <- .('The trend test needs an ordinal grouping variable with at least three groups.')
        if (length(m$manyCat) > 0)
            nt$many <- jmvcore::format(.('Not listed (more than {k} categories: free text, identifiers or dates): {v}.'),
                                       k = akmMaxCat, v = paste(m$manyCat, collapse = ", "))
        if ((o$showDiff || o$showOR) && m$multi && m$k != 2)
            nt$two <- .('Differences and odds ratios are given for two groups only.')
        # a forced choice applies only to a variable that is also in Variables and of the right type
        typ <- function(v) {
            x <- self$data[[v]]
            if (length(x) == 0) private$.headType(x) else private$.typeOf(x)  # .init sees the header only
        }
        np <- Filter(function(v) typ(v) != "nominal", intersect(o$forceNonpar, o$vars))
        ex <- Filter(function(v) typ(v) == "nominal", intersect(o$forceExact, o$vars))
        forced <- c(if (length(np) > 0) jmvcore::format(.('median (IQR) and rank test: {v}'), v = paste(np, collapse = ", ")),
                    if (length(ex) > 0) jmvcore::format(.("Fisher's exact test: {v}"), v = paste(ex, collapse = ", ")))
        if (length(forced) > 0)
            nt$forced <- paste0(.('Per-variable choices'), ": ", paste(forced, collapse = "; "), ".")
        unused <- c(setdiff(o$forceNonpar, np), setdiff(o$forceExact, ex))
        if (length(unused) > 0)
            nt$unused <- jmvcore::format(.('Not applied (not in Variables, or not a numeric / categorical variable as required): {v}.'),
                                         v = paste(unique(unused), collapse = ", "))
        wn <- attr(self$data, "jmv-weights-name")
        if (!is.null(wn) && length(wn) > 0 && nzchar(wn[1]))
            nt$w <- jmvcore::format(.('Frequency weights applied: {w}.'), w = wn[1])
        nt
    },

    .t1Write = function(tab, m) {
        tab$deleteRows()
        tab$setTitle(private$.t1Title(m))
        cols <- private$.t1Cols(m)
        tab$getColumn("stat")$setTitle(.('Statistic'))
        for (cc in cols[-(1:2)])
            private$.ensureCol(tab, cc$name, cc$title, type = cc$type, superTitle = cc$superTitle,
                               format = if (is.null(cc$format)) "" else cc$format)
        nm <- vapply(cols, function(cc) cc$name, "")
        for (cn in setdiff(names(tab$columns), nm))
            tab$getColumn(cn)$setVisible(FALSE)
        for (r in m$rows) {
            vals <- list(var = r$var, stat = r$stat)
            for (cn in setdiff(nm, c("var", "stat"))) {
                x <- switch(cn, n = r$n, p = r$p, q = r$q, tstat = r$tstat, trend = r$trend,
                            smd = if (is.null(r$smd) || is.na(r$smd)) NULL else akmFmtSMD(r$smd),
                            diff = r$diff, or = r$or, r$cells[[cn]])
                vals[[cn]] <- if (is.null(x) || (length(x) == 1 && !is.character(x) && is.na(x))) "" else x
            }
            akmAddRow(tab, rowKey = r$key, values = vals)
            if (r$style == "group")
                tab$addFormat(rowKey = r$key, col = 1, jmvcore::Cell.BEGIN_GROUP)
            if (r$style == "indent")
                tab$addFormat(rowKey = r$key, col = 1, jmvcore::Cell.INDENTED)
            if (!is.null(r$test) && "p" %in% nm)
                tab$addFootnote(rowKey = r$key, col = "p", private$.shortTest(r$test))
            if ("smd" %in% nm && akmSMDHigh(r$smd))
                tab$addFormat(rowKey = r$key, col = "smd", jmvcore::Cell.NEGATIVE)
        }
        nt <- private$.t1Notes(m)
        for (key in names(nt))
            tab$setNote(key, nt[[key]])
        if (is.null(m$stratum) && m$hasG) {
            gAll <- self$data[[self$options$group]]
            nm <- sum(is.na(gAll))
            if (nm > 0)
                tab$setNote("gmiss", jmvcore::format(.('{n} cases with a missing group were excluded.'), n = nm))
        }
    },

    # ---- results sentence for the report
    .t1Sentence = function(m) {
        if (!m$multi)
            return(character())
        lab <- function(r) r$lab
        main <- Filter(function(r) !is.null(r$varName), m$rows)
        s <- character()
        # randomised trial: p values are for information only, no significance statements
        if (m$showP && !isTRUE(m$rct)) {
            sig <- Filter(function(r) isTRUE(r$p < 0.05), main)
            s <- c(s, if (length(sig) == 0) .('The groups did not differ significantly in any of the characteristics.')
                      else jmvcore::format(.('The groups differed significantly in {v}; the other characteristics were similar.'),
                          v = paste0(vapply(sig, lab, ""), " (", vapply(sig, function(r) akmFmtP(r$p), ""), ")", collapse = ", ")))
        }
        if (m$showSMD) {
            imb <- Filter(function(r) akmSMDHigh(r$smd), main)
            s <- c(s, if (length(imb) == 0) .('All characteristics were balanced between the groups (all SMD ≤ 0.1).')
                      else jmvcore::format(.('Imbalance (SMD > 0.1) was present for {v}.'),
                          v = paste0(vapply(imb, lab, ""), " (", vapply(imb, function(r) akmFmtSMD(r$smd), ""), ")", collapse = ", ")))
        }
        s
    },

    # ---- Word-ready HTML version (APA-style lines, test footnotes as letters)
    .t1Html = function(models) {
        fp <- function(p) if (is.null(p) || is.na(p)) "" else if (p < 0.001) "&lt;0.001" else formatC(p, format = "f", digits = 3)
        out <- character()
        for (m in models) {
            cols <- private$.t1Cols(m)
            letters2 <- character()
            codes <- unique(unlist(lapply(m$rows, function(r) r$test)))
            fnl <- setNames(letters[seq_along(codes)], codes)
            th <- "border-top:1.5px solid #000;border-bottom:1px solid #000;padding:4px 8px;text-align:"
            hdr <- paste0(vapply(seq_along(cols), function(i) {
                cc <- cols[[i]]
                paste0("<th style='", th, if (i <= 2) "left" else "center", "'>", akmEsc(cc$title), "</th>")
            }, ""), collapse = "")
            body <- paste0(vapply(seq_along(m$rows), function(j) {
                r <- m$rows[[j]]
                last <- j == length(m$rows)
                td <- function(x, align = "center", bold = FALSE)
                    paste0("<td style='padding:3px 8px;text-align:", align, if (last) ";border-bottom:1.5px solid #000" else "",
                           if (bold) ";font-weight:bold" else "", "'>", x, "</td>")
                cells <- vapply(cols, function(cc) {
                    switch(cc$name,
                        var = td(paste0(if (r$style == "indent") "&nbsp;&nbsp;&nbsp;&nbsp;" else "", akmEsc(r$var)), "left"),
                        stat = td(akmEsc(r$stat), "left"),
                        n = td(if (is.null(r$n)) "" else r$n),
                        p = td(paste0(fp(r$p), if (!is.null(r$test)) paste0("<sup>", fnl[[r$test]], "</sup>") else ""),
                               bold = isTRUE(r$p < 0.05)),
                        q = td(fp(r$q), bold = isTRUE(r$q < 0.05)),
                        trend = td(fp(r$trend), bold = isTRUE(r$trend < 0.05)),
                        tstat = td(akmEsc(if (is.null(r$tstat)) "" else r$tstat)),
                        smd = td(if (is.null(r$smd) || is.na(r$smd)) "" else akmFmtSMD(r$smd),
                                 bold = akmSMDHigh(r$smd)),
                        diff = td(akmEsc(if (is.null(r$diff)) "" else r$diff)),
                        or = td(akmEsc(if (is.null(r$or)) "" else r$or)),
                        td(akmEsc(if (is.null(r$cells[[cc$name]])) "" else r$cells[[cc$name]])))
                }, "")
                paste0("<tr>", paste(cells, collapse = ""), "</tr>")
            }, ""), collapse = "")
            nt <- private$.t1Notes(m)
            foot <- c(if (length(codes) > 0) paste0(paste0(vapply(codes, function(cd) paste0("<sup>", fnl[[cd]], "</sup> ", akmEsc(private$.shortTest(cd))), ""), collapse = "; "), "."),
                      vapply(nt, akmEsc, ""))
            out <- c(out, paste0(
                "<p style='margin:14px 0 4px'><i>", akmEsc(private$.t1Title(m)), "</i></p>",
                "<table style='border-collapse:collapse;font-family:Times New Roman,serif;font-size:11pt'>",
                "<thead><tr>", hdr, "</tr></thead><tbody>", body, "</tbody></table>",
                "<p style='font-size:9.5pt;margin:4px 0 0'><i>", akmEsc(.('Note.')), "</i> ", paste(foot, collapse = " "), "</p>"))
        }
        paste0("<div>", paste(out, collapse = ""),
               "<p style='font-size:80%;color:#8A8FA3'>", akmEsc(.('Select the table, copy it and paste it into Word; the lines and footnotes keep the journal (APA) style.')), "</p></div>")
    }
)
