
# Shared implementation of the three test selection analyses:
#   bagimsizgrup  (Comparison: independent groups)
#   bagimliolcum  (Comparison: dependent groups / repeated measurements)
#   iliski        (Relationship / correlation)
# Each class sets `.aim` and `.design` and inherits these private methods.

akmSecimPrivate <- function() list(

    # several outcomes (independent groups) or several pairs (relationship) are analysed
    # one after the other: .R is the results group being filled, .dep / .v1 / .v2 the
    # variables of that analysis
    .R = NULL,
    .dep = NULL,
    .v1 = NULL,
    .v2 = NULL,

    .hide = function(name) {
        el <- tryCatch(private$.R[[name]], error = function(e) NULL)
        if (!is.null(el))
            el$setVisible(FALSE)
    },

    .opt = function(name, default) {
        v <- self$options[[name]]
        if (is.null(v)) default else v
    },

    # category chosen for the % differences, if it is one of the outcome levels
    .eventLevel = function(lv) {
        ev <- private$.opt("depLevel", NULL)
        if (length(ev) == 1 && !is.na(ev) && ev %in% lv) ev else NULL
    },

    # level order of the categories pooled over repeated measurements
    .pooledLevels = function(raw) {
        pooled <- unlist(lapply(raw, as.character))
        facs <- Filter(is.factor, raw)
        base <- unique(c(if (length(facs) > 0) akmMergeOrder(facs), sort(unique(pooled))))
        base <- base[base %in% pooled]
        levels(akmReorder(factor(pooled, levels = base), private$.opt("depOrder", "data")))
    },

    # numeric scores in a relationship analysis: 0/1 for two categories; for an
    # ordinal factor the values of numeric labels (0-10 scales) unless the level
    # order was reversed, then the level codes
    .relNum = function(x, type) {
        if (type == "binary")
            return(as.integer(as.factor(x)) - 1)
        if (is.factor(x)) {
            labs <- suppressWarnings(as.numeric(levels(x)))
            if (!anyNA(labs) && is.unsorted(labs))
                return(as.numeric(x))
        }
        private$.toNum(x)
    },

    # ------------------------------------------------------------------
    .multi = function() private$.aim == "relate" || (private$.aim == "compare" && private$.design == "independent"),

    # variable pairs of a relationship analysis: every variable of the first list with
    # every variable of the second, or all pairs of the first list when the second is empty
    .pairs = function() {
        o <- self$options
        v1 <- unique(o$var1)
        v2 <- unique(o$var2)
        if (length(v2) == 0)
            return(if (length(v1) < 2) list() else utils::combn(v1, 2, simplify = FALSE))
        out <- list()
        for (a in v1)
            for (b in v2)
                if (a != b)
                    out[[length(out) + 1]] <- c(a, b)
        out
    },

    .pairKey = function(p) paste(p[1], p[2], sep = " – "),

    .init = function() {
        self$results$instructions$setContent(private$.instructions())
        ready <- private$.isReady()
        if (!private$.multi()) {
            private$.R <- self$results
            if (!ready)
                for (nm in c("decision", "checks", "groupChecks", "test", "report", "plot", "qq"))
                    private$.hide(nm)
            return()
        }
        if (private$.aim == "relate") {
            arr <- self$results$pairs
            arr$clear()
            for (p in private$.pairs()) {
                arr$addItem(key = private$.pairKey(p))
                arr$get(key = private$.pairKey(p))$setTitle(private$.pairKey(p))
            }
        }
        if (!ready) {
            self$results$summary$setVisible(FALSE)
            (if (private$.aim == "relate") self$results$pairs else self$results$deps)$setVisible(FALSE)
        }
    },

    .instructions = function() {
        items <- switch(private$.aim,
            relate = c(.('Variables: two or more variables; every pair is analysed. With (optional): each variable of Variables is paired with each of these instead.'),
                        .('The correlation coefficient is chosen from the types of the two variables (continuous, ordinal, dichotomous, nominal) and their distribution.')),
            compare = c(
                if (private$.outcome == "numeric") .('This panel is for numeric (continuous) outcomes; use the Comparison of Categorical Outcome panels for nominal or ordinal outcomes.')
                else .('This panel is for categorical outcomes (nominal or ordinal); use the Comparison of Numerical Outcome panels for continuous outcomes.'),
                if (private$.design == "independent")
                    c(.('Outcome variables: one or more variables to be compared; each is analysed separately, and a summary table lists all of them.'),
                      .('Grouping variable: the groups of different cases (e.g. drug / placebo).'))
                else
                    .('Repeated measurements: two or more columns measured on the same cases, one column per time point (wide format).')))
        paste0("<div style='line-height:1.5'><ul>",
               paste0("<li>", akmEsc(items), "</li>", collapse = ""), "</ul><p>",
               akmEsc(.('The measurement level is read from jamovi (continuous, ordinal, nominal). Check the variable types in the data view.')),
               "</p></div>")
    },

    .isReady = function() {
        o <- self$options
        switch(private$.aim,
            relate = length(private$.pairs()) > 0,
            compare = if (private$.design == "independent")
                length(o$deps) > 0 && !is.null(o$group)
            else
                length(o$measures) >= 2)
    },

    # ------------------------------------------------------------------
    .run = function() {
        o <- self$options
        ready <- private$.isReady()
        self$results$instructions$setVisible(!ready)
        if (!ready)
            return()
        if (!private$.multi()) {
            private$.R <- self$results
            private$.runOne()
            return()
        }
        out <- list()
        if (private$.aim == "relate") {
            arr <- self$results$pairs
            for (p in private$.pairs()) {
                key <- private$.pairKey(p)
                private$.v1 <- p[1]
                private$.v2 <- p[2]
                private$.R <- arr$get(key = key)
                out[[key]] <- private$.runSafe()
            }
        } else {
            arr <- self$results$deps
            for (dep in o$deps) {
                private$.dep <- dep
                private$.R <- arr$get(key = dep)
                out[[dep]] <- private$.runSafe()
            }
        }
        private$.fillSummary(out)
    },

    # one outcome / pair; a problem with it is shown in its own group, the others go on
    .runSafe = function() {
        tryCatch(private$.runOne(), error = function(e) {
            private$.R$setError(conditionMessage(e))
            list(error = conditionMessage(e))
        })
    },

    # summary of all outcomes or pairs: test, p (and q when there are several) and effect size
    .fillSummary = function(out) {
        tb <- self$results$summary
        rel <- private$.aim == "relate"
        ps <- vapply(out, function(x) {
            r <- if (is.null(x$res)) NULL else x$res$rows[[1]]
            if (is.null(r) || is.null(r$p) || is.na(r$p)) NA_real_ else r$p
        }, 0)
        q <- if (sum(!is.na(ps)) > 1) stats::p.adjust(ps, "BH") else rep(NA_real_, length(ps))
        for (j in seq_along(out)) {
            x <- out[[j]]
            key <- names(out)[j]
            r <- if (is.null(x$res)) NULL else x$res$rows[[1]]
            vals <- list(var = key, n = if (is.null(x$ctx$nTotal)) "" else x$ctx$nTotal,
                         test = if (!is.null(x$error)) x$error else if (is.null(x$dec)) "" else akmTestName(self, x$dec$code),
                         stat = if (is.null(r)) "" else private$.statOnly(r),
                         p = if (is.na(ps[j])) "" else ps[j],
                         q = if (is.na(q[j])) "" else q[j],
                         es = if (is.null(r) || is.null(r$esName) || is.null(r$es) || is.na(r$es)) "" else paste0(r$esName, " = ", akmFmt(r$es, 2)))
            akmAddRow(tb, rowKey = key, values = vals)
        }
        tb$getColumn("q")$setVisible(length(out) > 1)
        tb$getColumn("var")$setTitle(if (rel) .('Variables') else .('Outcome'))
        if (length(out) > 1)
            tb$setNote("q", jmvcore::format(.('q: p corrected for testing {n} {what} (Benjamini-Hochberg false discovery rate).'),
                                            n = length(out), what = if (rel) .('pairs') else .('outcomes')))
        tb$setNote("detail", .('The details of each analysis (checks, decision, post-hoc tests, plot and report) follow below.'))
    },

    .statOnly = function(r) {
        if (is.null(r$stat) || is.na(r$stat) || is.null(r$statName) || !nzchar(r$statName))
            return("")
        paste0(r$statName, if (!is.null(r$df) && nzchar(r$df)) paste0("(", r$df, ")") else "", " = ",
               akmFmt(r$stat, if (identical(r$statName, "S")) 0 else 2))
    },

    .runOne = function() {
        o <- self$options
        ctx <- if (private$.aim == "relate") {
            private$.prepRelate()
        } else if (private$.design == "independent") {
            private$.prepIndependent()
        } else {
            private$.prepPaired()
        }

        dec <- akmDecide(self, ctx$facts)
        private$.R$decision$setContent(akmDecisionHtml(self, dec))
        private$.fillChecks(dec)

        res <- NULL
        if (o$runTest && dec$code != "none") {
            res <- private$.runTest(dec$code, ctx)
            private$.fillTest(dec$code, res)
            res$estRows <- private$.fillEstimates(dec$code, ctx, res)
            if (private$.aim == "compare" && identical(private$.outcome, "numeric") &&
                private$.design == "independent" && ctx$level == "continuous")
                # the report uses only the sensitivity tests that could be computed
                res$extraRows <- Filter(function(x) !is.na(x$p), private$.fillExtra(dec$code, ctx))
        } else {
            private$.R$test$setVisible(FALSE)
            private$.hide("estimates")
        }

        if (o$showReport)
            private$.R$report$setContent(private$.report(dec, ctx, res))

        if (o$showPlot)
            private$.R$plot$setState(private$.plotState(dec, ctx, res))
        showNorm <- private$.opt("showNormality", FALSE)
        if (showNorm && !is.null(ctx$qq)) {
            private$.fillNormality(ctx$qq)
            k <- length(unique(ctx$qq$g))
            ncol <- min(3, k)
            w <- 180 * ncol + 60
            h <- 200 * ceiling(k / ncol) + 40
            private$.R$hist$setSize(w, h)
            private$.R$hist$setState(ctx$qq[, c("y", "g")])
            private$.R$qq$setSize(w, h)
            private$.R$qq$setState(ctx$qq[, c("y", "g")])
        } else if (showNorm) {
            for (nm in c("normality", "hist", "qq"))
                private$.hide(nm)
        }
        if (private$.opt("showExtremes", FALSE)) {
            if (is.null(ctx$qq)) private$.R$outliers$setVisible(FALSE) else private$.fillOutliers(ctx$qq)
        }
        list(dec = dec, res = res, ctx = ctx)
    },

    # ------------------------------------------------------------------
    # Data preparation
    # ------------------------------------------------------------------
    .levelOf = function(x) {
        out <- private$.outcome
        if (identical(out, "numeric")) {
            if (is.numeric(x))
                return("continuous")
            if (is.ordered(x))
                return("ordinal")
            jmvcore::reject(.('This panel is for numeric outcomes. Use the Comparison of Categorical Outcome panels for nominal variables.'))
        }
        if (identical(out, "categorical")) {
            if (is.ordered(x) && private$.opt("ordinalTest", "rank") == "rank")
                return("ordinal")
            return("nominal")
        }
        if (is.numeric(x))
            return("continuous")
        if (is.ordered(x))
            return("ordinal")
        "nominal"
    },

    .typeOf = function(x) {
        lv <- if (is.numeric(x)) "continuous" else if (is.ordered(x)) "ordinal" else "nominal"
        if (length(unique(stats::na.omit(x))) == 2)
            lv <- "binary"
        lv
    },

    .toNum = function(x) {
        if (is.numeric(x))
            return(x)
        v <- suppressWarnings(as.numeric(as.character(x)))
        if (all(is.na(v) == is.na(x)))
            return(v)
        as.numeric(x)
    },

    # original row numbers of the data set (jamovi passes them as row names)
    .rowIds = function() {
        rn <- suppressWarnings(as.integer(rownames(self$data)))
        if (length(rn) == 0 || any(is.na(rn))) seq_len(nrow(self$data)) else rn
    },

    .groupRow = function(y, label, level) {
        q <- akmQuartiles(y)
        cont <- level == "continuous"
        om <- private$.opt("outlierMethod", "iqr")
        sw <- if (cont) akmShapiro(y) else c(W = NA, p = NA)
        ext <- if (cont && om != "none") sum(akmExtremeFlags(y, om)) else NA
        list(group = label, n = length(y), mean = mean(y), sd = stats::sd(y),
             median = q[2], q1 = q[1], q3 = q[3],
             swp = unname(sw["p"]), extremes = ext, dec = akmDataDecimals(y),
             derived = isTRUE(attr(akmDataDecimals(y), "derived")))
    },

    .numericFacts = function(rows, level, nForLarge) {
        largeN <- private$.opt("largeN", 30)
        swAlpha <- private$.opt("swAlpha", 0.05)
        om <- private$.opt("outlierMethod", "iqr")
        f <- list(level = level, largeN = largeN, extremes = NA)
        if (level != "continuous")
            return(f)
        ps <- sapply(rows, function(r) r$swp)
        labs <- sapply(rows, function(r) r$group)
        if (any(is.na(ps)) && max(nForLarge) > 5000) {
            f$normal <- FALSE
            f$normalTxt <- .('Not computed (Shapiro-Wilk is limited to n ≤ 5000; the large-sample rule applies)')
        } else if (any(is.na(ps))) {
            f$normal <- FALSE
            f$normalTxt <- .('No (Shapiro-Wilk could not be computed: n < 3 or no variation)')
        } else {
            f$normal <- all(ps > swAlpha)
            i <- which.min(ps)
            f$normalTxt <- jmvcore::format(
                if (f$normal) .('Yes (lowest {p})') else .('No (lowest {p}, {g})'),
                p = akmFmtP(ps[i]), g = labs[i])
        }
        f$large <- min(nForLarge) >= largeN
        # a group (or the paired differences) without variation: t-tests and ANOVA
        # cannot be computed, the rank-based test can (audit 17.12.2026)
        f$zeroVar <- any(vapply(rows, function(r) isTRUE(r$n >= 2 && r$sd == 0), logical(1)))
        f$largeTxt <- jmvcore::format(
            if (f$large) .('Yes (smallest n = {n})') else .('No (smallest n = {n})'),
            n = min(nForLarge))
        if (om != "none") {
            ne <- sum(sapply(rows, function(r) r$extremes), na.rm = TRUE)
            f$extremes <- ne > 0
            f$extremesTxt <- if (ne > 0) jmvcore::format(.('No (n = {n})'), n = ne) else .('Yes')
        }
        f
    },

    .fillGroupTable = function(rows) {
        tab <- private$.R$groupChecks
        # summaries with one more decimal place than the data
        d <- max(vapply(rows, function(r) r$dec, numeric(1))) + 1
        derived <- any(vapply(rows, function(r) isTRUE(r$derived), TRUE))
        for (i in seq_along(rows)) {
            r <- rows[[i]]
            r$dec <- NULL
            r$derived <- NULL
            for (nm in c("mean", "sd", "median", "q1", "q3"))
                r[[nm]] <- akmFmt(r[[nm]], d)
            tab$addRow(rowKey = i, values = r)
        }
        m <- if (identical(private$.opt("outlierMethod", "iqr"), "none")) NULL else
            .('Extreme values: beyond 3×IQR from the box edges.')
        if (!is.null(m))
            tab$setNote("ext", m)
        tab$setNote("pct", .('Percentiles and quartiles: linear interpolation (as in jamovi and R).'))
        tab$setNote("dec", .('Continuous summaries are given with one more decimal place than the data.'))
        if (derived)
            tab$setNote("derived", .('For calculated values without a recorded precision (e.g. ratios, hours from minutes), two significant digits of the typical value are taken as the data precision.'))
    },

    .prepIndependent = function() {
        o <- self$options
        dat <- data.frame(y = self$data[[private$.dep]], g = self$data[[o$group]])
        rowid <- private$.rowIds()[stats::complete.cases(dat)]
        dat <- dat[stats::complete.cases(dat), ]
        dat$row <- rowid
        dat$g <- akmReorder(droplevels(as.factor(dat$g)), private$.opt("groupOrder", "data"))
        level <- private$.levelOf(dat$y)
        # a group with a single case has no spread: numeric tests (Welch, robust,
        # post-hoc) cannot use it, so it is left out and named in a note
        tiny <- if (level == "nominal") character() else names(which(table(dat$g) < 2))
        if (length(tiny) > 0) {
            dat <- dat[!(dat$g %in% tiny), ]
            dat$g <- droplevels(dat$g)
        }
        k <- nlevels(dat$g)
        if (k < 2)
            jmvcore::reject(.('The grouping variable must have at least two groups with data.'))

        if (level == "nominal") {
            dat$y <- akmReorder(droplevels(as.factor(dat$y)), private$.opt("depOrder", "data"))
            if (nlevels(dat$y) < 2)
                jmvcore::reject(.('The outcome variable must have at least two categories.'))
            tab <- table(dat$g, dat$y)
            ex <- suppressWarnings(stats::chisq.test(tab, correct = FALSE)$expected)
            is2 <- all(dim(tab) == 2)
            low <- if (is2) any(ex < 5) else (mean(ex < 5) > 0.2 || any(ex < 1))
            expTxt <- if (is2) {
                jmvcore::format(if (low) .('Yes (smallest expected count {e})') else .('No (smallest expected count {e})'),
                                e = akmFmt(min(ex), 1))
            } else {
                jmvcore::format(.('{n}/{m} cells below 5 ({pct}); smallest {e}'),
                                n = sum(ex < 5), m = length(ex),
                                pct = akmFmtPct(mean(ex < 5), .('{}%'), 0), e = akmFmt(min(ex), 1))
            }
            facts <- list(aim = "compare", design = "independent", level = level, k = k,
                          is2x2 = is2, lowExpected = low, expTxt = expTxt)
            private$.R$groupChecks$setVisible(FALSE)
            private$.fillCrosstab(tab, o$group, private$.dep)
            return(list(facts = facts, dat = dat, nTotal = nrow(dat), tab = tab, level = level,
                        event = private$.eventLevel(levels(dat$y))))
        }

        yf <- NULL
        if (identical(private$.outcome, "categorical")) {
            yf <- akmReorder(droplevels(as.factor(dat$y)), private$.opt("depOrder", "data"))
            private$.fillCrosstab(table(dat$g, yf), o$group, private$.dep)
        }
        dat$y <- private$.toNum(dat$y)
        groups <- split(dat$y, dat$g)
        rows <- lapply(names(groups), function(nm) private$.groupRow(groups[[nm]], nm, level))
        private$.fillGroupTable(rows)
        if (length(tiny) > 0)
            private$.R$groupChecks$setNote("tiny", jmvcore::format(
                .('Left out of the comparison (fewer than two cases): {groups}.'), groups = paste(tiny, collapse = ", ")))

        facts <- private$.numericFacts(rows, level, sapply(groups, length))
        facts <- c(facts, list(aim = "compare", design = "independent", k = k,
                               twoGroupTest = private$.opt("twoGroupTest", "welch"),
                               multiNonpar = private$.opt("multiNonpar", "kw")))
        if (level == "continuous" && k == 2) {
            lev <- akmLevene(dat$y, dat$g)
            pL <- unname(lev["p"])
            facts$equalVar <- if (is.na(pL)) NA else pL > 0.05
            facts$equalVarTxt <- if (is.na(pL)) .('Not computable (no variation)') else
                jmvcore::format(if (facts$equalVar) .('Yes ({p})') else .('No ({p})'), p = akmFmtP(pL))
        }
        list(facts = facts, dat = dat, nTotal = nrow(dat), level = level, rows = rows, yf = yf,
             event = if (is.null(yf)) NULL else private$.eventLevel(levels(yf)),
             qq = if (level == "continuous") data.frame(y = dat$y, g = dat$g, row = dat$row) else NULL)
    },

    .prepPaired = function() {
        o <- self$options
        vars <- o$measures
        raw <- as.data.frame(lapply(vars, function(v) self$data[[v]]))
        names(raw) <- vars
        rowid <- private$.rowIds()[stats::complete.cases(raw)]
        raw <- raw[stats::complete.cases(raw), , drop = FALSE]
        if (nrow(raw) < 3)
            jmvcore::reject(.('At least three complete cases are needed.'))
        k <- length(vars)
        level <- private$.levelOf(raw[[1]])

        if (level == "nominal") {
            levs <- private$.pooledLevels(raw)
            F <- as.data.frame(lapply(raw, function(x) factor(as.character(x), levels = levs)))
            names(F) <- vars
            facts <- list(aim = "compare", design = "paired", level = level, k = k,
                          binary = length(levs) == 2)
            private$.R$groupChecks$setVisible(FALSE)
            if (k == 2)
                private$.fillCrosstab(table(F[[1]], F[[2]]), vars[1], vars[2])
            return(list(facts = facts, F = F, level = level, vars = vars))
        }

        Ford <- NULL
        if (identical(private$.outcome, "categorical")) {
            levs <- private$.pooledLevels(raw)
            Ford <- as.data.frame(lapply(raw, function(x) factor(as.character(x), levels = levs)))
            names(Ford) <- vars
            if (k == 2)
                private$.fillCrosstab(table(Ford[[1]], Ford[[2]]), vars[1], vars[2])
        }
        # ordinal: every measurement scored on the same, merged category order
        ordLev <- NULL
        Y <- if (level == "ordinal" && all(vapply(raw, is.factor, logical(1)))) {
                 ordLev <- akmMergeOrder(raw)
                 sapply(raw, function(x) match(as.character(x), ordLev))
             } else sapply(raw, private$.toNum)
        if (!is.matrix(Y))
            Y <- matrix(Y, ncol = k)
        colnames(Y) <- vars
        rows <- lapply(vars, function(v) private$.groupRow(Y[, v], v, level))
        if (k == 2) {
            d <- Y[, 1] - Y[, 2]
            rows[[3]] <- private$.groupRow(d, jmvcore::format(.('Difference ({a} − {b})'), a = vars[1], b = vars[2]), level)
            private$.fillGroupTable(rows)
            facts <- private$.numericFacts(rows[3], level, nrow(Y))
            qq <- if (level == "continuous") data.frame(y = d, g = rows[[3]]$group, row = rowid) else NULL
        } else {
            private$.fillGroupTable(rows)
            facts <- private$.numericFacts(rows, level, nrow(Y))
            if (level == "continuous" && !isTRUE(facts$zeroVar))
                facts$zeroVar <- any(vapply(akmPairs(vars), function(ij)
                    isTRUE(stats::sd(Y[, ij[1]] - Y[, ij[2]]) == 0), logical(1)))
            qq <- if (level == "continuous")
                data.frame(y = c(Y), g = factor(rep(vars, each = nrow(Y)), levels = vars),
                           row = rep(rowid, k)) else NULL
        }
        if (nrow(Y) < nrow(as.data.frame(lapply(vars, function(v) self$data[[v]]))))
            private$.R$groupChecks$setNote("cc", .('Only cases with all measurements are included.'))
        facts <- c(facts, list(aim = "compare", design = "paired", k = k))
        if (level == "ordinal")
            facts$nCat <- akmNCat(raw)      # defined levels of the scale, not only those observed
        list(facts = facts, Y = Y, level = level, rows = rows, qq = qq, vars = vars, F = Ford)
    },

    .prepRelate = function() {
        o <- self$options
        swAlpha <- private$.opt("swAlpha", 0.05)
        dat <- data.frame(a = self$data[[private$.v1]], b = self$data[[private$.v2]])
        rowid <- private$.rowIds()[stats::complete.cases(dat)]
        dat <- dat[stats::complete.cases(dat), ]
        if (nrow(dat) < 4)
            jmvcore::reject(.('At least four complete cases are needed.'))
        # categories without cases (a defined but unused label) would add an empty
        # row or column to the table and make the chi-square p NaN
        for (nm in c("a", "b"))
            if (is.factor(dat[[nm]]))
                dat[[nm]] <- droplevels(dat[[nm]])
        for (nm in c("a", "b"))
            if (length(unique(dat[[nm]])) < 2)
                jmvcore::reject(jmvcore::format(.('{v} has only one value in the complete cases: no relationship can be computed.'),
                                                v = if (nm == "a") private$.v1 else private$.v2))
        # optional reversal of the category order (changes the sign of the coefficient)
        revd <- c(a = isTRUE(private$.opt("rev1", FALSE)) && is.factor(dat$a),
                  b = isTRUE(private$.opt("rev2", FALSE)) && is.factor(dat$b))
        for (nm in names(revd)[revd])
            dat[[nm]] <- factor(as.character(dat[[nm]]), levels = rev(levels(dat[[nm]])),
                                ordered = is.ordered(dat[[nm]]))
        t1 <- private$.typeOf(dat$a)
        t2 <- private$.typeOf(dat$b)
        facts <- list(aim = "relate", type1 = t1, type2 = t2,
                      ties = anyDuplicated(dat$a) > 0 || anyDuplicated(dat$b) > 0)
        rows <- list()
        if (t1 == "continuous") {
            rows[[1]] <- private$.groupRow(dat$a, private$.v1, "continuous")
            facts$normal1 <- isTRUE(rows[[1]]$swp > swAlpha)
        }
        if (t2 == "continuous") {
            rows[[length(rows) + 1]] <- private$.groupRow(dat$b, private$.v2, "continuous")
            facts$normal2 <- isTRUE(rows[[length(rows)]]$swp > swAlpha)
        }
        if (length(rows) > 0) private$.fillGroupTable(rows) else private$.R$groupChecks$setVisible(FALSE)
        if (!(t1 %in% c("continuous", "ordinal")) && !(t2 %in% c("continuous", "ordinal")))
            private$.fillCrosstab(table(dat$a, dat$b), private$.v1, private$.v2)
        qq <- NULL
        if (length(rows) > 0) {
            cont <- c(if (t1 == "continuous") private$.v1, if (t2 == "continuous") private$.v2)
            qq <- do.call(rbind, lapply(cont, function(v)
                data.frame(y = if (v == private$.v1) dat$a else dat$b, g = v, row = rowid)))
        }
        list(facts = facts, dat = dat, nTotal = nrow(dat), t1 = t1, t2 = t2, qq = qq, revd = revd)
    },

    .fillNormality = function(qq) {
        tab <- private$.R$normality
        lv <- if (is.factor(qq$g)) levels(droplevels(qq$g)) else unique(qq$g)
        for (gl in lv) {
            v <- qq$y[qq$g == gl]
            tests <- list(
                list("Shapiro-Wilk", c(NA, akmShapiro(v)["p"])),
                list(.('Kolmogorov-Smirnov, Lilliefors (D)'), akmLillie(v)),
                list("Anderson-Darling (A²)", akmAD(v)),
                list("D'Agostino-Pearson (K²)", akmDagostino(v)))
            for (i in seq_along(tests)) {
                r <- tests[[i]][[2]]
                tab$addRow(rowKey = paste(gl, i), values = list(group = as.character(gl), test = tests[[i]][[1]],
                                                                stat = if (is.na(r[1])) "" else unname(r[1]), p = unname(r[2])))
            }
        }
        tab$setNote("p", .('p > 0.05: no evidence against normality. In large samples small deviations become significant, so also check the histogram and the Q-Q plot.'))
        tab$setNote("n", .('Minimum n: Shapiro-Wilk 3, Kolmogorov-Smirnov 5, Anderson-Darling 8, D’Agostino-Pearson 20.'))
    },

    .fillOutliers = function(qq) {
        tab <- private$.R$outliers
        lv <- if (is.factor(qq$g)) levels(droplevels(qq$g)) else unique(qq$g)
        found <- 0
        iqr0 <- FALSE
        for (gl in lv) {
            sel <- qq$g == gl
            ot <- akmOutlierTable(qq$y[sel], qq$row[sel])
            if (is.null(ot) || nrow(ot) == 0)
                next
            iqr0 <- iqr0 || anyNA(ot$dist)
            for (i in seq_len(nrow(ot))) {
                found <- found + 1
                tab$addRow(rowKey = found, values = list(
                    group = as.character(gl), row = ot$row[i], value = akmFmt(ot$value[i], akmDataDecimals(qq$y)),
                    side = if (ot$side[i] == "above") .('above') else .('below'),
                    tukey = switch(ot$tukey[i], extreme = .('Extreme (>3×IQR)'),
                                   outlier = .('Outlier (1.5–3×IQR)'), "—"),
                    dist = ot$dist[i]))
            }
        }
        if (found == 0)
            tab$addRow(rowKey = 1, values = list(group = .('None'), row = "", value = "", side = "",
                                                 tukey = .('No outliers or extreme values'), dist = ""))
        tab$setNote("def", .('Listed: values beyond 1.5×IQR (outlier) or 3×IQR (extreme) from the box edges (Tukey box plot). Distance: from the nearer box edge, in IQR units.'))
        if (iqr0)
            tab$setNote("iqr0", .('IQR = 0 (at least half of the values are equal): every value outside the box counts as extreme, and its distance cannot be given in IQR units.'))
    },

    .fillCrosstab = function(tab, rowVar, colVar) {
        ct <- private$.R$crosstab
        ct$setVisible(TRUE)
        ct$setTitle(jmvcore::format(.('Contingency table: {rv} × {cv}'), rv = rowVar, cv = colVar))
        cols <- colnames(tab)
        for (j in seq_along(cols))
            ct$addColumn(name = paste0("c", j), title = cols[j], type = "text", superTitle = colVar)
        ct$addColumn(name = "total", title = .('Total'), type = "text")
        rs <- rowSums(tab)
        cs <- colSums(tab)
        N <- sum(tab)
        mode <- private$.opt("pct", "row")
        den <- function(i, j) switch(mode, col = cs[j], total = N, rs[i])
        cell <- function(x, d) paste0(x, " (", akmFmtPct(if (d > 0) x / d else NA, .('{}%')), ")")
        for (i in seq_len(nrow(tab))) {
            vals <- list(row = rownames(tab)[i])
            for (j in seq_along(cols))
                vals[[paste0("c", j)]] <- cell(tab[i, j], den(i, j))
            vals$total <- if (mode == "row") as.character(rs[i]) else cell(rs[i], N)
            ct$addRow(rowKey = i, values = vals)
        }
        tot <- list(row = .('Total'))
        for (j in seq_along(cols))
            tot[[paste0("c", j)]] <- if (mode == "col") as.character(cs[j]) else cell(cs[j], N)
        tot$total <- as.character(N)
        ct$addRow(rowKey = "total", values = tot)
        ct$addFormat(rowKey = "total", col = 1, jmvcore::Cell.BEGIN_GROUP)
        ct$setNote("pct", switch(mode,
            col = .('Column percentages are shown in parentheses.'),
            total = .('Percentages of the total are shown in parentheses.'),
            .('Row percentages are shown in parentheses.')))
    },

    .fillChecks = function(dec) {
        tab <- private$.R$checks
        s <- dec$steps
        for (i in seq_len(nrow(s))) {
            tab$addRow(rowKey = i, values = list(step = s$question[i], finding = s$answer[i],
                                                 result = s$decision[i]))
            if (s$kind[i] == "cond")
                tab$addFormat(rowKey = i, col = 1, jmvcore::Cell.INDENTED)
        }
    },

    # ------------------------------------------------------------------
    # Running the selected test
    # ------------------------------------------------------------------
    .runTest = function(code, ctx) {
        adj <- private$.opt("padjust", "holm")
        r <- list(rows = list(), post = NULL, postTitle = NULL)
        row <- function(stat, statName, df, p, esName = "", es = NA, test = akmTestName(self, code))
            list(test = test, statName = statName, stat = stat, df = df, p = p, esName = esName, es = es)

        if (code %in% c("ttest_student", "ttest_welch", "mwu", "anova_welch", "robust", "kw")) {
            y <- ctx$dat$y
            g <- ctx$dat$g
            n <- tapply(y, g, length)
            if (code %in% c("ttest_student", "ttest_welch")) {
                tt <- stats::t.test(y ~ g, var.equal = code == "ttest_student")
                v <- tapply(y, g, stats::var)
                sp <- sqrt(((n[1] - 1) * v[1] + (n[2] - 1) * v[2]) / (sum(n) - 2))
                d <- unname(diff(rev(tapply(y, g, mean))) / sp)
                r$rows[[1]] <- row(unname(tt$statistic), "t", akmFmt(tt$parameter, if (code == "ttest_welch") 2 else 0),
                                   tt$p.value, "Cohen's d", d)
                r$ci <- tt$conf.int
                r$diff <- unname(tt$estimate[1] - tt$estimate[2])
                r$diffLabel <- .('Mean difference')
            } else if (code == "mwu") {
                w <- akmWilcox(y ~ g)
                U <- unname(w$statistic)
                r$rows[[1]] <- row(U, "U", "", w$p.value, .('Rank-biserial r'), 2 * U / prod(n) - 1)
                lv <- levels(droplevels(g))
                r$diff <- akmHL(y[g == lv[1]], y[g == lv[2]])
                r$ci <- w$conf.int
                r$diffLabel <- .('Hodges-Lehmann difference')
            } else if (code == "anova_welch") {
                ow <- stats::oneway.test(y ~ g, var.equal = FALSE)
                a <- stats::anova(stats::lm(y ~ g))
                eta <- a[["Sum Sq"]][1] / sum(a[["Sum Sq"]])
                r$rows[[1]] <- row(unname(ow$statistic), "F",
                                   paste0(akmFmt(ow$parameter[1], 0), ", ", akmFmt(ow$parameter[2], 2)),
                                   ow$p.value, "η²", eta)
                r$post <- akmGamesHowell(y, g)
                r$postTitle <- .('Post-hoc comparisons: Games-Howell')
            } else if (code == "robust") {
                t1 <- akmT1way(y, g)
                r$rows[[1]] <- row(t1$F, "F", if (t1$noSpread) "" else paste0(akmFmt(t1$df1, 0), ", ", akmFmt(t1$df2, 2)), t1$p)
                r$noSpread <- t1$noSpread
                r$post <- akmYuenPairs(y, g, adjust = adj)
                r$postTitle <- .('Post-hoc comparisons: Yuen test on trimmed means')
            } else if (code == "kw") {
                kw <- stats::kruskal.test(y ~ g)
                N <- length(y)
                r$rows[[1]] <- row(unname(kw$statistic), "χ²", akmFmt(kw$parameter, 0), kw$p.value,
                                   "ε²", unname(kw$statistic) * (N + 1) / (N^2 - 1))
                r$post <- akmDunnKW(y, g, adj)
                r$postTitle <- .('Post-hoc comparisons: Dunn test (difference in mean ranks)')
            }
        } else if (code %in% c("ttest_paired", "wilcoxon", "sign", "rm_anova", "friedman")) {
            Y <- ctx$Y
            if (code == "sign") {
                st <- akmSignTest(Y[, 1], Y[, 2])
                r$rows[[1]] <- row(st$pos, "S", "", st$p)
                r$sign <- st
                r$signNote <- jmvcore::format(.('Sign test (exact binomial): {v1} higher than {v2} in {pos} pairs, lower in {neg}, equal in {ties} (left out of the test); S = number of pairs with {v1} higher. With fewer than 5 categories the size of a change cannot be ranked, so only its direction is tested.'),
                    v1 = colnames(Y)[1], v2 = colnames(Y)[2], pos = st$pos, neg = st$neg, ties = st$ties)
                if (st$n == 0)
                    r$signNote <- paste(r$signNote, .('No pair changed, so the test cannot be computed.'))
            } else if (code == "ttest_paired") {
                tt <- stats::t.test(Y[, 1], Y[, 2], paired = TRUE)
                d <- Y[, 1] - Y[, 2]
                r$rows[[1]] <- row(unname(tt$statistic), "t", akmFmt(tt$parameter, 0), tt$p.value,
                                   "Cohen's d", mean(d) / stats::sd(d))
                r$ci <- tt$conf.int
                r$diff <- mean(d)
                r$diffLabel <- .('Mean difference')
            } else if (code == "wilcoxon") {
                w <- akmWilcox(Y[, 1], Y[, 2], paired = TRUE)
                r$diff <- akmHL(Y[, 1] - Y[, 2])
                r$ci <- w$conf.int
                r$diffLabel <- .('Hodges-Lehmann difference')
                d <- Y[, 1] - Y[, 2]
                nz <- sum(d != 0)
                V <- unname(w$statistic)
                tot <- nz * (nz + 1) / 2
                r$rows[[1]] <- row(V, "W", "", w$p.value, .('Rank-biserial r'), (2 * V - tot) / tot)
            } else if (code == "rm_anova") {
                rm <- akmRmAnova(Y)
                ee <- if (rm$useGG) rm$eps else rm$epsHF
                r$rows[[1]] <- row(rm$F, "F", paste0(akmFmt(rm$df1 * ee, 2), ", ", akmFmt(rm$df2 * ee, 2)),
                                   if (rm$useGG) rm$pGG else rm$pHF, .('Partial η²'), rm$eta2p)
                r$rmNote <- jmvcore::format(.('{c} correction (Greenhouse-Geisser if ε < 0.75, otherwise Huynh-Feldt): Greenhouse-Geisser ε = {e}, Huynh-Feldt ε = {h}; Mauchly sphericity test {p}.'),
                                            c = if (rm$useGG) "Greenhouse-Geisser" else "Huynh-Feldt",
                                            e = akmFmt(rm$eps, 3), h = akmFmt(rm$epsHF, 3), p = akmFmtP(rm$mauchlyP))
                r$post <- akmPairedT(Y, adj)
                r$postTitle <- .('Post-hoc comparisons: paired t-tests')
            } else {
                fr <- stats::friedman.test(Y)
                r$rows[[1]] <- row(unname(fr$statistic), "χ²", akmFmt(fr$parameter, 0), fr$p.value,
                                   "Kendall's W", unname(fr$statistic) / (nrow(Y) * (ncol(Y) - 1)))
                if (private$.opt("friedmanPost", "dunn") == "dunn") {
                    r$post <- akmDunnFriedman(Y, adj)
                    r$postTitle <- .('Post-hoc comparisons: Dunn test (difference in mean ranks)')
                } else {
                    r$post <- akmPairedWilcoxon(Y, adj)
                    r$postTitle <- .('Post-hoc comparisons: pairwise Wilcoxon signed-rank tests')
                }
            }
        } else if (code %in% c("chisq", "fisher", "fisher_rxc")) {
            tab <- ctx$tab
            is2 <- all(dim(tab) == 2)
            ch <- suppressWarnings(stats::chisq.test(tab, correct = is2))   # 2×2: Yates correction (decision of 1 Nov 2026)
            if (is2 && code == "chisq") r$yatesNote <- TRUE
            esName <- if (is2) "Phi" else "Cramér's V"
            es <- if (is2) akmPhi(tab) else akmCramerV(tab)
            if (code == "chisq") {
                r$rows[[1]] <- row(unname(ch$statistic), "χ²", akmFmt(ch$parameter, 0), ch$p.value, esName, es)
            } else if (code == "fisher") {
                fi <- stats::fisher.test(tab)
                # sample odds ratio, oriented as the % difference: odds of the event level in
                # the first group / in the second group; 0.5 added to every cell when a cell
                # is 0 (as in Risk Measures)
                eo <- if (!is.null(ctx$event) && ctx$event %in% colnames(tab)) ctx$event else colnames(tab)[2]
                t5 <- if (any(tab == 0)) tab + 0.5 else tab
                no <- setdiff(colnames(tab), eo)
                or <- (t5[1, eo] / t5[1, no]) / (t5[2, eo] / t5[2, no])
                r$zeroNote <- any(tab == 0)
                r$orNote <- jmvcore::format(.('Odds ratio: odds of ‘{lvl}’ in {g1} divided by the odds in {g2} (sample odds ratio).'),
                                            lvl = eo, g1 = rownames(tab)[1], g2 = rownames(tab)[2])
                r$rows[[1]] <- row(NA, "", "", fi$p.value, .('Odds ratio'), or)
            } else {
                fi <- tryCatch(stats::fisher.test(tab, workspace = 2e7),
                    error = function(e) {
                        set.seed(1)
                        stats::fisher.test(tab, simulate.p.value = TRUE, B = 1e5)
                    })
                r$rows[[1]] <- row(NA, "", "", fi$p.value, esName, es)
                r$rows[[2]] <- row(unname(ch$statistic), "χ²", akmFmt(ch$parameter, 0), ch$p.value,
                                   test = .('Pearson chi-square (for reference)'))
            }
            if (is2) {
                ei <- if (!is.null(ctx$event) && ctx$event %in% colnames(tab)) ctx$event else colnames(tab)[2]
                nd <- akmNewcombeDiff(tab[1, ei], sum(tab[1, ]), tab[2, ei], sum(tab[2, ]))
                r$diff <- nd[1]
                r$ci <- nd[2:3]
                r$diffLabel <- jmvcore::format(.('Difference in the proportion of ‘{lvl}’'), lvl = ei)
            }
            if (nrow(tab) >= 3) {
                r$post <- akmPairwiseChisq(ctx$dat$y, ctx$dat$g, adj)
                r$postTitle <- .('Post-hoc comparisons: pairwise chi-square tests between groups')
                r$postNote <- .('Pairwise tables: Fisher’s exact test when an expected count is small (the rule of the main test), otherwise χ² (with Yates continuity correction in 2 × 2 tables).')
            }
        } else if (code %in% c("mcnemar", "cochran")) {
            F <- ctx$F
            if (code == "mcnemar") {
                tab <- table(F[[1]], F[[2]])
                m <- akmBowker(tab)
                r$rows[[1]] <- if (all(dim(tab) == 2)) row(m$stat, "χ²", akmFmt(m$df, 0), m$p)
                               else row(m$stat, "χ²", akmFmt(m$df, 0), m$p, test = .('McNemar-Bowker test of symmetry'))
                if (all(dim(tab) == 2)) {
                    b <- tab[1, 2]; cc <- tab[2, 1]
                    if (b + cc > 0) {
                        bt <- stats::binom.test(b, b + cc)
                        r$rows[[2]] <- row(NA, "", "", bt$p.value, test = .('McNemar exact (binomial) test'))
                    }
                }
            } else {
                X <- sapply(F, function(x) as.integer(x == levels(x)[2]))
                cq <- akmCochranQ(X)
                r$rows[[1]] <- row(cq$Q, "Q", akmFmt(cq$df, 0), cq$p)
                r$post <- akmPairwiseMcNemar(X, adj)
                r$postTitle <- jmvcore::format(.('Post-hoc comparisons: pairwise McNemar tests (proportion of ‘{lvl}’)'),
                                               lvl = levels(F[[1]])[2])
            }
        } else {
            a <- ctx$dat$a
            b <- ctx$dat$b
            if (code %in% c("pearson", "pointbiserial", "spearman", "kendall")) {
                an <- private$.relNum(a, ctx$t1)
                bn <- private$.relNum(b, ctx$t2)
                meth <- switch(code, spearman = "spearman", kendall = "kendall", "pearson")
                # exact p for Spearman / Kendall when there are no ties (R's default rule)
                ct <- suppressWarnings(stats::cor.test(an, bn, method = meth))
                nm <- switch(code, spearman = "ρ", kendall = "τb", "r")
                r$rows[[1]] <- row(unname(ct$estimate), nm,
                                   if (code == "kendall") "" else akmFmt(length(an) - 2, 0), ct$p.value,
                                   if (code %in% c("pearson", "pointbiserial")) "r²" else "",
                                   if (code %in% c("pearson", "pointbiserial")) unname(ct$estimate)^2 else NA)
                r$est <- unname(ct$estimate)
                r$ci <- if (code %in% c("spearman", "kendall")) akmCorCI(r$est, length(an), code)
                        else as.numeric(ct$conf.int)
            } else {
                tab <- table(a, b)
                ch <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
                r$est <- if (code == "phi") akmPhi(tab) else akmCramerV(tab)
                if (code == "phi")
                    r$ci <- akmCorCI(r$est, sum(tab))
                # same test as the group comparison of the same table: exact (Fisher /
                # Fisher-Freeman-Halton) when expected counts are small, otherwise chi-square
                # with Yates in 2 x 2
                exact <- akmNeedsExact(tab)
                pv <- if (exact) akmTablePExact(tab)
                      else if (all(dim(tab) == 2)) suppressWarnings(stats::chisq.test(tab, correct = TRUE))$p.value
                      else ch$p.value
                r$yatesNote <- all(dim(tab) == 2) && !exact
                r$exactNote <- exact
                r$rows[[1]] <- row(r$est, if (code == "phi") "φ" else "V", "", pv)
                r$lowExp <- mean(ch$expected < 5) > 0.2
            }
        }
        r
    },

    .fillTest = function(code, r) {
        tab <- private$.R$test
        tab$setTitle(akmTestName(self, code))
        for (i in seq_along(r$rows))
            tab$addRow(rowKey = i, values = r$rows[[i]])
        if (!is.null(r$rmNote))
            tab$setNote("rm", r$rmNote)
        if (!is.null(r$signNote))
            tab$setNote("sign", r$signNote)
        if (isTRUE(r$exactNote))
            tab$setNote("exact", .('p from Fisher’s exact test (Fisher-Freeman-Halton for larger tables) because expected counts are small, as in the comparison of groups.'))
        if (isTRUE(r$yatesNote))
            tab$setNote("yates", .('2 × 2 table: χ² with Yates continuity correction.'))
        if (code == "mwu" || code == "wilcoxon")
            tab$setNote("es", .('Rank-biserial r: positive when the first group (or measurement) has higher values; 0.1 small, 0.3 medium, 0.5 large effect.'))
        if (code %in% c("ttest_student", "ttest_welch", "ttest_paired"))
            tab$setNote("es", .("Cohen's d: 0.2 small, 0.5 medium, 0.8 large effect."))
        if (code %in% c("anova_welch", "rm_anova"))
            tab$setNote("es", .('η² (partial η²): 0.01 small, 0.06 medium, 0.14 large effect.'))
        if (code == "kw")
            tab$setNote("es", .('ε²: 0.01 small, 0.08 medium, 0.26 large effect.'))
        if (code == "friedman")
            tab$setNote("es", .("Kendall's W: 0.1 small, 0.3 medium, 0.5 large effect."))
        if (code %in% c("chisq", "fisher_rxc", "phi", "cramer"))
            tab$setNote("es", .('Phi / Cramér V (Cohen 1988): with the smaller table dimension minus 1 = 1: 0.1 small, 0.3 medium, 0.5 large; = 2: 0.07, 0.21, 0.35; = 3: 0.06, 0.17, 0.29.'))
        if (code %in% c("pearson", "pointbiserial", "spearman", "kendall"))
            tab$setNote("es", .('Strength of the relationship (|coefficient|): < 0.3 weak, 0.3–0.7 moderate, > 0.7 strong.'))
        if (isTRUE(r$lowExp))
            tab$setNote("low", .('More than 20% of the expected counts are below 5; interpret with caution.'))
        if (isTRUE(r$noSpread))
            tab$setNote("spread", .('Robust test not computable: after 20% trimming a group has no spread (e.g. almost all values are equal).'))
        if (isTRUE(r$zeroNote))
            tab$setNote("zero", .('A cell contains zero: 0.5 was added to every cell to compute the ratios.'))
        if (!is.null(r$orNote))
            tab$setNote("or", r$orNote)

        if (!is.null(r$post)) {
            ph <- private$.R$posthoc
            ph$setVisible(TRUE)
            ph$setTitle(r$postTitle)
            fp <- private$.opt("friedmanPost", "dunn")
            if (code == "robust") ph$getColumn("diff")$setTitle(.('Trimmed mean difference'))
            if (code == "kw" || (code == "friedman" && fp == "dunn"))
                ph$getColumn("diff")$setTitle(.('Mean rank difference'))
            if (code == "friedman" && fp == "wilcoxon")
                ph$getColumn("diff")$setTitle(.('Median difference'))
            if (code == "cochran")
                ph$getColumn("diff")$setTitle(.('Difference in proportions'))
            if (all(is.na(r$post$diff)))
                ph$getColumn("diff")$setVisible(FALSE)
            for (i in seq_len(nrow(r$post))) {
                p <- r$post[i, ]
                ph$addRow(rowKey = i, values = list(g1 = p$g1, vs = "–", g2 = p$g2, diff = p$diff,
                                                    stat = p$stat, p = p$p, padj = p$padj))
            }
            adjName <- if (code == "anova_welch") "Tukey (Games-Howell)" else
                if (private$.opt("padjust", "holm") == "holm") "Holm" else "Bonferroni"
            ph$setNote("adj", jmvcore::format(.('Adjusted p: {m}.'), m = adjName))
            # Games-Howell p comes from the studentized range and is adjusted by
            # construction: an "unadjusted" column would repeat it (audit A10)
            if (code == "anova_welch") {
                ph$getColumn("p")$setVisible(FALSE)
                ph$setNote("gh", .('Games-Howell p values are adjusted for all pairwise comparisons by construction (studentized range distribution); there is no separate unadjusted p.'))
            }
            if (!is.null(r$postNote))
                ph$setNote("yates", r$postNote)
        }
    },

    # ------------------------------------------------------------------
    # Differences (or the correlation coefficient) with 95% CIs
    # ------------------------------------------------------------------
    .fillEstimates = function(code, ctx, r) {
        tb <- private$.R$estimates
        rows <- tryCatch(private$.estimateRows(code, ctx, r), error = function(e) list())
        if (length(rows) == 0) {
            tb$setVisible(FALSE)
            return(invisible(list()))
        }
        if (length(rows) > 60) {
            tb$setNote("cut", jmvcore::format(.('Only the first 60 of {n} comparisons are shown.'), n = length(rows)))
            rows <- rows[1:60]
        }
        for (i in seq_along(rows))
            tb$addRow(rowKey = i, values = rows[[i]])
        invisible(rows)
    },

    .estimateRows = function(code, ctx, r) {
        o <- self$options
        out <- list()
        add <- function(g1, g2, measure, v1, v2, est, lo, hi)
            out[[length(out) + 1]] <<- list(g1 = g1, vs = "–", g2 = g2, measure = measure,
                                            v1 = v1, v2 = v2, est = est, lower = lo, upper = hi)
        tb <- private$.R$estimates
        f3 <- function(x) akmFmt(x, 3)
        pc <- function(x) akmFmtPct(x, .('{}%'))

        if (private$.aim == "relate") {
            if (is.null(r$est))
                return(out)
            nm <- switch(code, pearson = "Pearson r", pointbiserial = .('Point-biserial r'),
                         spearman = "Spearman ρ", kendall = "Kendall τb", phi = "φ", cramer = "Cramér V", code)
            ci <- if (length(r$ci) == 2) r$ci else c(NA, NA)
            tb$setTitle(.('Correlation coefficient and 95% confidence interval'))
            tb$getColumn("v1")$setVisible(FALSE)
            tb$getColumn("v2")$setVisible(FALSE)
            tb$getColumn("est")$setTitle(.('Coefficient'))
            add(private$.v1, private$.v2, nm, "", "", f3(r$est), f3(ci[1]), f3(ci[2]))
            tb$setNote("ci", if (code == "cramer") .('No confidence interval is given for Cramér V.')
                             else if (code %in% c("spearman", "kendall")) .('95% CI: Fisher z transformation with the Bonett-Wright standard error.')
                             else .('95% CI: Fisher z transformation.'))
            return(out)
        }

        paired <- private$.design != "independent"
        tb$getColumn("v1")$setTitle(if (paired) .('Measurement 1') else .('Group 1'))
        tb$getColumn("v2")$setTitle(if (paired) .('Measurement 2') else .('Group 2'))

        if (identical(private$.outcome, "categorical")) {
            # differences in percentages (percentage points), Newcombe intervals
            if (!paired) {
                yf <- if (!is.null(ctx$yf)) ctx$yf else droplevels(as.factor(ctx$dat$y))
                tab <- table(droplevels(as.factor(ctx$dat$g)), yf)
                cats <- if (!is.null(ctx$event) && ctx$event %in% colnames(tab)) ctx$event
                        else if (ncol(tab) == 2) colnames(tab)[2] else colnames(tab)
                for (ij in akmPairs(rownames(tab))) {
                    i <- ij[1]; j <- ij[2]
                    n1 <- sum(tab[i, ]); n2 <- sum(tab[j, ])
                    for (cl in cats) {
                        nd <- akmNewcombeDiff(tab[i, cl], n1, tab[j, cl], n2)
                        add(rownames(tab)[i], rownames(tab)[j],
                            jmvcore::format(.('Difference in % of ‘{lvl}’'), lvl = cl),
                            pc(tab[i, cl] / n1), pc(tab[j, cl] / n2), pc(nd[1]), pc(nd[2]), pc(nd[3]))
                    }
                }
                tb$setNote("ci", .('Differences in percentage points (first minus second); 95% CI: Newcombe hybrid score method.'))
            } else {
                Fd <- ctx$F
                lv <- levels(Fd[[1]])
                cats <- if (length(lv) == 2) lv[2] else lv
                for (ij in akmPairs(names(Fd))) {
                    A0 <- Fd[[ij[1]]]; B0 <- Fd[[ij[2]]]
                    for (cl in cats) {
                        A <- A0 == cl; B <- B0 == cl
                        nd <- akmNewcombePaired(sum(A & B), sum(A & !B), sum(!A & B), sum(!A & !B))
                        add(names(Fd)[ij[1]], names(Fd)[ij[2]],
                            jmvcore::format(.('Difference in % of ‘{lvl}’'), lvl = cl),
                            pc(mean(A)), pc(mean(B)), pc(nd[1]), pc(nd[2]), pc(nd[3]))
                    }
                }
                tb$setNote("ci", .('Differences in percentage points (first minus second measurement); 95% CI: Newcombe method for paired proportions.'))
            }
            return(out)
        }

        # numeric outcome: mean, trimmed-mean or median differences
        if (!paired) {
            y <- ctx$dat$y
            g <- droplevels(as.factor(ctx$dat$g))
            lv <- levels(g)
            f <- function(x) akmFmt(x, akmDataDecimals(y) + 1)
            for (ij in akmPairs(lv)) {
                a <- y[g == lv[ij[1]]]; b <- y[g == lv[ij[2]]]
                g1 <- lv[ij[1]]; g2 <- lv[ij[2]]
                if (code %in% c("ttest_student", "ttest_welch", "anova_welch")) {
                    ci <- stats::t.test(a, b, var.equal = code == "ttest_student")$conf.int
                    add(g1, g2, .('Mean difference'), f(mean(a)), f(mean(b)), f(mean(a) - mean(b)), f(ci[1]), f(ci[2]))
                } else if (code == "robust") {
                    yp <- akmYuenPairs(c(a, b), factor(rep(c("a", "b"), c(length(a), length(b)))))
                    ta <- mean(a, trim = 0.2); tbm <- mean(b, trim = 0.2)
                    se <- akmYuenSE(a, b)
                    q <- stats::qt(0.975, yp$df[1])
                    add(g1, g2, .('Trimmed mean difference (20%)'), f(ta), f(tbm), f(ta - tbm),
                        f(ta - tbm - q * abs(se)), f(ta - tbm + q * abs(se)))
                } else {
                    w <- akmWilcox(a, b)
                    if (!is.null(w))
                        add(g1, g2, .('Hodges-Lehmann difference'), f(stats::median(a)), f(stats::median(b)),
                            f(akmHL(a, b)), f(w$conf.int[1]), f(w$conf.int[2]))
                    if (isTRUE(o$showMedDiff)) {
                        md <- akmMedianDiffBP(a, b)
                        add(g1, g2, .('Median difference'), f(stats::median(a)), f(stats::median(b)), f(md[1]), f(md[2]), f(md[3]))
                    }
                }
            }
        } else {
            Y <- ctx$Y
            f <- function(x) akmFmt(x, akmDataDecimals(c(Y)) + 1)
            for (ij in akmPairs(colnames(Y))) {
                a <- Y[, ij[1]]; b <- Y[, ij[2]]
                g1 <- colnames(Y)[ij[1]]; g2 <- colnames(Y)[ij[2]]
                if (code %in% c("ttest_paired", "rm_anova")) {
                    ci <- stats::t.test(a, b, paired = TRUE)$conf.int
                    add(g1, g2, .('Mean difference'), f(mean(a)), f(mean(b)), f(mean(a - b)), f(ci[1]), f(ci[2]))
                } else if (code == "sign") {
                    m <- akmMedianCI(a - b)
                    add(g1, g2, .('Median of the paired differences'), f(stats::median(a)), f(stats::median(b)),
                        f(m[1]), f(m[2]), f(m[3]))
                } else {
                    w <- akmWilcox(a, b, paired = TRUE)
                    if (!is.null(w))
                        add(g1, g2, .('Hodges-Lehmann difference'), f(stats::median(a)), f(stats::median(b)),
                            f(akmHL(a - b)), f(w$conf.int[1]), f(w$conf.int[2]))
                    if (isTRUE(o$showMedDiff)) {
                        m <- akmMedianCI(a - b)
                        add(g1, g2, .('Median of the paired differences'), f(stats::median(a)), f(stats::median(b)),
                            f(m[1]), f(m[2]), f(m[3]))
                    }
                }
            }
        }
        md <- isTRUE(o$showMedDiff)
        notes <- c(
            if (code %in% c("ttest_student", "ttest_welch", "anova_welch")) .('Mean difference: first group minus second group, 95% CI from the t-test (Welch’s unless Student’s t-test was chosen).'),
            if (code %in% c("ttest_paired", "rm_anova")) .('Mean difference: mean of the paired differences (first minus second measurement), 95% CI from the paired t-test.'),
            if (code == "mwu") .('Hodges-Lehmann difference: the median of all differences between a value of the first group and a value of the second group. It is the estimate that belongs to the Mann-Whitney test and the one usually reported with it; its 95% CI comes from the same test, so it normally excludes 0 when p < 0.05 (with tied values a limit can lie at 0).'),
            if (code == "kw") .('Hodges-Lehmann difference: the median of all differences between a value of the first group and a value of the second group, with the 95% CI of the Mann-Whitney test for that pair.'),
            if (code %in% c("mwu", "kw") && md) .('Median difference: first group median minus second group median, 95% CI by the Bonett-Price method; it is not tied to the test and can disagree with the p value near 0.05.'),
            if (code %in% c("wilcoxon", "friedman")) .('Hodges-Lehmann difference: the pseudo-median of the paired differences (the median of the averages of all pairs of differences); its 95% CI comes from the Wilcoxon signed-rank test (which leaves out zero differences), so for two measurements it normally excludes 0 when p < 0.05.'),
            if (code %in% c("wilcoxon", "friedman") && md) .('Median of the paired differences (not the difference of the medians): distribution-free 95% CI from the binomial distribution.'),
            if (code == "sign") .('Median of the paired differences (first minus second measurement, in scale steps): the estimate that belongs to the sign test, with its distribution-free 95% CI from the binomial distribution.'),
            if (code == "robust") .('Trimmed mean difference (20%): 95% CI of the Yuen test.'),
            .('Group 1 and Group 2 columns: means for a mean difference, otherwise medians (trimmed means for the robust test).'))
        for (i in seq_along(notes))
            tb$setNote(paste0("m", i), notes[i])
        if (length(out) > 2)
            tb$setNote("mult", .('Confidence intervals are not adjusted for multiple comparisons.'))
        out
    },

    # Welch and robust tests shown routinely next to the recommended test
    .fillExtra = function(code, ctx) {
        o <- self$options
        tb <- private$.R$extra
        y <- ctx$dat$y
        g <- droplevels(as.factor(ctx$dat$g))
        k <- nlevels(g)
        rows <- list()
        add <- function(test, statName, stat, df, p)
            rows[[length(rows) + 1]] <<- list(test = test, statName = statName, stat = stat, df = df, p = p)
        if (isTRUE(o$showWelch)) {
            if (k == 2 && code != "ttest_welch") {
                tt <- tryCatch(stats::t.test(y ~ g, var.equal = FALSE), error = function(e) NULL)
                if (is.null(tt)) {
                    add(.("Welch's t-test"), "t", NA, "", NA)
                    tb$setNote("welch0", .('Welch’s test not computable: the groups have no variation.'))
                } else
                    add(.("Welch's t-test"), "t", unname(tt$statistic), akmFmt(tt$parameter, 2), tt$p.value)
            } else if (k > 2 && code != "anova_welch") {
                ow <- tryCatch(stats::oneway.test(y ~ g, var.equal = FALSE), error = function(e) NULL)
                if (is.null(ow) || !is.finite(ow$statistic)) {
                    add(.("Welch's ANOVA"), "F", NA, "", NA)
                    tb$setNote("welch0", .('Welch’s ANOVA not computable: a group has no variation.'))
                } else
                    add(.("Welch's ANOVA"), "F", unname(ow$statistic),
                        paste0(akmFmt(ow$parameter[1], 0), ", ", akmFmt(ow$parameter[2], 2)), ow$p.value)
            }
        }
        if (isTRUE(o$showRobust) && code != "robust") {
            if (k == 2) {
                yp <- akmYuenPairs(y, g)
                noSpread <- is.na(yp$stat[1])
                add(.('Yuen test on trimmed means (20%)'), "t", yp$stat[1], if (noSpread) "" else akmFmt(yp$df[1], 2), yp$p[1])
            } else {
                t1 <- akmT1way(y, g)
                noSpread <- t1$noSpread
                add(.('Robust ANOVA (trimmed means, 20%)'), "F", t1$F,
                    if (noSpread) "" else paste0(akmFmt(t1$df1, 0), ", ", akmFmt(t1$df2, 2)), t1$p)
            }
            if (noSpread)
                tb$setNote("spread", .('Robust test not computable: after 20% trimming a group has no spread (e.g. almost all values are equal).'))
        }
        if (length(rows) == 0)
            return(invisible(list()))
        tb$setVisible(TRUE)
        for (i in seq_along(rows))
            tb$addRow(rowKey = i, values = rows[[i]])
        tb$setNote("info", .('Sensitivity analyses shown for comparison; the recommended test is given above. Welch’s test does not assume equal variances; the Yuen / robust test compares 20% trimmed means and is resistant to outliers.'))
        invisible(rows)
    },

    # ------------------------------------------------------------------
    # Reporting suggestion
    # ------------------------------------------------------------------
    .report = function(dec, ctx, r) {
        o <- self$options
        code <- dec$code
        f <- ctx$facts
        parts <- character()
        P <- function(...) parts <<- c(parts, paste0("<p>", ..., "</p>"))
        adjName <- if (private$.opt("padjust", "holm") == "holm") "Holm" else "Bonferroni"
        paired <- f$aim == "compare" && f$design != "independent"
        categorical <- identical(private$.outcome, "categorical")

        if (code == "none") {
            P(akmEsc(.('No suitable test could be selected automatically for this combination of variables.')))
            return(private$.wrapReport(parts))
        }

        # ---- methods
        m <- character()
        if (f$aim == "compare" && f$level == "continuous") {
            m <- c(m, if (identical(private$.opt("outlierMethod", "iqr"), "none"))
                .('Normality was assessed with the Shapiro-Wilk test, histograms and Q-Q plots.')
                else .('Normality was assessed with the Shapiro-Wilk test, histograms and Q-Q plots; extreme values were identified with the Tukey box plot criterion (beyond 3×IQR from the box edges).'))
            param <- (isTRUE(f$normal) || isTRUE(f$large)) && !isTRUE(f$extremes) && !isTRUE(f$zeroVar)
            checked <- isFALSE(f$extremes)
            if (param && isTRUE(f$normal)) {
                m <- c(m, if (checked) .('The data were normally distributed and there were no extreme values.')
                          else .('The data were normally distributed.'))
            } else if (param) {
                m <- c(m, jmvcore::format(if (checked) .('The sample size was large enough (n ≥ {n} in every group) to be robust to deviations from normality, and there were no extreme values.')
                                          else .('The sample size was large enough (n ≥ {n} in every group) to be robust to deviations from normality.'), n = f$largeN))
            } else if (isTRUE(f$zeroVar) && !isTRUE(f$extremes)) {
                m <- c(m, .('Because a group (or the paired differences) had no variation, a rank-based (non-parametric) test was used.'))
            } else if (isTRUE(f$extremes)) {
                m <- c(m, .('Because extreme values were present, a non-parametric (or robust) method was used.'))
            } else {
                m <- c(m, .('Because the sample was small and the data were not normally distributed, a non-parametric (or robust) method was used.'))
            }
        } else if (f$aim == "compare" && f$level == "ordinal") {
            m <- c(m, .('Because the outcome was ordinal, a rank-based (non-parametric) test was used.'))
        }
        m <- c(m, switch(code,
            ttest_student = .("Groups were compared with Student's t-test (Levene's test indicated equal variances)."),
            ttest_welch = .("Groups were compared with Welch's t-test, which does not assume equal variances."),
            mwu = .('Groups were compared with the Mann-Whitney U test.'),
            anova_welch = .("Regardless of the homogeneity of variances, Welch's correction and Games-Howell post-hoc analysis were applied."),
            robust = jmvcore::format(.('Groups were compared with robust ANOVA based on 20% trimmed means; pairwise comparisons were made with Yuen’s test ({adj} correction).'), adj = adjName),
            kw = jmvcore::format(.('Groups were compared with the Kruskal-Wallis test; pairwise comparisons were made with Dunn’s test ({adj} correction).'), adj = adjName),
            ttest_paired = .('Repeated measurements were compared with the paired samples t-test.'),
            wilcoxon = .('Repeated measurements were compared with the Wilcoxon signed-rank test.'),
            sign = .('Because the ordinal scale had fewer than 5 categories, the two measurements were compared with the sign test (exact binomial); pairs without change were left out of the test.'),
            rm_anova = jmvcore::format(.('Repeated measurements were compared with repeated measures ANOVA (Greenhouse-Geisser correction when ε < 0.75, Huynh-Feldt otherwise); pairwise comparisons were made with paired t-tests ({adj} correction).'), adj = adjName),
            friedman = jmvcore::format(.('Repeated measurements were compared with the Friedman test; pairwise comparisons were made with the {post} ({adj} correction).'),
                post = if (private$.opt("friedmanPost", "dunn") == "dunn") .('Dunn test') else .('Wilcoxon signed-rank test'), adj = adjName),
            chisq = if (isTRUE(f$is2x2)) .('Categorical variables were compared with the chi-square test with Yates continuity correction (2 × 2 table).')
                    else .('Categorical variables were compared with Pearson’s chi-square test.'),
            fisher = .('Categorical variables were compared with Fisher’s exact test because at least one cell had an expected count below 5.'),
            fisher_rxc = .('Categorical variables were compared with the Fisher-Freeman-Halton exact test because more than 20% of the cells had expected counts below 5 (or a cell below 1).'),
            mcnemar = .('Paired categorical measurements were compared with the McNemar test.'),
            cochran = jmvcore::format(.('Paired dichotomous measurements were compared with Cochran’s Q test; pairwise comparisons were made with McNemar tests ({adj} correction).'), adj = adjName),
            pearson = .('The relationship between the variables was assessed with Pearson correlation analysis.'),
            spearman = .('The relationship between the variables was assessed with Spearman correlation analysis.'),
            kendall = .('The relationship between the variables was assessed with Kendall’s tau-b correlation because the data contained ties.'),
            pointbiserial = .('The relationship between the variables was assessed with point-biserial correlation.'),
            phi = .('The association between the variables was assessed with the phi coefficient.'),
            cramer = .('The association between the variables was assessed with Cramér’s V.'),
            ""))
        if (!is.null(r)) {
            md <- isTRUE(private$.opt("showMedDiff", FALSE))
            ciTxt <- if (f$aim == "relate") {
                if (code == "cramer") NULL else .('The coefficient is given with its 95% confidence interval (Fisher z transformation).')
            } else if (categorical) {
                .('Differences in percentages are given with 95% confidence intervals (Newcombe method).')
            } else switch(code,
                ttest_student = , ttest_welch = , anova_welch = , ttest_paired = , rm_anova =
                    .('Mean differences are given with 95% confidence intervals.'),
                mwu = , kw = if (md) .('Differences between groups are given as Hodges-Lehmann estimates and as differences of medians (Bonett-Price) with 95% confidence intervals.')
                             else .('Differences between groups are given as Hodges-Lehmann estimates with 95% confidence intervals.'),
                sign = .('The change between the measurements is given as the median of the paired differences with its 95% confidence interval.'),
                wilcoxon = , friedman = if (md) .('Differences between measurements are given as Hodges-Lehmann estimates and as medians of the paired differences with 95% confidence intervals.')
                                        else .('Differences between measurements are given as Hodges-Lehmann estimates with 95% confidence intervals.'),
                robust = .('Differences of 20% trimmed means are given with 95% confidence intervals (Yuen).'),
                NULL)
            m <- c(m, ciTxt)
            if (length(r$rows) > 0 && nzchar(r$rows[[1]]$esName))
                m <- c(m, jmvcore::format(.('Effect size was expressed as {es}.'), es = r$rows[[1]]$esName))
            if (length(r$extraRows) > 0)
                m <- c(m, jmvcore::format(.('Sensitivity analyses: {tests}.'),
                    tests = paste(vapply(r$extraRows, function(x) x$test, ""), collapse = .(' and '))))
        }
        m <- c(m, .('A p value below 0.05 was considered statistically significant.'))
        P("<b>", akmEsc(.('Methods')), ":</b> ", akmEsc(paste(m, collapse = " ")))

        # ---- results
        if (!is.null(r) && length(r$rows) > 0) {
            main <- r$rows[[1]]
            sig <- isTRUE(main$p < 0.05)
            stat <- private$.statText(main)
            if (is.numeric(main$es) && length(main$es) == 1 && !is.na(main$es) && nzchar(main$esName))
                stat <- paste0(stat, ", ", main$esName, " = ", akmFmt(main$es, 2))
            res <- character()
            if (f$aim == "relate") {
                if (length(r$ci) == 2 && all(is.finite(r$ci)))
                    stat <- paste0(stat, jmvcore::format(.(', 95% CI {lo} to {hi}'), lo = akmFmt(r$ci[1], 2), hi = akmFmt(r$ci[2], 2)))
                dir <- if (isTRUE(r$est > 0)) .('positive') else .('negative')
                res <- if (sig)
                    jmvcore::format(.('A statistically significant {dir} relationship was found between {a} and {b} ({stats}).'),
                                    dir = dir, a = private$.v1, b = private$.v2, stats = stat)
                else
                    jmvcore::format(.('No statistically significant relationship was found between {a} and {b} ({stats}).'),
                                    a = private$.v1, b = private$.v2, stats = stat)
            } else if (is.na(main$p)) {
                res <- .('The main test could not be computed (see the note under the test table); interpret the post-hoc comparisons and the sensitivity analyses instead.')
            } else {
                what <- if (!paired) private$.dep else paste(ctx$vars, collapse = ", ")
                res <- if (paired) {
                    if (sig) jmvcore::format(.('There was a statistically significant difference in {v} between the measurements ({stats}).'), v = what, stats = stat)
                    else jmvcore::format(.('There was no statistically significant difference in {v} between the measurements ({stats}).'), v = what, stats = stat)
                } else {
                    if (sig) jmvcore::format(.('There was a statistically significant difference in {v} between the groups ({stats}).'), v = what, stats = stat)
                    else jmvcore::format(.('There was no statistically significant difference in {v} between the groups ({stats}).'), v = what, stats = stat)
                }
                if (!is.null(r$sign))
                    res <- c(res, jmvcore::format(.('{a} was higher than {b} in {pos} of {N} pairs ({pp}), lower in {neg} ({pn}) and equal in {ties} ({pt}).'),
                        a = ctx$vars[1], b = ctx$vars[2], N = r$sign$N, pos = r$sign$pos, neg = r$sign$neg, ties = r$sign$ties,
                        pp = akmFmtPct(r$sign$pos / r$sign$N, .('{}%')), pn = akmFmtPct(r$sign$neg / r$sign$N, .('{}%')),
                        pt = akmFmtPct(r$sign$ties / r$sign$N, .('{}%'))))
                er <- r$estRows
                if (length(er) > 0 && length(er) <= 3) {
                    res <- c(res, vapply(er, function(x) {
                        if (any(c(x$lower, x$upper) %in% c("—", "", "NA")) || anyNA(c(x$lower, x$upper)))
                            jmvcore::format(.('{measure} ({a} − {b}): {est} (95% CI not computable).'),
                                            measure = x$measure, a = x$g1, b = x$g2, est = x$est)
                        else jmvcore::format(.('{measure} ({a} − {b}): {est} (95% CI {lo} to {hi}).'),
                                             measure = x$measure, a = x$g1, b = x$g2, est = x$est, lo = x$lower, hi = x$upper)
                    }, ""))
                } else if (length(er) > 3) {
                    res <- c(res, .('Pairwise differences with 95% confidence intervals are given in the table.'))
                }
            }
            if (!is.null(r$post) && sig) {
                sp <- r$post[!is.na(r$post$padj) & r$post$padj < 0.05, ]
                res <- c(res, if (nrow(sp) > 0)
                    jmvcore::format(.('Significant pairwise differences: {pairs}.'),
                        pairs = paste0(sp$g1, " – ", sp$g2, " (", sapply(sp$padj, akmFmtP), ")", collapse = "; "))
                else .('None of the pairwise comparisons remained significant after correction.'))
            }
            if (length(r$extraRows) > 0 && !is.na(main$p)) {
                ex <- r$extraRows
                same <- all(vapply(ex, function(x) isTRUE(x$p < 0.05) == sig, logical(1)))
                lst <- paste0(vapply(ex, function(x) x$test, ""), " ", vapply(ex, function(x) akmFmtP(x$p), ""), collapse = "; ")
                res <- c(res, if (same) jmvcore::format(.('The sensitivity analyses led to the same conclusion ({tests}).'), tests = lst)
                              else jmvcore::format(.('The sensitivity analyses did not all lead to the same conclusion ({tests}); interpret the result with caution.'), tests = lst))
            }
            P("<b>", akmEsc(.('Results')), ":</b> ", akmEsc(paste(res, collapse = " ")))
        }

        # ---- how to present the data
        if (f$aim == "compare" && f$level != "nominal" && !is.null(ctx$rows) && !categorical) {
            yy <- if (paired) c(ctx$Y) else ctx$dat$y
            d <- akmDataDecimals(yy) + 1
            rows <- ctx$rows[seq_len(min(length(ctx$rows), f$k))]
            # presentation follows the presentation rule (akmDescNormal), not the test
            # chosen: mean (SD) only if every group / measurement is normal
            nonneg <- all(yy[is.finite(yy)] >= 0)
            parts1 <- if (paired) lapply(seq_len(ncol(ctx$Y)), function(j) ctx$Y[, j])
                      else split(ctx$dat$y, ctx$dat$g)
            param <- f$level == "continuous" && all(vapply(parts1, function(x)
                isTRUE(akmDescNormal(x, private$.opt("swAlpha", 0.05), private$.opt("largeN", 30), nonneg)$normal),
                logical(1)))
            desc <- vapply(rows, function(x) {
                if (param) paste0(x$group, ": ", akmFmt(x$mean, d), " (", akmFmt(x$sd, d), ")")
                else paste0(x$group, ": ", akmFmt(x$median, d), " (", akmFmt(x$q1, d), "–", akmFmt(x$q3, d), ")")
            }, character(1))
            lab <- if (param) .('Present as mean (SD)') else .('Present as median (IQR: 25th–75th percentile)')
            P("<b>", akmEsc(lab), ":</b> ", akmEsc(paste0(paste(desc, collapse = "; "), ".")))
        } else if (f$aim == "compare") {
            P("<b>", akmEsc(.('Present as n (%)')), ".</b>")
        }
        private$.wrapReport(parts)
    },

    .statText = function(main) {
        if (!is.na(main$stat) && nzchar(main$statName))
            paste0(main$statName, if (nzchar(main$df)) paste0("(", main$df, ")") else "",
                   " = ", akmFmt(main$stat, if (identical(main$statName, "S")) 0 else 2), ", ", akmFmtP(main$p))
        else akmFmtP(main$p)
    },

    .wrapReport = function(parts) {
        paste0("<div style='line-height:1.5;border:1px solid #d7ecf7;border-radius:6px;padding:10px 14px'>",
               paste(parts, collapse = ""),
               "<p style='font-size:80%;color:#8A8FA3;margin-bottom:0'>",
               akmEsc(.('Template text: check it against your study and edit before use.')), "</p></div>")
    },

    # ------------------------------------------------------------------
    # Plots
    # ------------------------------------------------------------------
    .plotState = function(dec, ctx, res) {
        o <- self$options
        code <- dec$code
        f <- ctx$facts
        param <- code %in% c("ttest_student", "ttest_welch", "anova_welch", "ttest_paired", "rm_anova")
        opts <- list(points = private$.opt("plotPoints", TRUE), zero = private$.opt("plotZero", FALSE),
                     angle = switch(private$.opt("plotXAngle", "a0"), a45 = 45, a90 = 90, 0),
                     xTitle = private$.opt("plotXTitle", ""), yTitle = private$.opt("plotYTitle", ""))
        # caption: test result, optionally the difference with its CI
        caption <- NULL
        brackets <- NULL
        if (!is.null(res) && length(res$rows) > 0 && private$.opt("plotStats", TRUE)) {
            main <- res$rows[[1]]
            caption <- paste0(akmTestName(self, code), ": ", private$.statText(main))
            if (!is.null(res$post)) {
                sp <- res$post[!is.na(res$post$padj) & res$post$padj < 0.05, ]
                if (nrow(sp) > 0)
                    brackets <- data.frame(g1 = sp$g1, g2 = sp$g2, lab = vapply(sp$padj, akmFmtP, ""))
            } else if (f$aim == "compare" && f$k == 2 && f$level != "nominal") {
                lv <- if (f$design == "independent") levels(ctx$dat$g) else ctx$vars
                brackets <- data.frame(g1 = lv[1], g2 = lv[2], lab = akmFmtP(main$p))
            }
        }
        if (!is.null(res$diff) && private$.opt("plotDiff", FALSE) && length(res$ci) == 2) {
            cl <- attr(res$ci, "conf.level")
            ci <- round(100 * if (is.null(cl)) 0.95 else cl)
            dtxt <- jmvcore::format(.('{label}: {d} ({ci}% CI {lo} to {hi})'), label = res$diffLabel,
                                    d = akmFmt(res$diff, 2), ci = ci, lo = akmFmt(res$ci[1], 2), hi = akmFmt(res$ci[2], 2))
            caption <- paste(c(caption, dtxt), collapse = "\n")
        }
        statLab <- NULL
        if (f$aim == "relate") {
            caption <- NULL
            if (!is.null(res) && !is.null(res$est) && private$.opt("plotStats", TRUE)) {
                sym <- switch(code, spearman = "ρ", kendall = "τb", phi = "φ", cramer = "V", "r")
                ciTxt <- if (length(res$ci) == 2 && all(is.finite(res$ci)))
                    jmvcore::format(.(' (95% CI {lo} to {hi})'), lo = akmFmt(res$ci[1], 2), hi = akmFmt(res$ci[2], 2)) else ""
                statLab <- paste0(sym, " = ", akmFmt(res$est, 2), ciTxt, ", ", akmFmtP(res$rows[[1]]$p))
            }
        }

        opts$regLine <- private$.opt("plotRegLine", TRUE)
        base <- list(opts = opts, caption = caption, brackets = brackets, code = code, statLab = statLab)
        if (f$aim == "relate")
            return(c(base, list(kind = "relate", a = ctx$dat$a, b = ctx$dat$b, t1 = ctx$t1, t2 = ctx$t2,
                                xlab = if (isTRUE(ctx$revd["a"])) paste0(private$.v1, " (", .('reversed'), ")") else private$.v1,
                                ylab = if (isTRUE(ctx$revd["b"])) paste0(private$.v2, " (", .('reversed'), ")") else private$.v2)))
        if (identical(private$.outcome, "categorical") && f$level == "ordinal") {
            if (f$design == "independent")
                return(c(base, list(kind = "bars", x = as.character(ctx$dat$g), fill = as.character(ctx$yf),
                                    flev = levels(ctx$yf), xlab = o$group, fillLab = private$.dep, ylab = "")))
            long <- data.frame(x = rep(ctx$vars, each = nrow(ctx$F)), fill = unlist(lapply(ctx$F, as.character)))
            return(c(base, list(kind = "bars", x = long$x, fill = long$fill, xlev = ctx$vars,
                                flev = levels(ctx$F[[1]]), xlab = "", fillLab = "", ylab = "")))
        }
        if (f$level == "nominal") {
            if (f$design == "independent")
                return(c(base, list(kind = "bars", x = as.character(ctx$dat$g), fill = as.character(ctx$dat$y),
                                    xlab = o$group, fillLab = private$.dep, ylab = "")))
            long <- data.frame(x = rep(ctx$vars, each = nrow(ctx$F)), fill = unlist(lapply(ctx$F, as.character)))
            return(c(base, list(kind = "bars", x = long$x, fill = long$fill, xlev = ctx$vars,
                                xlab = "", fillLab = "", ylab = "")))
        }
        if (f$design == "independent")
            return(c(base, list(kind = "groups", y = ctx$dat$y, g = as.character(ctx$dat$g),
                                glev = levels(ctx$dat$g), param = param, xlab = o$group, ylab = private$.dep)))
        Y <- ctx$Y
        c(base, list(kind = "paired", y = c(Y), g = rep(colnames(Y), each = nrow(Y)), glev = colnames(Y),
                     id = rep(seq_len(nrow(Y)), ncol(Y)), param = param, xlab = "", ylab = ""))
    },

    .plot = function(image, ggtheme, theme, ...) {
        st <- image$state
        if (is.null(st))
            return(FALSE)
        op <- st$opts
        gg <- ggplot2::ggplot
        xlab <- if (nzchar(op$xTitle)) op$xTitle else st$xlab
        ylab <- if (nzchar(op$yTitle)) op$yTitle else st$ylab
        bars <- function(df, fillLab)
            gg(df, ggplot2::aes(x = x, fill = fill)) +
                ggplot2::geom_bar(position = "fill", width = 0.65) +
                ggplot2::scale_y_continuous(labels = function(v) paste0(round(100 * v), "%")) +
                ggplot2::scale_fill_manual(values = rep(akmSeries, length.out = nlevels(df$fill))) +
                ggplot2::labs(fill = fillLab)
        if (st$kind %in% c("groups", "paired")) {
            df <- data.frame(y = st$y, g = factor(st$g, levels = st$glev))
            p <- gg(df, ggplot2::aes(x = g, y = y))
            if (st$kind == "paired") {
                df$id <- st$id
                p <- gg(df, ggplot2::aes(x = g, y = y))
                if (op$points)
                    p <- p + ggplot2::geom_line(ggplot2::aes(group = id), colour = akmCol$grey, alpha = 0.25)
            }
            top <- max(df$y, na.rm = TRUE)
            if (st$param) {
                s <- do.call(rbind, lapply(split(df$y, df$g), function(v)
                    data.frame(m = mean(v), s = stats::sd(v))))
                s$g <- factor(rownames(s), levels = st$glev)
                top <- max(top, s$m + 2 * s$s, na.rm = TRUE)
                if (op$points)
                    p <- p + ggplot2::geom_jitter(width = 0.12, height = 0, alpha = 0.35, colour = akmCol$grey)
                p <- p + ggplot2::geom_errorbar(data = s, ggplot2::aes(x = g, ymin = m - 2 * s, ymax = m + 2 * s),
                                                width = 0.18, linewidth = 0.9, colour = akmCol$dark, inherit.aes = FALSE) +
                    ggplot2::geom_point(data = s, ggplot2::aes(x = g, y = m), size = 3.8,
                                        colour = akmCol$primary, inherit.aes = FALSE) +
                    ggplot2::labs(subtitle = .('Mean ± 2 SD'))
            } else {
                p <- p + ggplot2::geom_boxplot(fill = akmCol$light, colour = akmCol$dark, width = 0.5,
                                               outlier.shape = if (op$points) NA else 19)
                if (op$points)
                    p <- p + ggplot2::geom_jitter(width = 0.12, height = 0, alpha = 0.35, colour = akmCol$primary)
                p <- p + ggplot2::labs(subtitle = .('Median and IQR (box plot)'))
            }
            if (!is.null(st$brackets) && nrow(st$brackets) > 0) {
                rng <- diff(range(c(df$y, top, if (op$zero) 0), na.rm = TRUE))
                if (!is.finite(rng) || rng == 0) rng <- 1
                b <- st$brackets
                b$x1 <- match(b$g1, st$glev)
                b$x2 <- match(b$g2, st$glev)
                b <- b[order(abs(b$x2 - b$x1)), ]
                b$yy <- top + rng * 0.08 * seq_len(nrow(b))
                tick <- rng * 0.02
                p <- p +
                    ggplot2::annotate("segment", x = b$x1, xend = b$x2, y = b$yy, yend = b$yy, colour = akmCol$dark) +
                    ggplot2::annotate("segment", x = b$x1, xend = b$x1, y = b$yy, yend = b$yy - tick, colour = akmCol$dark) +
                    ggplot2::annotate("segment", x = b$x2, xend = b$x2, y = b$yy, yend = b$yy - tick, colour = akmCol$dark) +
                    ggplot2::annotate("text", x = (b$x1 + b$x2) / 2, y = b$yy + tick, label = b$lab,
                                      vjust = 0, size = 3.6, colour = akmCol$dark)
            }
            if (op$zero)
                p <- p + ggplot2::expand_limits(y = 0)
        } else if (st$kind == "bars") {
            xlev <- if (is.null(st$xlev)) sort(unique(st$x)) else st$xlev
            flev <- if (is.null(st$flev)) sort(unique(st$fill)) else st$flev
            p <- bars(data.frame(x = factor(st$x, levels = xlev), fill = factor(st$fill, levels = flev)), st$fillLab)
        } else {
            a <- st$a
            b <- st$b
            cat1 <- st$t1 %in% c("binary", "nominal")
            cat2 <- st$t2 %in% c("binary", "nominal")
            if (cat1 && cat2) {
                p <- bars(data.frame(x = factor(a), fill = factor(b)), st$ylab)
                ylab <- if (nzchar(op$yTitle)) op$yTitle else ""
            } else if (cat1 || cat2) {
                df <- if (cat1) data.frame(g = factor(a), y = private$.relNum(b, st$t2))
                      else data.frame(g = factor(b), y = private$.relNum(a, st$t1))
                p <- gg(df, ggplot2::aes(x = g, y = y)) +
                    ggplot2::geom_boxplot(fill = akmCol$light, colour = akmCol$dark, width = 0.5,
                                          outlier.shape = if (op$points) NA else 19)
                if (op$points)
                    p <- p + ggplot2::geom_jitter(width = 0.12, height = 0, alpha = 0.35, colour = akmCol$primary)
                if (!cat1) {
                    xlab <- if (nzchar(op$xTitle)) op$xTitle else st$ylab
                    ylab <- if (nzchar(op$yTitle)) op$yTitle else st$xlab
                }
                if (op$zero)
                    p <- p + ggplot2::expand_limits(y = 0)
            } else {
                df <- data.frame(x = private$.relNum(a, st$t1), y = private$.relNum(b, st$t2))
                jit <- if ("ordinal" %in% c(st$t1, st$t2)) 0.15 else 0
                p <- gg(df, ggplot2::aes(x = x, y = y)) +
                    ggplot2::geom_jitter(width = jit, height = jit, colour = akmCol$primary, alpha = 0.6, size = 2)
                if (isTRUE(op$regLine))
                    p <- p + ggplot2::geom_smooth(method = "lm", formula = y ~ x, colour = akmCol$dark,
                                                  fill = akmCol$light, se = TRUE)
                if (op$zero)
                    p <- p + ggplot2::expand_limits(x = 0, y = 0)
            }
        }
        p <- p + ggplot2::labs(x = xlab, y = ylab, caption = st$caption) + akmTheme(ggtheme)
        if (!is.null(st$statLab))
            p <- p + ggplot2::labs(subtitle = st$statLab) +
                ggplot2::theme(plot.subtitle = ggplot2::element_text(size = 13, colour = akmCol$dark))
        if (op$angle != 0)
            p <- p + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = op$angle, hjust = 1,
                                                                       vjust = if (op$angle == 90) 0.5 else 1))
        if (!is.null(st$caption))
            p <- p + ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0, size = 11, colour = akmCol$dark))
        print(p)
        TRUE
    },

    .hist = function(image, ggtheme, theme, ...) {
        st <- image$state
        if (is.null(st))
            return(FALSE)
        st$g <- if (is.factor(st$g)) droplevels(st$g) else factor(st$g, levels = unique(st$g))
        curves <- do.call(rbind, lapply(levels(st$g), function(gl) {
            v <- st$y[st$g == gl]
            xs <- seq(min(v), max(v), length.out = 100)
            data.frame(x = xs, d = stats::dnorm(xs, mean(v), stats::sd(v)), g = gl)
        }))
        curves$g <- factor(curves$g, levels = levels(st$g))
        nb <- max(8, min(30, ceiling(sqrt(nrow(st) / nlevels(st$g)) * 2)))
        p <- ggplot2::ggplot(st, ggplot2::aes(x = y)) +
            ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density)), bins = nb,
                                    fill = akmCol$light, colour = akmCol$primary) +
            ggplot2::geom_line(data = curves, ggplot2::aes(x = x, y = d), colour = akmCol$dark, linewidth = 0.9) +
            ggplot2::facet_wrap(~g, scales = "free", ncol = 3) +
            ggplot2::labs(x = "", y = .('Density'))
        print(p + akmTheme(ggtheme))
        TRUE
    },

    .qq = function(image, ggtheme, theme, ...) {
        st <- image$state
        if (is.null(st))
            return(FALSE)
        p <- ggplot2::ggplot(st, ggplot2::aes(sample = y)) +
            ggplot2::stat_qq(colour = akmCol$primary, alpha = 0.7) +
            ggplot2::stat_qq_line(colour = akmCol$dark) +
            ggplot2::facet_wrap(~g, scales = "free", ncol = 3) +
            ggplot2::labs(x = .('Theoretical quantiles'), y = .('Sample quantiles'))
        print(p + akmTheme(ggtheme))
        TRUE
    })
