
uyumkategorikClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "uyumkategorikClass",
    inherit = uyumkategorikBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = list(

        .init = function() {
            if (length(self$options$raters) < 2) {
                self$results$instructions$setVisible(TRUE)
                self$results$instructions$setContent(paste0(
                    "<ul style='line-height:1.5'><li>",
                    akmEsc(.('Assign two or more columns, one per rater (observer) or method, with the same categories.')),
                    "</li><li>", akmEsc(.('Two raters: Cohen’s kappa (weighted kappa for ordinal categories). Three or more raters: Fleiss’ kappa.')),
                    "</li></ul><p>", akmEsc(.('Kappa measures consistency between raters, not accuracy against a reference standard.')), "</p>"))
                for (nm in c("agreeTable", "kappaTable", "pairwise", "categories", "report", "plot"))
                    self$results[[nm]]$setVisible(FALSE)
            }
        },

        .interp = function(k) {
            if (is.na(k)) return("")
            if (k < 0) .('Poor (worse than chance)')
            else if (k <= 0.20) .('Slight')
            else if (k <= 0.40) .('Fair')
            else if (k <= 0.60) .('Moderate')
            else if (k <= 0.80) .('Substantial (good)')
            else .('Almost perfect')
        },

        .run = function() {
            o <- self$options
            vars <- o$raters
            if (length(vars) < 2)
                return()
            raw <- as.data.frame(lapply(vars, function(v) self$data[[v]]))
            names(raw) <- vars
            raw <- raw[stats::complete.cases(raw), , drop = FALSE]
            if (nrow(raw) < 2)
                jmvcore::reject(.('At least two complete cases are needed.'))
            ordinal <- all(vapply(raw, is.ordered, logical(1)))
            # one category order for all raters: the order of each rater's (ordered)
            # levels is kept, numeric labels sorted numerically (weights depend on it)
            lev <- akmMergeOrder(raw)
            R <- as.data.frame(lapply(raw, function(x) factor(as.character(x), levels = lev)))
            names(R) <- vars
            lvl <- o$ciWidth / 100
            ciTitle <- jmvcore::format(.('{ci}% confidence interval'), ci = round(100 * lvl, 1))
            weights <- switch(o$weights,
                auto = if (ordinal) c("none", "linear", "quadratic") else "none",
                none = "none", linear = c("none", "linear"), quadratic = c("none", "quadratic"))
            wname <- function(w) switch(w, none = .("Cohen's kappa (unweighted)"),
                                        linear = .('Weighted kappa (linear)'),
                                        quadratic = .('Weighted kappa (quadratic)'))
            kt <- self$results$kappaTable
            kt$getColumn("lower")$setSuperTitle(ciTitle)
            kt$getColumn("upper")$setSuperTitle(ciTitle)
            main <- NULL
            pairRes <- NULL

            if (length(vars) == 2) {
                for (w in weights) {
                    kk <- akmCohenKappa(R[[1]], R[[2]], lev, w, level = lvl)
                    # SE 0 (perfect agreement, or one rater with a single category):
                    # a zero-width interval says nothing; leave it blank (audit C16)
                    if (!isTRUE(kk$se > 1e-6)) {
                        kk$lower <- kk$upper <- NA_real_
                        if (is.finite(kk$kappa))
                            kt$setNote("se0", .('Confidence interval not shown: the standard error is 0 (perfect agreement, or a rater used a single category).'))
                    }
                    if (w == "none") main <- kk
                    bl <- function(x) if (is.numeric(x) && !is.finite(x)) "" else x
                    kt$addRow(rowKey = w, values = list(method = wname(w), kappa = bl(kk$kappa), se = bl(kk$se),
                        lower = bl(kk$lower), upper = bl(kk$upper),
                        z = bl(kk$z), p = bl(kk$p), interp = private$.interp(kk$kappa)))
                }
                kt$addRow(rowKey = "pabak", values = list(method = .('PABAK (prevalence- and bias-adjusted kappa)'),
                    kappa = main$pabak, se = "", lower = "", upper = "", z = "", p = "", interp = private$.interp(main$pabak)))
                kt$addRow(rowKey = "po", values = list(method = .('Observed agreement (%)'), kappa = 100 * sum(diag(main$tab)) / main$n,
                    se = "", lower = "", upper = "", z = "", p = "", interp = ""))
                kt$addFormat(rowKey = "pabak", col = 1, jmvcore::Cell.BEGIN_GROUP)
                if (o$showTable)
                    private$.fillAgree(main$tab, vars)
                else
                    self$results$agreeTable$setVisible(FALSE)
                if (ordinal)
                    kt$setNote("w", .('Ordinal categories: weighted kappa gives partial credit to near-agreement (linear or quadratic weights).'))
            } else {
                fk <- akmFleissKappa(as.matrix(R), lev)
                bci <- akmFleissBoot(as.matrix(R), lev, lvl, B = 1000)
                main <- list(kappa = fk$kappa, lower = bci[1], upper = bci[2], p = fk$p, n = fk$n)
                kt$addRow(rowKey = "fleiss", values = list(method = .("Fleiss' kappa"), kappa = fk$kappa, se = "",
                    lower = bci[1], upper = bci[2], z = fk$z, p = fk$p, interp = private$.interp(fk$kappa)))
                pr <- akmPairs(vars)
                w <- switch(o$weights, auto = if (ordinal) "quadratic" else "none",
                            none = "none", linear = "linear", quadratic = "quadratic")
                pairRes <- lapply(pr, function(ij) {
                    kk <- akmCohenKappa(R[[ij[1]]], R[[ij[2]]], lev, w, level = lvl)
                    c(list(r1 = vars[ij[1]], r2 = vars[ij[2]]), kk[c("kappa", "lower", "upper", "p")])
                })
                # Light (1971): mean of the unweighted pairwise Cohen kappas
                light <- mean(vapply(pr, function(ij)
                    akmCohenKappa(R[[ij[1]]], R[[ij[2]]], lev, "none", level = lvl)$kappa, numeric(1)))
                kt$addRow(rowKey = "light", values = list(method = .("Light's kappa (mean of pairwise kappas)"), kappa = light,
                    se = "", lower = "", upper = "", z = "", p = "", interp = private$.interp(light)))
                kt$setNote("boot", .('Confidence interval of Fleiss’ kappa: percentile bootstrap (1000 resamples of cases).'))
                self$results$agreeTable$setVisible(FALSE)
                if (o$showPairwise) {
                    pt <- self$results$pairwise
                    pt$setVisible(TRUE)
                    pt$getColumn("lower")$setSuperTitle(ciTitle)
                    pt$getColumn("upper")$setSuperTitle(ciTitle)
                    if (w != "none")
                        pt$setTitle(jmvcore::format(.('Pairwise agreement ({w})'), w = wname(w)))
                    for (i in seq_along(pairRes)) {
                        x <- pairRes[[i]]
                        pt$addRow(rowKey = i, values = list(r1 = x$r1, vs = "–", r2 = x$r2, kappa = x$kappa,
                            lower = x$lower, upper = x$upper, p = x$p, interp = private$.interp(x$kappa)))
                    }
                }
                if (o$showCategories) {
                    ct <- self$results$categories
                    for (i in seq_len(nrow(fk$cat)))
                        ct$addRow(rowKey = i, values = list(level = fk$cat$level[i], kappa = fk$cat$kappa[i],
                                                            z = fk$cat$z[i], p = fk$cat$p[i]))
                }
            }
            kt$setNote("lk", .('Interpretation: Landis & Koch (1977): ≤0.20 slight, 0.21–0.40 fair, 0.41–0.60 moderate, 0.61–0.80 substantial (good), 0.81–1.00 almost perfect.'))
            if (length(vars) == 2 || !o$showCategories)
                self$results$categories$setVisible(FALSE)

            if (o$showReport)
                self$results$report$setContent(private$.report(main, vars, lvl, ordinal))
            if (o$showPlot) {
                if (length(vars) == 2) {
                    tb <- as.data.frame(main$tab)
                    names(tb) <- c("r1", "r2", "n")
                    self$results$plot$setState(list(kind = "heat", tab = tb, lev = lev, x = vars[1], y = vars[2]))
                } else {
                    pd <- do.call(rbind, lapply(pairRes, function(x)
                        data.frame(pair = paste(x$r1, "–", x$r2), k = x$kappa, lo = x$lower, hi = x$upper)))
                    self$results$plot$setState(list(kind = "pairs", d = pd))
                    self$results$plot$setSize(560, 120 + 50 * nrow(pd))
                }
            }
        },

        .fillAgree = function(tab, vars) {
            at <- self$results$agreeTable
            at$setTitle(jmvcore::format(.('Agreement table: {a} × {b}'), a = vars[1], b = vars[2]))
            lev <- colnames(tab)
            for (j in seq_along(lev))
                at$addColumn(name = paste0("c", j), title = lev[j], type = "integer", superTitle = vars[2])
            at$addColumn(name = "total", title = .('Total'), type = "integer")
            for (i in seq_along(lev)) {
                vals <- list(row = lev[i], total = sum(tab[i, ]))
                for (j in seq_along(lev))
                    vals[[paste0("c", j)]] <- tab[i, j]
                at$addRow(rowKey = i, values = vals)
            }
            tot <- list(row = .('Total'), total = sum(tab))
            for (j in seq_along(lev))
                tot[[paste0("c", j)]] <- sum(tab[, j])
            at$addRow(rowKey = "tot", values = tot)
            at$addFormat(rowKey = "tot", col = 1, jmvcore::Cell.BEGIN_GROUP)
            at$setNote("diag", jmvcore::format(.('Cells on the diagonal are agreements: {n} of {N} cases ({p}).'),
                n = sum(diag(tab)), N = sum(tab), p = akmFmtPct(sum(diag(tab)) / sum(tab), .('{}%'))))
        },

        .report = function(main, vars, lvl, ordinal) {
            ci <- round(100 * lvl, 1)
            method <- if (length(vars) == 2) .("Cohen's kappa") else .("Fleiss' kappa")
            s <- if (!is.finite(main$kappa))
                jmvcore::format(.('Agreement between {raters} was assessed with {m}. Kappa could not be computed because the raters used only one category (expected agreement 100%); report the observed agreement instead (n = {n}).'),
                    raters = paste(vars, collapse = ", "), m = method, n = main$n)
            else if (any(is.na(c(main$lower, main$upper))))
                jmvcore::format(.('Agreement between {raters} was assessed with {m}. Agreement was {level} (κ = {k}; {p}; n = {n}); a confidence interval cannot be given because the standard error is 0.'),
                    raters = paste(vars, collapse = ", "), m = method, level = tolower(private$.interp(main$kappa)),
                    k = akmFmt(main$kappa, 3), p = akmFmtP(main$p), n = main$n)
            else jmvcore::format(.('Agreement between {raters} was assessed with {m}. Agreement was {level} (κ = {k}, {ci}% CI {lo}–{hi}; {p}; n = {n}).'),
                raters = paste(vars, collapse = ", "), m = method, level = tolower(private$.interp(main$kappa)),
                k = akmFmt(main$kappa, 3), ci = ci, lo = akmFmt(main$lower, 3), hi = akmFmt(main$upper, 3),
                p = akmFmtP(main$p), n = main$n)
            paste0("<div style='line-height:1.5;border:1px solid #d7ecf7;border-radius:6px;padding:10px 14px'><p>",
                   akmEsc(s), "</p><p>", akmEsc(.('Kappa measures consistency, not accuracy; clinically important disagreements should also be examined.')),
                   "</p><p style='font-size:80%;color:#8A8FA3;margin-bottom:0'>",
                   akmEsc(.('Template text: check it against your study and edit before use.')), "</p></div>")
        },

        .plot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            if (st$kind == "heat") {
                d <- st$tab
                d$r1 <- factor(d$r1, levels = st$lev)
                d$r2 <- factor(d$r2, levels = rev(st$lev))
                d$agree <- as.character(d$r1) == as.character(d$r2)
                p <- ggplot2::ggplot(d, ggplot2::aes(x = r1, y = r2, fill = n)) +
                    ggplot2::geom_tile(ggplot2::aes(colour = agree), linewidth = 1.2) +
                    ggplot2::geom_text(ggplot2::aes(label = n), size = 5, colour = akmCol$dark) +
                    ggplot2::scale_fill_gradient(low = "#FFFFFF", high = akmCol$primary, guide = "none") +
                    ggplot2::scale_colour_manual(values = c(`FALSE` = "#FFFFFF", `TRUE` = akmCol$dark), guide = "none") +
                    ggplot2::labs(x = st$x, y = st$y)
            } else {
                d <- st$d
                d$pair <- factor(d$pair, levels = rev(d$pair))
                p <- ggplot2::ggplot(d, ggplot2::aes(y = pair, x = k)) +
                    ggplot2::geom_vline(xintercept = c(0.2, 0.4, 0.6, 0.8), linetype = "dotted", colour = akmCol$grey) +
                    ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi), width = 0.2, orientation = "y",
                                           colour = akmCol$dark) +
                    ggplot2::geom_point(size = 3.5, colour = akmCol$primary) +
                    ggplot2::coord_cartesian(xlim = c(min(0, d$lo, na.rm = TRUE), 1)) +
                    ggplot2::labs(x = "κ", y = NULL)
            }
            print(p + akmTheme(ggtheme))
            TRUE
        })
)
