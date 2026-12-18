
rocClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "rocClass",
    inherit = rocBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = list(

        .init = function() {
            o <- self$options
            if (is.null(o$ref) || length(o$tests) == 0) {
                self$results$instructions$setVisible(TRUE)
                self$results$instructions$setContent(paste0(
                    "<p>", .('Assign the reference standard (dichotomous, e.g. disease present / absent) and one or more continuous index tests.'), "</p>",
                    "<p>", .('Select the level of the reference standard that indicates disease. With two or more tests, the AUCs are compared with the DeLong test.'), "</p>"))
                for (nm in c("groupDiff", "aucTable", "cutoff", "detailTables", "coordTables", "report", "rocPlot"))
                    self$results[[nm]]$setVisible(FALSE)
            }
            if (length(o$tests) >= 2 && o$compare)
                self$results$delong$setVisible(TRUE)
        },

        .run = function() {
            o <- self$options
            if (is.null(o$ref) || length(o$tests) == 0)
                return()
            lvl <- o$ciWidth / 100
            ref <- self$data[[o$ref]]
            refF <- droplevels(as.factor(ref))
            if (nlevels(refF) < 2)
                jmvcore::reject(.('The reference standard must have two levels.'))
            pos <- if (!is.null(o$refPos) && o$refPos %in% levels(refF)) o$refPos else utils::tail(levels(refF), 1)

            res <- list()
            for (v in o$tests) {
                x <- jmvcore::toNumeric(self$data[[v]])
                ok <- !is.na(x) & !is.na(ref)
                xx <- x[ok]
                dd <- as.character(ref[ok]) == pos
                if (sum(dd) < 2 || sum(!dd) < 2)
                    jmvcore::reject(jmvcore::format(.('{v}: at least two cases with and two without the disease are needed.'), v = v))
                dir <- o$direction
                if (dir == "auto")
                    dir <- if (stats::median(xx[dd]) >= stats::median(xx[!dd])) "higher" else "lower"
                sgn <- if (dir == "higher") 1 else -1
                a <- akmDelongAUC(sgn * xx[dd], sgn * xx[!dd], lvl)
                co <- akmRocCoords(xx, dd, dir)
                best <- akmOptimalCut(co, o$cutMethod, o$target)
                m <- akmDiagMetrics(best$tp, best$fp, best$fn, best$tn, o$ciMethod, lvl)
                res[[v]] <- list(x = xx, d = dd, dir = dir, auc = a, coords = co, best = best, m = m,
                                 ok = ok)
            }

            if (o$groupDiff)
                private$.fillGroupDiff(res)
            private$.fillAuc(res, lvl)
            private$.fillCutoff(res)
            if (o$details)
                private$.fillDetails(res, lvl)
            if (o$coords)
                private$.fillCoords(res)
            cmp <- NULL
            if (length(o$tests) >= 2 && o$compare)
                cmp <- private$.fillDelong(res, lvl)
            if (o$showReport)
                self$results$report$setContent(private$.report(res, cmp, pos, lvl))
            if (o$plot)
                self$results$rocPlot$setState(lapply(res, function(r) {
                    co <- r$coords
                    list(fpr = c(0, 1 - co$spec, 1), tpr = c(0, co$sens, 1),
                         auc = r$auc$auc, bx = 1 - r$best$spec, by = r$best$sens)
                }))
        },

        .crit = function(r) {
            paste0(if (r$dir == "higher") "≥ " else "≤ ", akmFmtCut(r$best$cut))
        },

        .medIqr = function(v) {
            q <- akmQuartiles(v)
            paste0(akmFmt(q[2], 2), " (", akmFmt(q[1], 2), "–", akmFmt(q[3], 2), ")")
        },

        .fillGroupDiff = function(res) {
            tab <- self$results$groupDiff
            for (v in names(res)) {
                r <- res[[v]]
                w <- suppressWarnings(stats::wilcox.test(r$x[r$d], r$x[!r$d]))
                tab$addRow(rowKey = v, values = list(test = v, medPos = private$.medIqr(r$x[r$d]),
                                                     medNeg = private$.medIqr(r$x[!r$d]),
                                                     u = unname(w$statistic), p = w$p.value))
            }
            tab$setNote("pre", .('A meaningful ROC analysis presupposes a significant difference between the groups.'))
        },

        .fillAuc = function(res, lvl) {
            tab <- self$results$aucTable
            ciTitle <- jmvcore::format(.('{ci}% confidence interval'), ci = round(100 * lvl, 1))
            tab$getColumn("lower")$setSuperTitle(ciTitle)
            tab$getColumn("upper")$setSuperTitle(ciTitle)
            for (v in names(res)) {
                r <- res[[v]]
                tab$addRow(rowKey = v, values = list(test = v, auc = r$auc$auc, se = r$auc$se,
                                                     lower = r$auc$lower, upper = r$auc$upper, p = r$auc$p,
                                                     npos = sum(r$d), nneg = sum(!r$d)))
                if (r$dir == "lower")
                    tab$addFootnote(rowKey = v, col = "test", .('Lower values indicate disease.'))
            }
            tab$setNote("m", .('DeLong method for the standard error and confidence interval; p tests H0: AUC = 0.5.'))
        },

        .fillCutoff = function(res) {
            o <- self$options
            tab <- self$results$cutoff
            f <- if (o$percent) 100 else 1
            if (o$percent)
                for (cn in c("sens", "spec", "ppv", "npv"))
                    tab$getColumn(cn)$setTitle(paste0(tab$getColumn(cn)$title, " (%)"))
            for (v in names(res)) {
                r <- res[[v]]
                m <- r$m
                tab$addRow(rowKey = v, values = list(test = v, crit = private$.crit(r),
                    sens = f * m$sens[1], spec = f * m$spec[1], ppv = f * m$ppv[1], npv = f * m$npv[1],
                    lrp = m$lrp[1], lrn = m$lrn[1], youden = m$youden[1]))
            }
            tab$setNote("m", switch(o$cutMethod,
                youden = .('Cut-off maximising the Youden index (sensitivity + specificity − 1).'),
                closest = .('Cut-off closest to the top-left corner of the ROC curve.'),
                sens = jmvcore::format(.('Cut-off with the highest specificity among those with sensitivity ≥ {t}.'), t = o$target),
                spec = jmvcore::format(.('Cut-off with the highest sensitivity among those with specificity ≥ {t}.'), t = o$target)))
            miss <- names(res)[!vapply(res, function(r) !isFALSE(attr(r$best, "reached")), logical(1))]
            if (length(miss) > 0)
                tab$setNote("reach", jmvcore::format(.('Target not reached for {tests}: the cut-off with the highest attainable value is shown instead.'),
                                                     tests = paste(miss, collapse = ", ")))
        },

        .fillDetails = function(res, lvl) {
            o <- self$options
            for (v in names(res)) {
                r <- res[[v]]
                tab <- self$results$detailTables$get(key = v)
                tab$setTitle(jmvcore::format(.('{v}: diagnostic accuracy at cut-off {cut}'), v = v, cut = private$.crit(r)))
                akmFillMetrics(self, tab, r$m, o$percent, lvl)
                b <- r$best
                tab$setNote("tab", jmvcore::format(.('2×2 table at the cut-off: TP = {tp}, FP = {fp}, FN = {fn}, TN = {tn}.'),
                                                   tp = b$tp, fp = b$fp, fn = b$fn, tn = b$tn))
            }
        },

        .fillCoords = function(res) {
            o <- self$options
            f <- if (o$percent) 100 else 1
            for (v in names(res)) {
                r <- res[[v]]
                tab <- self$results$coordTables$get(key = v)
                co <- r$coords
                sym <- if (r$dir == "higher") "≥ " else "≤ "
                for (i in seq_len(nrow(co))) {
                    se <- co$sens[i]; sp <- co$spec[i]
                    tab$addRow(rowKey = i, values = list(
                        crit = paste0(sym, akmFmtCut(co$cut[i])),
                        sens = f * se, spec = f * sp, youden = co$youden[i],
                        lrp = if (sp < 1) se / (1 - sp) else NA_real_,   # infinite at 100% specificity: blank
                        lrn = if (sp > 0) (1 - se) / sp else NA_real_))
                }
                if (o$percent) {
                    tab$getColumn("sens")$setTitle(paste0(.('Sensitivity'), " (%)"))
                    tab$getColumn("spec")$setTitle(paste0(.('Specificity'), " (%)"))
                }
            }
        },

        .fillDelong = function(res, lvl) {
            tab <- self$results$delong
            ciTitle <- jmvcore::format(.('{ci}% confidence interval'), ci = round(100 * lvl, 1))
            tab$getColumn("lower")$setSuperTitle(ciTitle)
            tab$getColumn("upper")$setSuperTitle(ciTitle)
            # paired comparison requires the same cases for every test
            okAll <- Reduce(`&`, lapply(res, function(r) r$ok))
            o <- self$options
            ref <- self$data[[o$ref]]
            refF <- droplevels(as.factor(ref))
            pos <- if (!is.null(o$refPos) && o$refPos %in% levels(refF)) o$refPos else utils::tail(levels(refF), 1)
            dd <- as.character(ref[okAll]) == pos
            pls <- lapply(names(res), function(v) {
                sgn <- if (res[[v]]$dir == "higher") 1 else -1
                x <- sgn * jmvcore::toNumeric(self$data[[v]])[okAll]
                akmPlacements(x[dd], x[!dd])
            })
            names(pls) <- names(res)
            out <- list()
            nm <- names(res)
            for (pr in akmPairs(nm)) {
                t <- akmDelongTest(pls[[pr[1]]], pls[[pr[2]]], lvl)
                # same ranking of the cases (log or other monotone transform): no variance
                # of the difference, so z and p do not exist
                t$same <- !isTRUE(t$se > 0) && isTRUE(abs(t$diff) < 1e-12)
                t$noVar <- !isTRUE(t$se > 0) && !t$same
                if (!isTRUE(t$se > 0))
                    t$z <- t$p <- NA_real_
                if (t$same)
                    tab$setNote(paste0("same", length(out) + 1), jmvcore::format(.('The AUCs of {a} and {b} are identical: both tests rank the cases in the same order (e.g. one is a transformation of the other), so they cannot be compared.'), a = nm[pr[1]], b = nm[pr[2]]))
                if (t$noVar)
                    tab$setNote(paste0("novar", length(out) + 1), jmvcore::format(.('{a} vs {b}: the variance of the AUC difference is zero (a perfect or a constant marker), so the DeLong test cannot be computed.'), a = nm[pr[1]], b = nm[pr[2]]))
                key <- paste(nm[pr], collapse = "|")
                tab$addRow(rowKey = key, values = list(t1 = nm[pr[1]], vs = "–", t2 = nm[pr[2]],
                    diff = t$diff, se = t$se, lower = t$lower, upper = t$upper, z = t$z, p = t$p))
                out[[key]] <- c(t, list(t1 = nm[pr[1]], t2 = nm[pr[2]]))
            }
            tab$setNote("n", jmvcore::format(.('Paired DeLong test on the {n} cases with values for every test.'), n = sum(okAll)))
            out
        },

        .report = function(res, cmp, pos, lvl) {
            o <- self$options
            ps <- jmvcore::format(.('Methods: receiver operating characteristic (ROC) analysis was performed with {ref} = {pos} as the outcome. The area under the curve (AUC) is given with its {ci}% confidence interval (DeLong method; H0: AUC = 0.5); the optimal cut-off was chosen by the {crit}{cmp}.'),
                ref = o$ref, pos = pos, ci = round(100 * lvl, 1),
                crit = switch(o$cutMethod, youden = .('Youden index'), closest = .('point closest to the top-left corner'),
                              sens = .('target sensitivity'), spec = .('target specificity'), .('Youden index')),
                cmp = if (!is.null(cmp)) .(' and the AUCs were compared with the DeLong test') else "")
            for (v in names(res)) {
                r <- res[[v]]
                m <- r$m
                a <- r$auc
                ps <- c(ps, jmvcore::format(.('In the ROC analysis for discriminating {ref} = {pos}, the AUC of {v} was {auc} ({ci}% CI: {lo}–{hi}; {p}).'),
                    ref = o$ref, pos = pos, v = v, auc = akmFmt(a$auc, 3), ci = round(100 * lvl, 1),
                    lo = akmFmt(a$lower, 3), hi = akmFmt(a$upper, 3), p = akmFmtP(a$p)))
                ps <- c(ps, jmvcore::format(.('At the selected cut-off ({crit}), {metrics}.'),
                    crit = private$.crit(r), metrics = akmDiagSentence(self, m, lvl)))
            }
            if (!is.null(cmp)) {
                for (t in cmp) {
                    ps <- c(ps, if (isTRUE(t$same))
                        jmvcore::format(.('The AUCs of {a} and {b} are identical: both tests rank the cases in the same order (e.g. one is a transformation of the other), so they cannot be compared.'), a = t$t1, b = t$t2)
                    else if (isTRUE(t$noVar))
                        jmvcore::format(.('{a} vs {b}: the variance of the AUC difference is zero (a perfect or a constant marker), so the DeLong test cannot be computed.'), a = t$t1, b = t$t2)
                    else if (t$p < 0.05)
                        jmvcore::format(.('According to the DeLong test, the AUCs of {a} and {b} differed significantly (difference {d}; {p}).'),
                                        a = t$t1, b = t$t2, d = akmFmt(t$diff, 3), p = akmFmtP(t$p))
                    else
                        jmvcore::format(.('According to the DeLong test, there was no significant difference between the AUCs of {a} and {b} (difference {d}; {p}).'),
                                        a = t$t1, b = t$t2, d = akmFmt(t$diff, 3), p = akmFmtP(t$p)))
                }
            }
            paste0("<div style='line-height:1.5;border:1px solid #d7ecf7;border-radius:6px;padding:10px 14px'>",
                   paste0("<p>", akmEsc(ps), "</p>", collapse = ""),
                   "<p style='font-size:80%;color:#8A8FA3;margin-bottom:0'>",
                   akmEsc(.('Template text: check it against your study and edit before use.')), "</p></div>")
        },

        .rocPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            labs <- vapply(names(st), function(v) paste0(v, " (AUC = ", akmFmt(st[[v]]$auc, 3), ")"), character(1))
            df <- do.call(rbind, lapply(names(st), function(v) {
                s <- st[[v]]
                d <- data.frame(fpr = s$fpr, tpr = s$tpr, test = labs[[v]])
                d[order(d$fpr, d$tpr), ]
            }))
            df$test <- factor(df$test, levels = labs)
            best <- do.call(rbind, lapply(names(st), function(v)
                data.frame(fpr = st[[v]]$bx, tpr = st[[v]]$by, test = labs[[v]])))
            best$test <- factor(best$test, levels = labs)
            p <- ggplot2::ggplot(df, ggplot2::aes(x = fpr, y = tpr, colour = test)) +
                ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = akmCol$grey) +
                ggplot2::geom_path(linewidth = 1.1) +
                ggplot2::geom_point(data = best, size = 3.5, shape = 21, fill = "white", stroke = 1.6) +
                ggplot2::scale_colour_manual(values = rep(akmSeries, length.out = length(labs)), name = NULL) +
                ggplot2::scale_x_continuous(limits = c(0, 1), labels = function(v) paste0(round(100 * v), "%")) +
                ggplot2::scale_y_continuous(limits = c(0, 1), labels = function(v) paste0(round(100 * v), "%")) +
                ggplot2::coord_equal() +
                ggplot2::labs(x = .('1 − Specificity (false positive rate)'), y = .('Sensitivity (true positive rate)'))
            p <- p + akmTheme(ggtheme) + ggplot2::theme(legend.position = "bottom", legend.direction = "vertical")
            print(p)
            TRUE
        })
)
