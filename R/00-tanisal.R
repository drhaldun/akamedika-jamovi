
# Shared implementation of the diagnostic 2x2 analyses:
#   tanisal       (from data: index test and reference standard variables)
#   tanisalhesap  (calculator: the four cell counts are typed in)
akmTanisalPrivate <- function() list(

        # several index tests (data mode): .R is the results group being filled, .test its test
        .R = NULL,
        .test = NULL,

        .init = function() {
            o <- self$options
            if (private$.mode == "data" && (length(o$tests) == 0 || is.null(o$ref))) {
                self$results$instructions$setVisible(TRUE)
                self$results$instructions$setContent(paste0(
                    "<p>", .('Assign one or more dichotomous index tests and the reference standard, and select the positive level of the reference.'), "</p>",
                    "<p>", .('Positive level of the tests: the name of the positive category; if it is empty or not found, a category meaning positive (Pozitif, Var, Evet, 1) or else the last category is used.'), "</p>",
                    "<p>", .('To type the four cell counts instead, use Diagnostic Tests ▸ Manual Calculator (2×2).'), "</p>"))
                for (nm in c("summary", "tests"))
                    self$results[[nm]]$setVisible(FALSE)
            }
        },

        .run = function() {
            o <- self$options
            if (private$.mode == "counts") {
                private$.R <- self$results
                private$.runOne()
                return()
            }
            if (length(o$tests) == 0 || is.null(o$ref))
                return()
            out <- list()
            arr <- self$results$tests
            for (tv in o$tests) {
                private$.test <- tv
                private$.R <- arr$get(key = tv)
                out[[tv]] <- tryCatch(private$.runOne(), error = function(e) {
                    private$.R$setError(conditionMessage(e))
                    list(error = conditionMessage(e))
                })
            }
            private$.fillSummary(out)
        },

        # all index tests against the same reference standard in one table
        .fillSummary = function(out) {
            o <- self$options
            tb <- self$results$summary
            pctOut <- isTRUE(o$percent)
            fp <- function(v) if (pctOut) akmFmtPct(v, .('{}%')) else akmFmt(v, 3)
            ci <- function(v, f) paste0(f(v[1]), " (", f(v[2]), "–", f(v[3]), ")")
            f2 <- function(v) akmFmt(v, 2)
            for (j in seq_along(out)) {
                x <- out[[j]]
                key <- names(out)[j]
                if (!is.null(x$error)) {
                    akmAddRow(tb, rowKey = key, values = list(var = key, pos = x$error))
                    next
                }
                m <- x$m
                akmAddRow(tb, rowKey = key, values = list(
                    var = key, pos = x$cnt$testPos, n = x$cnt$a + x$cnt$b + x$cnt$c + x$cnt$d,
                    sens = ci(m$sens, fp), spec = ci(m$spec, fp), ppv = ci(m$ppv, fp), npv = ci(m$npv, fp),
                    lrp = ci(m$lrp, f2), lrn = ci(m$lrn, f2), acc = ci(m$acc, fp)))
            }
            lvl <- o$ciWidth / 100
            tb$setNote("ci", jmvcore::format(.('Values with {ci}% confidence intervals; reference standard: {r}.'),
                                             ci = round(100 * lvl, 1), r = o$ref))
            if (identical(o$prevMode, "custom"))
                tb$setNote("prev", jmvcore::format(.('PPV and NPV for the specified prevalence of {p}.'),
                                                   p = akmFmtPct(o$prevalence, .('{}%'))))
            if (length(out) > 1)
                tb$setNote("cmp", .('The tests were measured on the same cases: compare their sensitivities and specificities with McNemar’s test, or their AUCs with DeLong’s test (ROC Analysis), not by the overlap of these intervals.'))
        },

        .runOne = function() {
            o <- self$options
            if (private$.mode == "data") {
                cnt <- private$.countsFromData()
            } else {
                cnt <- list(a = o$tp, b = o$fp, c = o$fn, d = o$tn,
                            testLab = .('Test'), refLab = .('Reference'), testPos = "+", refPos = "+")
            }
            a <- cnt$a; b <- cnt$b; c <- cnt$c; d <- cnt$d
            if (a + c == 0 || b + d == 0)
                jmvcore::reject(.('Both diseased and non-diseased cases (reference standard) are needed.'))

            lvl <- o$ciWidth / 100
            prev <- if (o$prevMode == "custom") o$prevalence else NULL
            m <- akmDiagMetrics(a, b, c, d, o$ciMethod, lvl, prev)

            # 2x2 table
            t2 <- private$.R$table2x2
            t2$getColumn("pos")$setSuperTitle(jmvcore::format(.('Reference standard: {r}'), r = cnt$refLab))
            t2$getColumn("neg")$setSuperTitle(jmvcore::format(.('Reference standard: {r}'), r = cnt$refLab))
            n <- a + b + c + d
            pct <- function(x, den) akmFmtPct(if (den > 0) x / den else NA, .('{}%'))
            cells <- list(
                pos = list(lab = jmvcore::format(.('{t} positive'), t = cnt$testLab), v = c(a, b)),
                neg = list(lab = jmvcore::format(.('{t} negative'), t = cnt$testLab), v = c(c, d)),
                tot = list(lab = .('Total'), v = c(a + c, b + d)))
            colTot <- c(a + c, b + d, n)
            for (key in names(cells)) {
                v <- c(cells[[key]]$v, sum(cells[[key]]$v))
                akmAddRow(t2, rowKey = key, values = list(row = cells[[key]]$lab, pos = as.character(v[1]),
                                                      neg = as.character(v[2]), total = as.character(v[3])))
                if (key != "pos")
                    t2$addFormat(rowKey = key, col = 1, jmvcore::Cell.BEGIN_GROUP)
                if (o$rowPct) {
                    k <- paste0(key, "_row")
                    akmAddRow(t2, rowKey = k, values = list(row = .('% within row'), pos = pct(v[1], v[3]),
                                                        neg = pct(v[2], v[3]), total = pct(v[3], v[3])))
                    t2$addFormat(rowKey = k, col = 1, jmvcore::Cell.INDENTED)
                }
                if (o$colPct) {
                    k <- paste0(key, "_col")
                    akmAddRow(t2, rowKey = k, values = list(row = .('% within column'), pos = pct(v[1], colTot[1]),
                                                        neg = pct(v[2], colTot[2]), total = pct(v[3], colTot[3])))
                    t2$addFormat(rowKey = k, col = 1, jmvcore::Cell.INDENTED)
                }
            }
            if (o$rowPct || o$colPct)
                t2$setNote("pct", .('Under Positive: the row % of the positive row is the PPV and the column % is the sensitivity. Under Negative: the row % of the negative row is the NPV and the column % is the specificity.'))
            t2$setNote("cells", .('Cells: a = true positive, b = false positive (upper row); c = false negative, d = true negative (lower row).'))
            if (private$.mode == "data")
                t2$setNote("lv", jmvcore::format(.('Positive levels — index test: {t}; reference standard: {r}.'),
                                                 t = cnt$testPos, r = cnt$refPos))
            # audit C14: more than two levels are merged into "positive" vs "all others"
            if (length(cnt$refOther) > 1)
                t2$setNote("merge", jmvcore::format(.('The reference standard has more than two levels: {pos} is compared with all other levels combined ({other}).'),
                                                    pos = cnt$refPos, other = paste(cnt$refOther, collapse = ", ")))
            if (length(cnt$testOther) > 1)
                t2$setNote("mergeT", jmvcore::format(.('The index test has more than two levels: {pos} is counted as positive, all other levels ({other}) as negative.'),
                                                     pos = cnt$testPos, other = paste(cnt$testOther, collapse = ", ")))

            mt <- private$.R$metrics
            akmFillMetrics(self, mt, m, o$percent, lvl, !is.null(prev))
            mt$setNote("ci", if (o$ciMethod == "exact")
                .('Proportions: exact Clopper-Pearson intervals; likelihood ratios and DOR: log method.')
                else .('Proportions: Wilson intervals; likelihood ratios and DOR: log method.'))

            # post-test probability
            pt <- private$.R$posttest
            fromTable <- o$pretestMode != "custom"
            pre <- if (fromTable) (a + c) / (a + b + c + d) else o$pretest
            # 0.4.41: post-test probabilities use the uncorrected LRs; the LR column shows
            # the LR actually used (the corrected one only where the raw LR is infinite)
            lrpUse <- if (is.finite(m$lrpRaw)) m$lrpRaw else m$lrp[1]
            lrnUse <- if (is.finite(m$lrnRaw)) m$lrnRaw else m$lrn[1]
            akmAddRow(pt, rowKey = "pos", values = list(result = .('Positive'), pre = akmFmtPct(pre, .('{}%')),
                                                    lr = lrpUse, post = akmFmtPct(akmPostTest(pre, m$lrpRaw), .('{}%'))))
            akmAddRow(pt, rowKey = "neg", values = list(result = .('Negative'), pre = akmFmtPct(pre, .('{}%')),
                                                    lr = lrnUse, post = akmFmtPct(akmPostTest(pre, m$lrnRaw), .('{}%'))))
            pt$setNote("bayes", .('Post-test odds = pre-test odds × likelihood ratio.'))
            if (isTRUE(m$zeroCorrected))
                pt$setNote("zero", .('A cell is zero: post-test probabilities use the uncorrected likelihood ratios, so they match the sensitivity and specificity shown; the LR table above adds 0.5 to every cell.'))
            pt$setNote("pre", if (fromTable) .('Pre-test probability = prevalence in the 2×2 table, (a + c) / n. Choose "Enter manually" to use another value.')
                              else .('Pre-test probability entered manually.'))
            # audit C13: predictive values for a specified prevalence but post-test
            # probabilities from the sample prevalence would disagree without a word
            if (fromTable && o$prevMode == "custom")
                pt$setNote("prevdiff", jmvcore::format(.('The predictive values above use the specified prevalence ({p}), this table the prevalence of the sample; enter {p} manually as the pre-test probability to make them agree.'),
                                                       p = akmFmtPct(o$prevalence, .('{}%'))))

            if (o$showReport)
                private$.R$report$setContent(private$.report(cnt, m, lvl, pre, fromTable))
            if (o$fagan)
                private$.R$faganPlot$setState(list(pre = pre,
                    lrp = if (is.finite(m$lrpRaw) && m$lrpRaw > 0) m$lrpRaw else m$lrp[1],
                    lrn = if (is.finite(m$lrnRaw) && m$lrnRaw > 0) m$lrnRaw else m$lrn[1]))
            list(cnt = cnt, m = m)
        },

        .countsFromData = function() {
            o <- self$options
            x <- self$data[[private$.test]]
            y <- self$data[[o$ref]]
            ok <- !is.na(x) & !is.na(y)
            x <- droplevels(as.factor(x[ok]))
            y <- droplevels(as.factor(y[ok]))
            if (nlevels(x) < 2 || nlevels(y) < 2)
                jmvcore::reject(.('The index test and the reference standard must each have at least two levels.'))
            tp <- if (!is.null(o$testPos) && o$testPos %in% levels(x)) o$testPos else akmPositiveLevel(levels(x))
            rp <- if (!is.null(o$refPos) && o$refPos %in% levels(y)) o$refPos else utils::tail(levels(y), 1)
            tpos <- x == tp
            dpos <- y == rp
            list(a = sum(tpos & dpos), b = sum(tpos & !dpos), c = sum(!tpos & dpos), d = sum(!tpos & !dpos),
                 testLab = private$.test, refLab = o$ref, testPos = tp, refPos = rp,
                 testOther = setdiff(levels(x), tp), refOther = setdiff(levels(y), rp))
        },

        .report = function(cnt, m, lvl, pre, fromTable) {
            o <- self$options
            s1 <- jmvcore::format(.('Taking {ref} as the reference standard, {test} showed {metrics}.'),
                ref = cnt$refLab, test = cnt$testLab, metrics = akmDiagSentence(self, m, lvl))
            s2 <- jmvcore::format(.('For a patient with a pre-test probability of {pre}{src}, a positive result raises the probability of disease to {pp}, and a negative result lowers it to {pn}.'),
                pre = akmFmtPct(pre, .('{}%')), src = if (fromTable) .(' (the prevalence in this sample)') else "",
                pp = akmFmtPct(akmPostTest(pre, m$lrpRaw), .('{}%')),
                pn = akmFmtPct(akmPostTest(pre, m$lrnRaw), .('{}%')))
            if (!is.na(m$nnd[1]))
                s2 <- paste(s2, jmvcore::format(.('The number needed to diagnose was {nnd} and the number needed to misdiagnose was {nnm}.'),
                                                nnd = akmFmt(m$nnd[1], 1), nnm = akmFmt(m$nnm[1], 1)))
            s3 <- if (o$prevMode == "custom")
                jmvcore::format(.('Predictive values were calculated for a prevalence of {p} from the sensitivity and specificity (Bayes’ theorem, logit confidence interval).'), p = akmFmtPct(o$prevalence, .('{}%')))
            else .('Predictive values depend on the prevalence in the study sample; likelihood ratios are preferred for clinical interpretation.')
            s0 <- jmvcore::format(.('Methods: the diagnostic accuracy of {test} was assessed against {ref} as the reference standard. Sensitivity, specificity and predictive values are given with {ci}% confidence intervals ({m}), likelihood ratios and the diagnostic odds ratio with log-method intervals; post-test probabilities were obtained from the likelihood ratios (Bayes’ theorem, Fagan nomogram).'),
                test = cnt$testLab, ref = cnt$refLab, ci = round(100 * lvl, 1),
                m = if (o$ciMethod == "wilson") "Wilson" else .('exact Clopper-Pearson'))
            paste0("<div style='line-height:1.5;border:1px solid #d7ecf7;border-radius:6px;padding:10px 14px'>",
                   "<p>", akmEsc(s0), "</p><p>", akmEsc(s1), "</p><p>", akmEsc(s2), "</p><p>", akmEsc(s3), "</p>",
                   "<p style='font-size:80%;color:#8A8FA3;margin-bottom:0'>",
                   akmEsc(.('Template text: check it against your study and edit before use.')), "</p></div>")
        },

        .fagan = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            print(akmFaganPlot(self, st$pre, st$lrp, st$lrn))
            TRUE
        }
)
