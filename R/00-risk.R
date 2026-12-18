
# Shared implementation of the risk analyses:
#   risk       (from data: exposure and outcome variables)
#   riskhesap  (calculator: the four cell counts are typed in)
# default exposed category: one that means "present" (Var, Evet, Yes, 1 ...), else the last one
akmPositiveLevel <- function(lv) {
    pos <- c("var", "evet", "yes", "1", "present", "positive", "pozitif", "+", "pos", "exposed", "maruz", "true", "e",
             "abnormal", "anormal")
    hit <- lv[tolower(trimws(lv)) %in% pos]
    if (length(hit) > 0) hit[1] else utils::tail(lv, 1)
}

akmRiskPrivate <- function() list(

    # several exposures (data mode): .R is the results group being filled, .exp its exposure
    .R = NULL,
    .exp = NULL,

    .init = function() {
        o <- self$options
        if (private$.mode == "data" && (length(o$exposures) == 0 || is.null(o$outcome))) {
            self$results$instructions$setVisible(TRUE)
            self$results$instructions$setContent(paste0(
                "<ul style='line-height:1.5'><li>",
                akmEsc(.('Exposures / treatments: one or more grouping variables (e.g. smoker / non-smoker, drug / placebo); each is analysed against the outcome and summarised in one table.')),
                "</li><li>", akmEsc(.('Outcome: the event variable (e.g. died / survived); select the event level.')),
                "</li><li>", akmEsc(.('Exposed level: the name of the exposed (treatment) category; if it is empty or not found, a category meaning present (Var, Evet, Yes, 1) or else the last category is used.')),
                "</li></ul><p>", akmEsc(.('Prospective cohort and randomised trials: RR, risk difference and NNT. Retrospective and case-control studies: OR.')),
                "</p><p>", akmEsc(.('To type the four cell counts instead, use Relationship, Agreement and Risk ▸ Risk Manual Calculator (2×2).')), "</p>"))
            for (nm in c("summary", "forestAll", "exposures"))
                self$results[[nm]]$setVisible(FALSE)
        }
    },

    .counts = function() {
        o <- self$options
        if (private$.mode == "counts")
            return(list(a = o$a, b = o$b, c = o$c, d = o$d,
                        expLab = .('Exposed'), unexpLab = .('Unexposed'),
                        eventLab = .('Event'), noEventLab = .('No event'), outName = .('the event'),
                        expName = .('the exposed'), unexpName = .('the unexposed')))
        x <- self$data[[private$.exp]]
        y <- self$data[[o$outcome]]
        ok <- !is.na(x) & !is.na(y)
        x <- droplevels(as.factor(x[ok]))
        y <- droplevels(as.factor(y[ok]))
        if (nlevels(x) < 2 || nlevels(y) < 2)
            jmvcore::reject(.('The exposure and the outcome must each have at least two levels.'))
        ep <- if (!is.null(o$exposurePos) && o$exposurePos %in% levels(x)) o$exposurePos else akmPositiveLevel(levels(x))
        op <- if (!is.null(o$outcomePos) && o$outcomePos %in% levels(y)) o$outcomePos else utils::tail(levels(y), 1)
        ex <- x == ep
        ev <- y == op
        other <- function(lv, pos) {
            rest <- setdiff(lv, pos)
            if (length(rest) == 1) rest else jmvcore::format(.('not {x}'), x = pos)
        }
        list(a = sum(ex & ev), b = sum(ex & !ev), c = sum(!ex & ev), d = sum(!ex & !ev),
             expLab = ep, unexpLab = other(levels(x), ep), eventLab = op, noEventLab = other(levels(y), op),
             outName = paste0(o$outcome, " = ", op), expName = ep, unexpName = other(levels(x), ep),
             multiExp = nlevels(x) > 2, multiOut = nlevels(y) > 2)
    },

    .run = function() {
        o <- self$options
        if (private$.mode == "counts") {
            private$.R <- self$results
            private$.runOne()
            return()
        }
        if (length(o$exposures) == 0 || is.null(o$outcome))
            return()
        out <- list()
        arr <- self$results$exposures
        for (ex in o$exposures) {
            private$.exp <- ex
            private$.R <- arr$get(key = ex)
            out[[ex]] <- tryCatch(private$.runOne(), error = function(e) {
                private$.R$setError(conditionMessage(e))
                list(error = conditionMessage(e))
            })
        }
        private$.fillSummary(out)
    },

    # all exposures in one table (and one forest plot of RR or OR)
    .fillSummary = function(out) {
        o <- self$options
        tb <- self$results$summary
        cohort <- o$design == "cohort"
        ci <- function(v, pct = FALSE) {
            f <- if (pct) function(x) akmFmtPct(x, .('{}%')) else function(x) akmFmt(x, 2)
            paste0(f(v[1]), " (", f(v[2]), " to ", f(v[3]), ")")
        }
        ps <- vapply(out, function(x) if (is.null(x$tst)) NA_real_ else x$tst$p, 0)
        q <- if (sum(!is.na(ps)) > 1) stats::p.adjust(ps, "BH") else rep(NA_real_, length(ps))
        fr <- data.frame()
        for (j in seq_along(out)) {
            x <- out[[j]]
            key <- names(out)[j]
            if (!is.null(x$error)) {
                akmAddRow(tb, rowKey = key, values = list(var = key, cmp = x$error))
                next
            }
            k <- x$k
            rm <- x$rm
            akmAddRow(tb, rowKey = key, values = list(
                var = key, cmp = paste0(k$expLab, " vs ", k$unexpLab), n = k$a + k$b + k$c + k$d,
                r1 = if (cohort) akmFmtPct(rm$r1[1], .('{}%')) else "", r0 = if (cohort) akmFmtPct(rm$r0[1], .('{}%')) else "",
                rr = if (cohort) ci(rm$rr) else "", rd = if (cohort) ci(rm$rd, TRUE) else "", or = ci(rm$or),
                p = if (is.na(ps[j])) "" else ps[j], q = if (is.na(q[j])) "" else q[j]))
            est <- if (cohort) rm$rr else rm$or
            fr <- rbind(fr, data.frame(m = key, est = est[1], lo = est[2], hi = est[3]))
        }
        for (cn in c("r1", "r0", "rr", "rd"))
            tb$getColumn(cn)$setVisible(cohort)
        tb$getColumn("q")$setVisible(length(out) > 1)
        lvl <- o$ciWidth / 100
        tb$setNote("ci", jmvcore::format(.('Values with {ci}% confidence intervals; the exposed category is compared with the others, for the outcome {out}.'),
                                         ci = round(100 * lvl, 1), out = o$outcome))
        if (length(out) > 1)
            tb$setNote("q", jmvcore::format(.('q: p corrected for testing {n} {what} (Benjamini-Hochberg false discovery rate).'),
                                            n = length(out), what = .('exposures')))
        if (o$showPlot && nrow(fr) > 0) {
            fr$m <- paste0(fr$m, if (cohort) " (RR)" else " (OR)")
            self$results$forestAll$setState(list(rows = fr, ci = round(100 * lvl, 1)))
            self$results$forestAll$setSize(600, 120 + 55 * nrow(fr))
        } else {
            self$results$forestAll$setVisible(FALSE)
        }
    },

    .runOne = function() {
        o <- self$options
        k <- private$.counts()
        a <- k$a; b <- k$b; c <- k$c; d <- k$d
        if (a + b == 0 || c + d == 0)
            jmvcore::reject(.('Both the exposed and the unexposed group need cases.'))
        lvl <- o$ciWidth / 100
        cohort <- o$design == "cohort"
        rm <- akmRiskMeasures(a, b, c, d, lvl, o$rdMethod)
        ciTitle <- jmvcore::format(.('{ci}% confidence interval'), ci = round(100 * lvl, 1))

        # ---- 2x2 table
        t2 <- private$.R$table2x2
        t2$getColumn("ev")$setTitle(k$eventLab)
        t2$getColumn("noev")$setTitle(k$noEventLab)
        outTitle <- if (private$.mode == "data") o$outcome else .('Outcome')
        t2$getColumn("ev")$setSuperTitle(outTitle)
        t2$getColumn("noev")$setSuperTitle(outTitle)
        pc <- function(x, n) akmFmtPct(if (n > 0) x / n else NA, .('{}%'))
        n1 <- a + b; n0 <- c + d; e1 <- a + c; e0 <- b + d; N <- n1 + n0
        rows <- list(exp = list(lab = k$expLab, v = c(a, b)), unexp = list(lab = k$unexpLab, v = c(c, d)),
                     tot = list(lab = .('Total'), v = c(e1, e0)))
        colTot <- c(e1, e0, N)
        if (!cohort)
            t2$getColumn("risk")$setVisible(FALSE)
        for (key in names(rows)) {
            v <- c(rows[[key]]$v, sum(rows[[key]]$v))
            akmAddRow(t2, rowKey = key, values = list(row = rows[[key]]$lab, ev = as.character(v[1]),
                                                  noev = as.character(v[2]), total = as.character(v[3]),
                                                  risk = if (cohort) pc(v[1], v[3]) else ""))
            if (key == "tot" || (key == "unexp" && (isTRUE(o$rowPct) || isTRUE(o$colPct))))
                t2$addFormat(rowKey = key, col = 1, jmvcore::Cell.BEGIN_GROUP)
            if (isTRUE(o$rowPct)) {
                kk <- paste0(key, "_row")
                akmAddRow(t2, rowKey = kk, values = list(row = .('% within row'), ev = pc(v[1], v[3]),
                                                     noev = pc(v[2], v[3]), total = pc(v[3], v[3]), risk = ""))
                t2$addFormat(rowKey = kk, col = 1, jmvcore::Cell.INDENTED)
            }
            if (isTRUE(o$colPct)) {
                kk <- paste0(key, "_col")
                akmAddRow(t2, rowKey = kk, values = list(row = .('% within column'), ev = pc(v[1], colTot[1]),
                                                     noev = pc(v[2], colTot[2]), total = pc(v[3], colTot[3]), risk = ""))
                t2$addFormat(rowKey = kk, col = 1, jmvcore::Cell.INDENTED)
            }
        }
        if (cohort)
            t2$setNote("risk", .('Risk = number of events / number of cases in the row (the row % of the event column).'))
        else
            t2$setNote("risk", .('Case-control design: compare the column percentages (exposure among cases and among controls); risks cannot be estimated.'))
        if (isTRUE(k$multiExp))
            t2$setNote("mx", .('The exposure has more than two levels: the selected level is compared with all other levels.'))
        if (isTRUE(k$multiOut))
            t2$setNote("mo", .('The outcome has more than two levels: the selected event level is compared with all other levels.'))

        # ---- measures
        mt <- private$.R$measures
        mt$getColumn("lower")$setSuperTitle(ciTitle)
        mt$getColumn("upper")$setSuperTitle(ciTitle)
        add <- function(key, label, v, pct = FALSE) {
            f <- if (pct) 100 else 1
            akmAddRow(mt, rowKey = key, values = list(measure = label, value = f * v[1], lower = f * v[2], upper = f * v[3]))
        }
        nnt <- NULL
        if (cohort) {
            add("r1", jmvcore::format(.('Risk in {g} (%)'), g = k$expName), rm$r1, TRUE)
            add("r0", jmvcore::format(.('Risk in {g} (%)'), g = k$unexpName), rm$r0, TRUE)
            rd <- rm$rd
            if (rd[1] < 0) add("rd", .('Absolute risk reduction, ARR (%)'), -rd[c(1, 3, 2)], TRUE)
            else if (rd[1] > 0) add("rd", .('Absolute risk increase, ARI (%)'), rd, TRUE)
            else add("rd", .('Risk difference (%)'), rd, TRUE)
            mt$addFormat(rowKey = "rd", col = 1, jmvcore::Cell.BEGIN_GROUP)
            add("rr", .('Relative risk (RR)'), rm$rr)
            if (isTRUE(rm$noContrast)) add("rrr", .('Relative risk reduction, RRR (%)'), rep(NA_real_, 3), TRUE)
            else if (rm$rr[1] < 1) add("rrr", .('Relative risk reduction, RRR (%)'), 1 - rm$rr[c(1, 3, 2)], TRUE)
            else add("rrr", .('Relative risk increase, RRI (%)'), rm$rr - 1, TRUE)
            add("or", .('Odds ratio (OR)'), rm$or)
            if (isTRUE(rm$noContrast))
                mt$setNote("none", .('The outcome does not vary (no events at all, or events in everyone): RR and OR cannot be estimated.'))
            nnt <- akmNNT(rm$rd, harmful = o$eventType == "harmful")
            lab <- if (nnt$type == "benefit") .('Number needed to treat, NNT (benefit)') else .('Number needed to harm, NNH')
            akmAddRow(mt, rowKey = "nnt", values = list(measure = lab, value = nnt$nnt, lower = nnt$lower, upper = nnt$upper))
            mt$addFormat(rowKey = "nnt", col = 1, jmvcore::Cell.BEGIN_GROUP)
            if (nnt$crosses)
                mt$addFootnote(rowKey = "nnt", col = "lower", jmvcore::format(
                    .('The CI of the risk difference includes 0: NNT (benefit) {b} … ∞ … NNH (harm) {h}.'),
                    b = akmFmt(nnt$nntb, 1), h = akmFmt(nnt$nnth, 1)))
            mt$setNote("m", jmvcore::format(.('Risk difference CI: {m}; RR and OR: log method; NNT = 1 / |risk difference| (Altman 1998), round up when reporting.'),
                                            m = if (o$rdMethod == "wald") "Wald" else "Newcombe"))
        } else {
            add("or", .('Odds ratio (OR)'), rm$or)
            mt$setNote("cc", .('In a case-control design risks, RR, risk difference and NNT cannot be estimated; the OR is reported.'))
        }
        if (rm$rrCorrected && cohort)
            mt$setNote("zero", .('An event cell (a or c) is zero: 0.5 was added to every cell for the RR and the OR.'))
        else if (rm$orCorrected)
            mt$setNote("zero", if (cohort) .('A cell is zero: 0.5 was added to every cell for the OR; the RR needed no correction.')
                               else .('A cell contains zero: 0.5 was added to every cell to compute the ratios.'))

        # ---- tests (Fisher's exact test is reported when an expected count is below 5)
        tab <- matrix(c(a, c, b, d), 2)
        # 2 x 2 table: chi-square with Yates continuity correction (course decision 2026-11-01)
        ch <- suppressWarnings(stats::chisq.test(tab, correct = TRUE))
        fi <- stats::fisher.test(tab)
        useF <- any(ch$expected < 5)
        tst <- list(p = if (useF) fi$p.value else ch$p.value,
                    name = if (useF) .("Fisher's exact test") else .('the chi-square test with Yates continuity correction'))
        if (o$showTests) {
            tt <- private$.R$tests
            chiOK <- is.finite(ch$statistic)   # a margin of 0 leaves the chi-square undefined
            akmAddRow(tt, rowKey = "chi", values = list(test = .('Chi-square (Yates continuity correction)'),
                                                    stat = if (chiOK) unname(ch$statistic) else NA,
                                                    df = if (chiOK) 1 else "", p = if (chiOK) ch$p.value else NA))
            akmAddRow(tt, rowKey = "fisher", values = list(test = .("Fisher's exact test"), stat = "", df = "", p = fi$p.value))
            if (any(ch$expected < 5))
                tt$setNote("exp", .('At least one expected count is below 5: report Fisher’s exact test.'))
        }

        if (o$showReport)
            private$.R$report$setContent(private$.report(k, rm, nnt, lvl, cohort, tst))
        if (o$showPlot && isTRUE(rm$noContrast)) {
            private$.R$forest$setVisible(FALSE)
        } else if (o$showPlot) {
            rows <- if (cohort)
                data.frame(m = c("RR", "OR"), est = c(rm$rr[1], rm$or[1]), lo = c(rm$rr[2], rm$or[2]), hi = c(rm$rr[3], rm$or[3]))
            else data.frame(m = "OR", est = rm$or[1], lo = rm$or[2], hi = rm$or[3])
            private$.R$forest$setState(list(rows = rows, ci = round(100 * lvl, 1)))
            private$.R$forest$setSize(560, 120 + 70 * nrow(rows))
        }
        list(k = k, rm = rm, tst = tst)
    },

    .report = function(k, rm, nnt, lvl, cohort, tst) {
        o <- self$options
        ci <- round(100 * lvl, 1)
        f2 <- function(x) akmFmt(x, 2)
        pc <- function(x) akmFmtPct(x, .('{}%'))
        s <- if (cohort) {
            jmvcore::format(.('Methods: the risk of {out} was compared between {e} and {u}. The relative risk (RR) and odds ratio (OR) are given with {ci}% confidence intervals (log method), the risk difference with the {rd} interval and the NNT/NNH by Altman’s method; the groups were compared with {test}.'),
                out = k$outName, e = k$expName, u = k$unexpName, ci = ci,
                rd = if (o$rdMethod == "wald") "Wald" else "Newcombe", test = tst$name)
        } else {
            jmvcore::format(.('Methods: case-control design; the odds of exposure were compared between cases and controls. The odds ratio (OR) is given with its {ci}% confidence interval (log method); the groups were compared with {test}. Risks, RR and NNT cannot be estimated in a case-control design.'),
                ci = ci, test = tst$name)
        }
        if (cohort) {
            s <- c(s, jmvcore::format(.('The risk of {out} was {r1} in {e} and {r0} in {u} ({test}: {p}).'),
                out = k$outName, r1 = pc(rm$r1[1]), e = k$expName,
                r0 = pc(rm$r0[1]), u = k$unexpName, test = tst$name, p = akmFmtP(tst$p)))
            s <- c(s, jmvcore::format(.('The absolute risk difference was {rd} ({ci}% CI {lo} to {hi}).'),
                rd = pc(rm$rd[1]), ci = ci, lo = pc(rm$rd[2]), hi = pc(rm$rd[3])))
            rr <- rm$rr
            # 0.4.41: the verdict follows the P value of the reported test; the CI can
            # disagree near the threshold, and a note then says so
            sig <- tst$p < 1 - lvl
            s <- c(s, if (isTRUE(rm$noContrast)) {
                .('The outcome did not vary (no events at all, or events in everyone), so the RR and OR cannot be estimated; report the risks and their difference.')
            } else if (rm$rrCorrected) {
                jmvcore::format(.('Because one group had no events, the RR could only be calculated after adding 0.5 to every cell (RR = {rr}, {ci}% CI {lo}–{hi}); it is not reliable for direction or size, so report the risk difference.'),
                                rr = f2(rr[1]), ci = ci, lo = f2(rr[2]), hi = f2(rr[3]))
            } else if (sig && rr[1] >= 1) {
                jmvcore::format(.('Risk was {x} times higher in the exposed (RR = {rr}, {ci}% CI {lo}–{hi}).'),
                                x = f2(rr[1]), rr = f2(rr[1]), ci = ci, lo = f2(rr[2]), hi = f2(rr[3]))
            } else if (sig) {
                jmvcore::format(.('Risk was {x} lower in the exposed (RR = {rr}, {ci}% CI {lo}–{hi}).'),
                                x = akmFmtPct(1 - rr[1], .('{}%')), rr = f2(rr[1]), ci = ci, lo = f2(rr[2]), hi = f2(rr[3]))
            } else {
                jmvcore::format(.('No statistically significant difference in risk was shown between the groups (RR = {rr}, {ci}% CI {lo}–{hi}).'),
                                rr = f2(rr[1]), ci = ci, lo = f2(rr[2]), hi = f2(rr[3]))
            })
            if (!isTRUE(rm$noContrast) && ((rm$rd[2] > 0 || rm$rd[3] < 0) != sig || (!rm$rrCorrected && (rr[2] > 1 || rr[3] < 1) != sig)))
                s <- c(s, .('The P value and the confidence interval come from different methods and disagree near the threshold in these data; the result is borderline: report the P value together with the confidence interval.'))
            if (!is.null(nnt) && is.finite(nnt$nnt)) {
                s <- c(s, if (nnt$crosses) {
                    jmvcore::format(.('The confidence interval of the risk difference includes 0, so the confidence interval of the NNT passes through infinity (NNT (benefit) {b} … ∞ … NNH (harm) {h}).'),
                                    b = akmFmt(nnt$nntb, 1), h = akmFmt(nnt$nnth, 1))
                } else if (nnt$type == "benefit") {
                    jmvcore::format(.('For every {n} people treated (exposed), one additional favourable outcome is obtained (NNT = {n}, {ci}% CI {lo}–{hi}).'),
                                    n = akmCeil(nnt$nnt), ci = ci, lo = akmCeil(nnt$lower), hi = akmCeil(nnt$upper))
                } else {
                    jmvcore::format(.('For every {n} people treated (exposed), one additional unfavourable outcome occurs (NNH = {n}, {ci}% CI {lo}–{hi}).'),
                                    n = akmCeil(nnt$nnt), ci = ci, lo = akmCeil(nnt$lower), hi = akmCeil(nnt$upper))
                })
            }
        } else {
            or <- rm$or
            s <- c(s, jmvcore::format(.('Exposure was present in {r1} of cases and {r0} of controls ({test}: {p}).'),
                r1 = pc(k$a / (k$a + k$c)), r0 = pc(k$b / (k$b + k$d)), test = tst$name, p = akmFmtP(tst$p)))
            sig <- tst$p < 1 - lvl
            s <- c(s, if (rm$orCorrected) {
                jmvcore::format(.('Because a cell is zero, the OR could only be calculated after adding 0.5 to every cell (OR = {or}, {ci}% CI {lo}–{hi}); its size is not reliable, so base the interpretation on the P value.'),
                                or = f2(or[1]), ci = ci, lo = f2(or[2]), hi = f2(or[3]))
            } else if (sig && or[1] >= 1) {
                jmvcore::format(.('The odds of exposure were {x} times higher in cases than in controls (OR = {or}, {ci}% CI {lo}–{hi}).'),
                                x = f2(or[1]), or = f2(or[1]), ci = ci, lo = f2(or[2]), hi = f2(or[3]))
            } else if (sig) {
                jmvcore::format(.('The odds of exposure were lower in cases than in controls (OR = {or}, {ci}% CI {lo}–{hi}).'),
                                or = f2(or[1]), ci = ci, lo = f2(or[2]), hi = f2(or[3]))
            } else {
                jmvcore::format(.('No statistically significant difference in exposure was shown between cases and controls (OR = {or}, {ci}% CI {lo}–{hi}).'),
                                or = f2(or[1]), ci = ci, lo = f2(or[2]), hi = f2(or[3]))
            })
            if (!rm$orCorrected && (or[2] > 1 || or[3] < 1) != sig)
                s <- c(s, .('The P value and the confidence interval come from different methods and disagree near the threshold in these data; the result is borderline: report the P value together with the confidence interval.'))
        }
        paste0("<div style='line-height:1.5;border:1px solid #d7ecf7;border-radius:6px;padding:10px 14px'>",
               paste0("<p>", akmEsc(s), "</p>", collapse = ""),
               "<p style='font-size:80%;color:#8A8FA3;margin-bottom:0'>",
               akmEsc(.('Template text: check it against your study and edit before use.')), "</p></div>")
    },

    .forest = function(image, ggtheme, theme, ...) {
        st <- image$state
        if (is.null(st))
            return(FALSE)
        df <- st$rows
        df$m <- factor(df$m, levels = rev(df$m))
        df$lab <- paste0(akmFmtVec(df$est), " (", akmFmtVec(df$lo), "–", akmFmtVec(df$hi), ")")
        p <- ggplot2::ggplot(df, ggplot2::aes(y = m, x = est)) +
            ggplot2::geom_vline(xintercept = 1, linetype = "dashed", colour = akmCol$grey) +
            ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi), width = 0.18, orientation = "y",
                                   colour = akmCol$dark, linewidth = 0.9) +
            ggplot2::geom_point(shape = 15, size = 4, colour = akmCol$primary) +
            ggplot2::geom_text(ggplot2::aes(label = lab), vjust = -1.2, size = 3.8, colour = akmCol$dark) +
            ggplot2::scale_x_log10() +
            ggplot2::labs(x = jmvcore::format(.('Ratio (log scale) with {ci}% CI'), ci = st$ci), y = NULL)
        print(p + akmTheme(ggtheme))
        TRUE
    })
