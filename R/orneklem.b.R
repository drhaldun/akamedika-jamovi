
orneklemClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "orneklemClass",
    inherit = orneklemBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = list(

        .run = function() {
            o <- self$options
            sides <- if (o$sides == "two") 2 else 1
            res <- switch(o$type,
                twomeans = private$.twomeans(sides),
                paired = private$.paired(sides),
                anova = private$.anova(),
                twoprops = private$.twoprops(sides),
                chisq = private$.chisq(),
                corr = private$.corr(sides),
                oneprop = private$.oneprop(),
                onemean = private$.onemean(),
                diag = private$.diag(),
                auc = private$.auc(sides),
                survival = private$.survival(sides))

            inp <- self$results$inputs
            common <- if (res$precision) {
                list(list(.('Confidence level'), private$.pc(1 - o$alpha)))
            } else {
                list(list(.('Significance level (α)'), private$.ad(o$alpha, 2, 4)),
                     list(.('Power (1 − β)'), private$.pc(o$power)),
                     if (!isTRUE(res$omnibus)) list(.('Hypothesis'), if (sides == 2) .('Two-sided') else .('One-sided')))
            }
            all <- Filter(Negate(is.null), c(common, res$inputs))
            for (i in seq_along(all))
                inp$addRow(rowKey = i, values = list(param = all[[i]][[1]], value = all[[i]][[2]]))
            if (!is.null(res$inputNote))
                inp$setNote("n", res$inputNote)

            tab <- self$results$result
            keep <- 1 - o$dropout / 100
            # group rows are inflated one by one; totals are the sum of the
            # inflated groups; event counts are not inflated
            adjs <- vapply(res$rows, function(rw) {
                if (isTRUE(rw$noDropout) || isTRUE(rw$sumOf)) NA_real_ else akmCeil(rw$n / keep)
            }, numeric(1))
            comp <- !vapply(res$rows, function(rw) isTRUE(rw$noDropout) || isTRUE(rw$sumOf), logical(1))
            wts <- vapply(res$rows, function(rw) if (is.null(rw$weight)) 1 else rw$weight, numeric(1))
            totalAdj <- NA
            for (i in seq_along(res$rows)) {
                rw <- res$rows[[i]]
                adj <- if (isTRUE(rw$sumOf)) sum(adjs[comp] * wts[comp]) else adjs[i]
                tab$addRow(rowKey = i, values = list(label = rw$label, n = rw$n, nAdj = adj))
                if (isTRUE(rw$bold)) {
                    tab$addFormat(rowKey = i, col = 1, jmvcore::Cell.BEGIN_GROUP)
                    totalAdj <- adj
                }
            }
            tab$setNote("drop", jmvcore::format(.('Dropout allowance: n / (1 − {d}%), rounded up.'), d = o$dropout))
            if (!is.null(res$method))
                tab$setNote("m", res$method)

            self$results$report$setContent(private$.wrap(res$report, totalAdj))
            if (o$showPlot && !is.null(res$plot)) {
                self$results$plot$setState(res$plot)
                if (res$precision)
                    self$results$plot$setTitle(.('Precision curve'))
            }
        },

        .alphaTxt = function(sides) {
            a <- private$.ad(self$options$alpha, 2, 4)
            if (sides == 0)
                return(jmvcore::format(.('a significance level of {a}'), a = a))
            jmvcore::format(.('{side} significance level of {a}'),
                side = if (sides == 2) .('a two-sided') else .('a one-sided'), a = a)
        },

        .wrap = function(txt, totalAdj) {
            o <- self$options
            if (o$dropout > 0 && !is.na(totalAdj))
                txt <- paste(txt, jmvcore::format(.('Allowing for {d}% dropout, a total of {n} participants should be recruited.'),
                                                  d = o$dropout, n = totalAdj))
            paste0("<div style='line-height:1.5;border:1px solid #d7ecf7;border-radius:6px;padding:10px 14px'><p>",
                   akmEsc(txt), "</p><p style='font-size:80%;color:#8A8FA3;margin-bottom:0'>",
                   akmEsc(.('Template text: check it against your study and edit before use.')), "</p></div>")
        },

        .powerCurve = function(fun, nReq, totalOf = identity, xlab = NULL) {
            hi <- max(10, ceiling(nReq * 2.2))
            ns <- unique(round(seq(2, hi, length.out = 120)))
            ns <- ns[ns >= 2]
            pw <- vapply(ns, function(n) tryCatch(fun(n), error = function(e) NA_real_), numeric(1))
            list(kind = "power", x = vapply(ns, totalOf, numeric(1)), y = pw,
                 n = totalOf(nReq), target = self$options$power,
                 xlab = if (is.null(xlab)) .('Total sample size') else xlab)
        },

        # percentages and numbers with as many decimals as the value needs, so that
        # 99.5% is not shown as 100% or an SD of 0.004 as 0.00 (audit 17.12.2026)
        .pc = function(x) {
            if (is.na(x)) return("—")
            d <- 0
            while (d < 3 && abs(round(100 * x, d) - 100 * x) > 1e-9) d <- d + 1
            akmFmtPct(x, .('{}%'), d)
        },
        .ad = function(x, dmin = 2, dmax = 4) {
            if (is.na(x)) return("—")
            d <- dmin
            while (d < dmax && abs(round(x, d) - x) > 1e-12) d <- d + 1
            akmFmt(x, d)
        },
        .solveN = function(fun, target, nmin = 2) {
            n <- akmSolveN(fun, target, nmin = nmin)
            private$.need(!is.na(n), .('The required sample size exceeds 10 million; check the effect size.'))
            n
        },

        .need = function(cond, msg) {
            if (!cond)
                jmvcore::reject(msg)
        },

        # ---------------------------------------------------------------- types
        .twomeans = function(sides) {
            o <- self$options
            delta <- o$mean2 - o$mean1
            private$.need(o$sd > 0, .('The standard deviation must be greater than zero.'))
            private$.need(delta != 0, .('The two means must differ.'))
            fun <- function(n) akmPowT2(n, o$ratio, delta, o$sd, o$alpha, sides)
            n1 <- private$.solveN(fun, o$power)
            n2 <- akmCeil(o$ratio * n1)
            d <- abs(delta) / o$sd
            list(precision = FALSE,
                 inputs = list(list(.('Mean of group 1'), private$.ad(o$mean1, 2)),
                               list(.('Mean of group 2'), private$.ad(o$mean2, 2)),
                               list(.('Common standard deviation'), private$.ad(o$sd, 2)),
                               list(.("Effect size (Cohen's d)"), private$.ad(d, 3)),
                               list(.('Allocation ratio (group 2 / group 1)'), private$.ad(o$ratio, 2))),
                 rows = list(list(label = .('Group 1'), n = n1),
                             list(label = .('Group 2'), n = n2),
                             list(label = .('Total'), n = n1 + n2, sumOf = TRUE, bold = TRUE)),
                 total = n1 + n2,
                 method = .('Independent samples t-test, exact calculation with the non-central t distribution.'),
                 report = jmvcore::format(.('To detect a difference of {diff} between two group means (mean {m1} vs {m2}, SD = {sd}; Cohen’s d = {d}) with {alpha} and {pw} power, at least {n1} participants are required in group 1 and {n2} in group 2 (total {N}).'),
                    diff = private$.ad(abs(delta), 2), m1 = private$.ad(o$mean1, 2), m2 = private$.ad(o$mean2, 2),
                    sd = private$.ad(o$sd, 2), d = private$.ad(d, 2), alpha = private$.alphaTxt(sides),
                    pw = private$.pc(o$power), n1 = n1, n2 = n2, N = n1 + n2),
                 plot = private$.powerCurve(fun, n1, function(n) n + akmCeil(o$ratio * n)))
        },

        .paired = function(sides) {
            o <- self$options
            private$.need(o$sdDiff > 0, .('The standard deviation must be greater than zero.'))
            private$.need(o$meanDiff != 0, .('The mean difference must not be zero.'))
            fun <- function(n) akmPowTpaired(n, o$meanDiff, o$sdDiff, o$alpha, sides)
            n <- private$.solveN(fun, o$power)
            dz <- abs(o$meanDiff) / o$sdDiff
            list(precision = FALSE,
                 inputs = list(list(.('Mean difference'), private$.ad(o$meanDiff, 2)),
                               list(.('SD of the differences'), private$.ad(o$sdDiff, 2)),
                               list(.("Effect size (Cohen's dz)"), akmFmt(dz, 3))),
                 rows = list(list(label = .('Participants (pairs)'), n = n, bold = TRUE)),
                 total = n,
                 method = .('Paired samples t-test, exact calculation with the non-central t distribution.'),
                 report = jmvcore::format(.('To detect a mean difference of {diff} between paired measurements (SD of differences = {sd}; Cohen’s dz = {d}) with {alpha} and {pw} power, at least {n} participants are required.'),
                    diff = private$.ad(abs(o$meanDiff), 2), sd = private$.ad(o$sdDiff, 2), d = akmFmt(dz, 2),
                    alpha = private$.alphaTxt(sides), pw = private$.pc(o$power), n = n),
                 plot = private$.powerCurve(fun, n, xlab = .('Number of participants')))
        },

        .anova = function() {
            o <- self$options
            fun <- function(n) akmPowAnova(n, o$groupsK, o$effectF, o$alpha)
            n <- private$.solveN(fun, o$power)
            N <- n * o$groupsK
            list(precision = FALSE, omnibus = TRUE,
                 inputs = list(list(.('Number of groups'), as.character(o$groupsK)),
                               list(.("Effect size (Cohen's f)"), private$.ad(o$effectF, 3))),
                 rows = list(list(label = .('Each group'), n = n, weight = o$groupsK),
                             list(label = .('Total'), n = N, sumOf = TRUE, bold = TRUE)),
                 total = N,
                 method = .('One-way ANOVA, non-central F distribution (equal group sizes).'),
                 inputNote = .("Cohen's f = SD of the group means / common SD (0.10 small, 0.25 medium, 0.40 large)."),
                 report = jmvcore::format(.('To detect an effect size of f = {f} among {k} groups with one-way ANOVA, with {alpha} and {pw} power, at least {n} participants per group (total {N}) are required.'),
                    f = private$.ad(o$effectF, 2), k = o$groupsK, alpha = private$.alphaTxt(0),
                    pw = private$.pc(o$power), n = n, N = N),
                 plot = private$.powerCurve(fun, n, function(n) n * o$groupsK))
        },

        .twoprops = function(sides) {
            o <- self$options
            private$.need(o$p1 != o$p2, .('The two proportions must differ.'))
            n1 <- akmCeil(akmNTwoProps(o$p1, o$p2, o$ratio, o$alpha, o$power, sides, o$continuity))
            n2 <- akmCeil(o$ratio * n1)
            h <- abs(2 * asin(sqrt(o$p1)) - 2 * asin(sqrt(o$p2)))
            # power curve on the same footing as n: with the continuity correction the
            # corrected n_c corresponds to the uncorrected n = (n_c − a)² / n_c (Fleiss)
            aCC <- (o$ratio + 1) / (2 * o$ratio * abs(o$p1 - o$p2))
            fun <- function(n) {
                if (isTRUE(o$continuity)) {
                    if (n <= aCC) return(0)
                    n <- (n - aCC)^2 / n
                }
                akmPowTwoProps(n, o$p1, o$p2, o$ratio, o$alpha, sides)
            }
            list(precision = FALSE,
                 inputs = list(list(.('Proportion in group 1'), private$.pc(o$p1)),
                               list(.('Proportion in group 2'), private$.pc(o$p2)),
                               list(.("Effect size (Cohen's h)"), private$.ad(h, 3)),
                               list(.('Allocation ratio (group 2 / group 1)'), private$.ad(o$ratio, 2)),
                               list(.('Continuity correction'), if (o$continuity) .('Yes') else .('No'))),
                 rows = list(list(label = .('Group 1'), n = n1),
                             list(label = .('Group 2'), n = n2),
                             list(label = .('Total'), n = n1 + n2, sumOf = TRUE, bold = TRUE)),
                 total = n1 + n2,
                 method = .('Comparison of two proportions (chi-square / z test), Fleiss formula.'),
                 report = jmvcore::format(.('To detect a difference between proportions of {p1} and {p2} with {alpha} and {pw} power, at least {n1} participants are required in group 1 and {n2} in group 2 (total {N}).'),
                    p1 = private$.pc(o$p1), p2 = private$.pc(o$p2), alpha = private$.alphaTxt(sides),
                    pw = private$.pc(o$power), n1 = n1, n2 = n2, N = n1 + n2),
                 plot = private$.powerCurve(fun, n1, function(n) n + akmCeil(o$ratio * n)))
        },

        .chisq = function() {
            o <- self$options
            fun <- function(N) akmPowChisq(N, o$effectW, o$dfChisq, o$alpha)
            N <- private$.solveN(fun, o$power)
            list(precision = FALSE, omnibus = TRUE,
                 inputs = list(list(.("Effect size (Cohen's w)"), private$.ad(o$effectW, 3)),
                               list(.('Degrees of freedom'), as.character(o$dfChisq))),
                 rows = list(list(label = .('Total'), n = N, bold = TRUE)),
                 total = N,
                 method = .('Chi-square test, non-central chi-square distribution.'),
                 inputNote = .("Cohen's w: 0.10 small, 0.30 medium, 0.50 large; df = (rows − 1) × (columns − 1)."),
                 report = jmvcore::format(.('To detect an effect size of w = {w} with a chi-square test (df = {df}), with {alpha} and {pw} power, a total of at least {N} participants is required.'),
                    w = private$.ad(o$effectW, 2), df = o$dfChisq, alpha = private$.alphaTxt(0),
                    pw = private$.pc(o$power), N = N),
                 plot = private$.powerCurve(fun, N))
        },

        .corr = function(sides) {
            o <- self$options
            private$.need(o$r != 0, .('The expected correlation must not be zero.'))
            fun <- function(N) akmPowCorr(N, o$r, o$alpha, sides)
            N <- private$.solveN(fun, o$power, nmin = 4)
            list(precision = FALSE,
                 inputs = list(list(.('Expected correlation (r)'), private$.ad(o$r, 2))),
                 rows = list(list(label = .('Total'), n = N, bold = TRUE)),
                 total = N,
                 method = .('Correlation coefficient, Fisher z transformation (H0: r = 0).'),
                 report = jmvcore::format(.('To detect a correlation of r = {r} with {alpha} and {pw} power, at least {N} participants are required.'),
                    r = private$.ad(o$r, 2), alpha = private$.alphaTxt(sides),
                    pw = private$.pc(o$power), N = N),
                 plot = private$.powerCurve(fun, N))
        },

        .oneprop = function() {
            o <- self$options
            z <- stats::qnorm(1 - o$alpha / 2)
            n0 <- z^2 * o$prop * (1 - o$prop) / o$margin^2
            n <- akmCeil(akmFPC(n0, o$population))
            ns <- seq(10, max(40, n * 2.2), length.out = 120)
            fpcF <- function(ns) if (o$population > 0) pmax(0, (o$population - ns) / (o$population - 1)) else 1
            if (o$population > 0) ns <- ns[ns <= o$population]
            ys <- z * sqrt(o$prop * (1 - o$prop) / ns * fpcF(ns))
            inputs <- list(list(.('Expected proportion'), private$.pc(o$prop)),
                           list(.('Margin of error'), paste0("±", private$.pc(o$margin))))
            if (o$population > 0)
                inputs[[3]] <- list(.('Population size'), as.character(o$population))
            list(precision = TRUE, inputs = inputs,
                 rows = list(list(label = .('Total'), n = n, bold = TRUE)),
                 total = n,
                 method = if (o$population > 0) .('n = z²p(1−p)/d² with finite population correction.')
                          else .('n = z²p(1−p)/d².'),
                 report = jmvcore::format(.('To estimate an expected proportion of {p} with a margin of error of ±{d} at the {cl} confidence level, at least {n} participants are required.'),
                    p = private$.pc(o$prop), d = private$.pc(o$margin),
                    cl = private$.pc(1 - o$alpha), n = n),
                 plot = list(kind = "precision", x = ns, y = ys, n = n, target = o$margin,
                             xlab = .('Sample size'), ylab = .('Margin of error (±)')))
        },

        .onemean = function() {
            o <- self$options
            private$.need(o$sdOne > 0, .('The standard deviation must be greater than zero.'))
            z <- stats::qnorm(1 - o$alpha / 2)
            n0 <- (z * o$sdOne / o$marginMean)^2
            n <- akmCeil(akmFPC(n0, o$population))
            ns <- seq(5, max(30, n * 2.2), length.out = 120)
            fpcF <- function(ns) if (o$population > 0) pmax(0, (o$population - ns) / (o$population - 1)) else 1
            if (o$population > 0) ns <- ns[ns <= o$population]
            inputs <- list(list(.('Standard deviation'), private$.ad(o$sdOne, 2)),
                           list(.('Margin of error'), paste0("±", private$.ad(o$marginMean, 2))))
            if (o$population > 0)
                inputs[[3]] <- list(.('Population size'), as.character(o$population))
            list(precision = TRUE, inputs = inputs,
                 rows = list(list(label = .('Total'), n = n, bold = TRUE)),
                 total = n,
                 method = if (o$population > 0) .('n = (zσ/d)² with finite population correction.')
                          else .('n = (zσ/d)².'),
                 report = jmvcore::format(.('To estimate a mean with a margin of error of ±{d} (SD = {sd}) at the {cl} confidence level, at least {n} participants are required.'),
                    d = private$.ad(o$marginMean, 2), sd = private$.ad(o$sdOne, 2),
                    cl = private$.pc(1 - o$alpha), n = n),
                 plot = list(kind = "precision", x = ns, y = z * o$sdOne / sqrt(ns) * sqrt(fpcF(ns)), n = n, target = o$marginMean,
                             xlab = .('Sample size'), ylab = .('Margin of error (±)')))
        },

        .diag = function() {
            o <- self$options
            z <- stats::qnorm(1 - o$alpha / 2)
            d <- o$precision
            tpfn <- z^2 * o$sens * (1 - o$sens) / d^2
            fptn <- z^2 * o$spec * (1 - o$spec) / d^2
            nSe <- akmCeil(tpfn / o$prev)
            nSp <- akmCeil(fptn / (1 - o$prev))
            N <- max(nSe, nSp)
            ns <- seq(20, max(100, N * 2.2), length.out = 120)
            list(precision = TRUE,
                 inputs = list(list(.('Expected sensitivity'), private$.pc(o$sens)),
                               list(.('Expected specificity'), private$.pc(o$spec)),
                               list(.('Prevalence'), private$.pc(o$prev)),
                               list(.('Precision (± CI half-width)'), paste0("±", private$.pc(d)))),
                 rows = list(list(label = .('For sensitivity'), n = nSe),
                             list(label = .('For specificity'), n = nSp),
                             list(label = .('Required total (larger of the two)'), n = N, bold = TRUE)),
                 total = N,
                 method = .('Buderer (1996): n = z²·Se(1−Se)/(d²·prevalence) and z²·Sp(1−Sp)/(d²·(1−prevalence)).'),
                 report = jmvcore::format(.('Assuming a sensitivity of {se}, a specificity of {sp} and a prevalence of {pr}, at least {N} participants are required to estimate sensitivity and specificity with a precision of ±{d} at the {cl} confidence level (Buderer 1996). This sample is expected to include about {npos} participants with and {nneg} without the disease.'),
                    se = private$.pc(o$sens), sp = private$.pc(o$spec), pr = private$.pc(o$prev),
                    N = N, d = private$.pc(d), cl = private$.pc(1 - o$alpha),
                    npos = akmCeil(N * o$prev), nneg = N - akmCeil(N * o$prev)),
                 plot = list(kind = "precision2", x = ns,
                             y = z * sqrt(o$sens * (1 - o$sens) / (ns * o$prev)),
                             y2 = z * sqrt(o$spec * (1 - o$spec) / (ns * (1 - o$prev))),
                             n = N, target = d, xlab = .('Total sample size'),
                             ylab = .('Precision (± CI half-width)'),
                             lab1 = .('Sensitivity'), lab2 = .('Specificity')))
        },

        .auc = function(sides) {
            o <- self$options
            private$.need(o$auc > o$auc0, .('The expected AUC must be greater than the AUC under the null hypothesis.'))
            fun <- function(n) akmPowAuc(n, o$aucRatio, o$auc, o$auc0, o$alpha, sides)
            nPos <- private$.solveN(fun, o$power)
            nNeg <- akmCeil(o$aucRatio * nPos)
            list(precision = FALSE,
                 inputs = list(list(.('Expected AUC'), private$.ad(o$auc, 2)),
                               list(.('AUC under the null hypothesis'), private$.ad(o$auc0, 2)),
                               list(.('Ratio of negative to positive cases'), private$.ad(o$aucRatio, 2))),
                 rows = list(list(label = .('Positive cases (with disease)'), n = nPos),
                             list(label = .('Negative cases (without disease)'), n = nNeg),
                             list(label = .('Total'), n = nPos + nNeg, sumOf = TRUE, bold = TRUE)),
                 total = nPos + nNeg,
                 method = .('Hanley & McNeil (1982) variance of the AUC.'),
                 report = jmvcore::format(.('To show that an expected AUC of {a} differs from {a0}, with {alpha} and {pw} power, at least {np} positive and {nn} negative cases (total {N}) are required.'),
                    a = private$.ad(o$auc, 2), a0 = private$.ad(o$auc0, 2), alpha = private$.alphaTxt(sides),
                    pw = private$.pc(o$power), np = nPos, nn = nNeg, N = nPos + nNeg),
                 plot = private$.powerCurve(fun, nPos, function(n) n + akmCeil(o$aucRatio * n)))
        },

        .survival = function(sides) {
            o <- self$options
            private$.need(o$hr != 1, .('The hazard ratio must differ from 1.'))
            ev <- akmCeil(akmEventsLogrank(o$hr, o$ratio, o$alpha, o$power, sides))
            N <- akmCeil(ev / o$eventProb)
            n1 <- akmCeil(N / (1 + o$ratio))
            n2 <- akmCeil(N * o$ratio / (1 + o$ratio))
            fun <- function(e) akmPowLogrank(e, o$hr, o$ratio, o$alpha, sides)
            list(precision = FALSE,
                 inputs = list(list(.('Hazard ratio'), private$.ad(o$hr, 2)),
                               list(.('Probability of an event during follow-up'), private$.pc(o$eventProb)),
                               list(.('Allocation ratio (group 2 / group 1)'), private$.ad(o$ratio, 2))),
                 rows = list(list(label = .('Required number of events'), n = ev, noDropout = TRUE),
                             list(label = .('Group 1'), n = n1),
                             list(label = .('Group 2'), n = n2),
                             list(label = .('Total'), n = n1 + n2, sumOf = TRUE, bold = TRUE)),
                 total = n1 + n2,
                 method = .('Log-rank test, Schoenfeld (1983) formula.'),
                 report = jmvcore::format(.('To detect a hazard ratio of {hr} with the log-rank test, with {alpha} and {pw} power, {ev} events are required; assuming an event probability of {pe} during follow-up, at least {N} participants should be included ({n1} and {n2} per group).'),
                    hr = private$.ad(o$hr, 2), alpha = private$.alphaTxt(sides), pw = private$.pc(o$power),
                    ev = ev, pe = private$.pc(o$eventProb), N = n1 + n2, n1 = n1, n2 = n2),
                 plot = private$.powerCurve(fun, ev, xlab = .('Number of events')))
        },

        # ---------------------------------------------------------------- plot
        .plot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            if (st$kind == "power") {
                df <- data.frame(x = st$x, y = st$y)
                p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y)) +
                    ggplot2::geom_hline(yintercept = st$target, linetype = "dashed", colour = akmCol$grey) +
                    ggplot2::geom_line(colour = akmCol$primary, linewidth = 1.1) +
                    ggplot2::geom_vline(xintercept = st$n, linetype = "dotted", colour = akmCol$dark) +
                    ggplot2::annotate("point", x = st$n, y = st$target, colour = akmCol$red, size = 3.5) +
                    ggplot2::annotate("text", x = st$n, y = st$target, label = paste0("n = ", st$n),
                                      hjust = -0.15, vjust = 1.4, size = 4.2, fontface = "bold") +
                    ggplot2::scale_y_continuous(limits = c(0, 1), labels = function(v) paste0(round(100 * v), "%")) +
                    ggplot2::labs(x = st$xlab, y = .('Power'))
            } else {
                df <- data.frame(x = st$x, y = st$y)
                p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y)) +
                    ggplot2::geom_hline(yintercept = st$target, linetype = "dashed", colour = akmCol$grey)
                if (st$kind == "precision2") {
                    df2 <- rbind(data.frame(x = st$x, y = st$y, s = st$lab1),
                                 data.frame(x = st$x, y = st$y2, s = st$lab2))
                    p <- ggplot2::ggplot(df2, ggplot2::aes(x = x, y = y, colour = s)) +
                        ggplot2::geom_hline(yintercept = st$target, linetype = "dashed", colour = akmCol$grey) +
                        ggplot2::geom_line(linewidth = 1.1) +
                        ggplot2::scale_colour_manual(values = c(akmCol$primary, akmCol$red), name = NULL)
                } else {
                    p <- p + ggplot2::geom_line(colour = akmCol$primary, linewidth = 1.1)
                }
                p <- p + ggplot2::geom_vline(xintercept = st$n, linetype = "dotted", colour = akmCol$dark) +
                    ggplot2::annotate("text", x = st$n, y = st$target, label = paste0("n = ", st$n),
                                      hjust = -0.15, vjust = -0.6, size = 4.2, fontface = "bold") +
                    ggplot2::coord_cartesian(ylim = c(0, min(max(st$y, na.rm = TRUE), st$target * 4))) +
                    ggplot2::labs(x = st$xlab, y = st$ylab)
            }
            print(p + akmTheme(ggtheme))
            TRUE
        })
)
