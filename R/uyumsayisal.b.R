
uyumsayisalClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "uyumsayisalClass",
    inherit = uyumsayisalBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = list(

        .init = function() {
            if (length(self$options$measures) < 2) {
                self$results$instructions$setVisible(TRUE)
                self$results$instructions$setContent(paste0(
                    "<ul style='line-height:1.5'><li>",
                    akmEsc(.('Assign two or more numeric columns, one per rater or measurement method (wide format).')),
                    "</li><li>", akmEsc(.('ICC: agreement between raters (three or more raters possible). Bland-Altman: agreement between two methods.')),
                    "</li></ul><p>", akmEsc(.('Correlation is not agreement: two methods can be highly correlated yet disagree systematically.')), "</p>"))
                for (nm in c("iccTable", "baTable", "report", "baPlot"))
                    self$results[[nm]]$setVisible(FALSE)
            }
        },

        .iccInterp = function(v) {
            if (is.na(v)) return("")
            if (v < 0.5) .('Poor')
            else if (v < 0.75) .('Moderate')
            else if (v < 0.9) .('Good')
            else .('Excellent')
        },

        .run = function() {
            o <- self$options
            vars <- o$measures
            if (length(vars) < 2)
                return()
            Y <- as.data.frame(lapply(vars, function(v) jmvcore::toNumeric(self$data[[v]])))
            names(Y) <- vars
            Y <- Y[stats::complete.cases(Y), , drop = FALSE]
            if (nrow(Y) < 3)
                jmvcore::reject(.('At least three complete cases are needed.'))
            lvl <- o$ciWidth / 100
            ciTitle <- jmvcore::format(.('{ci}% confidence interval'), ci = round(100 * lvl, 1))
            ic <- NULL
            ba <- NULL

            if (o$showICC) {
                ic <- akmICC(as.matrix(Y), lvl)
                it <- self$results$iccTable
                it$getColumn("lower")$setSuperTitle(ciTitle)
                it$getColumn("upper")$setSuperTitle(ciTitle)
                labels <- list(
                    ICC1 = c(.('One-way random, single measures'), "ICC(1,1)"),
                    ICC2 = c(.('Two-way random, absolute agreement, single measures'), "ICC(2,1)"),
                    ICC3 = c(.('Two-way mixed, consistency, single measures'), "ICC(3,1)"),
                    ICC1k = c(.('One-way random, average measures'), "ICC(1,k)"),
                    ICC2k = c(.('Two-way random, absolute agreement, average measures'), "ICC(2,k)"),
                    ICC3k = c(.('Two-way mixed, consistency, average measures'), "ICC(3,k)"))
                for (i in seq_len(nrow(ic))) {
                    lb <- labels[[ic$form[i]]]
                    it$addRow(rowKey = ic$form[i], values = list(model = lb[1], form = lb[2], icc = ic$icc[i],
                        lower = ic$lower[i], upper = ic$upper[i], F = ic$F[i], df1 = ic$df1[i], df2 = ic$df2[i],
                        p = ic$p[i], interp = private$.iccInterp(ic$icc[i])))
                }
                it$addFormat(rowKey = "ICC1k", col = 1, jmvcore::Cell.BEGIN_GROUP)
                it$addFootnote(rowKey = "ICC2", col = "form", .('Usually reported for inter-rater reliability when the raters represent a larger population of raters.'))
                it$setNote("sk", .('Single measures: agreement of individual ratings; average measures: reliability of the mean of the k raters.'))
                it$setNote("koo", .('Interpretation (Koo & Li 2016): < 0.50 poor, 0.50–0.75 moderate, 0.75–0.90 good, > 0.90 excellent (use the lower CI limit to be conservative).'))
            }

            if (o$showBA) {
                bt <- self$results$baTable
                if (length(vars) > 2)
                    bt$setNote("two", jmvcore::format(.('Bland-Altman compares two methods: {a} and {b} are used.'), a = vars[1], b = vars[2]))
                ba <- akmBlandAltman(Y[[1]], Y[[2]], lvl, o$baPercent)
                bt$getColumn("lower")$setSuperTitle(ciTitle)
                bt$getColumn("upper")$setSuperTitle(ciTitle)
                unit <- if (o$baPercent) " (%)" else ""
                bt$setTitle(jmvcore::format(.('Bland-Altman: {a} − {b}'), a = vars[1], b = vars[2]))
                bt$addRow(rowKey = "bias", values = list(stat = paste0(.('Bias (mean difference)'), unit), value = ba$bias[1],
                                                         lower = ba$bias[2], upper = ba$bias[3], p = ba$biasP))
                bt$addRow(rowKey = "sd", values = list(stat = paste0(.('SD of the differences'), unit), value = ba$sd,
                                                       lower = "", upper = "", p = ""))
                bt$addRow(rowKey = "lo", values = list(stat = paste0(.('Lower limit of agreement'), unit), value = ba$loa_lo[1],
                                                       lower = ba$loa_lo[2], upper = ba$loa_lo[3], p = ""))
                bt$addRow(rowKey = "hi", values = list(stat = paste0(.('Upper limit of agreement'), unit), value = ba$loa_hi[1],
                                                       lower = ba$loa_hi[2], upper = ba$loa_hi[3], p = ""))
                bt$addRow(rowKey = "slope", values = list(stat = .('Proportional bias (slope of difference on mean)'),
                                                          value = ba$slope, lower = "", upper = "", p = ba$slopeP))
                bt$addRow(rowKey = "norm", values = list(stat = .('Normality of the differences (Shapiro-Wilk)'),
                                                         value = "", lower = "", upper = "", p = unname(ba$swP)))
                bt$addFormat(rowKey = "slope", col = 1, jmvcore::Cell.BEGIN_GROUP)
                bt$setNote("p", .('p of the bias: one-sample t-test against 0; p of the slope: regression of the difference on the mean.'))
                bt$setNote("n", if (isTRUE(ba$nDropped > 0))
                    jmvcore::format(.('n = {n} pairs; {d} pair(s) with a mean of 0 were left out of the percentage differences.'), n = ba$n, d = ba$nDropped)
                    else jmvcore::format(.('n = {n} pairs.'), n = ba$n))
                if (isTRUE(ba$swP < 0.05))
                    bt$setNote("nd", .('The differences are not normally distributed: the limits of agreement may be inaccurate (consider a log transformation or percentage differences).'))
                if (o$baLimit > 0) {
                    # 17.12.2026 (Haldun Akoğlu): the verdict uses the outer CI limits of
                    # the limits of agreement (Bland & Altman 1999), with three outcomes
                    bt$setNote("lim", private$.limVerdict(ba, o$baLimit))
                    bt$setNote("limWhy", .('The decision uses the outer confidence limits of the limits of agreement: the limits of agreement are estimated from the sample, and the true limits can be wider, especially in a small sample (Bland and Altman 1999).'))
                }
                if (o$baPlot)
                    self$results$baPlot$setState(list(mean = ba$mean, diff = ba$diff, bias = ba$bias, lo = ba$loa_lo,
                        hi = ba$loa_hi, slope = ba$slope, intercept = ba$intercept, reg = o$baRegression,
                        limit = o$baLimit, percent = o$baPercent, a = vars[1], b = vars[2]))
            }
            if (o$showReport)
                self$results$report$setContent(private$.report(ic, ba, vars, lvl))
        },

        .limVerdict = function(ba, d) {
            inLoA <- isTRUE(ba$loa_lo[1] >= -d && ba$loa_hi[1] <= d)
            inCI <- isTRUE(ba$loa_lo[2] >= -d && ba$loa_hi[3] <= d)
            jmvcore::format(
                if (inCI) .('The limits of agreement and their confidence intervals lie within the clinically acceptable difference of ±{d}: the methods can be used interchangeably (a proportional bias must be assessed separately).')
                else if (inLoA) .('The limits of agreement lie within the clinically acceptable difference of ±{d}, but their confidence intervals do not: interchangeability could not be shown with this sample; a larger sample may decide.')
                else .('The limits of agreement exceed the clinically acceptable difference of ±{d}: the methods cannot be used interchangeably.'),
                d = d)
        },

        .report = function(ic, ba, vars, lvl) {
            o <- self$options
            ci <- round(100 * lvl, 1)
            s <- character()
            if (!is.null(ic)) {
                r <- ic[ic$form == "ICC2", ]
                s <- c(s, jmvcore::format(.('Agreement between {m} was assessed with the intraclass correlation coefficient (two-way random effects, absolute agreement, single measures): ICC = {icc} ({ci}% CI {lo}–{hi}), indicating {lab} reliability.'),
                    m = paste(vars, collapse = ", "), icc = akmFmt(r$icc, 3), ci = ci, lo = akmFmt(r$lower, 3),
                    hi = akmFmt(r$upper, 3), lab = tolower(private$.iccInterp(r$icc))))
            }
            if (!is.null(ba)) {
                u <- if (o$baPercent) "%" else ""
                s <- c(s, jmvcore::format(.('In the Bland-Altman analysis the mean difference between {a} and {b} was {bias}{u} ({ci}% CI {blo} to {bhi}) and the limits of agreement were {lo}{u} to {hi}{u}.'),
                    a = vars[1], b = vars[2], bias = akmFmt(ba$bias[1], 2), u = u, ci = ci,
                    blo = akmFmt(ba$bias[2], 2), bhi = akmFmt(ba$bias[3], 2),
                    lo = akmFmt(ba$loa_lo[1], 2), hi = akmFmt(ba$loa_hi[1], 2)))
                s <- c(s, if (isTRUE(ba$slopeP < 0.05)) .('There was a proportional bias (the difference changed with the magnitude of the measurement).')
                       else .('There was no proportional bias.'))
                if (o$baLimit > 0)
                    s <- c(s, private$.limVerdict(ba, o$baLimit))
            }
            paste0("<div style='line-height:1.5;border:1px solid #d7ecf7;border-radius:6px;padding:10px 14px'>",
                   paste0("<p>", akmEsc(s), "</p>", collapse = ""),
                   "<p style='font-size:80%;color:#8A8FA3;margin-bottom:0'>",
                   akmEsc(.('Template text: check it against your study and edit before use.')), "</p></div>")
        },

        .baPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            df <- data.frame(m = st$mean, d = st$diff)
            band <- function(v) ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = v[2], ymax = v[3],
                                                  alpha = 0.15, fill = akmCol$primary)
            lab <- function(v, txt) ggplot2::annotate("text", x = Inf, y = v[1], label = paste0(txt, " ", akmFmt(v[1], 2)),
                                                      hjust = 1.05, vjust = -0.5, size = 3.6, colour = akmCol$dark)
            p <- ggplot2::ggplot(df, ggplot2::aes(x = m, y = d)) +
                band(st$bias) + band(st$lo) + band(st$hi) +
                ggplot2::geom_hline(yintercept = 0, colour = akmCol$grey, linewidth = 0.4) +
                ggplot2::geom_hline(yintercept = st$bias[1], colour = akmCol$dark, linewidth = 0.9) +
                ggplot2::geom_hline(yintercept = c(st$lo[1], st$hi[1]), colour = akmCol$red, linetype = "dashed", linewidth = 0.8) +
                ggplot2::geom_point(colour = akmCol$primary, alpha = 0.7, size = 2.2) +
                lab(st$bias, .('Bias')) + lab(st$hi, "+1.96 SD") + lab(st$lo, "−1.96 SD")
            if (isTRUE(st$reg))
                p <- p + ggplot2::geom_abline(intercept = st$intercept, slope = st$slope, colour = akmCol$green, linetype = "dotdash")
            if (st$limit > 0)
                p <- p + ggplot2::geom_hline(yintercept = c(-st$limit, st$limit), colour = akmCol$green, linetype = "dotted")
            ylab <- if (isTRUE(st$percent)) jmvcore::format(.('Difference (%): {a} − {b}'), a = st$a, b = st$b)
                    else jmvcore::format(.('Difference: {a} − {b}'), a = st$a, b = st$b)
            p <- p + ggplot2::labs(x = jmvcore::format(.('Mean of {a} and {b}'), a = st$a, b = st$b), y = ylab)
            print(p + akmTheme(ggtheme))
            TRUE
        })
)
