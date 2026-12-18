
# Helpers shared by the diagnostic analyses (2x2 table and ROC).
# They take `self` so that `.()` can translate their strings.

akmMetricRows <- function(self) {
    list(
        sens = list(.('Sensitivity'), TRUE),
        spec = list(.('Specificity'), TRUE),
        ppv = list(.('Positive predictive value (PPV)'), TRUE),
        npv = list(.('Negative predictive value (NPV)'), TRUE),
        lrp = list(.('Positive likelihood ratio (LR+)'), FALSE),
        lrn = list(.('Negative likelihood ratio (LR−)'), FALSE),
        acc = list(.('Accuracy'), TRUE),
        dor = list(.('Diagnostic odds ratio (DOR)'), FALSE),
        youden = list(.('Youden index (J)'), FALSE),
        nnd = list(.('Number needed to diagnose (NND)'), FALSE),
        nnm = list(.('Number needed to misdiagnose (NNM)'), FALSE),
        prev = list(.('Prevalence'), TRUE))
}

akmFillMetrics <- function(self, tab, m, percent = TRUE, ciLevel = 0.95, customPrev = FALSE) {
    rows <- akmMetricRows(self)
    ciTitle <- jmvcore::format(.('{ci}% confidence interval'),
                               ci = akmFmt(100 * ciLevel, if (100 * ciLevel == round(100 * ciLevel)) 0 else 1))
    tab$getColumn("lower")$setSuperTitle(ciTitle)
    tab$getColumn("upper")$setSuperTitle(ciTitle)
    for (key in names(rows)) {
        lab <- rows[[key]][[1]]
        isProp <- rows[[key]][[2]]
        v <- m[[key]]
        if (key == "prev" && customPrev)
            lab <- paste0(lab, " ", .('(sample)'))
        if (isProp && percent) {
            v <- 100 * v
            lab <- paste0(lab, " (%)")
        }
        tab$addRow(rowKey = key, values = list(measure = lab, value = v[1], lower = v[2], upper = v[3]))
    }
    if (customPrev)
        tab$addFootnote(rowKey = "ppv", col = "measure", .('Calculated for the specified prevalence (Bayes theorem; logit confidence interval).'))
    if (isTRUE(m$zeroCorrected))
    {
        tab$setNote("zero", .('A cell contains zero: 0.5 was added to every cell to compute the likelihood ratios and the diagnostic odds ratio.'))
        # 17.12.2026 (Haldun Akoğlu): explain why the correction stays
        tab$setNote("zeroWhy", .('With a zero cell the LR or the diagnostic odds ratio is zero or infinite and has no confidence interval; adding 0.5 to every cell (Haldane-Anscombe correction) gives a finite value and interval. Its size depends on the added 0.5 and is approximate: base the interpretation on the width of the confidence interval.'))
    }
    tab$addFormat(rowKey = "lrp", col = 1, jmvcore::Cell.BEGIN_GROUP)
    tab$addFormat(rowKey = "acc", col = 1, jmvcore::Cell.BEGIN_GROUP)
    tab$addFormat(rowKey = "nnd", col = 1, jmvcore::Cell.BEGIN_GROUP)
    if (is.na(m$nnd[1])) {
        tab$addFootnote(rowKey = "nnd", col = "measure", .('Not defined: the test is no better than chance (J ≤ 0).'))
    } else if (m$jLower <= 0) {
        tab$addFootnote(rowKey = "nnd", col = "lower", .('Not defined: the confidence interval of J includes 0.'))
    }
    tab$setNote("nn", .('NND = 1/J: patients to be tested for one additional correct diagnosis (diagnostic analogue of NNT). NNM = 1/(1 − accuracy): patients tested until one misdiagnosis (analogue of NNH); depends on prevalence. Round up when reporting.'))
}

# One sentence summarising the main accuracy measures (with CIs)
akmDiagSentence <- function(self, m, ciLevel = 0.95) {
    pc <- function(v) paste0(akmFmtPct(v[1], .('{}%')), " (", akmFmtPct(v[2], .('{}%')), "–", akmFmtPct(v[3], .('{}%')), ")")
    rt <- function(v) paste0(akmFmt(v[1], 2), " (", akmFmt(v[2], 2), "–", akmFmt(v[3], 2), ")")
    jmvcore::format(.('sensitivity {se}, specificity {sp}, PPV {ppv}, NPV {npv}, LR+ {lrp} and LR− {lrn} ({ci}% CI in parentheses)'),
        se = pc(m$sens), sp = pc(m$spec), ppv = pc(m$ppv), npv = pc(m$npv),
        lrp = rt(m$lrp), lrn = rt(m$lrn), ci = round(100 * ciLevel, 1))
}

akmFaganPlot <- function(self, pre, lrp, lrn) {
    logit <- function(p) log(p / (1 - p))
    probT <- c(0.001, 0.002, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9,
               0.95, 0.98, 0.99, 0.995, 0.999)
    lrT <- c(0.001, 0.002, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.5, 1, 2, 5, 10, 20, 50, 100, 200, 500, 1000)
    pl <- function(p) ifelse(p < 0.01, paste0(signif(100 * p, 2)), paste0(round(100 * p, 1)))
    left <- data.frame(x = 0, y = -logit(probT), lab = pl(probT))
    right <- data.frame(x = 2, y = logit(probT), lab = pl(probT))
    mid <- data.frame(x = 1, y = log(lrT) / 2, lab = format(lrT, scientific = FALSE, drop0trailing = TRUE, trim = TRUE))
    ylim <- range(c(left$y, right$y)) * 1.04
    lines <- list()
    cols <- c()
    labs <- c()
    if (is.finite(lrp)) {
        post <- akmPostTest(pre, lrp)
        lines[[length(lines) + 1]] <- data.frame(x = c(0, 2), y = c(-logit(pre), logit(post)),
            s = jmvcore::format(.('Positive test: LR+ {lr} → {p}'), lr = akmFmt(lrp, 2), p = akmFmtPct(post, .('{}%'))))
    }
    if (is.finite(lrn) && lrn > 0) {
        post <- akmPostTest(pre, lrn)
        lines[[length(lines) + 1]] <- data.frame(x = c(0, 2), y = c(-logit(pre), logit(post)),
            s = jmvcore::format(.('Negative test: LR− {lr} → {p}'), lr = akmFmt(lrn, 2), p = akmFmtPct(post, .('{}%'))))
    }
    ld <- do.call(rbind, lines)
    ld$s <- factor(ld$s, levels = unique(ld$s))
    ld$y <- pmax(pmin(ld$y, ylim[2]), ylim[1])
    gp <- ggplot2::ggplot() +
        ggplot2::geom_segment(ggplot2::aes(x = c(0, 1, 2), xend = c(0, 1, 2), y = ylim[1], yend = ylim[2]),
                              colour = akmCol$dark, linewidth = 0.7) +
        ggplot2::geom_segment(data = left, ggplot2::aes(x = x, xend = x + 0.04, y = y, yend = y), colour = akmCol$dark) +
        ggplot2::geom_segment(data = right, ggplot2::aes(x = x, xend = x - 0.04, y = y, yend = y), colour = akmCol$dark) +
        ggplot2::geom_segment(data = mid, ggplot2::aes(x = x - 0.03, xend = x + 0.03, y = y, yend = y), colour = akmCol$dark) +
        ggplot2::geom_text(data = left, ggplot2::aes(x = x - 0.06, y = y, label = lab), hjust = 1, size = 3.7) +
        ggplot2::geom_text(data = right, ggplot2::aes(x = x + 0.06, y = y, label = lab), hjust = 0, size = 3.7) +
        ggplot2::geom_text(data = mid, ggplot2::aes(x = x + 0.06, y = y, label = lab), hjust = 0, size = 3.7) +
        ggplot2::geom_line(data = ld, ggplot2::aes(x = x, y = y, colour = s), linewidth = 1.1) +
        ggplot2::geom_point(data = ld, ggplot2::aes(x = x, y = y, colour = s), size = 2.5) +
        ggplot2::scale_colour_manual(values = c(akmCol$red, akmCol$primary)[seq_len(nrow(ld) / 2)], name = NULL) +
        ggplot2::annotate("text", x = c(0, 1, 2), y = ylim[2] * 1.07,
                          label = c(.('Pre-test probability (%)'), .('Likelihood ratio'), .('Post-test probability (%)')),
                          fontface = "bold", size = 3.9) +
        ggplot2::scale_y_continuous(limits = c(ylim[1], ylim[2] * 1.1)) +
        ggplot2::scale_x_continuous(limits = c(-0.35, 2.35)) +
        ggplot2::theme_void() +
        ggplot2::theme(legend.position = "bottom", legend.direction = "vertical",
                       legend.text = ggplot2::element_text(size = 12))
    gp
}
