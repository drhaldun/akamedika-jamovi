# Estimates shared by the comparison panels (audit 17.12.2026).

# Hodges-Lehmann estimate. Two samples: the median of all differences a_i - b_j.
# One sample (paired differences): the median of the Walsh averages (d_i + d_j) / 2,
# i <= j, of all differences. stats::wilcox.test(exact = FALSE) returns the root of
# the asymptotic statistic instead, which differs from this definition with ties.
akmHL <- function(a, b = NULL) {
    a <- a[is.finite(a)]
    if (is.null(b)) {
        if (length(a) == 0) return(NA_real_)
        w <- outer(a, a, "+") / 2
        return(stats::median(w[lower.tri(w, diag = TRUE)]))
    }
    b <- b[is.finite(b)]
    if (length(a) == 0 || length(b) == 0) return(NA_real_)
    stats::median(outer(a, b, "-"))
}

# Wilcoxon / Mann-Whitney with a CI when one can be computed: the CI fails when all
# values (or all differences) are tied; the test itself is still returned.
akmWilcox <- function(...) {
    w <- tryCatch(suppressWarnings(stats::wilcox.test(..., conf.int = TRUE, exact = FALSE)),
                  error = function(e) NULL)
    if (is.null(w)) {
        w <- tryCatch(suppressWarnings(stats::wilcox.test(..., exact = FALSE)), error = function(e) NULL)
        if (!is.null(w)) w$conf.int <- c(NA_real_, NA_real_)
    }
    w
}

# Standard error of the difference of two 20% trimmed means (Yuen 1974), computed
# directly so that it exists when the trimmed means are equal.
akmYuenSE <- function(a, b, tr = 0.2) {
    dj <- function(x) {
        n <- length(x); h <- n - 2 * floor(tr * n)
        (n - 1) * akmWinvar(x, tr) / (h * (h - 1))
    }
    sqrt(dj(a) + dj(b))
}

# Common order of the categories of several (ordinal) measurements: the levels of
# every factor keep their order; a level missing from the longest set is inserted
# after its predecessor. Numeric labels are sorted numerically.
akmMergeOrder <- function(xs) {
    lv <- lapply(xs, function(x) if (is.factor(x)) levels(droplevels(x)) else sort(unique(as.character(x))))
    all <- unique(unlist(lv))
    num <- suppressWarnings(as.numeric(all))
    if (!anyNA(num)) return(all[order(num)])
    base <- lv[[which.max(lengths(lv))]]
    for (l in lv) for (j in seq_along(l)) if (!l[j] %in% base) {
        prev <- if (j > 1) match(l[j - 1], base) else 0
        base <- append(base, l[j], after = prev)
    }
    base
}

# McNemar-Bowker test of symmetry for a k x k paired table; pairs of cells that are
# both empty are left out (stats::mcnemar.test returns NaN for them).
akmBowker <- function(tab) {
    tab <- as.matrix(tab)
    s <- 0; df <- 0
    k <- nrow(tab)
    for (i in seq_len(k - 1)) for (j in (i + 1):k) {
        nij <- tab[i, j] + tab[j, i]
        if (nij > 0) { s <- s + (tab[i, j] - tab[j, i])^2 / nij; df <- df + 1 }
    }
    if (df == 0) return(list(stat = 0, df = 0, p = 1))
    list(stat = s, df = df, p = stats::pchisq(s, df, lower.tail = FALSE))
}

# Exact test when the expected counts are small, by the module's rule: 2 x 2 with any
# expected count < 5, larger tables with > 20% of expected counts < 5 or any < 1.
akmNeedsExact <- function(tab) {
    e <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))$expected
    if (all(dim(tab) == 2)) any(e < 5) else mean(e < 5) > 0.2 || any(e < 1)
}
akmTablePExact <- function(tab) {
    tryCatch(stats::fisher.test(tab, workspace = 2e7)$p.value, error = function(e) {
        set.seed(1); stats::fisher.test(tab, simulate.p.value = TRUE, B = 1e5)$p.value })
}

# Cut-off for display: enough significant digits to keep large values intact
# (signif(241293, 5) = 241290 would classify differently).
akmFmtCut <- function(x) {
    if (!is.finite(x)) return(as.character(x))
    d <- max(5, ceiling(log10(abs(x) + 1e-300)) + 3)
    format(signif(x, min(d, 15)), scientific = FALSE, drop0trailing = TRUE)
}
