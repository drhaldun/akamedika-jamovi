# Sign test for two paired ordinal measurements with few categories
# (Haldun Akoğlu's decision, 19.12.2026: fewer than 5 categories -> sign test,
# 5 or more -> Wilcoxon signed-rank). With few categories the size of a change
# cannot be ranked, only its direction. Ties (no change) are left out of the
# test and reported; p is the exact two-sided binomial p (as binom.test and
# DescTools::SignTest).
akmSignTest <- function(a, b) {
    d <- a - b
    d <- d[is.finite(d)]
    pos <- sum(d > 0)
    neg <- sum(d < 0)
    ties <- sum(d == 0)
    n <- pos + neg
    p <- if (n > 0) stats::binom.test(pos, n, 0.5)$p.value else NA_real_
    list(pos = pos, neg = neg, ties = ties, n = n, N = length(d), p = p)
}

# Number of categories of an ordinal scale: the defined levels of a factor,
# otherwise the distinct observed values
akmNCat <- function(raw, ordLev = NULL) {
    if (!is.null(ordLev))
        return(length(ordLev))
    if (all(vapply(raw, is.factor, logical(1))))
        return(length(unique(unlist(lapply(raw, levels)))))
    length(unique(stats::na.omit(unlist(lapply(raw, function(x) as.character(x))))))
}
