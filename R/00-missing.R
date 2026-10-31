
# ---------------------------------------------------------------------------
# Missing-value structure for Dataset Analysis: blocks of variables that are
# missing in exactly the same cases, missingness by design ("not applicable",
# e.g. intubation time only for intubated patients) and FDR-corrected checks of
# what the missingness is related to (MAR).
# ---------------------------------------------------------------------------

# cell contents used instead of an empty cell
akmPlaceholders <- c("*", "**", "***", "-", "--", "---", "?", "??", ".", "..", "x", "na", "n/a", "nan", "null",
                     "yok", "bilinmiyor", "belirsiz", "unknown", "missing", "#", "none")

# short name of a group of variables: common prefix ("snl_*") or suffix ("*_t0")
akmBlockLabel <- function(v) {
    if (length(v) == 1)
        return(v)
    common <- function(x) {
        k <- min(nchar(x))
        i <- 0
        while (i < k && length(unique(substr(x, 1, i + 1))) == 1)
            i <- i + 1
        substr(x[1], 1, i)
    }
    pre <- common(v)
    pre <- sub("[^_]*$", "", pre)
    if (nchar(pre) >= 2)
        return(paste0(pre, "*"))
    rev1 <- function(x) vapply(strsplit(x, NULL), function(ch) paste(rev(ch), collapse = ""), "")
    suf <- rev1(sub("[^_]*$", "", common(rev1(v))))
    if (nchar(suf) >= 2)
        return(paste0("*", suf))
    paste0(v[1], ", ", v[2], if (length(v) > 2) paste0(" … (", length(v), ")") else "")
}

# variables with any missing value, grouped by identical missingness (same cases)
akmMissBlocks <- function(D) {
    M <- is.na(D)
    cm <- colSums(M)
    mv <- names(D)[cm > 0]
    if (length(mv) == 0)
        return(list())
    key <- vapply(mv, function(v) paste(which(M[, v]), collapse = ","), "")
    lapply(unique(key), function(k) {
        vs <- mv[key == k]
        list(vars = vs, miss = M[, vs[1]], label = akmBlockLabel(vs))
    })
}

# missingness by design: a categorical variable (2-6 values, observed in at least
# 80% of the cases) whose values tell exactly when this variable is missing, e.g.
# "missing when entubasyon = 0". Every category with at least 3 cases must be
# (almost) always or never missing; agreement >= 95% and >= 90% of the missing
# cases explained.
akmStructural <- function(miss, D, exclude = character()) {
    if (all(miss) || sum(miss) < 3)
        return(NULL)
    best <- NULL
    for (w in setdiff(names(D), exclude)) {
        x <- D[[w]]
        ok <- !is.na(x)
        if (mean(ok) < 0.8)
            next
        xs <- as.character(x[ok])
        cnt <- table(xs)
        if (length(cnt) < 2 || length(cnt) > 6)
            next
        m <- miss[ok]
        rate <- tapply(m, xs, mean)[names(cnt)]
        big <- cnt >= 3
        if (sum(big) < 2 || !all(rate[big] <= 0.1 | rate[big] >= 0.9))
            next
        hi <- names(cnt)[big & rate >= 0.9]
        if (length(hi) == 0 || !any(big & rate <= 0.1))
            next
        pred <- xs %in% hi
        agree <- mean(pred == m)
        cover <- sum(m & pred) / sum(m)
        if (agree < 0.95 || cover < 0.9 || sum(pred) < 3)
            next
        if (is.null(best) || agree > best$agree)
            best <- list(var = w, levels = hi, agree = agree)
    }
    best
}

# what the missingness is related to: every other analysable variable compared
# between cases with and without a missing value, Benjamini-Hochberg corrected
akmMissRelated <- function(miss, D, candidates) {
    ps <- numeric()
    for (w in candidates) {
        p <- tryCatch(akmMissAssoc(miss, D[[w]]), error = function(e) NA_real_)
        if (!is.na(p))
            ps[w] <- p
    }
    if (length(ps) == 0)
        return(list(q = numeric(), tests = 0))
    q <- stats::p.adjust(ps, "BH")
    list(q = sort(q[q < 0.05]), tests = length(ps))
}
