
# Shared statistical helpers for the Akamedika module.
#
# These functions only return numbers and codes. Every user-facing string is
# produced inside the analysis classes, where `.()` can reach `self` and the
# jamovi translation catalogue.

akmCol <- list(
    primary = "#29ABE2",
    dark = "#1B1F3B",
    light = "#EAF7FD",
    red = "#E8505B",
    green = "#2E9E5B",
    grey = "#8A8FA3")

akmSeries <- c("#29ABE2", "#E8505B", "#2E9E5B", "#F2A541", "#7B61FF", "#1B1F3B")

# ---------------------------------------------------------------------------
# Descriptives, normality and extreme values
# ---------------------------------------------------------------------------

# Quartiles by linear interpolation (type 7, as in jamovi and R; course decision 2026-11-01)
akmQuartiles <- function(x, type = 7) {
    stats::quantile(x, c(0.25, 0.5, 0.75), type = type, names = FALSE)
}

akmShapiro <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 3 || length(x) > 5000 || stats::sd(x) == 0)
        return(c(W = NA_real_, p = NA_real_))
    r <- stats::shapiro.test(x)
    c(W = unname(r$statistic), p = r$p.value)
}

# Extreme values as taught in the course (Tukey box plot, SPSS '*'):
# beyond k x IQR (default 3) from the box edges. Any method other than
# "none" (including legacy "both"/"mz" from saved analyses) uses this rule.
akmExtremeFlags <- function(x, method = "iqr", k = 3, type = 7) {
    ok <- is.finite(x)
    flag <- rep(FALSE, length(x))
    if (identical(method, "none") || sum(ok) < 3)
        return(flag)
    v <- x[ok]
    q <- akmQuartiles(v, type)
    iqr <- q[3] - q[1]
    flag[ok] <- v < q[1] - k * iqr | v > q[3] + k * iqr
    flag
}

akmLevene <- function(y, g) {
    g <- droplevels(as.factor(g))
    dev <- abs(y - stats::ave(y, g, FUN = mean))
    a <- stats::anova(stats::lm(dev ~ g))
    c(F = a[["F value"]][1], df1 = a$Df[1], df2 = a$Df[2], p = a[["Pr(>F)"]][1])
}

# ---------------------------------------------------------------------------
# Group comparison tests that base R does not provide
# ---------------------------------------------------------------------------

akmPairs <- function(lv) {
    k <- length(lv)
    out <- list()
    for (i in seq_len(k - 1))
        for (j in (i + 1):k)
            out[[length(out) + 1]] <- c(i, j)
    out
}

akmGamesHowell <- function(y, g) {
    g <- droplevels(as.factor(g))
    lv <- levels(g)
    k <- length(lv)
    n <- tapply(y, g, length)
    m <- tapply(y, g, mean)
    v <- tapply(y, g, stats::var)
    rows <- lapply(akmPairs(lv), function(ij) {
        i <- ij[1]; j <- ij[2]
        se2 <- v[i] / n[i] + v[j] / n[j]
        df <- se2^2 / ((v[i] / n[i])^2 / (n[i] - 1) + (v[j] / n[j])^2 / (n[j] - 1))
        t <- (m[i] - m[j]) / sqrt(se2)
        p <- stats::ptukey(abs(t) * sqrt(2), k, df, lower.tail = FALSE)
        data.frame(g1 = lv[i], g2 = lv[j], diff = unname(m[i] - m[j]),
                   stat = unname(t), df = unname(df), p = unname(p), padj = unname(p))
    })
    do.call(rbind, rows)
}

# Dunn's test after Kruskal-Wallis (tie corrected; identical to SPSS pairwise)
akmDunnKW <- function(y, g, adjust = "holm") {
    g <- droplevels(as.factor(g))
    lv <- levels(g)
    N <- length(y)
    r <- rank(y)
    ties <- table(r)
    sigma2 <- N * (N + 1) / 12 - sum(ties^3 - ties) / (12 * (N - 1))
    n <- tapply(r, g, length)
    mr <- tapply(r, g, mean)
    rows <- lapply(akmPairs(lv), function(ij) {
        i <- ij[1]; j <- ij[2]
        z <- (mr[i] - mr[j]) / sqrt(sigma2 * (1 / n[i] + 1 / n[j]))
        data.frame(g1 = lv[i], g2 = lv[j], diff = unname(mr[i] - mr[j]),
                   stat = unname(z), df = NA_real_, p = unname(2 * stats::pnorm(-abs(z))))
    })
    out <- do.call(rbind, rows)
    out$padj <- stats::p.adjust(out$p, adjust)
    out
}

# Pairwise comparisons after Friedman: mean rank differences (SPSS style)
akmDunnFriedman <- function(Y, adjust = "holm") {
    k <- ncol(Y)
    n <- nrow(Y)
    R <- t(apply(Y, 1, rank))
    mr <- colMeans(R)
    se <- sqrt(k * (k + 1) / (6 * n))
    lv <- colnames(Y)
    rows <- lapply(akmPairs(lv), function(ij) {
        i <- ij[1]; j <- ij[2]
        z <- (mr[i] - mr[j]) / se
        data.frame(g1 = lv[i], g2 = lv[j], diff = unname(mr[i] - mr[j]),
                   stat = unname(z), df = NA_real_, p = unname(2 * stats::pnorm(-abs(z))))
    })
    out <- do.call(rbind, rows)
    out$padj <- stats::p.adjust(out$p, adjust)
    out
}

akmPairedWilcoxon <- function(Y, adjust = "holm") {
    lv <- colnames(Y)
    rows <- lapply(akmPairs(lv), function(ij) {
        a <- Y[, ij[1]]; b <- Y[, ij[2]]
        w <- suppressWarnings(stats::wilcox.test(a, b, paired = TRUE, exact = FALSE))
        data.frame(g1 = lv[ij[1]], g2 = lv[ij[2]],
                   diff = stats::median(a - b), stat = unname(w$statistic),
                   df = NA_real_, p = w$p.value)
    })
    out <- do.call(rbind, rows)
    out$padj <- stats::p.adjust(out$p, adjust)
    out
}

akmPairedT <- function(Y, adjust = "holm") {
    lv <- colnames(Y)
    rows <- lapply(akmPairs(lv), function(ij) {
        tt <- stats::t.test(Y[, ij[1]], Y[, ij[2]], paired = TRUE)
        data.frame(g1 = lv[ij[1]], g2 = lv[ij[2]], diff = unname(tt$estimate),
                   stat = unname(tt$statistic), df = unname(tt$parameter), p = tt$p.value)
    })
    out <- do.call(rbind, rows)
    out$padj <- stats::p.adjust(out$p, adjust)
    out
}

akmWinvar <- function(x, tr = 0.2) {
    x <- sort(x)
    n <- length(x)
    g <- floor(tr * n)
    if (g > 0) {
        x[seq_len(g)] <- x[g + 1]
        x[(n - g + 1):n] <- x[n - g]
    }
    stats::var(x)
}

# Wilcox's heteroscedastic one-way ANOVA on trimmed means (WRS2::t1way)
akmT1way <- function(y, g, tr = 0.2) {
    g <- droplevels(as.factor(g))
    x <- split(y, g)
    J <- length(x)
    n <- sapply(x, length)
    h <- n - 2 * floor(tr * n)
    tm <- sapply(x, mean, trim = tr)
    wv <- sapply(x, akmWinvar, tr = tr)
    d <- (n - 1) * wv / (h * (h - 1))
    w <- 1 / d
    U <- sum(w)
    xt <- sum(w * tm) / U
    A <- sum(w * (tm - xt)^2) / (J - 1)
    B <- 2 * (J - 2) / (J^2 - 1) * sum((1 - w / U)^2 / (h - 1))
    Ft <- A / (1 + B)
    df2 <- 1 / (3 / (J^2 - 1) * sum((1 - w / U)^2 / (h - 1)))
    # a group without spread after trimming (e.g. almost all zeros) gets an infinite
    # weight: the test is not computable (WRS2::t1way fails the same way)
    if (any(!(wv > 0)))
        return(list(F = NA_real_, df1 = J - 1, df2 = NA_real_, p = NA_real_, tmeans = tm, noSpread = TRUE))
    list(F = Ft, df1 = J - 1, df2 = df2,
         p = stats::pf(Ft, J - 1, df2, lower.tail = FALSE), tmeans = tm, noSpread = FALSE)
}

# Pairwise Yuen tests on trimmed means (as in WRS2::lincon)
akmYuenPairs <- function(y, g, tr = 0.2, adjust = "holm") {
    g <- droplevels(as.factor(g))
    x <- split(y, g)
    lv <- names(x)
    n <- sapply(x, length)
    h <- n - 2 * floor(tr * n)
    tm <- sapply(x, mean, trim = tr)
    d <- (n - 1) * sapply(x, akmWinvar, tr = tr) / (h * (h - 1))
    rows <- lapply(akmPairs(lv), function(ij) {
        i <- ij[1]; j <- ij[2]
        t <- (tm[i] - tm[j]) / sqrt(d[i] + d[j])
        df <- (d[i] + d[j])^2 / (d[i]^2 / (h[i] - 1) + d[j]^2 / (h[j] - 1))
        if (!(d[i] + d[j] > 0))   # neither group has spread after trimming
            t <- df <- NA_real_
        data.frame(g1 = lv[i], g2 = lv[j], diff = unname(tm[i] - tm[j]),
                   stat = unname(t), df = unname(df),
                   p = unname(2 * stats::pt(abs(t), df, lower.tail = FALSE)))
    })
    out <- do.call(rbind, rows)
    out$padj <- stats::p.adjust(out$p, adjust)
    out
}

# One-way repeated measures ANOVA; Greenhouse-Geisser (ε < 0.75) or Huynh-Feldt correction
akmRmAnova <- function(Y) {
    n <- nrow(Y)
    k <- ncol(Y)
    gm <- mean(Y)
    ssTime <- n * sum((colMeans(Y) - gm)^2)
    ssSubj <- k * sum((rowMeans(Y) - gm)^2)
    ssErr <- sum((Y - gm)^2) - ssTime - ssSubj
    df1 <- k - 1
    df2 <- (k - 1) * (n - 1)
    Fv <- (ssTime / df1) / (ssErr / df2)
    C <- stats::contr.poly(k)
    M <- t(C) %*% stats::cov(Y) %*% C
    eps <- sum(diag(M))^2 / ((k - 1) * sum(M^2))
    eps <- min(1, eps)
    hf <- min(1, (n * (k - 1) * eps - 2) / ((k - 1) * (n - 1 - (k - 1) * eps)))
    if (!is.finite(hf) || hf < eps)   # tiny n: HF is undefined, fall back to GG
        hf <- eps
    mauchlyP <- NA_real_
    if (k > 2 && n > k) {
        mauchlyP <- tryCatch(
            stats::mauchly.test(stats::lm(Y ~ 1), X = ~1)$p.value,
            error = function(e) NA_real_)
    }
    list(F = Fv, df1 = df1, df2 = df2,
         p = stats::pf(Fv, df1, df2, lower.tail = FALSE),
         eps = eps, df1GG = df1 * eps, df2GG = df2 * eps,
         pGG = stats::pf(Fv, df1 * eps, df2 * eps, lower.tail = FALSE),
         epsHF = hf, pHF = stats::pf(Fv, df1 * hf, df2 * hf, lower.tail = FALSE),
         useGG = eps < 0.75,   # Girden 1992: ε < 0,75 → Greenhouse-Geisser, aksi hâlde Huynh-Feldt
         eta2p = ssTime / (ssTime + ssErr), mauchlyP = mauchlyP)
}

akmCochranQ <- function(X) {
    k <- ncol(X)
    Cj <- colSums(X)
    Ri <- rowSums(X)
    N <- sum(X)
    den <- k * N - sum(Ri^2)
    # den = 0: no case changed between the measurements, so Q = 0 (no difference)
    Q <- if (den > 0) (k - 1) * (k * sum(Cj^2) - N^2) / den else 0
    list(Q = Q, df = k - 1, p = stats::pchisq(Q, k - 1, lower.tail = FALSE))
}

akmPairwiseMcNemar <- function(X, adjust = "holm") {
    lv <- colnames(X)
    rows <- lapply(akmPairs(lv), function(ij) {
        tab <- table(factor(X[, ij[1]], levels = 0:1), factor(X[, ij[2]], levels = 0:1))
        m <- suppressWarnings(stats::mcnemar.test(tab, correct = FALSE))
        data.frame(g1 = lv[ij[1]], g2 = lv[ij[2]],
                   diff = mean(X[, ij[1]]) - mean(X[, ij[2]]),
                   stat = unname(m$statistic), df = 1,
                   p = ifelse(is.na(m$p.value), 1, m$p.value))
    })
    out <- do.call(rbind, rows)
    out$padj <- stats::p.adjust(out$p, adjust)
    out
}

# Pairwise 2 x C chi-square tests between groups (Yates when the table is 2 x 2; course: Holm)
akmPairwiseChisq <- function(dep, group, adjust = "holm") {
    group <- droplevels(as.factor(group))
    lv <- levels(group)
    rows <- lapply(akmPairs(lv), function(ij) {
        keep <- group %in% lv[ij]
        tab <- table(droplevels(group[keep]), droplevels(as.factor(dep[keep])))
        if (ncol(tab) < 2)
            return(data.frame(g1 = lv[ij[1]], g2 = lv[ij[2]], diff = NA_real_,
                              stat = NA_real_, df = NA_real_, p = 1))
        # same rule as the main test: Fisher when the expected counts are small (audit 17.12.2026)
        if (akmNeedsExact(tab))
            return(data.frame(g1 = lv[ij[1]], g2 = lv[ij[2]], diff = NA_real_,
                              stat = NA_real_, df = NA_real_, p = akmTablePExact(tab)))
        ch <- suppressWarnings(stats::chisq.test(tab, correct = TRUE))   # pairwise 2×2 table: Yates correction
        data.frame(g1 = lv[ij[1]], g2 = lv[ij[2]], diff = NA_real_,
                   stat = unname(ch$statistic), df = unname(ch$parameter), p = ch$p.value)
    })
    out <- do.call(rbind, rows)
    out$padj <- stats::p.adjust(out$p, adjust)
    out
}

akmCramerV <- function(tab) {
    ch <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
    n <- sum(tab)
    sqrt(unname(ch$statistic) / (n * (min(dim(tab)) - 1)))
}

akmPhi <- function(tab) {
    a <- tab[1, 1]; b <- tab[1, 2]; c <- tab[2, 1]; d <- tab[2, 2]
    den <- sqrt(as.numeric(a + b) * (c + d) * (a + c) * (b + d))
    if (den == 0) NA_real_ else (a * d - b * c) / den
}

# ---------------------------------------------------------------------------
# Diagnostic accuracy
# ---------------------------------------------------------------------------

akmPropCI <- function(x, n, method = "exact", level = 0.95) {
    if (is.na(n) || n == 0)
        return(c(NA_real_, NA_real_, NA_real_))
    p <- x / n
    a <- 1 - level
    if (method == "wilson") {
        z <- stats::qnorm(1 - a / 2)
        den <- 1 + z^2 / n
        cen <- (p + z^2 / (2 * n)) / den
        half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
        # x = 0 and x = n: the limits are exactly 0 and 1 (not 1e-17 from rounding)
        return(c(p, if (x == 0) 0 else max(0, cen - half), if (x == n) 1 else min(1, cen + half)))
    }
    lo <- if (x == 0) 0 else stats::qbeta(a / 2, x, n - x + 1)
    hi <- if (x == n) 1 else stats::qbeta(1 - a / 2, x + 1, n - x)
    c(p, lo, hi)
}

# All accuracy measures for a 2x2 table: a = TP, b = FP, c = FN, d = TN.
# `prev` (optional) replaces the sample prevalence for PPV/NPV (Bayes).
akmDiagMetrics <- function(a, b, c, d, method = "exact", level = 0.95, prev = NULL) {
    z <- stats::qnorm(1 - (1 - level) / 2)
    n <- a + b + c + d
    se <- akmPropCI(a, a + c, method, level)
    sp <- akmPropCI(d, b + d, method, level)
    acc <- akmPropCI(a + d, n, method, level)
    pv <- akmPropCI(a + c, n, method, level)

    # zero cells: add 0.5 to every cell for ratio estimates and their CIs
    cc <- if (min(a, b, c, d) == 0) 0.5 else 0
    A <- a + cc; B <- b + cc; C <- c + cc; D <- d + cc
    seR <- A / (A + C); spR <- D / (B + D)

    lrp <- seR / (1 - spR)
    lrpSE <- sqrt(1 / A - 1 / (A + C) + 1 / B - 1 / (B + D))
    lrn <- (1 - seR) / spR
    lrnSE <- sqrt(1 / C - 1 / (A + C) + 1 / D - 1 / (B + D))
    dor <- (A * D) / (B * C)
    dorSE <- sqrt(1 / A + 1 / B + 1 / C + 1 / D)

    # uncorrected Se and Sp: predictive values at a given prevalence and post-test
    # probabilities must agree with the sensitivity and specificity shown (0.4.41)
    se0 <- a / (a + c); sp0 <- d / (b + d)
    lrpRaw <- se0 / (1 - sp0); lrnRaw <- (1 - se0) / sp0
    if (is.null(prev)) {
        ppv <- akmPropCI(a, a + b, method, level)
        npv <- akmPropCI(d, c + d, method, level)
    } else {
        # Mercaldo et al. (2007) logit intervals for a given prevalence; the estimate
        # uses the raw Se/Sp, the interval the zero-corrected ones
        P <- prev
        ppvE <- se0 * P / (se0 * P + (1 - sp0) * (1 - P))
        npvE <- sp0 * (1 - P) / ((1 - se0) * P + sp0 * (1 - P))
        lp <- log(P * seR / ((1 - P) * (1 - spR)))
        vp <- ((1 - seR) / seR) / (A + C) + (spR / (1 - spR)) / (B + D)
        ln <- log((1 - P) * spR / (P * (1 - seR)))
        vn <- (seR / (1 - seR)) / (A + C) + ((1 - spR) / spR) / (B + D)
        ilogit <- function(x) 1 / (1 + exp(-x))
        ppv <- c(ppvE, min(ppvE, ilogit(lp - z * sqrt(vp))), max(ppvE, ilogit(lp + z * sqrt(vp))))
        npv <- c(npvE, min(npvE, ilogit(ln - z * sqrt(vn))), max(npvE, ilogit(ln + z * sqrt(vn))))
    }

    J <- se[1] + sp[1] - 1
    jSE <- sqrt(se[1] * (1 - se[1]) / max(1, a + c) + sp[1] * (1 - sp[1]) / max(1, b + d))

    # number needed to diagnose (1 / Youden J; Larner 2018) and number needed
    # to misdiagnose (1 / (1 - accuracy); Habibzadeh & Yadollahie 2013)
    jLo <- max(-1, J - z * jSE)
    jHi <- min(1, J + z * jSE)
    nnd <- c(if (J > 0) 1 / J else NA_real_,
             if (jLo > 0) 1 / jHi else NA_real_,
             if (jLo > 0) 1 / jLo else NA_real_)
    inv <- function(a) if (a < 1) 1 / (1 - a) else NA_real_
    nnm <- c(inv(acc[1]), inv(acc[2]), inv(acc[3]))

    list(
        sens = se, spec = sp, ppv = ppv, npv = npv, nnd = nnd, nnm = nnm, jLower = jLo,
        lrp = c(lrp, exp(log(lrp) - z * lrpSE), exp(log(lrp) + z * lrpSE)),
        lrn = c(lrn, exp(log(lrn) - z * lrnSE), exp(log(lrn) + z * lrnSE)),
        acc = acc,
        dor = c(dor, exp(log(dor) - z * dorSE), exp(log(dor) + z * dorSE)),
        youden = c(J, max(-1, J - z * jSE), min(1, J + z * jSE)),
        prev = pv,
        lrpRaw = lrpRaw, lrnRaw = lrnRaw,
        zeroCorrected = cc > 0)
}

akmPostTest <- function(pre, lr) {
    odds <- pre / (1 - pre) * lr
    odds / (1 + odds)
}

# ---------------------------------------------------------------------------
# ROC analysis (DeLong et al. 1988)
# ---------------------------------------------------------------------------

# Placement values; `pos`/`neg` are oriented so that higher = diseased
akmPlacements <- function(pos, neg) {
    m <- length(pos)
    n <- length(neg)
    allr <- rank(c(pos, neg))
    v10 <- (allr[seq_len(m)] - rank(pos)) / n
    v01 <- 1 - (allr[m + seq_len(n)] - rank(neg)) / m
    list(auc = mean(v10), v10 = v10, v01 = v01, m = m, n = n)
}

akmDelongAUC <- function(pos, neg, level = 0.95) {
    pl <- akmPlacements(pos, neg)
    se <- sqrt(stats::var(pl$v10) / pl$m + stats::var(pl$v01) / pl$n)
    z <- stats::qnorm(1 - (1 - level) / 2)
    zs <- (pl$auc - 0.5) / se
    list(auc = pl$auc, se = se,
         lower = max(0, pl$auc - z * se), upper = min(1, pl$auc + z * se),
         p = 2 * stats::pnorm(-abs(zs)), pl = pl)
}

# Paired comparison of two correlated AUCs (same subjects)
akmDelongTest <- function(pl1, pl2, level = 0.95) {
    S10 <- stats::cov(cbind(pl1$v10, pl2$v10))
    S01 <- stats::cov(cbind(pl1$v01, pl2$v01))
    S <- S10 / pl1$m + S01 / pl1$n
    L <- c(1, -1)
    se <- sqrt(as.numeric(t(L) %*% S %*% L))
    diff <- pl1$auc - pl2$auc
    z <- diff / se
    zc <- stats::qnorm(1 - (1 - level) / 2)
    list(diff = diff, se = se, lower = diff - zc * se, upper = diff + zc * se,
         z = z, p = 2 * stats::pnorm(-abs(z)))
}

# Sensitivity/specificity at every observed value. For direction "higher",
# a case is test positive when x >= cut; for "lower", when x <= cut.
akmRocCoords <- function(x, d, direction = "higher") {
    cuts <- sort(unique(x))
    nP <- sum(d)
    nN <- sum(!d)
    res <- t(sapply(cuts, function(ct) {
        pos <- if (direction == "higher") x >= ct else x <= ct
        tp <- sum(pos & d); fp <- sum(pos & !d)
        c(cut = ct, tp = tp, fp = fp, fn = nP - tp, tn = nN - fp)
    }))
    res <- as.data.frame(res)
    res$sens <- res$tp / nP
    res$spec <- res$tn / nN
    res$youden <- res$sens + res$spec - 1
    res$dist <- sqrt((1 - res$sens)^2 + (1 - res$spec)^2)
    res
}

akmOptimalCut <- function(coords, method = "youden", target = 0.9) {
    i <- switch(method,
        youden = which.max(coords$youden),
        closest = which.min(coords$dist),
        # ties broken by the other measure, so that a dominated point is never chosen
        sens = {
            ok <- which(coords$sens >= target - 1e-12)
            if (length(ok) == 0) order(-coords$sens, -coords$spec)[1] else ok[order(-coords$spec[ok], -coords$sens[ok])][1]
        },
        spec = {
            ok <- which(coords$spec >= target - 1e-12)
            if (length(ok) == 0) order(-coords$spec, -coords$sens)[1] else ok[order(-coords$sens[ok], -coords$spec[ok])][1]
        })
    out <- coords[i, ]
    attr(out, "reached") <- !(method == "sens" && max(coords$sens) < target - 1e-12) &&
                            !(method == "spec" && max(coords$spec) < target - 1e-12)
    out
}

# ---------------------------------------------------------------------------
# Sample size
# ---------------------------------------------------------------------------

# Rounds up while ignoring floating-point noise: 21 / 0.7 is 30.000000000000004
# in double precision, and ceiling() alone would give 31 instead of 30
akmCeil <- function(x) ceiling(x - 1e-9)

# Smallest integer n with powerFun(n) >= target (powerFun increasing in n)
akmSolveN <- function(powerFun, target, nmin = 2, nmax = 1e7) {
    if (powerFun(nmin) >= target)
        return(nmin)
    lo <- nmin
    hi <- nmin * 2
    while (powerFun(hi) < target) {
        lo <- hi
        hi <- hi * 2
        if (hi > nmax)
            return(NA_real_)
    }
    while (hi - lo > 1) {
        mid <- floor((lo + hi) / 2)
        if (powerFun(mid) >= target) hi <- mid else lo <- mid
    }
    hi
}

akmPowT2 <- function(n1, ratio, delta, sd, alpha, sides) {
    n2 <- akmCeil(ratio * n1)
    df <- n1 + n2 - 2
    ncp <- abs(delta) / (sd * sqrt(1 / n1 + 1 / n2))
    tc <- stats::qt(1 - alpha / sides, df)
    pw <- stats::pt(tc, df, ncp, lower.tail = FALSE)
    if (sides == 2) pw <- pw + stats::pt(-tc, df, ncp)
    pw
}

akmPowTpaired <- function(n, delta, sd, alpha, sides) {
    df <- n - 1
    ncp <- abs(delta) * sqrt(n) / sd
    tc <- stats::qt(1 - alpha / sides, df)
    pw <- stats::pt(tc, df, ncp, lower.tail = FALSE)
    if (sides == 2) pw <- pw + stats::pt(-tc, df, ncp)
    pw
}

# n = per-group size, k groups, Cohen's f
akmPowAnova <- function(n, k, f, alpha) {
    N <- n * k
    df1 <- k - 1
    df2 <- N - k
    stats::pf(stats::qf(1 - alpha, df1, df2), df1, df2, ncp = f^2 * N, lower.tail = FALSE)
}

akmPowChisq <- function(N, w, df, alpha) {
    stats::pchisq(stats::qchisq(1 - alpha, df), df, ncp = w^2 * N, lower.tail = FALSE)
}

akmPowCorr <- function(N, r, alpha, sides) {
    if (N <= 3)
        return(NA_real_)
    C <- 0.5 * log((1 + abs(r)) / (1 - abs(r)))
    stats::pnorm(C * sqrt(N - 3) - stats::qnorm(1 - alpha / sides))
}

# Two independent proportions (Fleiss, Levin & Paik); n1 = group 1 size
akmNTwoProps <- function(p1, p2, ratio, alpha, power, sides, correct = TRUE) {
    za <- stats::qnorm(1 - alpha / sides)
    zb <- stats::qnorm(power)
    pbar <- (p1 + ratio * p2) / (1 + ratio)
    qbar <- 1 - pbar
    d <- abs(p1 - p2)
    n <- (za * sqrt((1 + 1 / ratio) * pbar * qbar) +
          zb * sqrt(p1 * (1 - p1) + p2 * (1 - p2) / ratio))^2 / d^2
    if (correct)
        n <- n / 4 * (1 + sqrt(1 + 2 * (ratio + 1) / (n * ratio * d)))^2
    n
}

akmPowTwoProps <- function(n1, p1, p2, ratio, alpha, sides) {
    za <- stats::qnorm(1 - alpha / sides)
    pbar <- (p1 + ratio * p2) / (1 + ratio)
    num <- abs(p1 - p2) * sqrt(n1) - za * sqrt((1 + 1 / ratio) * pbar * (1 - pbar))
    stats::pnorm(num / sqrt(p1 * (1 - p1) + p2 * (1 - p2) / ratio))
}

# Hanley & McNeil (1982) variance of an AUC
akmAucVar <- function(A, nPos, nNeg) {
    Q1 <- A / (2 - A)
    Q2 <- 2 * A^2 / (1 + A)
    (A * (1 - A) + (nPos - 1) * (Q1 - A^2) + (nNeg - 1) * (Q2 - A^2)) / (nPos * nNeg)
}

akmPowAuc <- function(nPos, ratio, A, A0, alpha, sides) {
    nNeg <- ratio * nPos
    za <- stats::qnorm(1 - alpha / sides)
    v0 <- akmAucVar(A0, nPos, nNeg)
    v1 <- akmAucVar(A, nPos, nNeg)
    stats::pnorm((abs(A - A0) - za * sqrt(v0)) / sqrt(v1))
}

# Schoenfeld (1983): required number of events for a log-rank test
akmEventsLogrank <- function(hr, ratio, alpha, power, sides) {
    za <- stats::qnorm(1 - alpha / sides)
    zb <- stats::qnorm(power)
    p1 <- 1 / (1 + ratio)
    p2 <- ratio / (1 + ratio)
    (za + zb)^2 / (p1 * p2 * log(hr)^2)
}

akmPowLogrank <- function(events, hr, ratio, alpha, sides) {
    p1 <- 1 / (1 + ratio)
    p2 <- ratio / (1 + ratio)
    stats::pnorm(sqrt(events * p1 * p2) * abs(log(hr)) - stats::qnorm(1 - alpha / sides))
}

akmFPC <- function(n0, N) {
    if (is.null(N) || is.na(N) || N <= 0)
        return(n0)
    n0 / (1 + (n0 - 1) / N)
}

# ---------------------------------------------------------------------------
# Formatting helpers (language independent)
# ---------------------------------------------------------------------------

akmFmt <- function(x, digits = 2) {
    if (length(x) == 0 || is.na(x))
        return("—")
    # adding 0 turns a rounded -0 into 0 (no "-0.0")
    formatC(round(x, digits) + 0, format = "f", digits = digits)
}

akmFmtVec <- function(x, digits = 2) formatC(x, format = "f", digits = digits)

akmFmtP <- function(p) {
    if (is.na(p))
        return("—")
    if (p < 0.001)
        return("p<0.001")
    paste0("p=", formatC(p, format = "f", digits = 3))
}

# `tpl` is a translated template such as "{}%" (English) or "%{}" (Turkish)
akmFmtPct <- function(x, tpl = "{}%", digits = 1) {
    if (is.na(x))
        return("—")
    sub("{}", formatC(100 * x, format = "f", digits = digits), tpl, fixed = TRUE)
}

akmEsc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
}

# ---------------------------------------------------------------------------
# Descriptives for Table 1
# ---------------------------------------------------------------------------

# SPSS-style skewness (G1) and excess kurtosis (G2)
akmSkewKurt <- function(x) {
    x <- x[is.finite(x)]
    n <- length(x)
    s <- stats::sd(x)
    if (n < 4 || !is.finite(s) || s == 0)
        return(c(skew = NA_real_, kurt = NA_real_))
    z <- (x - mean(x)) / s
    skew <- n / ((n - 1) * (n - 2)) * sum(z^3)
    kurt <- n * (n + 1) / ((n - 1) * (n - 2) * (n - 3)) * sum(z^4) -
        3 * (n - 1)^2 / ((n - 2) * (n - 3))
    c(skew = skew, kurt = kurt)
}

# p value of the group comparison chosen by akmDecide() (Table 1)
akmGroupP <- function(code, y, g) {
    g <- droplevels(as.factor(g))
    p <- tryCatch(switch(code,
        ttest_welch = stats::t.test(y ~ g, var.equal = FALSE)$p.value,
        ttest_student = stats::t.test(y ~ g, var.equal = TRUE)$p.value,
        mwu = suppressWarnings(stats::wilcox.test(y ~ g, exact = FALSE))$p.value,   # as in the comparison panel
        anova_welch = stats::oneway.test(y ~ g, var.equal = FALSE)$p.value,
        kw = stats::kruskal.test(y ~ g)$p.value,
        robust = akmT1way(y, g)$p,
        chisq = suppressWarnings(stats::chisq.test(table(g, y), correct = TRUE))$p.value,   # Yates only in 2x2
        fisher = stats::fisher.test(table(g, y))$p.value,
        fisher_rxc = tryCatch(stats::fisher.test(table(g, y), workspace = 2e7)$p.value,
            error = function(e) {
                set.seed(1)
                stats::fisher.test(table(g, y), simulate.p.value = TRUE, B = 1e5)$p.value
            }),
        NA_real_), error = function(e) NA_real_)
    p
}

# ---------------------------------------------------------------------------
# Normality tests (no extra dependencies)
# ---------------------------------------------------------------------------

# Kolmogorov-Smirnov with Lilliefors correction (as nortest::lillie.test, SPSS)
akmLillie <- function(x) {
    x <- sort(x[is.finite(x)])
    n <- length(x)
    if (n < 5 || stats::sd(x) == 0)
        return(c(stat = NA_real_, p = NA_real_))
    p <- stats::pnorm((x - mean(x)) / stats::sd(x))
    K <- max(max(seq_len(n) / n - p), max(p - (seq_len(n) - 1) / n))
    if (n <= 100) {
        Kd <- K
        nd <- n
    } else {
        Kd <- K * ((n / 100)^0.49)
        nd <- 100
    }
    pv <- exp(-7.01256 * Kd^2 * (nd + 2.78019) + 2.99587 * Kd * sqrt(nd + 2.78019) -
              0.122119 + 0.974598 / sqrt(nd) + 1.67997 / nd)
    if (pv > 0.1) {
        KK <- (sqrt(n) - 0.01 + 0.85 / sqrt(n)) * K
        pv <- if (KK <= 0.302) 1
            else if (KK <= 0.5) 2.76773 - 19.828315 * KK + 80.709644 * KK^2 - 138.55152 * KK^3 + 81.218052 * KK^4
            else if (KK <= 0.9) -4.901232 + 40.662806 * KK - 97.490286 * KK^2 + 94.029866 * KK^3 - 32.355711 * KK^4
            else if (KK <= 1.31) 6.198765 - 19.558097 * KK + 23.186922 * KK^2 - 12.234627 * KK^3 + 2.423045 * KK^4
            else 0
    }
    c(stat = K, p = pv)
}

# Anderson-Darling (as nortest::ad.test)
akmAD <- function(x) {
    x <- sort(x[is.finite(x)])
    n <- length(x)
    if (n < 8 || stats::sd(x) == 0)
        return(c(stat = NA_real_, p = NA_real_))
    z <- (x - mean(x)) / stats::sd(x)
    h <- (2 * seq_len(n) - 1) * (stats::pnorm(z, log.p = TRUE) + rev(stats::pnorm(-z, log.p = TRUE)))
    A <- -n - mean(h)
    AA <- (1 + 0.75 / n + 2.25 / n^2) * A
    pv <- if (AA < 0.2) 1 - exp(-13.436 + 101.14 * AA - 223.73 * AA^2)
        else if (AA < 0.34) 1 - exp(-8.318 + 42.796 * AA - 59.938 * AA^2)
        else if (AA < 0.6) exp(0.9177 - 4.279 * AA - 1.38 * AA^2)
        else if (AA < 10) exp(1.2937 - 5.709 * AA + 0.0186 * AA^2)
        else 3.7e-24
    c(stat = A, p = pv)
}

# D'Agostino-Pearson K2 omnibus test (skewness: D'Agostino 1970;
# kurtosis: Anscombe & Glynn 1983); needs n >= 20
akmDagostino <- function(x) {
    x <- x[is.finite(x)]
    n <- length(x)
    if (n < 20 || stats::sd(x) == 0)
        return(c(stat = NA_real_, p = NA_real_))
    d <- x - mean(x)
    m2 <- mean(d^2); m3 <- mean(d^3); m4 <- mean(d^4)
    b1 <- m3 / m2^1.5
    y <- b1 * sqrt((n + 1) * (n + 3) / (6 * (n - 2)))
    beta2 <- 3 * (n^2 + 27 * n - 70) * (n + 1) * (n + 3) / ((n - 2) * (n + 5) * (n + 7) * (n + 9))
    W2 <- -1 + sqrt(2 * (beta2 - 1))
    delta <- 1 / sqrt(log(sqrt(W2)))
    a <- sqrt(2 / (W2 - 1))
    Z1 <- delta * log(y / a + sqrt((y / a)^2 + 1))
    b2 <- m4 / m2^2
    E <- 3 * (n - 1) / (n + 1)
    varb2 <- 24 * n * (n - 2) * (n - 3) / ((n + 1)^2 * (n + 3) * (n + 5))
    xs <- (b2 - E) / sqrt(varb2)
    sb1 <- 6 * (n^2 - 5 * n + 2) / ((n + 7) * (n + 9)) * sqrt(6 * (n + 3) * (n + 5) / (n * (n - 2) * (n - 3)))
    A <- 6 + 8 / sb1 * (2 / sb1 + sqrt(1 + 4 / sb1^2))
    t <- (1 - 2 / A) / (1 + xs * sqrt(2 / (A - 4)))
    Z2 <- ((1 - 2 / (9 * A)) - sign(t) * abs(t)^(1 / 3)) / sqrt(2 / (9 * A))
    K2 <- Z1^2 + Z2^2
    c(stat = K2, p = stats::pchisq(K2, 2, lower.tail = FALSE))
}

# Values beyond the Tukey fences: outlier 1.5-3 x IQR ('o'), extreme > 3 x IQR ('*').
# dist = distance from the nearer box edge in IQR units.
akmOutlierTable <- function(x, rows, type = 7) {
    ok <- is.finite(x)
    v <- x[ok]
    rows <- rows[ok]
    if (length(v) < 3)
        return(NULL)
    q <- akmQuartiles(v, type)
    iqr <- q[3] - q[1]
    med <- q[2]
    d <- ifelse(v > q[3], v - q[3], ifelse(v < q[1], q[1] - v, 0))
    dist <- if (iqr > 0) d / iqr else ifelse(d > 0, Inf, 0)
    # the same fence comparisons as akmExtremeFlags, so the list and the count agree at a fence
    tukey <- ifelse(v < q[1] - 3 * iqr | v > q[3] + 3 * iqr, "extreme",
             ifelse(v < q[1] - 1.5 * iqr | v > q[3] + 1.5 * iqr, "outlier", "none"))
    flag <- tukey != "none"
    if (!any(flag))
        return(data.frame())
    out <- data.frame(row = rows[flag], value = v[flag], dist = dist[flag],
                      tukey = tukey[flag], side = ifelse(v[flag] > med, "above", "below"),
                      stringsAsFactors = FALSE)
    out <- out[order(-out$dist), ]
    # IQR = 0: the distance has no IQR units; Inf is kept only for the ordering
    out$dist[!is.finite(out$dist)] <- NA
    out
}

# ---------------------------------------------------------------------------
# Risk measures (cohort / RCT and case-control)
# ---------------------------------------------------------------------------

# a = exposed with event, b = exposed without event,
# c = unexposed with event, d = unexposed without event
akmRiskMeasures <- function(a, b, c, d, level = 0.95, rdMethod = "newcombe") {
    z <- stats::qnorm(1 - (1 - level) / 2)
    n1 <- a + b
    n0 <- c + d
    w1 <- akmPropCI(a, n1, "wilson", level)
    w0 <- akmPropCI(c, n0, "wilson", level)
    r1 <- w1[1]
    r0 <- w0[1]
    rd <- r1 - r0
    rdCI <- if (rdMethod == "wald") {
        se <- sqrt(r1 * (1 - r1) / n1 + r0 * (1 - r0) / n0)
        c(rd - z * se, rd + z * se)
    } else {
        # Newcombe (1998) hybrid score interval, method 10
        c(rd - sqrt((r1 - w1[2])^2 + (w0[3] - r0)^2),
          rd + sqrt((w1[3] - r1)^2 + (r0 - w0[2])^2))
    }
    # a Wald interval can leave [-1, 1]; a risk difference cannot
    rdCI <- c(max(-1, rdCI[1]), min(1, rdCI[2]))
    # zero cells (0.4.41): 0.5 only where the ratio needs it. The RR is defined
    # whenever both groups have events; the OR needs it for any zero cell.
    ccR <- if (a == 0 || c == 0) 0.5 else 0
    cc <- if (min(a, b, c, d) == 0) 0.5 else 0
    rr <- ((a + ccR) / (a + b + 2 * ccR)) / ((c + ccR) / (c + d + 2 * ccR))
    rrSE <- sqrt(1 / (a + ccR) - 1 / (a + b + 2 * ccR) + 1 / (c + ccR) - 1 / (c + d + 2 * ccR))
    A <- a + cc; B <- b + cc; C <- c + cc; D <- d + cc
    or <- (A * D) / (B * C)
    orSE <- sqrt(1 / A + 1 / B + 1 / C + 1 / D)
    # no events at all, or events in everyone (audit B5): the outcome does not vary,
    # so no ratio can be estimated; only the risks and their difference remain
    noContrast <- (a + c == 0) || (b + d == 0)
    if (noContrast) {
        rr <- or <- NA_real_; rrSE <- orSE <- NA_real_
        ccR <- cc <- 0
    }
    list(n1 = n1, n0 = n0,
         r1 = w1, r0 = w0,
         rd = c(rd, rdCI),
         rr = c(rr, exp(log(rr) - z * rrSE), exp(log(rr) + z * rrSE)),
         or = c(or, exp(log(or) - z * orSE), exp(log(or) + z * orSE)),
         odds1 = A / B, odds0 = C / D,
         rrCorrected = ccR > 0, orCorrected = cc > 0,
         zeroCorrected = ccR > 0 || cc > 0, noContrast = noContrast)
}

# Number needed to treat (Altman 1998). `harmful`: the event is undesirable.
# Returns the point estimate, its type (benefit / harm) and the CI limits;
# when the CI of the risk difference includes 0 the interval runs through
# infinity and is returned as text limits.
akmNNT <- function(rd, harmful = TRUE) {
    est <- rd[1]; lo <- rd[2]; hi <- rd[3]
    benefitSign <- if (harmful) -1 else 1     # direction of a favourable change
    type <- if (sign(est) == benefitSign) "benefit" else "harm"
    nnt <- if (est == 0) Inf else 1 / abs(est)
    if (lo > 0 || hi < 0) {
        lims <- sort(1 / abs(c(lo, hi)))
        return(list(nnt = nnt, type = type, lower = lims[1], upper = lims[2], crosses = FALSE))
    }
    benLim <- if (benefitSign < 0) lo else hi
    harmLim <- if (benefitSign < 0) hi else lo
    list(nnt = nnt, type = type, lower = NA_real_, upper = NA_real_, crosses = TRUE,
         nntb = if (benLim == 0) Inf else 1 / abs(benLim),
         nnth = if (harmLim == 0) Inf else 1 / abs(harmLim))
}

# ---------------------------------------------------------------------------
# Agreement: kappa family, ICC, Bland-Altman
# ---------------------------------------------------------------------------

akmKappaWeights <- function(k, type = "none") {
    i <- matrix(seq_len(k), k, k)
    j <- t(i)
    switch(type,
        linear = 1 - abs(i - j) / (k - 1),
        quadratic = 1 - (i - j)^2 / (k - 1)^2,
        diag(k))
}

# Cohen's (weighted) kappa with the Fleiss, Cohen & Everitt (1969) variances
akmCohenKappa <- function(x, y, lev, type = "none", level = 0.95) {
    tab <- table(factor(x, levels = lev), factor(y, levels = lev))
    n <- sum(tab)
    k <- length(lev)
    W <- akmKappaWeights(k, type)
    p <- tab / n
    pr <- rowSums(p)
    pc <- colSums(p)
    po <- sum(W * p)
    pe <- sum(W * outer(pr, pc))
    kap <- (po - pe) / (1 - pe)
    wr <- as.vector(W %*% pc)
    wc <- as.vector(t(W) %*% pr)
    term <- outer(wr, wc, "+")
    v <- (sum(p * (W - term * (1 - kap))^2) - (kap - pe * (1 - kap))^2) / (n * (1 - pe)^2)
    v0 <- (sum(outer(pr, pc) * (W - term)^2) - pe^2) / (n * (1 - pe)^2)
    zc <- stats::qnorm(1 - (1 - level) / 2)
    se <- sqrt(max(v, 0))
    zz <- kap / sqrt(v0)
    list(kappa = kap, se = se, lower = max(-1, kap - zc * se), upper = min(1, kap + zc * se),
         z = zz, p = 2 * stats::pnorm(-abs(zz)), po = po, pe = pe, n = n, tab = tab,
         pabak = (k * sum(diag(p)) - 1) / (k - 1))
}

# Fleiss' kappa for m >= 2 raters (Fleiss 1971); z test as irr::kappam.fleiss
akmFleissKappa <- function(R, lev) {
    n <- nrow(R)
    m <- ncol(R)
    nij <- t(apply(R, 1, function(r) table(factor(r, levels = lev))))
    pj <- colSums(nij) / (n * m)
    Pi <- (rowSums(nij^2) - m) / (m * (m - 1))
    Pbar <- mean(Pi)
    PbarE <- sum(pj^2)
    kap <- (Pbar - PbarE) / (1 - PbarE)
    # variance under H0: Fleiss, Nee & Landis (1979)
    q <- sum(pj * (1 - pj))
    v0 <- 2 / (q^2 * n * m * (m - 1)) * (q^2 - sum(pj * (1 - pj) * (1 - 2 * pj)))
    zz <- kap / sqrt(v0)
    kj <- 1 - colSums(nij * (m - nij)) / (n * m * (m - 1) * pj * (1 - pj))
    vj <- 2 / (n * m * (m - 1))
    list(kappa = kap, z = zz, p = 2 * stats::pnorm(-abs(zz)), n = n, m = m,
         cat = data.frame(level = lev, kappa = kj, z = kj / sqrt(vj),
                          p = 2 * stats::pnorm(-abs(kj / sqrt(vj))), stringsAsFactors = FALSE))
}

# Bootstrap percentile CI of Fleiss' kappa (resampling subjects)
akmFleissBoot <- function(R, lev, level = 0.95, B = 1000) {
    old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
    set.seed(2024)
    ks <- replicate(B, {
        idx <- sample.int(nrow(R), replace = TRUE)
        suppressWarnings(akmFleissKappa(R[idx, , drop = FALSE], lev)$kappa)
    })
    if (!is.null(old)) assign(".Random.seed", old, envir = globalenv())
    stats::quantile(ks, c((1 - level) / 2, 1 - (1 - level) / 2), na.rm = TRUE, names = FALSE)
}

# Shrout & Fleiss (1979) / McGraw & Wong (1996) ICCs with F tests and CIs
akmICC <- function(Y, level = 0.95) {
    Y <- as.matrix(Y)
    n <- nrow(Y)
    k <- ncol(Y)
    alpha <- 1 - level
    gm <- mean(Y)
    SSR <- k * sum((rowMeans(Y) - gm)^2)
    SSC <- n * sum((colMeans(Y) - gm)^2)
    SST <- sum((Y - gm)^2)
    SSE <- SST - SSR - SSC
    MSR <- SSR / (n - 1)
    MSC <- SSC / (k - 1)
    MSE <- SSE / ((n - 1) * (k - 1))
    MSW <- (SSC + SSE) / (n * (k - 1))
    icc1 <- (MSR - MSW) / (MSR + (k - 1) * MSW)
    icc2 <- (MSR - MSE) / (MSR + (k - 1) * MSE + k * (MSC - MSE) / n)
    icc3 <- (MSR - MSE) / (MSR + (k - 1) * MSE)
    icc1k <- (MSR - MSW) / MSR
    icc2k <- (MSR - MSE) / (MSR + (MSC - MSE) / n)
    icc3k <- (MSR - MSE) / MSR
    F1 <- MSR / MSW; df1n <- n - 1; df1d <- n * (k - 1)
    F3 <- MSR / MSE; df3n <- n - 1; df3d <- (n - 1) * (k - 1)
    F1L <- F1 / stats::qf(1 - alpha / 2, df1n, df1d)
    F1U <- F1 * stats::qf(1 - alpha / 2, df1d, df1n)
    F3L <- F3 / stats::qf(1 - alpha / 2, df3n, df3d)
    F3U <- F3 * stats::qf(1 - alpha / 2, df3d, df3n)
    Fj <- MSC / MSE
    vn <- (k - 1) * (n - 1) * (k * icc2 * Fj + n * (1 + (k - 1) * icc2) - k * icc2)^2
    vd <- (n - 1) * k^2 * icc2^2 * Fj^2 + (n * (1 + (k - 1) * icc2) - k * icc2)^2
    v <- vn / vd
    FU2 <- stats::qf(1 - alpha / 2, n - 1, v)
    FL2 <- stats::qf(1 - alpha / 2, v, n - 1)
    L2 <- n * (MSR - FU2 * MSE) / (FU2 * (k * MSC + (k * n - k - n) * MSE) + n * MSR)
    U2 <- n * (FL2 * MSR - MSE) / (k * MSC + (k * n - k - n) * MSE + n * FL2 * MSR)
    out <- data.frame(
        form = c("ICC1", "ICC2", "ICC3", "ICC1k", "ICC2k", "ICC3k"),
        icc = c(icc1, icc2, icc3, icc1k, icc2k, icc3k),
        lower = c((F1L - 1) / (F1L + k - 1), L2, (F3L - 1) / (F3L + k - 1),
                  1 - 1 / F1L, L2 * k / (1 + L2 * (k - 1)), 1 - 1 / F3L),
        upper = c((F1U - 1) / (F1U + k - 1), U2, (F3U - 1) / (F3U + k - 1),
                  1 - 1 / F1U, U2 * k / (1 + U2 * (k - 1)), 1 - 1 / F3U),
        F = c(F1, F3, F3, F1, F3, F3),
        df1 = c(df1n, df3n, df3n, df1n, df3n, df3n),
        df2 = c(df1d, df3d, df3d, df1d, df3d, df3d),
        stringsAsFactors = FALSE)
    out$p <- stats::pf(out$F, out$df1, out$df2, lower.tail = FALSE)
    out
}

# Bland & Altman (1986, 1999): bias, limits of agreement and their CIs
akmBlandAltman <- function(x1, x2, level = 0.95, percent = FALSE) {
    ok <- is.finite(x1) & is.finite(x2)
    zeroMean <- if (percent) sum(ok & (x1 + x2) == 0) else 0
    if (percent) ok <- ok & (x1 + x2) != 0          # percentage of a mean of 0 is undefined
    x1 <- x1[ok]; x2 <- x2[ok]
    m <- (x1 + x2) / 2
    d <- if (percent) 100 * (x1 - x2) / m else x1 - x2
    n <- length(d)
    nDropped <- zeroMean
    bias <- mean(d)
    s <- stats::sd(d)
    # limits of agreement are always mean ± 1.96 SD (Bland & Altman); `level` sets
    # only the confidence intervals of the bias and of the limits
    z <- stats::qnorm(0.975)
    tq <- stats::qt(1 - (1 - level) / 2, n - 1)
    seB <- s / sqrt(n)
    seL <- sqrt(3 * s^2 / n)
    lo <- bias - z * s
    hi <- bias + z * s
    fit <- stats::lm(d ~ m)
    cf <- suppressWarnings(summary(fit)$coefficients)
    if (nrow(cf) < 2) cf <- rbind(cf, c(NA, NA, NA, NA))
    list(n = n, nDropped = nDropped, mean = m, diff = d, bias = c(bias, bias - tq * seB, bias + tq * seB), sd = s,
         loa_lo = c(lo, lo - tq * seL, lo + tq * seL), loa_hi = c(hi, hi - tq * seL, hi + tq * seL),
         biasP = if (isTRUE(s > 0)) 2 * stats::pt(-abs(bias / (s / sqrt(n))), n - 1) else if (bias == 0) NA_real_ else 0,
         slope = cf[2, 1], slopeP = cf[2, 4], intercept = cf[1, 1],
         swP = akmShapiro(d)["p"])
}

# ---------------------------------------------------------------------------
# Missing data: EM estimates and Little's MCAR test (Little 1988)
# ---------------------------------------------------------------------------

# Maximum-likelihood mean vector and covariance matrix of a multivariate
# normal sample with missing values (EM algorithm). Rows must have at least
# one observed value.
akmEMNorm <- function(X, maxit = 5000, tol = 1e-10) {
    X <- as.matrix(X)
    n <- nrow(X)
    p <- ncol(X)
    miss <- is.na(X)
    mu <- colMeans(X, na.rm = TRUE)
    S <- diag(apply(X, 2, stats::var, na.rm = TRUE), p)
    pat <- apply(miss, 1, function(r) paste(as.integer(r), collapse = ""))
    groups <- split(seq_len(n), pat)
    for (it in seq_len(maxit)) {
        T1 <- numeric(p)
        T2 <- matrix(0, p, p)
        for (rows in groups) {
            m <- miss[rows[1], ]
            o <- !m
            Xf <- matrix(0, length(rows), p)
            Xf[, o] <- X[rows, o]
            if (any(m)) {
                B <- S[m, o, drop = FALSE] %*% solve(S[o, o, drop = FALSE])
                Xf[, m] <- sweep(sweep(X[rows, o, drop = FALSE], 2, mu[o]) %*% t(B), 2, mu[m], "+")
                C <- S[m, m, drop = FALSE] - B %*% S[o, m, drop = FALSE]
                T2[m, m] <- T2[m, m] + length(rows) * C
            }
            T1 <- T1 + colSums(Xf)
            T2 <- T2 + crossprod(Xf)
        }
        muN <- T1 / n
        SN <- T2 / n - tcrossprod(muN)
        done <- max(abs(muN - mu)) < tol && max(abs(SN - S)) < tol
        mu <- muN
        S <- SN
        if (done)
            break
    }
    list(mu = mu, sigma = S, iter = it)
}

# Little's chi-square test of missing completely at random for numeric data
akmLittleMCAR <- function(X) {
    X <- as.matrix(X)
    X <- X[rowSums(!is.na(X)) > 0, , drop = FALSE]
    n <- nrow(X)
    p <- ncol(X)
    em <- akmEMNorm(X)
    miss <- is.na(X)
    pat <- apply(miss, 1, function(r) paste(as.integer(r), collapse = ""))
    d2 <- 0
    df <- 0
    for (rows in split(seq_len(n), pat)) {
        o <- !miss[rows[1], ]
        dif <- colMeans(X[rows, o, drop = FALSE]) - em$mu[o]
        d2 <- d2 + length(rows) * drop(t(dif) %*% solve(em$sigma[o, o, drop = FALSE]) %*% dif)
        df <- df + sum(o)
    }
    df <- df - p
    list(statistic = d2, df = df, p = if (df > 0) stats::pchisq(d2, df, lower.tail = FALSE) else NA_real_,
         patterns = length(unique(pat)), n = n)
}

# p value for "is missingness of one variable related to another variable?":
# Mann-Whitney U for a numeric variable, chi-square (Fisher when expected < 5)
# for a categorical one. `isMiss` is the missingness indicator of the first.
akmMissAssoc <- function(isMiss, w) {
    ok <- !is.na(w)
    r <- isMiss[ok]
    w <- w[ok]
    if (sum(r) < 2 || sum(!r) < 2)
        return(NA_real_)
    if (is.numeric(w)) {
        if (length(unique(w)) < 2)
            return(NA_real_)
        return(suppressWarnings(stats::wilcox.test(w[r], w[!r], exact = FALSE)$p.value))
    }
    tb <- table(r, droplevels(as.factor(w)))
    if (ncol(tb) < 2)
        return(NA_real_)
    ex <- suppressWarnings(stats::chisq.test(tb, correct = FALSE)$expected)
    if (any(ex < 5))
        return(tryCatch(stats::fisher.test(tb, workspace = 2e7)$p.value,
                        error = function(e) stats::fisher.test(tb, simulate.p.value = TRUE, B = 5000)$p.value))
    suppressWarnings(stats::chisq.test(tb, correct = FALSE)$p.value)
}

# jamovi's ggtheme carries discrete colour and fill scales from its palette;
# they would replace the module's own scales (and fail on continuous ones), so
# only the theme elements are kept.
akmTheme <- function(ggtheme) {
    if (is.null(ggtheme))
        return(NULL)
    if (inherits(ggtheme, "Scale"))
        return(NULL)
    if (is.list(ggtheme) && !inherits(ggtheme, "theme"))
        return(Filter(function(x) !inherits(x, "Scale"), ggtheme))
    ggtheme
}

# ---------------------------------------------------------------------------
# Differences with confidence intervals
# ---------------------------------------------------------------------------

# x1/n1 - x2/n2 with the Newcombe (1998) hybrid score interval (method 10)
akmNewcombeDiff <- function(x1, n1, x2, n2, level = 0.95) {
    w1 <- akmPropCI(x1, n1, "wilson", level)
    w2 <- akmPropCI(x2, n2, "wilson", level)
    d <- w1[1] - w2[1]
    c(d, d - sqrt((w1[1] - w1[2])^2 + (w2[3] - w2[1])^2),
      d + sqrt((w1[3] - w1[1])^2 + (w2[1] - w2[2])^2))
}

# Paired proportions, first minus second, from the table of the pairs
# (a = yes/yes, b = yes/no, cc = no/yes, d = no/no): Newcombe (1998, paired
# data) square-and-add interval, method 10, with Newcombe's continuity-corrected
# phi: max(ad - bc - n/2, 0) / sqrt(margins) when ad > bc
akmNewcombePaired <- function(a, b, cc, d, level = 0.95) {
    n <- a + b + cc + d
    w1 <- akmPropCI(a + b, n, "wilson", level)
    w2 <- akmPropCI(a + cc, n, "wilson", level)
    D <- w1[1] - w2[1]
    den <- (a + b) * (cc + d) * (a + cc) * (b + d)
    phi <- if (den == 0) 0 else if (a * d > b * cc) max(a * d - b * cc - n / 2, 0) / sqrt(den)
           else (a * d - b * cc) / sqrt(den)
    l1 <- w1[1] - w1[2]; u1 <- w1[3] - w1[1]
    l2 <- w2[1] - w2[2]; u2 <- w2[3] - w2[1]
    c(D, D - sqrt(max(0, l1^2 - 2 * phi * l1 * u2 + u2^2)),
      D + sqrt(max(0, u1^2 - 2 * phi * u1 * l2 + l2^2)))
}

# Variance of a sample median (Price & Bonett 2001)
akmMedianVarBP <- function(x) {
    x <- sort(x[is.finite(x)])
    n <- length(x)
    k <- max(1, round((n + 1) / 2 - sqrt(n)))
    z <- stats::qnorm(1 - stats::pbinom(k - 1, n, 0.5))
    ((x[n - k + 1] - x[k]) / (2 * z))^2
}

# Difference between two independent medians with the Bonett & Price (2002) interval
akmMedianDiffBP <- function(x, y, level = 0.95) {
    x <- x[is.finite(x)]
    y <- y[is.finite(y)]
    d <- stats::median(x) - stats::median(y)
    se <- sqrt(akmMedianVarBP(x) + akmMedianVarBP(y))
    z <- stats::qnorm(1 - (1 - level) / 2)
    c(d, d - z * se, d + z * se)
}

# Median with its distribution-free (binomial) confidence interval: the r-th
# and (n - r + 1)-th order statistics (used for the median of paired differences)
akmMedianCI <- function(x, level = 0.95) {
    x <- sort(x[is.finite(x)])
    n <- length(x)
    a <- (1 - level) / 2
    r <- 0
    while (r < n && stats::pbinom(r, n, 0.5) <= a)
        r <- r + 1
    if (r == 0)
        return(c(stats::median(x), NA_real_, NA_real_))
    c(stats::median(x), x[r], x[n - r + 1])
}

# Confidence interval of a correlation coefficient via Fisher's z, with the
# Bonett & Wright (2000) standard errors for Spearman and Kendall
akmCorCI <- function(r, n, type = "pearson", level = 0.95) {
    if (!is.finite(r) || n < 5)
        return(c(NA_real_, NA_real_))
    if (abs(r) >= 1)
        return(c(r, r))
    se <- switch(type,
        spearman = sqrt((1 + r^2 / 2) / (n - 3)),
        kendall = sqrt(0.437 / (n - 4)),
        1 / sqrt(n - 3))
    q <- stats::qnorm(1 - (1 - level) / 2)
    tanh(atanh(r) + c(-1, 1) * q * se)
}

# Skewness and kurtosis criteria for normality (Kim 2013): |z| < 1.96 for
# n < 50, |z| < 3.29 for n < 300, otherwise |skewness| <= 2 and |kurtosis| <= 7;
# for a variable that cannot be negative also mean >= 2 SD (Altman & Bland 1996)
akmShapeOK <- function(x, nonneg = NULL) {
    x <- x[is.finite(x)]
    n <- length(x)
    sk <- akmSkewKurt(x)
    if (any(is.na(sk)))
        return(NA)
    # Altman & Bland (BMJ 1996): a variable that cannot be negative is skewed when mean < 2 SD
    # nonneg: decided on the whole variable by the caller (a change score negative in one
    # group only must not get different rules per group); default: this sample
    if (is.null(nonneg))
        nonneg <- min(x) >= 0
    if (isTRUE(nonneg) && mean(x) < 2 * stats::sd(x))
        return(FALSE)
    if (n >= 300)
        return(unname(abs(sk["skew"]) <= 2 && abs(sk["kurt"]) <= 7))
    ses <- sqrt(6 * n * (n - 1) / ((n - 2) * (n + 1) * (n + 3)))
    sek <- 2 * ses * sqrt((n^2 - 1) / ((n - 3) * (n + 5)))
    lim <- if (n < 50) 1.96 else 3.29
    unname(abs(sk["skew"] / ses) <= lim && abs(sk["kurt"] / sek) <= lim)
}

# Normality for describing data, as in the Akamedika flowchart: Shapiro-Wilk
# p > alpha -> normal; p <= alpha with n < largeN -> not normal; p <= alpha
# with n >= largeN -> judged on the histogram / Q-Q plot ("visual"), for which
# the skewness and kurtosis criteria stand in.
akmDescNormal <- function(x, alpha = 0.05, largeN = 30, nonneg = NULL) {
    x <- x[is.finite(x)]
    n <- length(x)
    p <- unname(akmShapiro(x)["p"])
    if (!is.na(p) && p > alpha)
        return(list(status = "normal", normal = TRUE, p = p))
    if (n < largeN)
        return(list(status = "notnormal", normal = FALSE, p = p))
    list(status = "visual", normal = isTRUE(akmShapeOK(x, nonneg)), p = p)
}

# Order of the levels of a categorical variable: "data" keeps the order defined
# in jamovi, "reverse" reverses it, "freq" sorts by decreasing frequency (ties
# keep the data order). Ordered factors stay ordered.
# text categories that are numbers ("7", "10", "2,5") in numeric order instead of
# alphabetical ("10" before "7"); the other categories follow in their own order
akmNaturalOrder <- function(lv) {
    num <- suppressWarnings(as.numeric(sub(",", ".", trimws(lv), fixed = TRUE)))
    ok <- !is.na(num)
    if (sum(ok) < 2 || mean(ok) < 0.5)
        return(seq_along(lv))
    c(which(ok)[order(num[ok])], which(!ok))
}

akmReorder <- function(x, how = "data") {
    f <- if (is.factor(x)) x else factor(x)
    lv <- levels(f)
    if (!is.ordered(f))
        lv <- lv[akmNaturalOrder(lv)]
    lv <- switch(how,
        reverse = rev(lv),
        freq = lv[order(-as.vector(table(f)[lv]))],
        lv)
    factor(as.character(f), levels = lv, ordered = is.ordered(f))
}

# ---------------------------------------------------------------------------
# Table 1: standardized differences, trend tests
# ---------------------------------------------------------------------------

# Standardized mean difference (Cohen's d with the average variance), absolute
akmSMDcont <- function(a, b) {
    a <- a[is.finite(a)]
    b <- b[is.finite(b)]
    if (length(a) < 2 || length(b) < 2)
        return(NA_real_)
    s <- sqrt((stats::var(a) + stats::var(b)) / 2)
    # both groups constant: no difference -> 0, different values -> complete separation
    if (!is.finite(s) || s == 0)
        return(if (mean(a) == mean(b)) 0 else Inf)
    abs(mean(a) - mean(b)) / s
}

# Standardized difference of a categorical variable (Yang & Dalton 2012)
akmSMDcat <- function(fa, fb, lev) {
    fa <- fa[!is.na(fa)]
    fb <- fb[!is.na(fb)]
    if (length(lev) < 2 || length(fa) == 0 || length(fb) == 0)
        return(NA_real_)
    pa <- as.vector(table(factor(fa, levels = lev))) / length(fa)
    pb <- as.vector(table(factor(fb, levels = lev))) / length(fb)
    d <- (pa - pb)[-1]
    cv <- function(p) {
        p <- p[-1]
        S <- -outer(p, p)
        diag(S) <- p * (1 - p)
        S
    }
    S <- (cv(pa) + cv(pb)) / 2
    v <- tryCatch(drop(t(d) %*% solve(S) %*% d), error = function(e) {
        # singular S (e.g. 100% vs 0%): a difference outside the span of S means
        # complete separation, i.e. an infinite SMD (a generalized inverse gives 0)
        Sg <- MASS::ginv(S)
        if (sum(abs(d - S %*% Sg %*% d)) > 1e-8) Inf else drop(t(d) %*% Sg %*% d)
    })
    sqrt(max(v, 0))
}

# SMD as text: complete separation shown as ∞
akmFmtSMD <- function(x) if (is.infinite(x)) "∞" else formatC(x, format = "f", digits = 2)

# Mean of the pairwise SMDs over all pairs of groups (as tableone does for > 2 groups)
akmSMD <- function(x, g, categorical = FALSE) {
    g <- droplevels(as.factor(g))
    lv <- levels(g)
    if (length(lv) < 2)
        return(NA_real_)
    lev <- if (categorical) levels(droplevels(as.factor(x))) else NULL
    s <- vapply(akmPairs(lv), function(ij) {
        a <- x[g == lv[ij[1]]]
        b <- x[g == lv[ij[2]]]
        if (categorical) akmSMDcat(as.character(a), as.character(b), lev) else akmSMDcont(a, b)
    }, numeric(1))
    if (all(is.na(s))) NA_real_ else mean(s, na.rm = TRUE)
}

# Jonckheere-Terpstra test for an ordered alternative across ordered groups,
# normal approximation with the tie-corrected variance (Hollander & Wolfe)
akmJT <- function(x, g) {
    ok <- is.finite(x) & !is.na(g)
    x <- x[ok]
    g <- droplevels(as.factor(g[ok]))
    lv <- levels(g)
    k <- length(lv)
    N <- length(x)
    if (k < 2 || N < 4)
        return(list(J = NA_real_, z = NA_real_, p = NA_real_))
    J <- 0
    for (i in seq_len(k - 1))
        for (j in (i + 1):k) {
            a <- x[g == lv[i]]
            b <- x[g == lv[j]]
            J <- J + sum(outer(a, b, "<")) + 0.5 * sum(outer(a, b, "=="))
        }
    n <- as.vector(table(g))
    t <- as.vector(table(x))
    EJ <- (N^2 - sum(n^2)) / 4
    V <- (N * (N - 1) * (2 * N + 5) - sum(n * (n - 1) * (2 * n + 5)) - sum(t * (t - 1) * (2 * t + 5))) / 72 +
        sum(n * (n - 1) * (n - 2)) * sum(t * (t - 1) * (t - 2)) / (36 * N * (N - 1) * (N - 2)) +
        sum(n * (n - 1)) * sum(t * (t - 1)) / (8 * N * (N - 1))
    z <- (J - EJ) / sqrt(V)
    list(J = J, z = z, p = 2 * stats::pnorm(-abs(z)))
}

# Linear-by-linear association (Mantel-Haenszel M2 = (N - 1) r^2) between two
# ordered factors scored 1, 2, ...; for a binary variable it is the
# Cochran-Armitage trend test
# ca = TRUE: Cochran-Armitage for a binary x (statistic N r^2, as DescTools);
# otherwise the linear-by-linear association test (Agresti, (N - 1) r^2)
akmLinLin <- function(x, g, ca = FALSE) {
    ok <- !is.na(x) & !is.na(g)
    a <- as.numeric(droplevels(as.factor(x[ok])))
    b <- as.numeric(droplevels(as.factor(g[ok])))
    N <- length(a)
    if (N < 3 || stats::sd(a) == 0 || stats::sd(b) == 0)
        return(list(M2 = NA_real_, p = NA_real_))
    M2 <- (if (ca) N else N - 1) * stats::cor(a, b)^2
    list(M2 = M2, p = stats::pchisq(M2, 1, lower.tail = FALSE))
}

# ---------------------------------------------------------------------------
# Detailed descriptives (SPSS Explore / SAS UNIVARIATE extras)
# ---------------------------------------------------------------------------

# distribution-free CI for the p-th quantile from order statistics (binomial);
# for p = 0.5 the same ranks as akmMedianCI
akmQuantileCI <- function(x, p, level = 0.95) {
    x <- sort(x[is.finite(x)])
    n <- length(x)
    if (n == 0)
        return(c(NA_real_, NA_real_))
    a <- (1 - level) / 2
    r <- 0
    while (r < n && stats::pbinom(r, n, p) <= a)
        r <- r + 1
    s <- n + 1
    while (s > 1 && stats::pbinom(s - 2, n, p, lower.tail = FALSE) <= a)
        s <- s - 1
    c(if (r >= 1) x[r] else NA_real_, if (s <= n) x[s] else NA_real_)
}

# CI for the standard deviation (chi-square, normal data)
akmSDCI <- function(x, level = 0.95) {
    x <- x[is.finite(x)]
    n <- length(x)
    if (n < 2)
        return(c(NA_real_, NA_real_))
    a <- (1 - level) / 2
    ss <- (n - 1) * stats::var(x)
    sqrt(ss / stats::qchisq(c(1 - a, a), n - 1))
}

# geometric mean and its CI (back-transformed t interval of the logs); all x > 0
akmGeoCI <- function(x, level = 0.95) {
    x <- x[is.finite(x)]
    n <- length(x)
    if (n < 2 || any(x <= 0))
        return(c(NA_real_, NA_real_, NA_real_))
    l <- log(x)
    h <- stats::qt(1 - (1 - level) / 2, n - 1) * stats::sd(l) / sqrt(n)
    exp(mean(l) + c(0, -h, h))
}

# winsorized mean: the lowest and highest floor(tr * n) values replaced by their neighbours
akmWinsorMean <- function(x, tr = 0.2) {
    x <- sort(x[is.finite(x)])
    n <- length(x)
    g <- floor(tr * n)
    if (n == 0)
        return(NA_real_)
    if (g > 0 && n > 2 * g) {
        x[seq_len(g)] <- x[g + 1]
        x[(n - g + 1):n] <- x[n - g]
    }
    mean(x)
}

# M-estimators of location with the scaled MAD as fixed scale, iterated from the median
akmHuber <- function(x, k = 1.339) {
    x <- x[is.finite(x)]
    if (length(x) < 3 || stats::mad(x) == 0)
        return(stats::median(x))
    tryCatch(MASS::huber(x, k = k)$mu, error = function(e) NA_real_)
}

akmBiweight <- function(x, c = 4.685, tol = 1e-8, maxit = 200) {
    x <- x[is.finite(x)]
    mu <- stats::median(x)
    s <- stats::mad(x)
    if (length(x) < 3 || s == 0)
        return(mu)
    for (i in seq_len(maxit)) {
        u <- (x - mu) / (c * s)
        w <- ifelse(abs(u) < 1, (1 - u^2)^2, 0)
        mu1 <- sum(w * x) / sum(w)
        done <- abs(mu1 - mu) < tol * s
        mu <- mu1
        if (done)
            break
    }
    mu
}

# Shapiro-Francia (as nortest::sf.test), n 5 to 5000
akmShapiroFrancia <- function(x) {
    x <- sort(x[is.finite(x)])
    n <- length(x)
    if (n < 5 || n > 5000 || stats::sd(x) == 0)
        return(c(W = NA_real_, p = NA_real_))
    W <- stats::cor(x, stats::qnorm(stats::ppoints(n, a = 3 / 8)))^2
    u <- log(n)
    v <- log(u)
    z <- (log(1 - W) - (-1.2725 + 1.0521 * (v - u))) / (1.0308 - 0.26758 * (v + 2 / u))
    c(W = W, p = stats::pnorm(z, lower.tail = FALSE))
}

# Cramer-von Mises (as nortest::cvm.test), n >= 8
akmCvM <- function(x) {
    x <- sort(x[is.finite(x)])
    n <- length(x)
    if (n < 8 || stats::sd(x) == 0)
        return(c(W = NA_real_, p = NA_real_))
    pp <- stats::pnorm((x - mean(x)) / stats::sd(x))
    W <- 1 / (12 * n) + sum((pp - (2 * seq_len(n) - 1) / (2 * n))^2)
    WW <- (1 + 0.5 / n) * W
    p <- if (WW < 0.0275) 1 - exp(-13.953 + 775.5 * WW - 12542.61 * WW^2)
         else if (WW < 0.051) 1 - exp(-5.903 + 179.546 * WW - 1515.29 * WW^2)
         else if (WW < 0.092) exp(0.886 - 31.62 * WW + 10.897 * WW^2)
         else if (WW < 1.1) exp(1.111 - 34.242 * WW + 12.832 * WW^2)
         else 7.37e-10
    c(W = W, p = p)
}

# Jarque-Bera (as moments::jarque.test)
akmJarqueBera <- function(x) {
    x <- x[is.finite(x)]
    n <- length(x)
    if (n < 3 || stats::sd(x) == 0)
        return(c(JB = NA_real_, p = NA_real_))
    d <- x - mean(x)
    m2 <- mean(d^2)
    b1 <- (mean(d^3) / m2^1.5)^2
    b2 <- mean(d^4) / m2^2
    JB <- n * b1 / 6 + n * (b2 - 3)^2 / 24
    c(JB = JB, p = stats::pchisq(JB, 2, lower.tail = FALSE))
}

# Brown-Forsythe version of Levene's test (deviations from the group medians)
akmBrownForsythe <- function(y, g) {
    g <- droplevels(as.factor(g))
    dev <- abs(y - stats::ave(y, g, FUN = stats::median))
    a <- stats::anova(stats::lm(dev ~ g))
    c(F = a[["F value"]][1], df1 = a$Df[1], df2 = a$Df[2], p = a[["Pr(>F)"]][1])
}
