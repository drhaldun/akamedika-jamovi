# Checks inst/learn/stats.js against R: writes random data sets with
# R's p values, then runs tests/learn_stats_check.js under node.
#     Rscript tests/learn_stats_check.R
set.seed(11)
cases <- list()
for (i in 1:40) {
    k <- if (i %% 2) 2 else 3
    n <- sample(4:40, k, replace = TRUE)
    g <- lapply(seq_len(k), function(j) {
        x <- rnorm(n[j], runif(1, -1, 1), runif(1, 0.5, 3))
        if (i %% 5 == 0) x <- round(x)          # ties
        if (i %% 7 == 0) x <- exp(x / 2)        # skewed
        x
    })
    yy <- unlist(g); ff <- factor(rep(seq_len(k), n))
    ref <- if (k == 2) list(
        student = t.test(g[[1]], g[[2]], var.equal = TRUE)$p.value,
        welch = t.test(g[[1]], g[[2]])$p.value,
        mwu = suppressWarnings(wilcox.test(g[[1]], g[[2]], exact = FALSE)$p.value))
    else list(
        anova = oneway.test(yy ~ ff, var.equal = TRUE)$p.value,
        welchAnova = oneway.test(yy ~ ff)$p.value,
        kruskal = kruskal.test(yy ~ ff)$p.value)
    cases[[i]] <- list(groups = g, ref = ref)
}
dir.create("tests/out", showWarnings = FALSE)
writeLines(jsonlite::toJSON(cases, digits = NA, auto_unbox = TRUE), "tests/out/learn_stats_ref.json")
dist <- list(pt = c(2.1, 7.3, 2 * pt(-2.1, 7.3)), pf = c(3.2, 2, 17.5, pf(3.2, 2, 17.5, lower.tail = FALSE)),
             pchisq = c(9.4, 3, pchisq(9.4, 3, lower.tail = FALSE)), pz = c(2.7, 2 * pnorm(-2.7)))
writeLines(jsonlite::toJSON(dist, digits = NA), "tests/out/learn_dist_ref.json")
system("node tests/learn_stats_check.js")
