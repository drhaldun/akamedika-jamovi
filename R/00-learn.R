
# Akamedika Learn: helpers shared by the teaching simulations (menu group
# "Akamedika Learn"; ornekdagilim, saglamlik). Until v0.4.41 these lived in the
# separate module akamedikalearn.

# The simulations are JavaScript files in inst/learn/. They are inlined
# in an Html result together with their configuration: jamovi runs the inline
# scripts of Html results, and each analysis has its own results document.
aklScript <- function(names) {
    one <- function(name) {
        f <- system.file("learn", name, package = "akamedika")
        if (!nzchar(f))
            f <- file.path("inst", "learn", name)   # tests run from the source tree
        paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    }
    paste(vapply(names, one, ""), collapse = "\n")
}

# Html of a simulation: a container and the inline scripts that fill it
aklSimHtml <- function(id, scripts, fun, cfg) {
    json <- jsonlite::toJSON(cfg, auto_unbox = TRUE, digits = NA, na = "null")
    json <- gsub("</", "<\\/", json, fixed = TRUE)
    paste0("<div id='", id, "'></div><script>", aklScript(scripts),
           "\nAkmLearn.", fun, "(document.getElementById('", id, "'), ", json, ");</script>")
}

aklEsc <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
}

akmlF <- function(x, d) formatC(x, format = "f", digits = max(0, d))

# order statistic r for the distribution-free CI of a median: x(r) to x(n - r + 1);
# 0 when no interval reaches the level (the tolerance keeps exact levels such as
# 75% at n = 3 or 87.5% at n = 4 from losing the order statistic to rounding)
aklMedianR <- function(n, level) {
    a <- (1 - level) / 2
    r <- 0
    while (r < n && stats::pbinom(r, n, 0.5) <= a + 1e-12)
        r <- r + 1
    r
}

# exact coverage of x(r) to x(n - r + 1) (the range when r = 0): it cannot hit the
# level exactly, e.g. 97.85% at n = 10 for 95%
aklMedianCov <- function(n, level) {
    r <- max(1, aklMedianR(n, level))
    1 - 2 * stats::pbinom(r - 1, n, 0.5)
}

# density of the sampling.js populations at their median, and the median itself
# (mean mu, SD sigma); the SE of the median is about 1 / (2 f(M) sqrt(n))
aklPopMedian <- function(shape, mu, sigma) {
    s <- 0.6
    E <- exp(s^2 / 2)
    sV <- sqrt((exp(s^2) - 1) * exp(s^2))
    switch(shape,
        right = list(median = mu + sigma * (1 - E) / sV, f = stats::dnorm(0) * sV / (s * sigma)),
        left = list(median = mu - sigma * (1 - E) / sV, f = stats::dnorm(0) * sV / (s * sigma)),
        uniform = list(median = mu, f = 1 / (2 * sqrt(3) * sigma)),
        bimodal = list(median = mu, f = stats::dnorm(0.8 / 0.6) / (0.6 * sigma)),
        list(median = mu, f = stats::dnorm(0) / sigma))
}

# notes and exercises as Html: list(h = heading, p = paragraph, l = list items)
aklNotesHtml <- function(parts) {
    out <- vapply(parts, function(x) {
        switch(x[[1]],
            h = paste0("<h4 style='margin:12px 0 4px;color:#1B1F3B'>", aklEsc(x[[2]]), "</h4>"),
            p = paste0("<p style='margin:0 0 6px'>", aklEsc(x[[2]]), "</p>"),
            l = paste0("<ol style='margin:0 0 6px 18px;padding:0'>",
                       paste0("<li style='margin-bottom:3px'>", aklEsc(x[[2]]), "</li>", collapse = ""), "</ol>"))
    }, "")
    paste0("<div style='line-height:1.55;max-width:760px'>", paste(out, collapse = ""), "</div>")
}
