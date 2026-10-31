# Writes the decision-path HTML of typical scenarios to tests/out/decisions.html
suppressPackageStartupMessages(library(jmvcore))
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE)))
    if (!grepl("\\.(b|h)\\.R$", f)) source(f)
for (f in list.files("R", pattern = "\\.(h|b)\\.R$", full.names = TRUE)) source(f)
dir.create("tests/out", showWarnings = FALSE)
set.seed(3)
d <- data.frame(g = factor(rep(c("Eski Protokol", "Yeni Protokol"), each = 100)),
                y = c(rnorm(100, 50, 10), rexp(100, 1 / 50)))
two <- bagimsizgrup(d, dep = "y", group = "g", showNormality = TRUE, showExtremes = TRUE, plotDiff = TRUE)
m <- data.frame(g = factor(sample(c("A", "B", "C"), 40, TRUE)), y = factor(sample(c("x", "y", "z"), 40, TRUE, prob = c(.8, .15, .05))))
nom <- bagimsizgrup(m, dep = "y", group = "g")
rel <- data.frame(a = rnorm(50), b = factor(sample(1:5, 50, TRUE), ordered = TRUE))
r3 <- iliski(rel, var1 = "a", var2 = "b")
page <- paste0("<html><head><meta charset='utf-8'><style>body{font-family:-apple-system,Segoe UI,sans-serif;",
               "font-size:14px;max-width:820px;margin:20px auto;color:#222}h3{color:#29ABE2}</style></head><body>",
               "<h3>Two groups (continuous)</h3>", two$decision$content,
               "<h3>3×3 sparse table</h3>", nom$decision$content,
               "<h3>Relationship: continuous × ordinal</h3>", r3$decision$content, "</body></html>")
writeLines(page, "tests/out/decisions.html", useBytes = TRUE)
print(two$normality); print(two$outliers); print(two$test)
