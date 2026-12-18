# Akamedika Learn: runs the simulations outside jamovi and writes their Html
# results to tests/out/learn_*.html for review in a browser:
#     Rscript tests/learn_preview.R
invisible(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"))
suppressPackageStartupMessages(library(jmvcore))
for (f in c("R/00-learn.R", "R/00-lang.R", "R/ornekdagilim.h.R", "R/ornekdagilim.b.R",
           "R/saglamlik.h.R", "R/saglamlik.b.R", "R/learneslestirme.h.R", "R/learneslestirme.b.R"))
    source(f, encoding = "UTF-8")
dir.create("tests/out", showWarnings = FALSE)
page <- function(file, ..., fun = ornekdagilim) {
    r <- fun(...)
    vals <- tryCatch(r$values, error = function(e) NULL)
    tab <- if (!is.null(vals)) paste0("<pre>", paste(capture.output(print(vals)), collapse = "\n"), "</pre>") else ""
    body <- paste0("<h3>", r$sim$title, "</h3>", r$sim$content, tab, r$notes$content)
    writeLines(paste0("<!doctype html><html><head><meta charset='utf-8'><title>preview</title></head>",
                      "<body style='margin:16px;max-width:760px'>", body, "</body></html>"),
               file.path("tests/out", file), useBytes = TRUE)
    cat("wrote", file, "\n")
}
page("learn_normal.html", varName = "Systolic BP (mmHg)")
page("learn_skewed.html", shape = "right", mu = 10, sigma = 8, n = 5, stat = "median")
page("learn_binary.html", shape = "binary", p = 0.05, n = 10)
page("learn_robust2.html", fun = saglamlik)
page("learn_robust3.html", fun = saglamlik, k = "three")
page("learn_paired.html", fun = learneslestirme, varName = "Systolic BP (mmHg)")
