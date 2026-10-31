# Runs the INSTALLED module the way the jamovi engine does: jamovi's own R (4.6),
# jmvcore 28.3 and packages, the dataset read from .omv files, .init with the
# dataset header only, .run with the data, every plot rendered by jmvcore and the
# results serialised to protobuf (what jamovi sends to the results view).
# Start with tests/jamovi_engine.sh <dataset.omv ...>; output in tests/engine/.

suppressMessages({
    library(jmvcore)
    library(jmvReadWrite)
    library(akamedika)
})
ns <- asNamespace("akamedika")
# AKM_SRC=1: use the source files in R/ on top of the installed package (no reinstall needed)
if (nzchar(Sys.getenv("AKM_SRC"))) {
    ns <- new.env(parent = asNamespace("akamedika"))
    for (f in sort(list.files("R", "\\.R$", full.names = TRUE)))
        sys.source(f, envir = ns, keep.source = FALSE)
}
jmvcore:::initProtoBuf()
pbSerialize <- function(x) jmvcore:::RProtoBuf_serialize(x, NULL)
args <- commandArgs(trailingOnly = TRUE)
outDir <- if (nzchar(Sys.getenv("AKM_OUT"))) Sys.getenv("AKM_OUT") else file.path("tests", "engine")
dir.create(file.path(outDir, "img"), recursive = TRUE, showWarnings = FALSE)

# ---- dataset as jamovi gives it to an analysis ---------------------------------------
loadOmv <- function(path) {
    d <- if (grepl("\\.csv$", path)) {
            first <- readLines(path, n = 1, warn = FALSE)
            sep <- if (lengths(regmatches(first, gregexpr(";", first))) > lengths(regmatches(first, gregexpr(",", first)))) ";" else ","
            utils::read.csv(path, sep = sep, stringsAsFactors = TRUE, check.names = FALSE)
         }
         else read_omv(path, getSyn = FALSE, getHTM = FALSE)
    for (v in names(d)) {
        x <- d[[v]]
        desc <- attr(x, "description")
        mt <- attr(x, "measureType")
        keep <- if (is.factor(x)) factor(as.character(x), levels = levels(x), ordered = identical(mt, "Ordinal")) else
                if (is.character(x)) factor(x) else as.vector(x)
        if (is.factor(keep) && identical(mt, "Ordinal")) class(keep) <- c("ordered", "factor")
        if (!is.null(desc) && nzchar(desc)) attr(keep, "jmv-desc") <- desc
        if (identical(mt, "ID")) attr(keep, "jmv-id") <- TRUE
        d[[v]] <- keep
    }
    attributes(d)[setdiff(names(attributes(d)), c("names", "row.names", "class"))] <- NULL
    d
}

# ---- one analysis: header-only init, run, plots, protobuf ----------------------------
runA <- function(name, data, opts, tag) {
    t0 <- Sys.time()
    stage <- "options"
    warn <- character()
    res <- withCallingHandlers(tryCatch({
        o <- do.call(get(paste0(name, "Options"), ns)$new, opts)
        a <- get(paste0(name, "Class"), ns)$new(options = o, data = NULL, datasetId = "test", analysisId = 1L, revision = 1L)
        cols <- function(vars) intersect(unlist(vars), names(data))
        a$.setReadDatasetHeaderSource(function(vars) data[0, cols(vars), drop = FALSE])
        a$.setReadDatasetSource(function(vars) data[, cols(vars), drop = FALSE])
        a$.setResourcesPathSource(function(name, suffix)
            list(rootPath = normalizePath(file.path(outDir, "img")), relPath = paste0(tag, "_", gsub("[^A-Za-z0-9]", "", name), ".", suffix)))
        stage <- "init"; a$init(noThrow = FALSE)
        if (a$.__enclos_env__$private$.status == "error") stop("init: ", a$results$.__enclos_env__$private$.error)
        initPb <- pbSerialize(a$asProtoBuf())
        stage <- "postInit"; a$postInit(noThrow = FALSE)
        stage <- "run"; a$run(noThrow = FALSE)
        stage <- "render"; a$.createImages(noThrow = FALSE)
        stage <- "serialise"; pb <- pbSerialize(a$asProtoBuf(final = TRUE))
        list(ok = TRUE, a = a, size = length(pb), initSize = length(initPb))
    }, error = function(e) list(ok = FALSE, error = conditionMessage(e), stage = stage)),
    warning = function(w) { warn <<- c(warn, conditionMessage(w)); invokeRestart("muffleWarning") })
    res$time <- round(as.numeric(Sys.time() - t0, units = "secs"), 1)
    res$warn <- unique(warn)
    if (isTRUE(res$ok)) {
        txt <- tryCatch(paste(capture.output(print(res$a$results)), collapse = "\n"), error = function(e) conditionMessage(e))
        res$errors <- tryCatch(elementErrors(res$a$results), error = function(e) character())
        res$issues <- tryCatch(contentIssues(res$a$results), error = function(e) paste("check failed:", conditionMessage(e)))
        writeLines(txt, file.path(outDir, paste0(tag, ".txt")))
    }
    res
}

# errors set on result elements (setError) are not thrown; collect them
elementErrors <- function(el, path = "") {
    out <- character()
    e <- tryCatch(el$.__enclos_env__$private$.error, error = function(e) NULL)
    if (!is.null(e) && length(e) == 1 && !is.na(e) && nzchar(e))
        out <- c(out, paste0(path, el$name, ": ", e))
    items <- tryCatch(el$items, error = function(e) NULL)
    for (it in items)
        out <- c(out, elementErrors(it, paste0(path, el$name, "/")))
    out
}

# what a reader would see as broken: visible tables without rows, NaN / Inf / "NA" in cells
contentIssues <- function(el, path = "") {
    out <- character()
    vis <- tryCatch(isTRUE(el$visible), error = function(e) TRUE)
    if (!vis)
        return(out)
    err <- tryCatch(el$.__enclos_env__$private$.error, error = function(e) NA)
    hasErr <- length(err) == 1 && !is.na(err) && nzchar(err)
    where <- paste0(path, el$name)
    if (inherits(el, "Table") && !hasErr) {
        if (el$rowCount == 0)
            out <- c(out, paste0(where, ": visible table without rows"))
        bad <- character()
        for (col in el$columns) {
            if (!isTRUE(col$visible)) next
            for (i in seq_len(el$rowCount)) {
                v <- tryCatch(el$getCell(rowNo = i, col$name)$value, error = function(e) NULL)
                if (length(v) != 1) next
                if ((is.numeric(v) && (is.nan(v) || is.infinite(v))) ||
                    (is.character(v) && grepl("(^|[^A-Za-z])(NaN|NA|-?Inf)([^A-Za-z]|$)", v)))
                    bad <- c(bad, paste0(col$name, "[", i, "]=", format(v)))
            }
        }
        if (length(bad) > 0)
            out <- c(out, paste0(where, ": ", paste(head(unique(bad), 4), collapse = ", "),
                                 if (length(bad) > 4) paste0(" (+", length(bad) - 4, ")") else ""))
    }
    if (inherits(el, "Html") && !hasErr) {
        h <- tryCatch(el$content, error = function(e) "")
        if (length(h) == 1 && !is.na(h) && grepl(">[^<]*(\\bNaN\\b|\\bNA\\b|\\bInf\\b)[^<]*<", h))
            out <- c(out, paste0(where, ": NaN/NA/Inf in text"))
    }
    for (it in tryCatch(el$items, error = function(e) NULL))
        out <- c(out, contentIssues(it, paste0(where, "/")))
    out
}

# ---- options built from the variable types of the dataset ----------------------------
plan <- function(d) {
    nm <- names(d)
    isId <- vapply(d, function(x) isTRUE(attr(x, "jmv-id")), TRUE)
    nd <- vapply(d, function(x) length(unique(stats::na.omit(x))), 1L)
    isId <- isId | grepl("^(id|no|sira|sıra|hasta_?no|protokol(_?no)?)$", tolower(nm))
    cont <- nm[vapply(d, is.numeric, TRUE) & nd > 7 & !isId]
    fac <- nm[vapply(d, is.factor, TRUE) & nd >= 2 & nd <= 8 & !isId]
    bin <- fac[nd[fac] == 2]
    grp <- c(bin, setdiff(fac, bin))[1]
    grpOpt <- if (is.na(grp)) NULL else grp
    multi <- setdiff(fac, bin)[1]
    sameLev <- function(vs) {
        if (length(vs) < 2) return(character())
        key <- vapply(vs, function(v) paste(sort(levels(droplevels(d[[v]]))), collapse = "|"), "")
        tb <- table(key)
        if (max(tb) < 2) character() else vs[key == names(tb)[which.max(tb)]][1:2]
    }
    allv <- nm[!vapply(d, function(x) all(is.na(x)), TRUE)]
    p <- list(
        veriseti = list(vars = allv, missAnalysis = TRUE, split = grpOpt),
        tanimlayici = list(vars = head(setdiff(allv, nm[isId]), 60), group = grpOpt, showSMD = TRUE, showFreq = TRUE,
                           showOutliers = TRUE, showExtremeN = TRUE, plotHist = TRUE, plotBox = TRUE, plotBar = TRUE,
                           plotQQ = TRUE, table1Html = TRUE, showHomog = TRUE),
        tanimlayici_strata = if (length(bin) >= 2) list(vars = head(c(cont, fac), 12), group = bin[1], strata = bin[2],
                           showDiff = TRUE, showOR = TRUE, showQ = TRUE, showStat = TRUE))
    if (length(cont) >= 1 && !is.na(grp))
        p$sayisalbagimsiz <- list(deps = head(cont, 5), group = grp, showNormality = TRUE, showExtremes = TRUE)
    if (length(cont) >= 1 && !is.na(multi))
        p$sayisalbagimsiz_k <- list(deps = head(cont, 3), group = multi)
    cats <- setdiff(fac, grp)
    if (length(cats) >= 1 && !is.na(grp))
        p$kategorikbagimsiz <- list(deps = head(cats, 4), group = grp)
    if (length(cont) >= 2)
        p$sayisalbagimli <- list(measures = head(cont, 3), showNormality = TRUE)
    sl <- sameLev(fac)
    if (length(sl) == 2)
        p$kategorikbagimli <- list(measures = sl)
    if (length(c(cont, bin)) >= 2)
        p$iliski <- list(var1 = head(c(cont, bin), 4))
    if (length(bin) >= 2) {
        p$risk <- list(exposures = head(bin[-1], 3), outcome = bin[1])
        p$tanisal <- list(tests = head(bin[-1], 3), ref = bin[1])
        if (length(cont) >= 1)
            p$roc <- list(tests = head(cont, 3), ref = bin[1])
    }
    if (length(sl) == 2)
        p$uyumkategorik <- list(raters = sl)
    if (length(cont) >= 2)
        p$uyumsayisal <- list(measures = head(cont, 2))
    p <- Filter(Negate(is.null), p)
    # AKM_ALLON=1: every analysis once more with all checkbox options on (optional tables, plots, notes)
    if (nzchar(Sys.getenv("AKM_ALLON")))
        for (an in names(p)) {
            y <- yaml::read_yaml(file.path("jamovi", paste0(sub("_.*$", "", an), ".a.yaml")))
            bools <- vapply(Filter(function(o) identical(o$type, "Bool"), y$options), function(o) o$name, "")
            p[[paste0(an, "_all")]] <- utils::modifyList(p[[an]], stats::setNames(as.list(rep(TRUE, length(bools))), bools))
        }
    p
}

# ---- go -----------------------------------------------------------------------------
rows <- list()
for (f in args) {
    ds <- sub("\\.omv$", "", basename(f))
    d <- tryCatch(loadOmv(f), error = function(e) { cat("LOAD FAILED", f, conditionMessage(e), "\n"); NULL })
    if (is.null(d)) next
    cat(sprintf("\n## %s  (%d x %d)\n", ds, nrow(d), ncol(d)))
    for (an in names(pl <- plan(d))) {
        name <- sub("_.*$", "", an)
        tag <- paste0(gsub("[^A-Za-z0-9]", "", ds), "__", an)
        r <- runA(name, d, pl[[an]], tag)
        status <- if (!isTRUE(r$ok)) paste0("FAIL at ", r$stage, ": ", r$error)
                  else if (length(r$errors) > 0) paste0("item errors: ", paste(r$errors, collapse = " | "))
                  else if (length(r$issues) > 0) paste0("content: ", paste(r$issues, collapse = " | ")) else "ok"
        cat(sprintf("  %-22s %5.1fs  %s%s\n", an, r$time, status,
                    if (length(r$warn) > 0) paste0("  [warnings: ", paste(head(r$warn, 2), collapse = " | "), "]") else ""))
        rows[[length(rows) + 1]] <- data.frame(dataset = ds, analysis = an, seconds = r$time, status = status,
                                               warnings = paste(head(r$warn, 3), collapse = " | "))
    }
}
if (length(rows) > 0) {
    s <- do.call(rbind, rows)
    write.csv(s, file.path(outDir, "summary.csv"), row.names = FALSE)
    cat(sprintf("\n%d runs: %d ok, %d content issues, %d with item errors, %d failed; slowest %.1fs\n", nrow(s),
                sum(s$status == "ok"), sum(grepl("^content", s$status)), sum(grepl("^item errors", s$status)),
                sum(grepl("^FAIL", s$status)), max(s$seconds)))
}
