
# ---------------------------------------------------------------------------
# Final pass over the results after every run.
#
# jamovi shows columns with format "pvalue" in APA style (.034, < .001). The
# module reports p with a leading zero and three decimals instead (0.034,
# <0.001): after the analysis has run, every p column is switched to the
# fixed-decimal format "zto" and values below 0.001 become the text "<0.001".
# Significant p values (< 0.05) get the NEGATIVE cell format, which akmCSS shows
# in bold on a yellow background. The rule is written as a <style> element into
# the Html item `akmStyle` that every analysis has at the end of its results:
# each analysis has its own results document, and content is re-inserted on
# every update (a linked stylesheet in <head> is removed when jamovi re-renders).
# Every analysis class uses `public = list(initialize = akmInitialize, run = akmRun)`.
# ---------------------------------------------------------------------------

# The detailed descriptives table (results item "detail"; jamovi writes
# the item name base64-encoded into data-name) colour normality instead: significant
# normality test = NEGATIVE (pink), "Is it normal?" visual check likely no = INDENTED
# (light pink), No = NEGATIVE + INDENTED (dark pink).
akmCSSdetail <- function(sel) paste0(
    sel, " td.jmv-results-table-cell-negative{background-color:#f7b8cc!important;color:#1a1a1a!important}",
    sel, " td.jmv-results-table-cell-indented{background-color:#fde3eb!important;padding-inline-start:8px!important}",
    sel, " td.jmv-results-table-cell-negative.jmv-results-table-cell-indented{background-color:#d9467a!important;",
    "color:#ffffff!important;font-weight:bold!important}")

akmCSS <- paste0(
    "td.jmv-results-table-cell-negative{color:#1a1a1a!important;",
    "font-weight:bold!important;background-color:#fff3a3!important}",
    akmCSSdetail('.jmv-results-item[data-name="ZGV0YWls"]'))

akmRun <- function(noThrow = FALSE) {
    out <- super$run(noThrow = noThrow)
    try(akmPolish(self$results), silent = TRUE)
    try({
        self$results$akmStyle$setContent(paste0("<style>", akmCSS, "</style>"))
    }, silent = TRUE)
    out
}

# jmvcore's Table$addRow encodes the keys of ALL rows again on every call, so a
# table of n rows costs n^2 encodings (about 10 s for the 700 rows of a wide Table 1).
# This adds a row in the same way (jmvcore 28.3) and encodes only the new key; if the
# table internals ever differ it falls back to Table$addRow.
akmAddRow <- function(tab, rowKey, values = list()) {
    p <- tab$.__enclos_env__$private
    if (is.null(p) || !is.list(p$.rowKeys) || is.null(p$.columns))
        return(tab$addRow(rowKey = rowKey, values = values))
    for (value in values)
        if (!(is.null(value) || (is.atomic(value) && length(value) == 1)))
            jmvcore::reject("Table$addRow(): value is not atomic", code = "error")
    p$.rowKeys[length(p$.rowKeys) + 1] <- list(rowKey)
    p$.rowCount <- p$.rowCount + 1
    p$.rowNames <- c(as.character(p$.rowNames), get("toJSON", envir = asNamespace("jmvcore"))(rowKey))
    vn <- names(values)
    for (column in p$.columns) {
        if (column$name %in% vn)
            column$addCell(values[[column$name]], .key = rowKey, .index = p$.rowCount)
        else
            column$addCell(.key = rowKey, .index = p$.rowCount)
    }
    invisible(NULL)
}

akmPolish <- function(item) {
    if (inherits(item, "Table"))
        return(akmPolishTable(item))
    if (inherits(item, "Group") || inherits(item, "Array"))
        for (child in item$items)
            akmPolish(child)
    invisible(NULL)
}

akmPolishTable <- function(tab) {
    for (col in tab$columns) {
        fmt <- strsplit(col$format, ",", fixed = TRUE)[[1]]
        if (!"pvalue" %in% fmt)
            next
        col$.__enclos_env__$private$.format <- union(setdiff(fmt, "pvalue"), "zto")
        for (i in seq_len(tab$rowCount)) {
            cell <- tryCatch(col$getCell(i), error = function(e) NULL)
            v <- if (is.null(cell)) NULL else cell$value
            if (!is.numeric(v) || length(v) != 1 || is.na(v))
                next
            if (v < 0.05)
                cell$addFormat(jmvcore::Cell.NEGATIVE)
            if (v < 0.001)
                col$setCell(i, "<0.001")
        }
    }
    invisible(NULL)
}

# Number of decimal places used in the data (0 to `max`); descriptive
# statistics are reported with one more decimal place than the data.
akmDataDecimals <- function(x, max = 3) {
    x <- x[is.finite(x)]
    if (length(x) == 0)
        return(0)
    for (k in 0:max) {
        y <- x * 10^k
        # tolerance only for floating point noise (0.1 * 3 = 0.30000000000000004);
        # 1e-6 of a large value (3230.9164 * 1000) would accept any fraction
        if (all(abs(y - round(y)) < 1e-9 * pmax(1, abs(y))))
            return(k)
    }
    # calculated values (ratios, minutes / 60 ...) have no recorded precision:
    # two significant digits of the typical value are taken as the data precision
    m <- stats::median(abs(x[x != 0]))
    d <- if (!is.finite(m) || m == 0) 1 else max(0, 1 - floor(log10(m)))
    structure(min(d, 6), derived = TRUE)
}
