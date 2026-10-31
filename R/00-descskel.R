
# ---------------------------------------------------------------------------
# Shapes of the Descriptives results, built in .init.
#
# jamovi shows the .init results while .run is working. Tables that get their
# rows only in .run are empty in that moment, the results become much shorter
# and jamovi scrolls the window up to keep the (now short) analysis in view.
# Building the same rows (and image sizes) in .init keeps the height, so the
# view stays where it is; .run then deletes these rows and writes the real ones.
# In jamovi .init sees the dataset header only (levels, no rows).
# Used as `private = c(akmT1Private(), akmDescSkelPrivate(), list(...))`.
# ---------------------------------------------------------------------------

akmDescSkelPrivate <- function() list(

    # type from the header (no rows at init): numeric columns count as continuous
    .headType = function(x) {
        if (is.numeric(x)) "continuous" else if (is.ordered(x)) "ordinal" else "nominal"
    },

    # a column is added once; a later call only updates it and shows it again
    .ensureCol = function(tab, name, title, type = "number", superTitle = NULL, format = "", index = NA) {
        if (name %in% names(tab$columns)) {
            col <- tab$getColumn(name)
            col$setTitle(title)
            if (!is.null(superTitle))
                col$setSuperTitle(superTitle)
            col$setVisible(TRUE)
            return(invisible(col))
        }
        tab$addColumn(name = name, index = index, title = title, superTitle = superTitle, type = type, format = format)
        invisible(tab$getColumn(name))
    },

    .headGroups = function() {
        o <- self$options
        if (is.null(o$group))
            return(character())
        # no droplevels: the header has no rows, so every level would be dropped
        x <- as.factor(self$data[[o$group]])
        if (nrow(self$data) > 0)
            x <- droplevels(x)
        levels(akmReorder(x, o$groupOrder))
    },

    # variables that get a row in the detailed table
    .headNumeric = function() {
        o <- self$options
        Filter(function(v) {
            t <- private$.headType(self$data[[v]])
            t == "continuous" || (t == "ordinal" && o$ordFormat != "npct")
        }, o$vars)
    },

    .skeleton = function() {
        o <- self$options
        if (length(o$vars) == 0)
            return()
        glev <- private$.headGroups()
        # only the grouping / strata variables selected: Table 1 has no rows
        if (o$showTable1 && length(private$.t1Vars()) == 0)
            for (nm in c("table1", "table1s", "t1Html"))
                self$results[[nm]]$setVisible(FALSE)
        if (o$showTable1 && length(private$.t1Vars()) > 0) {
            private$.t1Write(self$results$table1, private$.t1SkelModel(glev, NULL))
            if (!is.null(o$strata))
                for (lv in self$results$table1s$itemKeys)
                    private$.t1Write(self$results$table1s$get(key = lv), private$.t1SkelModel(glev, lv))
        }
        if (o$showDetail)
            private$.detailSkel(glev)
        if (o$showFreq)
            private$.freqSkel()
        if (o$showExtremeN)
            private$.extremeSkel(glev)
        if (o$showHomog && length(glev) >= 2) {
            tb <- self$results$homog
            for (v in Filter(function(v) is.numeric(self$data[[v]]), o$vars))
                akmAddRow(tb, rowKey = v, values = list(var = v))
        }
        # without a grouping variable (or numeric variables) there is nothing to compare
        if (o$showHomog && self$results$homog$rowCount == 0)
            self$results$homog$setVisible(FALSE)
        private$.plotSizes(length(glev))
    },

    # Table 1 rows as far as the header tells: one row per summary, a head row and
    # one row per category (missing-value rows are only known in .run)
    .t1SkelModel = function(glev, stratum) {
        o <- self$options
        m <- private$.t1Flags(glev, is.ordered(if (is.null(o$group)) NULL else self$data[[o$group]]),
                              rep(NA, length(glev)), NA, stratum)
        newRow <- function(key, var, stat, style = "") list(key = key, var = var, stat = stat, style = style, cells = list())
        for (v in private$.t1Vars()) {
            x <- self$data[[v]]
            lab <- private$.label(v)
            type <- private$.headType(x)
            if (type != "continuous" && nlevels(as.factor(x)) > akmMaxCat) {
                m$rows[[length(m$rows) + 1]] <- newRow(paste0(v, "|many"), lab, "", "group")
                next
            }
            parts <- if (type == "continuous") "cont" else if (type == "ordinal")
                switch(o$ordFormat, mediqr = "ord", both = c("ord", "cat"), "cat") else "cat"
            both <- length(parts) == 2
            for (part in parts) {
                if (part %in% c("cont", "ord")) {
                    m$anyCont <- TRUE
                    fmts <- if (o$contFormat == "both" && part == "cont") c("meansd", "mediqr")
                            else if (o$contFormat == "meansd" && part == "cont") "meansd" else "mediqr"
                    for (j in seq_along(fmts))
                        m$rows[[length(m$rows) + 1]] <- newRow(paste0(v, "|", fmts[j]), if (j == 1) lab else "",
                                                                private$.statLabel(fmts[j]), if (j == 1) "group" else "")
                } else {
                    levs <- levels(x)
                    if (isTRUE(o$binaryOneRow) && length(levs) == 2 && !both) {
                        m$rows[[length(m$rows) + 1]] <- newRow(paste0(v, "|bin"), paste0(lab, " (", levs[2], ")"), .('n (%)'), "group")
                    } else {
                        m$rows[[length(m$rows) + 1]] <- newRow(paste0(v, "|head"), if (both) "" else lab, .('n (%)'), if (both) "" else "group")
                        for (lv in levs)
                            m$rows[[length(m$rows) + 1]] <- newRow(paste0(v, "|", lv), lv, "", "indent")
                    }
                }
            }
        }
        m
    },

    .detailSkel = function(glev) {
        o <- self$options
        vars <- private$.headNumeric()
        if (length(vars) == 0)
            return()
        groups <- c(glev, .('Total'))
        spec <- private$.detailSpec()
        tb <- self$results$detail
        private$.detailRowsCols(tb)
        if (length(glev) == 0)
            tb$getColumn("group")$setVisible(FALSE)
        for (v in vars)
            for (gr in groups)
                akmAddRow(tb, rowKey = paste(v, gr), values = list(var = v, group = gr))
    },

    .freqSkel = function() {
        o <- self$options
        tb <- self$results$freq
        for (v in o$vars) {
            x <- self$data[[v]]
            if (!is.factor(x) || nlevels(x) > akmMaxCat)
                next
            for (j in seq_len(nlevels(x)))
                akmAddRow(tb, rowKey = paste0(v, "|", j), values = list(var = v, level = levels(x)[j]))
            if (o$freqTotal)
                akmAddRow(tb, rowKey = paste0(v, "|total"), values = list(var = v, level = .('Total')))
        }
    },

    .extremeSkel = function(glev) {
        o <- self$options
        tb <- self$results$extremeN
        nG <- max(1, length(glev))
        r <- 0
        for (v in Filter(function(v) is.numeric(self$data[[v]]), o$vars))
            for (i in seq_len(nG * 2 * o$extremeN)) {
                r <- r + 1
                akmAddRow(tb, rowKey = r, values = list(var = v))
            }
    },

    # image sizes from the number of groups and categories; set in .init so a
    # re-run keeps the size, and again in .run
    .plotSizes = function(k) {
        o <- self$options
        arr <- self$results$plots
        k <- max(1, k)
        nc <- min(3, k)
        for (v in o$vars) {
            item <- arr$get(key = v)
            x <- self$data[[v]]
            if (private$.headType(x) == "continuous") {
                for (nm in c("hist", "qq", "dqq", "pp"))
                    item[[nm]]$setSize(max(420, 230 * nc + 60), 90 + 230 * ceiling(k / nc))
                item$box$setSize(max(420, 170 + 110 * k), 400)
                item$err$setSize(max(420, 170 + 100 * k), 380)
            } else {
                nl <- max(1, nlevels(as.factor(x)))
                item$bar$setSize(if (o$plotBarType == "stack") max(420, 200 + 90 * k) else max(420, 140 + 55 * nl * k), 360)
                item$pie$setSize(max(420, 60 + 300 * min(3, k)), 60 + 300 * ceiling(k / 3))
                item$pareto$setSize(max(420, 160 + 55 * nl), 360)
            }
        }
    }
)
