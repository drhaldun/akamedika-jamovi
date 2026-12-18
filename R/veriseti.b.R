
# Levels that suggest an ordered scale (English and Turkish)
akmOrdinalVocab <- list(
    c("low", "medium", "high"),
    c("none", "mild", "moderate", "severe"),
    c("never", "rarely", "sometimes", "often", "always"),
    c("poor", "fair", "good", "very good", "excellent"),
    c("strongly disagree", "disagree", "neutral", "agree", "strongly agree"),
    c("yok", "hafif", "orta", "ağır", "şiddetli", "agir", "siddetli"),
    c("düşük", "orta", "yüksek", "dusuk", "yuksek"),
    c("hiç", "nadiren", "bazen", "sık", "sıklıkla", "her zaman", "hic", "sik"),
    c("kötü", "orta", "iyi", "çok iyi", "mükemmel", "kotu", "cok iyi", "mukemmel"),
    c("kesinlikle katılmıyorum", "katılmıyorum", "kararsızım", "katılıyorum", "kesinlikle katılıyorum"),
    c("i", "ii", "iii", "iv", "v"))

akmLooksOrdinal <- function(levs) {
    l <- tolower(trimws(levs))
    if (length(l) < 3)
        return(FALSE)
    for (v in akmOrdinalVocab)
        if (sum(l %in% v) >= max(2, ceiling(2 * length(l) / 3)))
            return(TRUE)
    # numeric ranges such as "<18", "18-30", "65+"
    rng <- grepl("^[<>\u2264\u2265]?=?\\s*[0-9]+([.,][0-9]+)?\\s*([-\u2013]\\s*[0-9]+([.,][0-9]+)?)?\\s*\\+?$", l)
    if (mean(rng) >= 0.8 && any(grepl("[-\u2013<>\u2264\u2265+]", l)))
        return(TRUE)
    # stages and grades such as "Evre 2", "Grade III"
    mean(grepl("^(evre|stage|grade|derece|sınıf|class)\\s*([0-9]+|[ivx]+)[a-c]?$", l)) >= 0.8
}

# share of the values that can be read as numbers (decimal comma allowed)
akmNumLike <- function(v) {
    v <- trimws(as.character(v))
    v <- v[!is.na(v) & v != ""]
    if (length(v) == 0)
        return(NA_real_)
    mean(!is.na(suppressWarnings(as.numeric(sub(",", ".", v, fixed = TRUE)))))
}

akmShorten <- function(x, n = 30) {
    x <- as.character(x)
    ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "…"), x)
}

akmMissingCodes <- c(-99999, -9999, -999, -99, -9, 88, 99, 888, 999, 8888, 9999, 99999)

verisetiClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "verisetiClass",
    inherit = verisetiBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = list(

        .rel = NULL,
        .missByGroup = NULL,
        .emptyRows = integer(),
        .ms = NULL,
        .little = NULL,

        .items = c("report", "summary", "types", "missing", "little", "patterns", "missPlot", "values", "warnings", "text"),

        .init = function() {
            if (length(self$options$vars) == 0) {
                self$results$instructions$setVisible(TRUE)
                self$results$instructions$setContent(paste0(
                    "<ul style='line-height:1.5'><li>",
                    akmEsc(.('Select all variables in the list (click the first one, then Shift-click the last one) and move them to Variables.')),
                    "</li><li>", akmEsc(.('For every variable: type and suggested type, label, missing values (with MCAR / MAR checks), distinct values and value labels, and data-quality warnings.')),
                    "</li><li>", akmEsc(.('Split by (optional): a categorical variable; the summary, the missing values and the category counts are also given for each of its groups.')),
                    "</li><li>", akmEsc(.('Missing value analysis: missing values per variable with the variables related to missingness (MAR check), Little’s MCAR test, missing-data patterns and the missing-data map.')),
                    "</li><li>", akmEsc(.('The other tables are produced automatically. Detailed descriptive statistics, Table 1 and the list of outliers are in Descriptives.')),
                    "</li></ul>"))
                for (nm in private$.items)
                    self$results[[nm]]$setVisible(FALSE)
            }
        },

        .rowIds = function() {
            rn <- suppressWarnings(as.integer(rownames(self$data)))
            if (length(rn) == 0 || any(is.na(rn))) seq_len(nrow(self$data)) else rn
        },

        # ---- labels ----
        .groupLabel = function(g) switch(g,
            numeric = .('Numeric'), nominal = .('Categorical (nominal)'),
            ordinal = .('Categorical (ordinal)'), text = .('Text'), id = .('ID')),

        .dtypeLabel = function(d) switch(d,
            integer = .('Integer'), decimal = .('Decimal'), text = .('Text')),

        .pct = function(x) akmFmtPct(x, .('{}%')),

        # ---- one variable ----
        .varInfo = function(x, name, rows) {
            isId <- isTRUE(as.logical(attr(x, "jmv-id")))
            desc <- attr(x, "jmv-desc")
            desc <- if (is.null(desc) || length(desc) == 0 || is.na(desc[1])) "" else as.character(desc[1])
            codes <- attr(x, "values")
            mcodes <- attr(x, "jmv-missings")
            if (is.logical(x))
                x <- factor(x)
            # an empty text cell is a missing value (as in jamovi)
            if (is.character(x))
                x[!is.na(x) & trimws(x) == ""] <- NA
            if (is.factor(x) && any(trimws(levels(x)) == "")) {
                keep <- attributes(x)[c("values", "jmv-desc", "jmv-id", "jmv-missings")]
                x <- droplevels(factor(x, levels = levels(x)[trimws(levels(x)) != ""], ordered = is.ordered(x)))
                for (a in names(keep)) if (!is.null(keep[[a]]) && a != "values") attr(x, a) <- keep[[a]]
            }
            measure <- if (isId) "id" else if (is.ordered(x)) "ordinal"
                       else if (is.factor(x) || is.character(x)) "nominal" else "continuous"
            N <- length(x)
            ok <- !is.na(x)
            i <- list(name = name, desc = desc, measure = measure, N = N, n = sum(ok), miss = N - sum(ok),
                      levs = NULL, counts = NULL, codes = NULL, mcodes = mcodes, ext = 0, extVals = numeric())
            if (is.numeric(x)) {
                i$vals <- as.numeric(x[ok])
                i$rows <- rows[ok]
                i$dtype <- if (is.integer(x)) "integer" else "decimal"
            } else {
                f <- if (is.factor(x)) x else factor(x)
                i$levs <- levels(f)
                i$counts <- as.vector(table(factor(as.character(f[ok]), levels = i$levs)))
                i$vals <- as.character(f[ok])
                hasCodes <- !is.null(codes) && length(codes) == length(i$levs) && !all(is.na(codes))
                i$dtype <- if (hasCodes) "integer" else "text"
                if (hasCodes)
                    i$codes <- codes
            }
            i$distinct <- length(unique(i$vals))
            i$intValued <- is.numeric(i$vals) && i$n > 0 && all(i$vals == round(i$vals))
            i$numlike <- if (is.character(i$vals)) akmNumLike(i$vals) else NA_real_
            i$dates <- is.character(i$vals) && length(i$vals) > 0 &&
                mean(grepl("^\\s*([0-9]{1,2}[./-][0-9]{1,2}[./-][0-9]{2,4}|[0-9]{4}-[0-9]{1,2}-[0-9]{1,2})([ T][0-9]{1,2}:[0-9]{2}(:[0-9]{2})?)?\\s*$",
                           i$vals)) >= 0.8
            freeText <- measure == "nominal" && i$dtype == "text" && i$distinct > 20 && i$distinct > 0.5 * i$n
            i$group <- if (measure == "id") "id" else if (measure == "continuous") "numeric"
                       else if (freeText) "text" else measure
            if (measure == "continuous" && i$n >= 3 && i$distinct > 7) {
                fl <- akmExtremeFlags(i$vals, "iqr")
                i$ext <- sum(fl)
                i$extVals <- i$vals[fl]
            }
            i$suggested <- private$.suggest(i)
            i$noteList <- private$.notes(i)
            i$notes <- paste(vapply(i$noteList, function(x) x$text, ""), collapse = "; ")
            i
        },

        .suggest = function(i) {
            if (i$n == 0)
                return("—")
            if (i$measure == "id")
                return(.('ID'))
            if (i$group == "text" || isTRUE(i$dates)) {
                if (isTRUE(i$dates))
                    return(.('Date / time (stored as text)'))
                if (isTRUE(i$numlike >= 0.9))
                    return(.('Continuous? (numbers stored as text)'))
                if (i$distinct == i$n)
                    return(.('ID or free text'))
                return(.('Free text'))
            }
            if (i$distinct <= 2)
                return(.('Nominal (binary)'))
            if (i$measure == "continuous") {
                if (i$intValued && i$distinct <= 7)
                    return(.('Categorical? (few integer codes)'))
                return(if (i$intValued) .('Continuous (discrete)') else .('Continuous'))
            }
            if (i$measure == "ordinal")
                return(.('Ordinal'))
            if (isTRUE(i$numlike >= 0.9) && i$distinct > 10)
                return(.('Continuous? (numbers stored as categories)'))
            if (akmLooksOrdinal(i$levs[i$counts > 0]))
                return(.('Ordinal? (ordered categories)'))
            if (i$distinct == i$n && i$n > 10)
                return(.('ID? (every value is unique)'))
            .('Nominal')
        },

        # data-quality notes of one variable: list(type, text, detail); `text` is the
        # message for the variable, `detail` its short form when warnings are grouped by type
        .notes = function(i) {
            if (i$n == 0)
                return(list(list(type = "noData", text = .('No data (empty column): remove it or check the import'), detail = "")))
            out <- list()
            add <- function(type, text, detail = "") out[[length(out) + 1]] <<- list(type = type, text = text, detail = detail)
            q <- function(x, n = 3) paste0("“", akmShorten(utils::head(x, n), 15), "”", collapse = ", ")
            if (i$miss / i$N >= 0.2)
                add("highMiss", jmvcore::format(.('High missingness ({pct})'), pct = private$.pct(i$miss / i$N)), private$.pct(i$miss / i$N))
            if (i$distinct == 1)
                add("constant", .('Constant: a single value'))
            if (length(i$mcodes) > 0 && any(nzchar(as.character(i$mcodes))))
                add("mcodes", jmvcore::format(.('Missing-value codes defined in jamovi: {m}'), m = paste(i$mcodes, collapse = ", ")),
                    paste(i$mcodes, collapse = ", "))
            if (i$measure == "continuous") {
                if (i$distinct == 2)
                    add("twoVals", .('Only two values: define it as nominal'))
                else if (i$intValued && i$distinct >= 3 && i$distinct <= 7)
                    add("fewInt", .('Few integer values: check whether it is a coded category'))
                if (i$ext > 0)
                    add("extremes", jmvcore::format(.('{n} extreme values'), n = i$ext), as.character(i$ext))
                cand <- intersect(sort(unique(i$extVals)), akmMissingCodes)
                if (length(cand) > 0)
                    add("missCode", jmvcore::format(.('Possible missing-value code: {v}'), v = paste(cand, collapse = ", ")),
                        paste(cand, collapse = ", "))
            }
            if (!is.null(i$levs)) {
                used <- i$levs[i$counts > 0]
                numOrDate <- isTRUE(i$dates) || (i$dtype == "text" && isTRUE(i$numlike >= 0.5))
                numCat <- i$measure %in% c("nominal", "ordinal") && i$dtype != "text" && i$distinct > 10 &&
                    isTRUE(akmNumLike(i$levs) >= 0.9)
                if (numCat) {
                    add("numCat", .('Numbers stored as a categorical variable: set the measure type to continuous'))
                    numOrDate <- TRUE
                }
                if (i$group %in% c("nominal", "ordinal") && !numOrDate) {
                    sp <- sum(i$counts > 0 & i$counts < 5)
                    if (sp > 0 && i$distinct > 1)
                        add("sparse", jmvcore::format(.('{n} categories with fewer than 5 cases'), n = sp), as.character(sp))
                    un <- i$levs[i$counts == 0]
                    if (length(un) > 0)
                        add("unused", jmvcore::format(.('Unused levels: {l}'), l = akmShorten(paste(un, collapse = ", "), 60)),
                            akmShorten(paste(un, collapse = ", "), 30))
                }
                key <- tolower(trimws(used))
                dk <- unique(key[duplicated(key)])
                if (length(dk) > 0)
                    add("caseDup", jmvcore::format(.('Categories that differ only in case or spaces: {l}'),
                                                   l = paste0("“", used[key == dk[1]], "”", collapse = " / ")),
                        paste0("“", used[key == dk[1]], "”", collapse = " / "))
                if (i$dtype == "text" && isTRUE(i$dates)) {
                    add("dates", .('Dates or times stored as text: compute the durations you need (e.g. minutes) as numeric variables'))
                } else if (i$dtype == "text" && !is.na(i$numlike)) {
                    nonnum <- unique(used[is.na(suppressWarnings(as.numeric(sub(",", ".", trimws(used), fixed = TRUE))))])
                    if (i$numlike >= 0.5 && length(nonnum) > 0) {
                        # a numeric column with some text: say what kind of text it is
                        xe <- nonnum[grepl("^#(REF!|VALUE!|DIV/0!|N/A|NAME\\?|NUM!|NULL!|SPILL!|CALC!)$", trimws(nonnum))]
                        if (length(xe) > 0)
                            add("excelError", jmvcore::format(.('Excel formula errors: {ex}; repair the formula in Excel (the cell is left empty in the analysis)'), ex = q(xe)), q(xe))
                        nonnum <- setdiff(nonnum, xe)
                        ph <- nonnum[tolower(trimws(nonnum)) %in% akmPlaceholders]
                        un <- nonnum[grepl("^\\s*[0-9]+([.,][0-9]+)?\\s*[[:alpha:]]", nonnum)]
                        ot <- setdiff(nonnum, c(ph, un))
                        if (length(ph) > 0)
                            add("placeholder", jmvcore::format(.('Placeholders used for missing values: {ex}; leave these cells empty'), ex = q(ph)), q(ph))
                        if (length(un) > 0)
                            add("units", jmvcore::format(.('Numbers with units in the cells: {ex}; convert to one unit and keep the numbers only'), ex = q(un)), q(un))
                        if (length(ot) > 0)
                            add("textInNum", jmvcore::format(.('Text in a numeric column: {ex}; record it in a separate variable and leave these cells empty'), ex = q(ot)), q(ot))
                    } else if (i$numlike == 1 && i$distinct > 7 && i$measure != "id") {
                        add("numText", .('Numbers stored as text: if this is a measurement, change the data type to numeric'))
                    }
                }
            }
            if (i$measure == "id") {
                if (i$n > i$distinct)
                    add("repIds", jmvcore::format(.('{n} repeated IDs'), n = i$n - i$distinct), as.character(i$n - i$distinct))
            } else if (i$measure != "continuous" && i$distinct == i$n && i$n > 10 && !isTRUE(i$dates) &&
                       !isTRUE(i$numlike >= 0.9)) {
                add("allUnique", .('Every value is unique: identifier or free text?'))
            }
            out
        },

        # generic title of a warning type (warnings grouped by type)
        .noteTitle = function(type) switch(type,
            noData = .('No data (empty column)'), highMiss = .('High missingness (≥ 20%)'),
            constant = .('Constant: a single value'), mcodes = .('Missing-value codes defined in jamovi'),
            twoVals = .('Only two values: define as nominal'), fewInt = .('Few integer values: coded category?'),
            extremes = .('Extreme values'), missCode = .('Possible missing-value code'),
            sparse = .('Categories with fewer than 5 cases'), unused = .('Unused levels'),
            caseDup = .('Categories that differ only in case or spaces'),
            dates = .('Dates or times stored as text'), placeholder = .('Placeholders for missing values (e.g. “*”)'),
            units = .('Numbers with units in the cells'), textInNum = .('Text in a numeric column'),
            numText = .('Numbers stored as text'), repIds = .('Repeated IDs'),
            excelError = .('Excel formula errors (#REF!, #VALUE! …)'), numCat = .('Numbers stored as a categorical variable'),
            allUnique = .('Every value is unique (identifier or free text?)'), type),

        # ---- run ----
        .run = function() {
            o <- self$options
            vars <- o$vars
            if (length(vars) == 0)
                return()
            D <- self$data[vars]
            rows <- private$.rowIds()
            # (almost) empty rows: no value, or at most 2% of the variables filled in
            filled <- rowSums(!is.na(D))
            private$.emptyRows <- rows[filled <= (if (ncol(D) >= 10) floor(0.02 * ncol(D)) else 0)]
            infos <- lapply(vars, function(v) private$.varInfo(D[[v]], v, rows))
            grpOrder <- c("numeric", "nominal", "ordinal", "text", "id")
            grp <- vapply(infos, function(i) i$group, "")
            infos <- infos[order(match(grp, grpOrder), seq_along(infos))]
            grp <- vapply(infos, function(i) i$group, "")
            # split variable: groups with data, in the order of its levels
            sp <- if (is.null(o$split)) NULL else as.factor(self$data[[o$split]])
            glev <- if (is.null(sp)) character() else levels(droplevels(sp))
            if (!is.null(sp) && length(glev) < 2)
                jmvcore::reject(.('The split variable must have at least two groups with data.'))

            private$.fillSummary(D, infos, sp, glev)
            private$.rel <- list()
            private$.fillTypes(infos)
            private$.missByGroup <- numeric()
            private$.ms <- NULL
            private$.little <- NULL
            if (o$missAnalysis) {
                keepR <- !(rows %in% private$.emptyRows)
                private$.ms <- private$.missStructure(D[keepR, , drop = FALSE], infos)
                private$.fillMissing(D[keepR, , drop = FALSE], infos, if (is.null(sp)) NULL else sp[keepR], glev)
                private$.fillLittle(D[keepR, , drop = FALSE], infos)
                private$.fillPatterns(D[keepR, , drop = FALSE])
                private$.missState(D[keepR, , drop = FALSE])
            }
            private$.fillValues(infos, D, sp, glev)
            private$.fillWarnings(infos)
            self$results$report$setContent(private$.report(D, infos, sp, glev))
            txt <- infos[grp %in% c("text", "id")]
            if (length(txt) > 0) private$.fillText(txt) else self$results$text$setVisible(FALSE)
        },

        # group columns of the split variable: "level (n = x)" under the variable name
        .splitCols = function(tb, sp, glev, after = NA, type = "text") {
            if (length(glev) == 0)
                return(character())
            nm <- paste0("sg", seq_along(glev))
            for (j in seq_along(glev))
                tb$addColumn(name = nm[j], index = if (is.na(after)) NA else after + j, type = type,
                             superTitle = self$options$split,
                             title = jmvcore::format(.('{g} (n = {n})'), g = glev[j], n = sum(!is.na(sp) & sp == glev[j])))
            nm
        },

        # methods and results text for the data-preparation section of a paper
        .report = function(D, infos, sp = NULL, glev = character()) {
            o <- self$options
            largeN <- 30
            swAlpha <- 0.05
            N <- nrow(D)
            grp <- vapply(infos, function(i) i$group, "")
            num <- infos[grp == "numeric"]
            m <- c(.('Before the analysis, the dataset was checked for variable types, value labels, distinct values and data-quality problems.'),
                   if (o$missAnalysis) .('Missing data were examined per variable, as groups of variables missing in the same cases and as patterns. Values missing by design (not applicable) were identified and left out of the MCAR / MAR checks; whether the remaining missingness was related to the other variables was checked with the Mann-Whitney U and chi-square / Fisher tests (Benjamini-Hochberg correction), and Little’s MCAR test was applied to numeric variables with 1–50% missing values.'),
                   jmvcore::format(.('Normality was assessed with the Shapiro-Wilk test; for n ≥ {n} with a significant test it was judged on skewness and kurtosis (Kim 2013) and, for variables that cannot be negative, on whether the mean was at least twice the standard deviation (Altman and Bland 1996). Outliers and extreme values were identified with the Tukey box plot (1.5 and 3 × IQR).'), n = largeN))
            if (length(glev) > 0)
                m <- c(m, if (o$missAnalysis)
                    jmvcore::format(.('Missing values and category counts were also examined in each group of {v}; missingness was compared between the groups with the chi-square or Fisher’s exact test.'), v = o$split)
                    else jmvcore::format(.('Category counts were also given for each group of {v}.'), v = o$split))
            types <- vapply(c("numeric", "nominal", "ordinal", "text", "id"), function(g)
                if (any(grp == g)) paste0(sum(grp == g), " ", tolower(private$.groupLabel(g))) else "", "")
            types <- types[nzchar(types)]
            cc <- sum(stats::complete.cases(D))
            r <- c(jmvcore::format(.('The dataset contained {n} cases and {k} variables ({types}); {cc} cases ({pct}) had no missing value in these variables.'),
                       n = N, k = length(infos), types = paste(types, collapse = ", "), cc = cc,
                       pct = private$.pct(if (N > 0) cc / N else NA)))
            # long lists are cut: the first k names and "and n more"
            lst <- function(x, k = 10) paste0(paste(utils::head(x, k), collapse = ", "),
                                              if (length(x) > k) jmvcore::format(.(' and {n} more'), n = length(x) - k) else "")
            if (length(private$.emptyRows) == 1)
                r <- c(r, jmvcore::format(.('An empty or almost empty row was found (row {r}) and should be deleted.'), r = private$.emptyRows))
            else if (length(private$.emptyRows) > 1)
                r <- c(r, jmvcore::format(.('{n} empty or almost empty rows were found (row {r}) and should be deleted.'),
                                          n = length(private$.emptyRows), r = lst(private$.emptyRows, 5)))
            De <- D[!(private$.rowIds() %in% private$.emptyRows), , drop = FALSE]
            mpAll <- colMeans(is.na(De))
            mv <- Filter(function(i) mpAll[[i$name]] > 0, infos)
            if (length(mv) > 0) {
                mp <- vapply(mv, function(i) mpAll[[i$name]], 0)
                mn <- vapply(mv, function(i) i$name, "")
                if (length(mv) <= 10) {
                    r <- c(r, jmvcore::format(.('Missing values: {v}.'), v = paste0(mn, " ", vapply(mp, private$.pct, ""), collapse = ", ")))
                } else {
                    hi <- order(-mp)[mp[order(-mp)] > 0.2]
                    r <- c(r, jmvcore::format(.('Missing values occurred in {k} of {p} variables (median {med}, range {lo}–{hi}).'),
                                              k = length(mv), p = length(infos), med = private$.pct(stats::median(mp)),
                                              lo = private$.pct(min(mp)), hi = private$.pct(max(mp))))
                    if (length(hi) > 0)
                        r <- c(r, jmvcore::format(.('More than 20% was missing in {n} variables: {v}.'), n = length(hi),
                                                  v = lst(paste0(mn[hi], " ", vapply(mp[hi], private$.pct, "")))))
                }
                des <- Filter(function(b) !is.null(b$design), if (is.null(private$.ms)) list() else private$.ms)
                if (length(des) > 0) {
                    nd <- sum(vapply(des, function(b) length(b$vars), 1L))
                    r <- c(r, jmvcore::format(.('{n} variables were missing by design (not applicable), e.g. {ex}; they were not treated as missing data.'),
                        n = nd, ex = paste(vapply(utils::head(des, 3), function(b) paste0(b$label, " ", private$.designText(b$design)), ""), collapse = "; ")))
                }
                if (o$missAnalysis) {
                    lt <- private$.little
                    if (!is.null(lt) && !is.na(lt$p))
                        r <- c(r, jmvcore::format(if (lt$p < 0.05)
                            .('Little’s MCAR test showed that the data were not missing completely at random (χ²({df}) = {chi}, {p}).')
                            else .('Little’s MCAR test was compatible with data missing completely at random (χ²({df}) = {chi}, {p}).'),
                            df = lt$df, chi = akmFmt(lt$statistic, 2), p = akmFmtP(lt$p)))
                }
                rel <- private$.rel
                if (length(rel) > 0 && length(rel) <= 5)
                    r <- c(r, paste(vapply(names(rel), function(v)
                        jmvcore::format(.('Missingness of {v} was related to {w}.'), v = v,
                            w = paste0(names(rel[[v]])[seq_len(min(3, length(rel[[v]])))], collapse = ", ")), ""),
                        collapse = " "))
                else if (length(rel) > 5)
                    r <- c(r, jmvcore::format(.('After correction for multiple testing, the missingness of {n} variables or groups of variables was related to other variables (e.g. {ex}).'),
                        n = length(rel), ex = paste0(names(rel)[1:3], " → ", vapply(rel[1:3], function(x) names(x)[1], ""), collapse = "; ")))
            } else {
                r <- c(r, .('There were no missing values.'))
            }
            num <- Filter(function(i) i$distinct > 7, num)
            if (length(num) > 0) {
                dn <- vapply(num, function(i) if (i$n >= 3) akmDescNormal(i$vals, swAlpha, largeN)$normal else FALSE, logical(1))
                nms <- vapply(num, function(i) i$name, "")
                r <- c(r, if (all(dn)) .('All numeric variables were normally distributed.')
                          else if (!any(dn)) .('None of the numeric variables was normally distributed.')
                          else if (length(nms) > 10) jmvcore::format(.('{a} of {b} numeric measurements (more than 7 distinct values) were normally distributed.'), a = sum(dn), b = length(dn))
                          else jmvcore::format(.('Normally distributed: {a}; not normally distributed: {b}.'),
                                               a = paste(nms[dn], collapse = ", "), b = paste(nms[!dn], collapse = ", ")))
                ot <- vapply(num, function(i) {
                    t <- if (i$n >= 3) akmOutlierTable(i$vals, i$rows) else NULL
                    if (is.null(t)) 0L else nrow(t)
                }, 1L)
                if (any(ot > 0)) {
                    io <- order(-ot)[ot[order(-ot)] > 0]
                    r <- c(r, jmvcore::format(.('Outliers or extreme values were found in {v}.'),
                        v = lst(paste0(nms[io], " (", ot[io], ")"))))
                }
            }
            if (length(glev) > 0) {
                pg <- private$.missByGroup
                if (length(pg) > 0)
                    r <- c(r, jmvcore::format(.('The proportion of missing values differed between the groups of {g} for {v}.'), g = o$split,
                        v = lst(paste0(names(pg), " (", vapply(pg, akmFmtP, ""), ")"))))
            }
            nw <- sum(vapply(infos, function(i) nzchar(i$notes), TRUE))
            if (nw > 0)
                r <- c(r, jmvcore::format(.('{n} variables had data-quality warnings (see the Warnings table); they should be corrected or justified before the analysis.'), n = nw))
            paste0("<div style='line-height:1.5;border:1px solid #d7ecf7;border-radius:6px;padding:10px 14px'>",
                   "<p><b>", akmEsc(.('Methods')), ":</b> ", akmEsc(paste(m, collapse = " ")), "</p>",
                   "<p><b>", akmEsc(.('Results')), ":</b> ", akmEsc(paste(r, collapse = " ")), "</p>",
                   "<p style='font-size:80%;color:#8A8FA3;margin-bottom:0'>",
                   akmEsc(.('Template text: check it against your study and edit before use.')), "</p></div>")
        },

        .fillSummary = function(D, infos, sp = NULL, glev = character()) {
            tb <- self$results$summary
            N <- nrow(D)
            gcols <- private$.splitCols(tb, sp, glev)
            if (length(glev) > 0)
                tb$getColumn("value")$setTitle(.('Total'))
            # per group: cases, complete cases, missing cells (blank for the dataset-level rows)
            byG <- function(f) {
                out <- list()
                for (j in seq_along(glev)) {
                    sel <- !is.na(sp) & sp == glev[j]
                    out[[gcols[j]]] <- f(D[sel, , drop = FALSE])
                }
                out
            }
            blank <- function() setNames(as.list(rep("", length(gcols))), gcols)
            add <- function(key, item, value, g = blank(), indent = FALSE) {
                akmAddRow(tb, rowKey = key, values = c(list(item = item, value = value), g))
                if (indent)
                    tb$addFormat(rowKey = key, col = 1, jmvcore::Cell.INDENTED)
            }
            ccTxt <- function(d) {
                cc <- sum(stats::complete.cases(d))
                paste0(cc, " (", private$.pct(if (nrow(d) > 0) cc / nrow(d) else NA), ")")
            }
            cellTxt <- function(d) {
                mc <- sum(is.na(d))
                tc <- nrow(d) * ncol(d)
                jmvcore::format(.('{m} of {total} ({pct})'), m = mc, total = tc, pct = private$.pct(if (tc > 0) mc / tc else NA))
            }
            add("rows", .('Cases (rows)'), as.character(N), byG(function(d) as.character(nrow(d))))
            add("vars", .('Variables analysed'), as.character(length(infos)))
            grp <- vapply(infos, function(i) i$group, "")
            for (g in c("numeric", "nominal", "ordinal", "text", "id"))
                if (any(grp == g))
                    add(paste0("g_", g), private$.groupLabel(g), as.character(sum(grp == g)), indent = TRUE)
            add("complete", .('Complete cases (no missing value in these variables)'), ccTxt(D), byG(ccTxt))
            add("cells", .('Missing cells'), cellTxt(D), byG(cellTxt))
            add("dup", .('Duplicate rows (identical in these variables)'), as.character(sum(duplicated(D))))
            if (length(private$.emptyRows) > 0)
                add("empty", .('Empty or almost empty rows'), paste0(length(private$.emptyRows), " (",
                    jmvcore::format(.('row {r}'), r = paste(utils::head(private$.emptyRows, 5), collapse = ", ")), ")"))
            add("warn", .('Variables with warnings'),
                as.character(sum(vapply(infos, function(i) nzchar(i$notes), TRUE))))
            tb$addFormat(rowKey = "complete", col = 1, jmvcore::Cell.BEGIN_GROUP)
            if (length(glev) > 0 && any(is.na(sp)))
                tb$setNote("splitNA", jmvcore::format(.('{n} cases with a missing {v} are counted in the total only.'),
                                                      n = sum(is.na(sp)), v = self$options$split))
        },

        .fillTypes = function(infos) {
            tb <- self$results$types
            prev <- ""
            for (i in infos) {
                akmAddRow(tb, rowKey = i$name, values = list(group = private$.groupLabel(i$group), var = i$name,
                                                         label = i$desc, suggested = i$suggested))
                if (i$group != prev)
                    tb$addFormat(rowKey = i$name, col = 1, jmvcore::Cell.BEGIN_GROUP)
                prev <- i$group
            }
            tb$setNote("sugg", .('Suggested type: judged from the values (e.g. a numeric variable with only two values is suggested as nominal); the dataset is not changed.'))
        },

        # blocks of variables missing in the same cases, missingness by design and
        # what the remaining missingness is related to (empty rows already removed)
        .missStructure = function(D, infos) {
            grp <- vapply(infos, function(i) i$group, "")
            names(grp) <- vapply(infos, function(i) i$name, "")
            analysable <- names(grp)[grp %in% c("numeric", "nominal", "ordinal")]
            blocks <- akmMissBlocks(D)
            for (b in seq_along(blocks)) {
                bl <- blocks[[b]]
                bl$pct <- mean(bl$miss)
                bl$empty <- all(bl$miss)
                bl$design <- if (bl$empty) NULL else akmStructural(bl$miss, D[analysable], exclude = bl$vars)
                bl$rel <- if (bl$empty || !is.null(bl$design) || sum(bl$miss) < 2) NULL
                          else akmMissRelated(bl$miss, D, setdiff(analysable, bl$vars))
                blocks[[b]] <- bl
            }
            blocks[order(-vapply(blocks, function(b) b$pct, 0))]
        },

        .designText = function(d) {
            if (is.null(d))
                return("")
            jmvcore::format(.('missing when {v} = {l}'), v = d$var, l = paste(d$levels, collapse = " / "))
        },

        # one row per block (variables missing in the same cases), largest first, then
        # one row for the variables without missing values
        .fillMissing = function(D, infos, sp = NULL, glev = character()) {
            tb <- self$results$missing
            o <- self$options
            ms <- private$.ms
            private$.missByGroup <- numeric()
            private$.rel <- list()
            gcols <- character()
            if (length(glev) > 0) {
                gcols <- paste0("mg", seq_along(glev))
                st <- jmvcore::format(.('Missing % by {g}'), g = o$split)
                for (j in seq_along(glev))
                    tb$addColumn(name = gcols[j], index = 5 + j, title = glev[j], superTitle = st, type = "text")
                tb$addColumn(name = "pg", index = 6 + length(glev), title = "p", superTitle = st, type = "number", format = "zto,pvalue")
            }
            N <- nrow(D)
            anyBlock <- FALSE
            for (b in seq_along(ms)) {
                bl <- ms[[b]]
                key <- paste0("b", b)
                rel <- ""
                if (!is.null(bl$rel)) {
                    qv <- bl$rel$q
                    if (length(qv) > 0)
                        private$.rel[[bl$label]] <- qv
                    rel <- if (length(qv) == 0) .('None')
                           else paste0(paste0(names(qv)[seq_len(min(3, length(qv)))], " (q", vapply(qv[seq_len(min(3, length(qv)))],
                                       function(x) sub("^p", "", akmFmtP(x)), ""), ")", collapse = "; "),
                                       if (length(qv) > 3) jmvcore::format(.(' and {n} more'), n = length(qv) - 3) else "")
                }
                vals <- list(var = bl$label, k = length(bl$vars), n = N - sum(bl$miss), miss = sum(bl$miss),
                             missPct = private$.pct(bl$pct),
                             design = if (bl$empty) .('Empty column') else private$.designText(bl$design), related = rel)
                if (length(glev) > 0) {
                    for (j in seq_along(glev)) {
                        sel <- !is.na(sp) & sp == glev[j]
                        vals[[gcols[j]]] <- if (sum(sel) > 0) private$.pct(mean(bl$miss[sel])) else ""
                    }
                    pg <- if (!bl$empty && !(o$split %in% bl$vars)) tryCatch(akmMissAssoc(bl$miss, sp), error = function(e) NA_real_) else NA_real_
                    vals$pg <- if (is.na(pg)) "" else pg
                    if (!is.na(pg) && pg < 0.05)
                        private$.missByGroup[bl$label] <- pg
                }
                akmAddRow(tb, rowKey = key, values = vals)
                if (length(bl$vars) > 1) {
                    anyBlock <- TRUE
                    tb$addFootnote(rowKey = key, col = "var", paste(bl$vars, collapse = ", "))
                }
            }
            complete <- setdiff(names(D), unlist(lapply(ms, function(b) b$vars)))
            if (length(complete) > 0) {
                vals <- list(var = .('No missing values'), k = length(complete), n = N, miss = 0, missPct = private$.pct(0),
                             design = "", related = "")
                for (cn in c(gcols, if (length(glev) > 0) "pg"))
                    vals[[cn]] <- ""
                akmAddRow(tb, rowKey = "complete", values = vals)
                tb$addFormat(rowKey = "complete", col = 1, jmvcore::Cell.BEGIN_GROUP)
                if (length(complete) > 1)
                    tb$addFootnote(rowKey = "complete", col = "var", paste(complete, collapse = ", "))
            }
            if (anyBlock)
                tb$setNote("block", .('A row with several variables: they are missing in exactly the same cases (the footnote lists them).'))
            if (any(vapply(ms, function(b) !is.null(b$design), TRUE)))
                tb$setNote("design", .('Missing by design: the value is missing exactly when another variable has the given value (e.g. intubation time when not intubated); these are “not applicable”, not missing data, and are left out of the MCAR / MAR checks. Analyse them in the subgroup where they apply.'))
            tb$setNote("rel", .('Related to: the other variables compared between cases with and without a missing value (Mann-Whitney U, chi-square or Fisher’s exact test); q = p corrected for the number of tests (Benjamini-Hochberg), the three strongest shown. A relation argues against MCAR and is consistent with MAR.'))
            if (length(glev) > 0)
                tb$setNote("pg", jmvcore::format(.('p: the proportion of missing values compared between the groups of {g} (chi-square or Fisher’s exact test); p < 0.05 means missingness depends on the group (not MCAR).'), g = o$split))
            if (length(private$.emptyRows) > 0)
                tb$setNote("empty", private$.emptyNote())
            tb$setNote("mech", .('MCAR: missingness unrelated to any data. MAR: related to other observed variables. MNAR: related to the missing value itself (e.g. the sickest patients miss the follow-up visit); MNAR cannot be tested from the data and must be judged clinically.'))
        },

        .emptyNote = function() {
            er <- private$.emptyRows
            if (length(er) == 1)
                return(jmvcore::format(.('An empty or almost empty row (row {r}) was left out of the missing value analysis.'), r = er))
            jmvcore::format(.('{n} empty or almost empty rows (row {r}) were left out of the missing value analysis.'),
                            n = length(er), r = paste(utils::head(er, 10), collapse = ", "))
        },

        # Little's test needs fewer variables than cases: numeric variables with 1-50%
        # missing values that are not missing by design, one per block, at most n / 5
        .fillLittle = function(D, infos) {
            tb <- self$results$little
            ms <- private$.ms
            num <- vapply(Filter(function(i) i$group == "numeric" && i$distinct > 7, infos), function(i) i$name, "")
            cap <- max(2, floor(nrow(D) / 5))
            cand <- character()
            for (bl in ms) {
                if (bl$empty || !is.null(bl$design) || bl$pct > 0.5)
                    next
                v <- intersect(bl$vars, num)
                if (length(v) > 0)
                    cand <- c(cand, v[1])
            }
            dropped <- max(0, length(cand) - cap)
            cand <- utils::head(cand, cap)
            # complete measurements too: a relation of the missingness to them (MAR) is what the test detects
            if (length(cand) > 0) {
                full <- setdiff(num, unlist(lapply(ms, function(b) b$vars)))
                room <- cap - length(cand)
                dropped <- dropped + max(0, length(full) - room)
                cand <- c(cand, utils::head(full, max(0, room)))
            }
            reason <- NULL
            r <- NULL
            if (length(num) < 2) {
                reason <- .('Not applicable: at least two numeric measurements (more than 7 distinct values) are needed.')
            } else if (length(cand) < 2) {
                reason <- .('Not applicable: no numeric variables with 1–50% missing values that are not missing by design.')
            } else {
                # drop variables from the end until the EM estimates exist
                repeat {
                    X <- as.matrix(as.data.frame(lapply(D[cand], as.numeric)))
                    r <- tryCatch(akmLittleMCAR(X), error = function(e) NULL)
                    if ((!is.null(r) && !is.na(r$p)) || length(cand) <= 2)
                        break
                    dropped <- dropped + 1
                    cand <- cand[-length(cand)]
                }
                if (is.null(r) || is.na(r$p))
                    reason <- .('Could not be computed (too few cases or collinear variables).')
            }
            if (!is.null(reason)) {
                akmAddRow(tb, rowKey = 1, values = list(chi2 = "", df = "", p = "", patterns = "", interp = reason))
            } else {
                akmAddRow(tb, rowKey = 1, values = list(chi2 = r$statistic, df = r$df, p = r$p, patterns = r$patterns,
                    interp = if (r$p < 0.05) .('Not MCAR: missingness depends on the data (MAR or MNAR)')
                             else .('Consistent with MCAR')))
                private$.little <- r
            }
            if (length(cand) >= 2)
                tb$setNote("vars", jmvcore::format(.('Variables tested: {v}. Means and covariances estimated with the EM algorithm.'),
                                                   v = paste(cand, collapse = ", ")))
            if (length(num) > length(cand))
                tb$setNote("sel", jmvcore::format(.('The test needs fewer variables than cases ({n} cases): numeric measurements (more than 7 distinct values) were used: those with 1–50% missing values (one from each group missing in the same cases, none missing by design), then complete ones{more}.'),
                                                  n = nrow(D), more = if (dropped > 0) jmvcore::format(.(' (at most {k}; {d} more not used)'), k = cap, d = dropped) else ""))
            if (dropped > 0)
                tb$setNote("choice", .('With many variables the result depends on which variables are tested; for a decision, look at the variables of the planned analysis.'))
            tb$setNote("h0", .('H0: the data are missing completely at random (MCAR). A non-significant result does not prove MCAR, and MNAR cannot be tested.'))
        },

        # patterns over the blocks (variables missing in the same cases count once)
        .fillPatterns = function(D) {
            tb <- self$results$patterns
            ms <- Filter(function(b) !b$empty && is.null(b$design), private$.ms)
            N <- nrow(D)
            if (length(ms) == 0) {
                akmAddRow(tb, rowKey = 1, values = list(pattern = .('None (complete cases)'), nmiss = 0, n = N, pct = private$.pct(1)))
                return()
            }
            B <- sapply(ms, function(b) b$miss)
            if (is.null(dim(B)))
                B <- matrix(B, nrow = N)
            labs <- vapply(ms, function(b) if (length(b$vars) > 1) paste0(b$label, " [", length(b$vars), "]") else b$label, "")
            nvar <- vapply(ms, function(b) length(b$vars), 1L)
            key <- apply(B, 1, function(r) paste0("k", paste(which(r), collapse = ",")))
            tab <- sort(table(key), decreasing = TRUE)
            shown <- utils::head(names(tab), 15)
            for (j in seq_along(shown)) {
                idx <- if (shown[j] == "k") integer() else as.integer(strsplit(sub("^k", "", shown[j]), ",")[[1]])
                akmAddRow(tb, rowKey = j, values = list(
                    pattern = if (length(idx) == 0) .('None (complete cases)') else akmShorten(paste(labs[idx], collapse = ", "), 120),
                    nmiss = sum(nvar[idx]), n = as.integer(tab[[shown[j]]]), pct = private$.pct(tab[[shown[j]]] / N)))
            }
            if (length(tab) > 15)
                tb$setNote("more", jmvcore::format(.('{n} further patterns are not shown.'), n = length(tab) - 15))
            if (length(tab) > N / 2)
                tb$setNote("scatter", .('Most cases have a pattern of their own: the missing values are scattered over many variables. Look at the variables with the most missing values in the Missing values table instead.'))
            if (any(nvar > 1))
                tb$setNote("blocks", .('[k]: a group of k variables missing in the same cases (see the Missing values table).'))
            tb$setNote("read", .('Each row is a combination of variables that are missing together; a few large patterns are easier to handle than many small ones.'))
            if (any(vapply(private$.ms, function(b) b$empty || !is.null(b$design), TRUE)))
                tb$setNote("design", .('Empty columns and variables missing by design (not applicable) are not part of the patterns.'))
            if (length(private$.emptyRows) > 0)
                tb$setNote("empty", private$.emptyNote())
        },

        # map of the blocks with missing values (largest first)
        .missState = function(D) {
            ms <- Filter(function(b) !b$empty, private$.ms)
            if (length(ms) == 0) {
                self$results$missPlot$setVisible(FALSE)
                return()
            }
            ms <- utils::head(ms, 40)
            M <- sapply(ms, function(b) b$miss)
            if (is.null(dim(M)))
                M <- matrix(M, nrow = nrow(D))
            if (nrow(M) > 5000)
                M <- M[seq_len(5000), , drop = FALSE]
            labs <- vapply(ms, function(b) if (length(b$vars) > 1) paste0(b$label, " [", length(b$vars), "]") else b$label, "")
            self$results$missPlot$setState(list(m = M, vars = labs, pct = vapply(ms, function(b) b$pct, 0)))
            self$results$missPlot$setSize(max(450, 160 + 34 * ncol(M)), 460)
        },

        .missPlot = function(image, ggtheme, theme, ...) {
            st <- image$state
            if (is.null(st))
                return(FALSE)
            M <- st$m
            labs <- paste0(st$vars, " (", vapply(st$pct, private$.pct, ""), ")")
            d <- data.frame(case = rep(seq_len(nrow(M)), ncol(M)),
                            var = factor(rep(labs, each = nrow(M)), levels = labs),
                            miss = factor(ifelse(as.vector(M), "m", "o"), levels = c("o", "m")))
            p <- ggplot2::ggplot(d, ggplot2::aes(x = var, y = case, fill = miss)) +
                ggplot2::geom_raster() +
                ggplot2::scale_fill_manual(values = c(o = "#DCE6EE", m = akmCol$red), drop = FALSE,
                                           labels = c(o = .('Present'), m = .('Missing')), name = NULL) +
                ggplot2::scale_y_reverse(expand = c(0, 0)) +
                ggplot2::scale_x_discrete(position = "top") +
                ggplot2::labs(x = NULL, y = .('Case (row)'))
            print(p + akmTheme(ggtheme) + ggplot2::theme(legend.position = "bottom", axis.line = ggplot2::element_blank(),
                axis.text.x.top = ggplot2::element_text(angle = 60, hjust = 0, vjust = 0, size = 9)))
            TRUE
        },

        .fillValues = function(infos, D, sp = NULL, glev = character()) {
            tb <- self$results$values
            o <- self$options
            gcols <- private$.splitCols(tb, sp, glev)
            anySparse <- FALSE
            nTxt <- function(k, tot) paste0(k, " (", private$.pct(if (tot > 0) k / tot else NA), ")")
            for (i in infos) {
                listed <- i$n > 0 && i$distinct <= o$maxValues && i$group %in% c("numeric", "nominal", "ordinal")
                head <- list(var = i$name, distinct = i$distinct, n = i$n, miss = i$miss, sparse = "")
                if (!listed) {
                    cat <- if (i$n == 0) .('No data') else jmvcore::format(.('{n} distinct values (not listed)'), n = i$distinct)
                    akmAddRow(tb, rowKey = paste0(i$name, "|0"), values = c(head, list(cat = cat), setNames(as.list(rep("", length(gcols))), gcols)))
                    tb$addFormat(rowKey = paste0(i$name, "|0"), col = 1, jmvcore::Cell.BEGIN_GROUP)
                    next
                }
                # categories with their counts (numeric variables: their few distinct values)
                if (is.null(i$levs)) {
                    lv <- sort(unique(i$vals))
                    lab <- format(lv)
                    lab <- trimws(lab)
                    cnt <- as.vector(table(factor(i$vals, levels = lv)))
                    x <- D[[i$name]]
                    key <- function(sel) as.vector(table(factor(x[sel & !is.na(x)], levels = lv)))
                } else {
                    nz <- i$counts > 0
                    lab <- akmShorten(i$levs[nz], 30)
                    if (!is.null(i$codes))
                        lab <- ifelse(as.character(i$codes[nz]) == lab, lab, paste0(i$codes[nz], " : ", lab))
                    cnt <- i$counts[nz]
                    lvUsed <- i$levs[nz]
                    x <- as.character(D[[i$name]])
                    key <- function(sel) as.vector(table(factor(x[sel & !is.na(x)], levels = lvUsed)))
                }
                base <- if (!is.null(i$levs) && i$measure == "nominal" && is.null(i$codes)) akmNaturalOrder(i$levs[i$counts > 0])
                        else seq_along(cnt)
                ord <- base[private$.levelOrder(cnt[base])]
                gcnt <- lapply(seq_along(glev), function(j) key(!is.na(sp) & sp == glev[j]))
                gtot <- vapply(gcnt, sum, 1)
                head$sparse <- sum(cnt < 5)
                for (r in seq_along(ord)) {
                    k <- ord[r]
                    rk <- paste0(i$name, "|", r)
                    vals <- if (r == 1) head else list(var = "", distinct = "", n = "", miss = "", sparse = "")
                    vals$cat <- paste0(lab[k], " | ", nTxt(cnt[k], i$n))
                    for (j in seq_along(glev))  # the split variable itself: nothing to cross
                        vals[[gcols[j]]] <- if (identical(i$name, o$split)) "" else nTxt(gcnt[[j]][k], gtot[j])
                    akmAddRow(tb, rowKey = rk, values = vals)
                    if (r == 1)
                        tb$addFormat(rowKey = rk, col = 1, jmvcore::Cell.BEGIN_GROUP)
                    if (cnt[k] < 5) {
                        tb$addFormat(rowKey = rk, col = "cat", jmvcore::Cell.NEGATIVE)
                        anySparse <- TRUE
                    }
                    for (j in seq_along(glev))  # sparse within a group of the split variable, too
                        if (!identical(i$name, o$split) && gcnt[[j]][k] < 5) {
                            tb$addFormat(rowKey = rk, col = gcols[j], jmvcore::Cell.NEGATIVE)
                            anySparse <- TRUE
                        }
                }
            }
            tb$setNote("values", jmvcore::format(
                .('Categories are listed for variables with at most {n} distinct values (code : label for coded variables); n (%) of the non-missing values.'),
                n = o$maxValues))
            if (anySparse)
                tb$setNote("sparse", if (length(glev) > 0)
                    .('Highlighted: fewer than 5 cases in the category, overall or within a group; such categories may need to be merged (e.g. for chi-square tests).')
                    else .('Highlighted: categories with fewer than 5 cases; they may need to be merged (e.g. for chi-square tests).'))
            if (length(glev) > 0)
                tb$setNote("split", jmvcore::format(.('Group columns: n (%) within each group of {g}.'), g = o$split))
        },

        # per variable; with more than 15 variables with warnings grouped by type
        .fillWarnings = function(infos) {
            tb <- self$results$warnings
            k <- 0
            addRow <- function(var, note, first) {
                k <<- k + 1
                akmAddRow(tb, rowKey = k, values = list(var = var, notes = note))
                if (first)
                    tb$addFormat(rowKey = k, col = 1, jmvcore::Cell.BEGIN_GROUP)
            }
            er <- private$.emptyRows
            if (length(er) == 1)
                addRow(.('Dataset'), jmvcore::format(.('An empty or almost empty row (row {r}): delete it'), r = er), TRUE)
            else if (length(er) > 1)
                addRow(.('Dataset'), jmvcore::format(.('{n} empty or almost empty rows (row {r}): delete them'),
                       n = length(er), r = paste(utils::head(er, 10), collapse = ", ")), TRUE)
            nm <- vapply(infos, function(i) i$name, "")
            low <- tolower(nm)
            for (dn in unique(low[duplicated(low)]))
                addRow(.('Dataset'), jmvcore::format(.('Variable names that differ only in upper / lower case: {v}; check whether one is a copy'),
                       v = paste(nm[low == dn], collapse = " / ")), length(er) == 0 && dn == low[duplicated(low)][1])
            withW <- Filter(function(i) length(i$noteList) > 0, infos)
            if (length(withW) <= 15) {
                for (i in withW)
                    for (j in seq_along(i$noteList))
                        addRow(i$name, i$noteList[[j]]$text, j == 1)
            } else {
                tb$getColumn("var")$setTitle(.('Warning'))
                tb$getColumn("notes")$setTitle(.('Variables'))
                types <- unique(unlist(lapply(withW, function(i) vapply(i$noteList, function(x) x$type, ""))))
                for (ty in types) {
                    hit <- list()
                    for (i in withW)
                        for (x in i$noteList)
                            if (x$type == ty)
                                hit[[length(hit) + 1]] <- if (nzchar(x$detail)) paste0(i$name, " (", x$detail, ")") else i$name
                    addRow(paste0(private$.noteTitle(ty), " [", length(hit), "]"), paste(unlist(hit), collapse = ", "), TRUE)
                }
                tb$setNote("grouped", .('Many variables have warnings, so they are grouped by type; [n] is the number of variables.'))
            }
            if (k == 0)
                akmAddRow(tb, rowKey = "none", values = list(var = "—", notes = .('No data-quality warnings.')))
        },

        # display order of categories with counts `cnt` (option "freqOrder")
        .levelOrder = function(cnt) {
            switch(self$options$freqOrder,
                reverse = rev(seq_along(cnt)),
                freq = order(-cnt),
                seq_along(cnt))
        },

        .fillText = function(infos) {
            tb <- self$results$text
            for (i in infos) {
                v <- as.character(i$vals)
                vals <- list(var = i$name, type = private$.groupLabel(i$group), n = i$n, distinct = i$distinct,
                             unique = "—", dup = 0, top = "—", len = "—", numlike = "—")
                if (length(v) > 0) {
                    tv <- sort(table(v), decreasing = TRUE)
                    len <- nchar(v)
                    vals$unique <- if (i$distinct == i$n) .('Yes') else .('No')
                    vals$dup <- i$n - i$distinct
                    if (tv[1] > 1)
                        vals$top <- paste0("“", akmShorten(names(tv)[1], 25), "” (n = ", tv[1], ")")
                    vals$len <- paste0(min(len), "–", max(len))
                    vals$numlike <- private$.pct(akmNumLike(v))
                }
                akmAddRow(tb, rowKey = i$name, values = vals)
            }
            tb$setNote("rep", .('Repeated values: the number of values that occur more than once beyond their first occurrence.'))
        })
)
