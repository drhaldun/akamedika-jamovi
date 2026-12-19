
# Decision engine: the Akamedika test selection rules as code.
#
# The rules combine the Akamedika flowcharts (v4, January 2026) and the
# EZStatistics test selector, choosing the more defensible option for
# clinical research where they differ:
#   * parametric = (normal in every group OR n >= 30 per group) AND no extreme
#     values (Tukey: beyond 3 x IQR from the box edges)
#   * two independent groups: Welch's t-test by default (no Levene pre-test)
#   * 3+ independent groups: Welch's ANOVA + Games-Howell, otherwise
#     Kruskal-Wallis + Dunn (robust ANOVA optional)
#   * 2x2 tables: Fisher if any expected count < 5; larger tables:
#     Fisher-Freeman-Halton if > 20% of expected counts < 5 or any < 1
#   * correlation: Pearson / point-biserial only with normal data, Kendall's
#     tau-b for ordinal data with ties, otherwise Spearman
#
# Functions take `self` so that `.()` can translate their strings.

# kind: "step" (sequential stage), "cond" (condition evaluated together with
# the other conditions of its stage; `grp` members are joined by OR, groups by
# `join`), "result" (outcome of a stage's conditions), "info" (shown only)
akmStep <- function(question, answer, ok = NA, decision = "", stage = 0, kind = "step",
                    grp = 0, box = "", join = "AND") {
    data.frame(question = question, answer = answer, ok = ok, decision = decision,
               stage = stage, kind = kind, grp = grp, box = box, join = join,
               stringsAsFactors = FALSE)
}

akmYesNo <- function(self, x) {
    if (is.na(x)) .('Unknown') else if (isTRUE(x)) .('Yes') else .('No')
}

akmLevelLabel <- function(self, level) {
    switch(level,
        continuous = .('Continuous'),
        ordinal = .('Ordinal'),
        nominal = .('Nominal'),
        binary = .('Dichotomous'),
        level)
}

akmDecide <- function(self, f) {

    steps <- list()
    add <- function(...) steps[[length(steps) + 1]] <<- akmStep(...)
    code <- "none"
    note <- character()
    done <- function() list(code = code, steps = do.call(rbind, steps), note = note, panel = akmPanelPath(self, f))

    # ---- relationship -------------------------------------------------------
    if (f$aim == "relate") {
        add(.('Type of variable 1'), akmLevelLabel(self, f$type1), NA, stage = 1, kind = "cond",
            grp = 1, box = .('Variable types'), join = "+")
        add(.('Type of variable 2'), akmLevelLabel(self, f$type2), NA, stage = 1, kind = "cond",
            grp = 2, box = .('Variable types'), join = "+")
        types <- sort(c(f$type1, f$type2))
        key <- paste(types, collapse = "+")
        if (key == "continuous+continuous") {
            both <- isTRUE(f$normal1) && isTRUE(f$normal2)
            add(.('Are both variables normally distributed?'), akmYesNo(self, both), both,
                if (both) .('Parametric correlation') else .('Rank-based correlation'), stage = 2)
            code <- if (both) "pearson" else "spearman"
            if (both)
                note <- c(note, .('Pearson correlation also assumes a linear relationship: check the scatter plot.'))
        } else if (key == "binary+continuous") {
            nrm <- if (f$type1 == "continuous") isTRUE(f$normal1) else isTRUE(f$normal2)
            add(.('Is the continuous variable normally distributed?'), akmYesNo(self, nrm), nrm,
                if (nrm) .('Point-biserial correlation') else .('Rank-based correlation'), stage = 2)
            code <- if (nrm) "pointbiserial" else "spearman"
        } else if (key %in% c("continuous+ordinal", "ordinal+ordinal", "binary+ordinal")) {
            ties <- isTRUE(f$ties)
            add(.('Do the data contain ties (repeated values)?'), akmYesNo(self, ties), NA,
                if (ties) .("Kendall's tau-b handles ties") else .("Spearman's rho"), stage = 2)
            code <- if (ties) "kendall" else "spearman"
        } else if (key == "binary+binary") {
            code <- "phi"
        } else if (key %in% c("binary+nominal", "nominal+nominal", "nominal+ordinal")) {
            code <- "cramer"
        } else if (key == "continuous+nominal") {
            note <- c(note, .('A continuous variable and a nominal variable with more than two categories are not correlated; compare the groups instead (Comparison of Numerical Outcome ▸ Independent Groups).'))
        }
        return(done())
    }

    # ---- comparisons --------------------------------------------------------
    add(.('Measurement level of the outcome'), akmLevelLabel(self, f$level), stage = 1)
    multi <- f$k >= 3
    add(.('Number of groups / measurements'),
        if (multi) jmvcore::format(.('3 or more (k = {k})'), k = f$k) else "2", stage = 2)
    add(.('Are the groups independent or dependent?'),
        if (f$design == "independent") .('Independent (different cases)') else .('Dependent (same cases)'),
        stage = 3)

    if (f$level == "nominal") {
        if (f$design == "independent") {
            ok <- !isTRUE(f$lowExpected)
            if (isTRUE(f$is2x2)) {
                add(.('Any cell with an expected count below 5 (2×2 table)?'),
                    if (is.null(f$expTxt)) akmYesNo(self, !ok) else f$expTxt, ok,
                    if (ok) .('Chi-square assumptions are met') else .('Use the exact test'), stage = 4)
                code <- if (ok) "chisq" else "fisher"
            } else {
                add(.('Expected counts below 5 in more than 20% of cells, or any below 1?'),
                    if (is.null(f$expTxt)) akmYesNo(self, !ok) else f$expTxt, ok,
                    if (ok) .('Chi-square assumptions are met') else .('Use the exact test'), stage = 4)
                code <- if (ok) "chisq" else "fisher_rxc"
                if (!ok)
                    note <- c(note, .('Combining sparse categories or groups (where clinically meaningful) is an alternative to the exact test.'))
            }
        } else {
            if (!multi) {
                code <- "mcnemar"
            } else if (isTRUE(f$binary)) {
                code <- "cochran"
            } else {
                note <- c(note, .('Cochran’s Q requires a dichotomous outcome. For nominal outcomes with more than two categories measured three or more times, consider GEE or mixed-effects models.'))
            }
        }
        return(done())
    }

    if (f$level == "ordinal") {
        add(.('Ordinal outcome'), .('Rank-based (non-parametric) test'), NA,
            .('Normality is not assessed'), stage = 4)
        code <- if (f$design == "independent") {
            if (multi) "kw" else "mwu"
        } else {
            if (multi) "friedman" else "wilcoxon"
        }
        # two paired ordinal measurements: with fewer than 5 categories the size of
        # a change cannot be ranked, so the sign test (Haldun Akoğlu, 19.12.2026)
        if (f$design == "paired" && !multi) {
            if (is.null(f$nCat)) {
                note <- c(note, .('With fewer than 5 categories on the ordinal scale (e.g. mild / moderate / severe) use the sign test; with 5 or more categories, the Wilcoxon signed-rank test.'))
            } else {
                few <- f$nCat < 5
                add(.('Fewer than 5 categories on the ordinal scale?'),
                    jmvcore::format(if (few) .('Yes ({k} categories)') else .('No ({k} categories)'), k = f$nCat), NA,
                    if (few) .('Only the direction of a change can be compared: sign test')
                    else .('Changes can be ranked by size: Wilcoxon signed-rank test'), stage = 5)
                if (few)
                    code <- "sign"
            }
        }
        return(done())
    }

    # ---- continuous outcome -------------------------------------------------
    normQ <- if (f$design == "paired" && !multi)
        .('Are the differences normally distributed (Shapiro-Wilk p > α)?')
    else
        .('Normally distributed in every group (Shapiro-Wilk p > α)?')
    box <- .('Conditions for a parametric test')
    add(normQ, if (is.null(f$normalTxt)) akmYesNo(self, f$normal) else f$normalTxt, f$normal,
        stage = 4, kind = "cond", grp = 1, box = box)

    largeQ <- jmvcore::format(.('Large sample (n ≥ {n} in every group)?'), n = f$largeN)
    add(largeQ, if (is.null(f$largeTxt)) akmYesNo(self, f$large) else f$largeTxt, f$large,
        stage = 4, kind = "cond", grp = 1, box = box)

    if (!is.na(f$extremes))
        add(.('No extreme values?'),
            if (is.null(f$extremesTxt)) akmYesNo(self, !f$extremes) else f$extremesTxt,
            !f$extremes, stage = 4, kind = "cond", grp = 2, box = box)

    param <- (isTRUE(f$normal) || isTRUE(f$large)) && !isTRUE(f$extremes) && !isTRUE(f$zeroVar)
    reason <- if (param) {
        .('Conditions for a parametric test are met (normal OR large sample, AND no extreme values)')
    } else if (isTRUE(f$extremes)) {
        .('Extreme values present: a parametric test is not appropriate')
    } else if (isTRUE(f$zeroVar)) {
        .('A group (or the paired differences) has no variation: a parametric test cannot be computed')
    } else {
        .('Small sample and not normally distributed: a parametric test is not appropriate')
    }
    add(.('Parametric test?'), akmYesNo(self, param), param, reason, stage = 4, kind = "result", box = box)

    if (f$design == "independent") {
        if (!multi) {
            if (param) {
                eq <- f$equalVar
                if (identical(f$twoGroupTest, "levene")) {
                    add(.('Equal variances (Levene p > 0.05)?'),
                        if (is.null(f$equalVarTxt)) akmYesNo(self, eq) else f$equalVarTxt, eq,
                        if (isTRUE(eq)) .('Student’s t-test') else .('Use Welch’s correction'), stage = 5)
                    code <- if (isTRUE(eq)) "ttest_student" else "ttest_welch"
                } else {
                    if (!is.null(f$equalVarTxt))
                        add(.('Equal variances (Levene p > 0.05)?'), f$equalVarTxt, NA,
                            .('Welch’s t-test does not assume equal variances (recommended default)'),
                            stage = 5, kind = "info")
                    code <- "ttest_welch"
                }
            } else {
                code <- "mwu"
            }
        } else {
            if (param) {
                code <- "anova_welch"
                note <- c(note, .('Welch’s correction is applied regardless of the homogeneity of variances.'))
            } else {
                code <- if (identical(f$multiNonpar, "robust")) "robust" else "kw"
            }
        }
    } else {
        if (!multi) {
            code <- if (param) "ttest_paired" else "wilcoxon"
        } else {
            code <- if (param) "rm_anova" else "friedman"
            if (param)
                note <- c(note, .('Cases with a missing measurement are excluded. With missing data, a linear mixed model (MMRM) is preferable.'))
        }
    }

    done()
}

# Akamedika menu entry where the recommended analysis is run
akmPanelPath <- function(self, f) {
    if (f$aim == "relate")
        return(.('Relationship, Agreement and Risk ▸ Correlation'))
    num <- identical(f$level, "continuous")
    if (f$design == "independent")
        if (num) .('Comparison of Numerical Outcome ▸ Independent Groups') else .('Comparison of Categorical Outcome ▸ Independent Groups')
    else
        if (num) .('Comparison of Numerical Outcome ▸ Dependent Groups') else .('Comparison of Categorical Outcome ▸ Dependent Groups')
}

akmTestName <- function(self, code) {
    switch(code,
        ttest_student = .("Student's t-test"),
        ttest_welch = .("Welch's t-test"),
        mwu = .('Mann-Whitney U test'),
        ttest_paired = .('Paired samples t-test'),
        wilcoxon = .('Wilcoxon signed-rank test'),
        sign = .('Sign test (exact binomial)'),
        anova_welch = .("Welch's ANOVA + Games-Howell post-hoc"),
        robust = .('Robust ANOVA (20% trimmed means) + Yuen post-hoc'),
        kw = .('Kruskal-Wallis test + Dunn post-hoc'),
        rm_anova = if (identical(tryCatch(self$options$padjust, error = function(e) NULL), "bonferroni"))
            .('Repeated measures ANOVA (Greenhouse-Geisser or Huynh-Feldt) + Bonferroni')
            else .('Repeated measures ANOVA (Greenhouse-Geisser or Huynh-Feldt) + Holm'),
        friedman = .('Friedman test + post-hoc'),
        chisq = .('Chi-square test (Yates correction in 2 × 2 tables)'),
        fisher = .("Fisher's exact test"),
        fisher_rxc = .('Fisher-Freeman-Halton exact test'),
        mcnemar = .('McNemar test'),
        cochran = .("Cochran's Q test + pairwise McNemar"),
        pearson = .('Pearson correlation'),
        spearman = .("Spearman's rho correlation"),
        kendall = .("Kendall's tau-b correlation"),
        pointbiserial = .('Point-biserial correlation'),
        phi = .('Phi coefficient'),
        cramer = .("Cramér's V"),
        .('No suitable test'))
}

akmMenuPath <- function(self, code) {
    switch(code,
        ttest_student = .("T-Tests ▸ Independent Samples T-Test ▸ Student's"),
        ttest_welch = .("T-Tests ▸ Independent Samples T-Test ▸ Welch's"),
        mwu = .('T-Tests ▸ Independent Samples T-Test ▸ Mann-Whitney U'),
        ttest_paired = .("T-Tests ▸ Paired Samples T-Test ▸ Student's"),
        wilcoxon = .('T-Tests ▸ Paired Samples T-Test ▸ Wilcoxon rank'),
        sign = .('Not in the jamovi menus: use the result below'),
        anova_welch = .("ANOVA ▸ One-Way ANOVA ▸ Don't assume equal (Welch's); Post-Hoc Tests ▸ Games-Howell"),
        robust = .('walrus module ▸ Robust ANOVA (or the result below)'),
        kw = .('ANOVA ▸ Non-Parametric ▸ One-Way ANOVA (Kruskal-Wallis); Dunn post-hoc: result below'),
        rm_anova = .('ANOVA ▸ Repeated Measures ANOVA ▸ Sphericity corrections: Greenhouse-Geisser and Huynh-Feldt (GG if ε < 0.75); Post Hoc Tests ▸ Holm'),
        friedman = .('ANOVA ▸ Non-Parametric ▸ Repeated Measures ANOVA (Friedman)'),
        chisq = .('Frequencies ▸ Independent Samples (χ² test of association) ▸ Statistics: χ² continuity correction (2 × 2 table); Cells: Expected counts'),
        fisher = .("Frequencies ▸ Independent Samples ▸ Statistics ▸ Fisher's exact test"),
        fisher_rxc = .('Frequencies ▸ Independent Samples ▸ Cells: Expected counts (exact test: result below)'),
        mcnemar = .('Frequencies ▸ Paired Samples (McNemar test)'),
        cochran = .('ANOVA ▸ Non-Parametric ▸ Repeated Measures ANOVA (Friedman) as an approximation; pairwise: Durbin-Conover'),
        pearson = .('Regression ▸ Correlation Matrix ▸ Pearson'),
        spearman = .('Regression ▸ Correlation Matrix ▸ Spearman'),
        kendall = .("Regression ▸ Correlation Matrix ▸ Kendall's tau-b"),
        pointbiserial = .('Regression ▸ Correlation Matrix ▸ Pearson (dichotomous variable coded 0/1)'),
        phi = .("Frequencies ▸ Independent Samples ▸ Statistics ▸ Phi and Cramer's V"),
        cramer = .("Frequencies ▸ Independent Samples ▸ Statistics ▸ Phi and Cramer's V"),
        "")
}

# Renders the decision steps as a flowchart: sequential stages are joined by
# arrows; conditions evaluated together share one box, with OR / AND connectors.
akmDecisionHtml <- function(self, dec) {
    s <- dec$steps
    green <- "#2E9E5B"; red <- "#E8505B"; blue <- "#29ABE2"; muted <- "#5b6075"

    icon <- function(ok) {
        if (is.na(ok)) paste0("<span style='color:", blue, ";font-weight:bold'>●</span>")
        else if (isTRUE(ok)) paste0("<span style='color:", green, ";font-weight:bold'>✓</span>")
        else paste0("<span style='color:", red, ";font-weight:bold'>✗</span>")
    }
    edge <- function(ok) if (is.na(ok)) "#c9d6e2" else if (isTRUE(ok)) green else red
    pill <- function(txt, bg = "#EAF7FD", fg = "#1B1F3B")
        paste0("<span style='display:inline-block;margin:2px 6px;padding:1px 8px;border-radius:10px;",
               "background:", bg, ";color:", fg, ";font-size:80%;font-weight:bold;vertical-align:middle'>",
               akmEsc(txt), "</span>")
    arrow <- paste0("<div style='margin:2px 0 2px 26px;color:#9fb3c8;line-height:1.1'>│<br>▼</div>")
    badge <- function(n) paste0("<span style='display:inline-block;min-width:18px;height:18px;line-height:18px;",
                                "text-align:center;border-radius:9px;background:#1B1F3B;color:#fff;font-size:75%;",
                                "margin-right:8px;vertical-align:middle'>", n, "</span>")
    note <- function(d) if (nzchar(d))
        paste0("<div style='color:", muted, ";font-size:90%;margin:3px 0 0 26px'>→ ", akmEsc(d), "</div>") else ""
    boxStyle <- "border:1px solid #d7e3ec;border-radius:8px;padding:7px 10px;background:#ffffff;"

    chip <- function(r) paste0(
        "<span style='display:inline-block;vertical-align:middle;margin:3px 0;padding:4px 9px;",
        "border:1px solid #d7e3ec;border-left:4px solid ", edge(r$ok), ";border-radius:6px;background:#f8fbfd'>",
        icon(r$ok), "&nbsp;", akmEsc(r$question), "<br><b style='margin-left:16px'>", akmEsc(r$answer), "</b></span>")

    stages <- unique(s$stage)
    out <- character()
    num <- 0
    for (st in stages) {
        rows <- s[s$stage == st, , drop = FALSE]
        conds <- rows[rows$kind == "cond", , drop = FALSE]
        if (length(out) > 0)
            out <- c(out, arrow)
        if (nrow(conds) > 0) {
            num <- num + 1
            res <- rows[rows$kind == "result", , drop = FALSE]
            parts <- character()
            for (g in unique(conds$grp)) {
                cg <- conds[conds$grp == g, , drop = FALSE]
                if (nrow(cg) > 1) {
                    inner <- paste(vapply(seq_len(nrow(cg)), function(i) paste0("<div>", chip(cg[i, ]), "</div>"),
                                          character(1)),
                                   collapse = paste0("<div style='margin:1px 0 1px 18px'>",
                                                     pill(.('OR'), "#FFF4D6", "#8a5a00"), "</div>"))
                    anyOk <- any(cg$ok %in% TRUE)
                    part <- paste0("<span style='display:inline-block;vertical-align:middle;padding:4px 6px;",
                                   "border:1px dashed #9fb3c8;border-radius:8px'>", inner,
                                   "<div style='font-size:80%;color:", if (anyOk) green else red, ";text-align:center'>",
                                   icon(anyOk), " ", akmEsc(if (anyOk) .('at least one is met') else .('none is met')),
                                   "</div></span>")
                } else {
                    part <- chip(cg[1, ])
                }
                parts <- c(parts, part)
            }
            body <- if (conds$join[1] == "+") {
                paste(parts, collapse = pill("+", "#E7F6EC", "#1f6b3f"))
            } else {
                paste(paste0("<div>", parts, "</div>"),
                      collapse = paste0("<div style='margin:3px 0 3px 18px'>",
                                        pill(.('AND'), "#E7F6EC", "#1f6b3f"), "</div>"))
            }
            resHtml <- if (nrow(res) > 0) paste0(
                "<div style='margin-top:6px;padding-top:5px;border-top:1px solid #edf2f7'>⇒ ",
                icon(res$ok[1]), " ", akmEsc(res$question[1]), " <b>", akmEsc(res$answer[1]), "</b>",
                note(res$decision[1]), "</div>") else ""
            out <- c(out, paste0("<div style='", boxStyle, "'>", badge(num),
                                 "<b>", akmEsc(conds$box[1]), "</b><div style='margin:4px 0 0 26px'>",
                                 body, "</div>", resHtml, "</div>"))
        } else {
            for (i in seq_len(nrow(rows))) {
                r <- rows[i, ]
                if (r$kind == "info") {
                    out <- c(out, paste0("<div style='border:1px dotted #c9d6e2;border-radius:8px;padding:6px 10px;",
                                         "color:", muted, "'>ℹ&nbsp; ", akmEsc(r$question), " <b>", akmEsc(r$answer),
                                         "</b>", note(r$decision), "</div>"))
                } else {
                    num <- num + 1
                    if (i > 1)
                        out <- c(out, arrow)
                    out <- c(out, paste0("<div style='", boxStyle, "border-left:4px solid ", edge(r$ok), "'>",
                                         badge(num), akmEsc(r$question), " <b>", akmEsc(r$answer), "</b>",
                                         note(r$decision), "</div>"))
                }
            }
        }
    }

    final <- paste0(
        arrow,
        "<div style='padding:10px 14px;border-left:5px solid #29ABE2;background:#EAF7FD;border-radius:6px'>",
        "<div style='font-size:85%;color:#1B1F3B;text-transform:uppercase;letter-spacing:.5px'>",
        akmEsc(.('Recommended test')), "</div>",
        "<div style='font-size:120%;font-weight:bold;color:#1B1F3B;margin:3px 0'>",
        akmEsc(akmTestName(self, dec$code)), "</div>")
    path <- akmMenuPath(self, dec$code)
    if (inherits(self, "testsihirbazClass") && !is.null(dec$panel))
        final <- paste0(final, "<div style='font-size:90%;color:#1B1F3B;margin-bottom:2px'><b>Akamedika:</b> ",
                        akmEsc(dec$panel), "</div>")
    if (nzchar(path))
        final <- paste0(final, "<div style='font-size:90%;color:", muted, "'>jamovi: ", akmEsc(path), "</div>")
    final <- paste0(final, "</div>")

    notes <- if (length(dec$note) > 0)
        paste0("<div style='margin-top:8px;font-size:90%;color:#8a5a00'>⚠ ",
               paste(akmEsc(dec$note), collapse = "<br>⚠ "), "</div>")
    else ""

    paste0("<div style='max-width:760px'>", paste(out, collapse = ""), final, notes,
           "<div style='margin-top:8px;font-size:80%;color:#8A8FA3'>",
           akmEsc(.('Based on the Akamedika flowcharts and the EZStatistics test selector. The final choice also depends on the study design and clinical judgement.')),
           "</div></div>")
}
