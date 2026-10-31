
testsihirbazClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "testsihirbazClass",
    inherit = testsihirbazBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = list(
        .run = function() {
            o <- self$options
            if (o$aim == "relate") {
                f <- list(aim = "relate", type1 = o$type1, type2 = o$type2,
                          normal1 = o$normal1, normal2 = o$normal2, ties = o$ties)
            } else {
                f <- list(aim = "compare", level = o$level, design = o$design,
                          k = if (o$groups == "two") 2 else 3, largeN = 30,
                          normal = o$normal, large = o$large, extremes = o$extremes,
                          twoGroupTest = "welch", multiNonpar = o$multiNonpar,
                          lowExpected = o$lowExpected, is2x2 = o$table2x2, binary = o$binary)
            }
            dec <- akmDecide(self, f)
            if (f$aim == "compare" && o$groups == "multi")
                dec$steps$answer[dec$steps$question == .('Number of groups / measurements')] <- .('3 or more')
            self$results$decision$setContent(akmDecisionHtml(self, dec))
            self$results$guide$setContent(private$.guide(dec$code))
        },

        .guide = function(code) {
            post <- switch(code,
                anova_welch = .('If the omnibus test is significant, report the Games-Howell pairwise comparisons.'),
                robust = .('If significant, report pairwise comparisons of trimmed means (Yuen test, walrus module).'),
                kw = .('If significant, report Dunn pairwise comparisons with Bonferroni correction.'),
                rm_anova = .('If significant, compare the measurements pairwise with Bonferroni correction.'),
                friedman = .('If significant, report Dunn (or pairwise Wilcoxon) comparisons with Bonferroni correction.'),
                chisq = , fisher_rxc = .('With 3 or more groups, follow a significant result with pairwise comparisons and Bonferroni correction.'),
                cochran = .('If significant, compare the measurements pairwise with McNemar tests and Bonferroni correction.'),
                NULL)
            desc <- switch(code,
                ttest_student = , ttest_welch = , anova_welch = , ttest_paired = , rm_anova = , pearson =
                    .('Describe the data as mean (SD); plot: mean with error bars (2 SD).'),
                mwu = , wilcoxon = , kw = , robust = , friedman = , spearman = , kendall =
                    .('Describe the data as median (IQR: 25th–75th percentile); plot: box plot.'),
                chisq = , fisher = , fisher_rxc = , mcnemar = , cochran = , phi = , cramer =
                    .('Describe the data as n (%); plot: bar chart.'),
                NULL)
            items <- c(desc, post,
                       .('To have the checks done automatically from your data and the test run, use the Akamedika panel shown above.'))
            paste0("<ul style='line-height:1.5'>", paste0("<li>", akmEsc(items), "</li>", collapse = ""), "</ul>")
        })
)
