
saglamlikClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "saglamlikClass",
    inherit = saglamlikBase,
    public = list(initialize = akmInitialize),
    private = list(

        .run = function() {
            o <- self$options
            k <- if (o$k == "three") 3 else 2
            n <- c(o$n1, o$n2, o$n3)[seq_len(k)]
            sd <- c(o$sd1, o$sd2, o$sd3)[seq_len(k)]
            cfg <- list(
                k = k, shape = o$shape, n = n, sd = sd, diff = o$diff,
                alpha = min(max(o$alpha, 0.001), 0.2),
                speed = switch(o$speed, slow = 1400, fast = 250, 700),
                showPHist = o$showPHist, locale = .('en-US'),
                presets = private$.presets(k),
                shapeNames = list(
                    normal = .('Normal population'), skewMild = .('Mildly right-skewed population'),
                    skewStrong = .('Strongly right-skewed population'), heavy = .('Heavy-tailed population (t, 3 df)'),
                    outliers = .('Normal population with 5% outliers'), uniform = .('Uniform population')),
                help = if (o$showHelp) private$.help() else list(),
                T = private$.texts())
            self$results$sim$setContent(aklSimHtml("akml-robust", c("stats.js", "ui.js", "robust.js"), "robust", cfg))
            if (o$showNotes)
                self$results$notes$setContent(private$.notes())
        },

        # ready-made scenarios, switched inside the simulation
        .presets = function(k) {
            P <- function(id, name, desc, shape, n, sd, diff = 0)
                list(id = id, name = name, desc = desc, shape = shape, n = n, sd = sd, diff = diff)
            if (k == 2) list(
                P("ok", .('Assumptions met'),
                  .('Normal data, equal n and equal variances: all three tests give about 5% false alarms.'),
                  "normal", c(25, 25), c(1, 1)),
                P("smallBig", .('Smaller group has the larger variance'),
                  .('Student t pools the variances: the pooled SD is pulled towards the small variance of the large group, the standard error is underestimated and false alarms increase (liberal). Welch is not affected.'),
                  "normal", c(10, 40), c(2, 1)),
                P("bigBig", .('Larger group has the larger variance'),
                  .('Now the pooled SD is too large: Student t becomes conservative (fewer false alarms, but also less power).'),
                  "normal", c(10, 40), c(1, 2)),
                P("equalN", .('Equal n, unequal variances'),
                  .('With equal n Student t tolerates unequal variances fairly well. The false alarm rate of Mann-Whitney rises somewhat, because it compares whole distributions, not means; the larger the difference in spread, the stronger the effect.'),
                  "normal", c(25, 25), c(1, 3)),
                P("skew", .('Strongly skewed, small n'),
                  .('Very skewed data with 8 cases per group: compare the false alarm rates of the t-tests and the rank test.'),
                  "skewStrong", c(8, 8), c(1, 1)),
                P("outliers", .('Outliers (power)'),
                  .('There is a true difference of 0.6 SD and 5% of the values are outliers: outliers inflate the SD, so the t-tests lose power while the rank test keeps it.'),
                  "outliers", c(20, 20), c(1, 1), 0.6))
            else list(
                P("ok", .('Assumptions met'),
                  .('Normal data, equal n and equal variances: all three tests give about 5% false alarms.'),
                  "normal", c(20, 20, 20), c(1, 1, 1)),
                P("smallBig", .('Smaller groups have the larger variances'),
                  .('Classic ANOVA pools the variances: when the small groups vary most, false alarms increase (liberal). Welch ANOVA is not affected.'),
                  "normal", c(8, 16, 32), c(2, 1.5, 1)),
                P("bigBig", .('Larger groups have the larger variances'),
                  .('Now the pooled variance is too large: classic ANOVA becomes conservative.'),
                  "normal", c(8, 16, 32), c(1, 1.5, 2)),
                P("equalN", .('Equal n, unequal variances'),
                  .('With equal n and clearly different spreads, classic ANOVA and Kruskal-Wallis both give somewhat more false alarms than α; only Welch ANOVA keeps α.'),
                  "normal", c(20, 20, 20), c(1, 2, 3)),
                P("skew", .('Strongly skewed, small n'),
                  .('Very skewed data with 8 cases per group: compare the false alarm rates of the ANOVAs and Kruskal-Wallis.'),
                  "skewStrong", c(8, 8, 8), c(1, 1, 1)),
                P("outliers", .('Outliers (power)'),
                  .('The means differ (0.8 SD between the first and the last group) and 5% of the values are outliers: the ANOVAs lose power, Kruskal-Wallis keeps it.'),
                  "outliers", c(20, 20, 20), c(1, 1, 1), 0.8))
        },

        # plain-language explanation of each panel (option "Panel explanations")
        .help = function() {
            list(
                pop = .('The values of the groups come from these populations; each curve is one group. The wider a curve, the more the values in that group vary. When the mean difference is 0 the groups do not really differ, so every “significant” result is a false alarm. Change the shape, the group sizes and the spreads in the options panel or with the scenario buttons.'),
                last = .('One experiment is like one real study: a sample is drawn from each group (each dot is one person; black lines: mean ± SD) and the same data are analysed with three different tests. The table shows the p value and the decision of each test. A single experiment can be lucky or unlucky; what matters is how the tests behave over thousands of experiments (panel 3).'),
                rate = .("How often each test says “significant” over all experiments. When there is no true difference this is the false alarm rate, and it should be close to α (usually 5%); the green band is the acceptable range (Bradley's criterion). A bar above the band means too many false alarms, a bar below it a test that is more cautious than needed. The whiskers show the uncertainty of the simulation itself. Bar colours: green inside the band, red outside, orange not yet clear, grey not enough experiments yet. When there is a true difference the same panel shows power: the share of experiments in which the test found the difference (higher is better)."),
                pHist = .('The p values of all experiments. When there is no true difference every p value between 0 and 1 is equally likely, so the bars should reach about the dashed line. The first (orange) bar collects the p values below 0.05: if it towers above the others, the test gives too many false alarms. When there is a true difference, small p values pile up in the first bar.'))
        },

        .texts = function() {
            list(
                one = .('One experiment'), auto = .('Auto'), stop = .('Stop'), reset = .('Reset'),
                helpSummary = .('What does this panel show?'),
                scenarios = .('Scenarios:'),
                student = "Student t", welch = "Welch t", mwu = "Mann-Whitney U",
                anova = .('Classic ANOVA'), welchAnova = .('Welch ANOVA'), kruskal = "Kruskal-Wallis",
                popTitleH0 = .('1. Populations: the means are equal (H0 is true)'),
                popTitleH1 = .('1. Populations: the means differ by {d} (H0 is false)'),
                groupLegend = .('group {g}: n = {n}, σ = {sd}, mean = {m}'),
                lastTitle = .('2. Latest experiment: one sample from each group and the p value of each test'),
                test = .('Test'), decision = .('Decision'),
                falseAlarm = .('significant: false alarm ✗'), correctNs = .('not significant ✓'),
                hit = .('significant: difference detected ✓'), miss = .('not significant: difference missed ✗'),
                hitMedian = .('significant: the medians differ ✓'), missMedian = .('not significant: median difference missed'),
                medDiffPop = .('The means are equal but the medians are not ({md}): in a skewed population a larger SD also moves the median. The rank test compares distributions, so its significant results here are real differences, not false alarms.'),
                rankMedian = .("{test}: {pct}%: the medians differ in this scenario, so these are real differences, not false alarms; Bradley's criterion does not apply."),
                meanSd = .('Black lines: mean ± SD of each sample.'),
                rateTitleH0 = .('3. False alarm rate (type I error): share of experiments with p < {alpha} although H0 is true'),
                rateTitleH1 = .('3. Power: share of experiments with p < {alpha}, detecting the true difference'),
                rateStatsH0 = .("{k} experiments. Green band: Bradley's robustness criterion ({lo}%–{hi}%); whiskers: 95% CI of the simulated rate."),
                rateStatsH1 = .('{k} experiments. Whiskers: 95% CI of the simulated power.'),
                rateEmpty = .('No experiments yet.'),
                pTitle = .('4. Distribution of the p values (orange: the first bin, p < 0.05)'),
                pStats = .('When H0 is true every p value is equally likely, so the bars should follow the dashed line; a tall first bar means too many false alarms.'),
                start = .('Press “One experiment”: a sample is drawn from each group and analysed with three tests. Then add 1000 experiments and compare how often each test is significant. Try the ready-made scenarios as well.'),
                oneExp = .('One experiment: compare the p values of the three tests in panel 2.'),
                needMore = .('Add at least {n} experiments to evaluate the tests (the smaller α, the more experiments are needed).'),
                sumH0 = .('{k} experiments with equal means (H0 true); expected share of significant results: {alpha}%.'),
                liberal = .('{test}: {pct}%: liberal, too many false alarms.'),
                conservative = .('{test}: {pct}%: conservative, fewer false alarms than α at the cost of power.'),
                ok = .("{test}: {pct}%: within Bradley's criterion, the test keeps its α."),
                borderline = .("{test}: {pct}%: just outside Bradley's band, but the 95% CI of the simulated rate ({lo}%–{hi}%) still reaches it: add more experiments before judging."),
                sumH1 = .('{k} experiments with a true difference: power of each test (higher is better):'),
                powerLine = .('{test}: power {pct}%'),
                powerNote = .('Compare power only between tests that keep their false alarm rate: run the same scenario with a mean difference of 0 first.'),
                pct = .('{v}%'))
        },

        .notes = function() {
            aklNotesHtml(list(
                list("h", .('What is robustness?')),
                list("p", .("A test is robust when its false alarm rate stays close to α although an assumption such as normality or equal variances is violated. Bradley's criterion accepts rates between 0.5α and 1.5α (2.5%–7.5% for α = 5%).")),
                list("h", .('Student t and unequal variances')),
                list("p", .('Student t pools the two variances. When the smaller group has the larger variance, the pooled SD is pulled towards the small variance of the large group, the standard error is underestimated and false alarms increase (liberal). In the opposite case the test becomes conservative. With equal n the effect is small.')),
                list("h", .("Welch's test")),
                list("p", .("Welch's t-test (and Welch's ANOVA) estimates the variance of each group separately and corrects the degrees of freedom. It keeps α when the variances differ and loses almost nothing when they are equal, which is why it is the default in the Akamedika decision rules.")),
                list("h", .('Mann-Whitney and Kruskal-Wallis')),
                list("p", .('Rank tests do not need normality, but they compare whole distributions, not means: with equal medians and different spreads they also give false alarms. They are not a remedy for unequal variances.')),
                list("p", .("In skewed populations equal means with different SDs mean different medians. A significant rank test is then a correct decision about the distributions (the medians), not a false alarm, so the simulation does not judge it by Bradley's criterion.")),
                list("h", .('Non-normal data and outliers')),
                list("p", .('With moderate n the t-test keeps α even for skewed data (central limit theorem); with very skewed data and small n it can become conservative. Outliers inflate the SD, so the t-test loses power, while rank tests and robust tests on trimmed means keep it.')),
                list("h", .('In practice (Akamedika decision rules)')),
                list("p", .('Two groups: Welch t when the data are normal or n ≥ 30 per group and there are no extreme values; Mann-Whitney when n is small and the data are not normal; a robust test on trimmed means when there are extreme values. Three or more groups: Welch ANOVA with Games-Howell, Kruskal-Wallis with Dunn, or robust ANOVA.')),
                list("h", .('Exercises')),
                list("l", c(
                    .('Run 1000 experiments in the scenario “Smaller group has the larger variance”. Which test leaves the green band?'),
                    .('Swap the variances (“Larger group has the larger variance”). What happens to the false alarm rate of Student t, and why?'),
                    .('With equal n and unequal variances, compare Student t with Mann-Whitney.'),
                    .('Choose the outlier scenario: which test has the highest power? Then set up the same situation in the left panel without a difference (population with 5% outliers, n = 20 and SD = 1 in both groups, mean difference 0) and run 1000 experiments: do all tests keep α?'),
                    .('Strongly skewed population with n = 50 per group: does the t-test keep α?'),
                    .('Repeat the scenarios with three groups (ANOVA).')))))
        })
)
