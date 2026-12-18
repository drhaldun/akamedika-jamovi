
# Akamedika Learn: paired versus independent groups. The same people are measured
# before and after; every simulated experiment is analysed with the paired t-test
# and with an independent-samples t-test (inst/learn/paired.js).
learneslestirmeClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "learneslestirmeClass",
    inherit = learneslestirmeBase,
    public = list(initialize = akmInitialize),
    private = list(

        .run = function() {
            o <- self$options
            sigma <- max(o$sigma, 1e-6)
            cfg <- list(
                mu = o$mu, sigma = sigma, delta = o$delta,
                rho = min(max(o$rho, -0.95), 0.95),
                n = max(3L, as.integer(o$n)),
                alpha = min(max(o$alpha, 0.001), 0.2),
                indepTest = o$indepTest,
                speed = switch(o$speed, slow = 1400, fast = 250, 700),
                showCI = o$showCI, showRho = o$showRho,
                digits = max(0, 1 - floor(log10(sigma))),
                varName = if (nzchar(o$varName)) paste0(" · ", o$varName) else "",
                locale = .('en-US'),
                presets = private$.presets(),
                help = if (o$showHelp) private$.help() else list(),
                T = private$.texts())
            self$results$sim$setContent(aklSimHtml("akml-paired", c("stats.js", "ui.js", "paired.js"), "paired", cfg))
            if (o$showNotes)
                self$results$notes$setContent(private$.notes())
        },

        # scenario buttons; NA keeps the value of the options panel
        .presets = function() {
            P <- function(id, name, desc, rho = NA, delta = NA) list(id = id, name = name, desc = desc, rho = rho, delta = delta)
            list(
                P("settings", .('Settings'), .('The correlation and the change set in the options panel.')),
                P("strong", .('Strong correlation (ρ 0.8)'),
                  .('The people are very consistent: whoever is high before is high after. The paired standard error is less than half of the independent one.'),
                  rho = 0.8),
                P("none", .('No correlation (ρ 0)'),
                  .('Before and after are unrelated: pairing gains nothing and the two tests have about the same power.'),
                  rho = 0),
                P("negative", .('Negative correlation (ρ −0.5)'),
                  .('A rare situation: whoever is high before is low after. The differences vary more, and this time the paired test is the weaker one.'),
                  rho = -0.5),
                P("nodiff", .('No difference (δ 0)'),
                  .('The treatment has no effect: every significant result is a false alarm. Look at the false alarm rate of the independent test.'),
                  delta = 0))
        },

        # plain-language explanation of each panel (option "Panel explanations")
        .help = function() {
            list(
                pop = .("The same people are measured twice, for example before and after a treatment. Left: the values before (dark) and after (purple); the two curves overlap a lot, because people differ from each other much more than the treatment changes them. Right: the distribution of each person's change (blue). It is much narrower than the grey dashed curve, which shows the difference between two unrelated people. The stronger the correlation ρ between the two measurements, the narrower the blue curve. The orange dashed line is the true change, the grey line is 0."),
                last = .("One experiment, like one real study. Left: each line is one person, from the value before to the value after; most lines go the same way although the people start at very different levels. Right: the same data analysed in two ways. The paired test uses each person's own difference (blue dots); the independent test compares only the two group means, as if they came from different people. Both find the same mean difference, but the paired interval (blue) is narrower than the independent one (grey). An interval that does not cross 0 means a significant result."),
                ci = .('Each pair of lines comes from one experiment, the newest on top: blue is the paired interval, grey the independent interval from the same data. Faded intervals cross 0 (not significant). The paired intervals are clearly shorter: with the same people and the same data, pairing gives a more precise estimate. The orange dashed line is the true change.'),
                rate = .("How often each test says “significant” over all experiments. With a true change this is the power: the share of experiments in which the test found the change (higher is better). With no true change (scenario “No difference”) the same panel shows the false alarm rate, which should be close to α; the green band is the acceptable range (Bradley's criterion): green inside the band, red outside, orange not yet clear, faded not enough experiments yet. The whiskers show the uncertainty of the simulation itself."),
                rho = .('Why does pairing help? The curve shows how large the paired standard error is compared with the independent one, for every correlation between the two measurements. At ρ = 0 they are equal and pairing gains nothing. The higher the correlation, the smaller the paired error; with a negative correlation (rare) it is even larger. The dots are the ratios observed in the simulation, the orange circle is the current ρ.'))
        },

        # texts of the simulation (translated here, filled in by the script)
        .texts = function() {
            list(
                one = .('One experiment'), auto = .('Auto'), stop = .('Stop'), reset = .('Reset'),
                helpSummary = .('What does this panel show?'),
                scenarios = .('Scenarios:'),
                pairedT = .('Paired t'), welchT = .('Independent (Welch) t'), studentT = .('Independent (Student) t'),
                popTitle = .('1. Population: the same people are measured twice (ρ = {rho})'),
                before = .('before'), after = .('after'),
                diffAxis = .('difference (after − before)'), diffIndep = .('if measured in different people'),
                popStats = .('Before: μ = {mu}, σ = {s} · after: μ = {mu2}, σ = {s} · correlation ρ = {rho} · SD of the differences σ√(2(1 − ρ)) = {sd}'),
                lastTitle = .('2. Latest experiment: each line is one person (n = {n})'),
                rowPaired = .("paired: each dot is one person's difference"),
                rowIndep = .('independent: only the two group means are compared'),
                test = .('Test'), diff = .('Difference'), se = .('SE'), ci = .('{level}% CI'), decision = .('Decision'),
                falseAlarm = .('significant: false alarm ✗'), correctNs = .('not significant ✓'),
                hit = .('significant: difference detected ✓'), miss = .('not significant: difference missed ✗'),
                start = .('Press “One experiment”: n people are measured before and after, and the same data are analysed with both tests. Then add 1000 experiments and compare how often each test finds the change. Try the scenarios as well.'),
                oneExp = .('Same data, same mean difference ({d}). The standard error of the paired test is {sp}, that of the independent test {si}: pairing removes the differences between people from the calculation.'),
                needMore = .('Add at least {n} experiments to evaluate the tests (the smaller α, the more experiments are needed).'),
                ciTitle = .('3. {level}% confidence intervals of the last {k} experiments: two intervals from the same data'),
                ciStats = .('Mean width: paired {wp}, independent {wi}. Intervals excluding 0 (significant): paired {sp} of {k}, independent {si} of {k}.'),
                ciEmpty = .('No intervals yet.'),
                rateTitleH0 = .('4. False alarm rate (type I error): share of experiments with p < {alpha} although there is no true change'),
                rateTitleH1 = .('4. Power: share of experiments with p < {alpha}, detecting the true change'),
                rateStatsH0 = .("{k} experiments. Green band: Bradley's robustness criterion ({lo}%–{hi}%); whiskers: 95% CI of the simulated rate."),
                rateStatsH1 = .('{k} experiments. Whiskers: 95% CI of the simulated power.'),
                rateEmpty = .('No experiments yet.'),
                sumH0 = .('{k} experiments with equal means (H0 true); expected share of significant results: {alpha}%.'),
                liberal = .('{test}: {pct}%: liberal, too many false alarms.'),
                conservative = .('{test}: {pct}%: conservative, fewer false alarms than α at the cost of power.'),
                ok = .("{test}: {pct}%: within Bradley's criterion, the test keeps its α."),
                borderline = .("{test}: {pct}%: just outside Bradley's band, but the 95% CI of the simulated rate ({lo}%–{hi}%) still reaches it: add more experiments before judging."),
                indepCons = .('The independent test is too cautious with these data: it overestimates the standard error, so its false alarm rate stays below α. This is also why it loses power when there is a true change.'),
                sumH1 = .('{k} experiments with a true change of {d}: power of each test (higher is better):'),
                powerLine = .('{test}: power {pct}%'),
                seLine = .('Mean standard error: paired {sp}, independent {si} (ratio {r}; expected √(1 − ρ) = {re}).'),
                noGain = .('The correlation is close to zero or negative: pairing gains nothing here (with a negative correlation the paired standard error is even larger).'),
                rhoTitle = .('5. Correlation and standard error'),
                rhoAxisY = .('paired SE / independent SE'),
                indepLine = .('independent test'),
                rhoSmaller = .('ρ = {rho}: the paired standard error is {r} times the independent one, {pct}% smaller.'),
                rhoLarger = .('ρ = {rho}: the paired standard error is {r} times the independent one, {pct}% larger.'),
                rhoStats = .('Curve: √(1 − ρ), the paired standard error as a share of the independent one (equal SDs). Dots: the ratio observed in the simulation at the correlations you tried; orange: the current ρ.'),
                pct = .('{v}%'))
        },

        .notes = function() {
            aklNotesHtml(list(
                list("h", .('What is a paired design?')),
                list("p", .("The same people are measured twice (before and after a treatment, two eyes, two methods), or each person is compared with a matched partner. Each person's own difference is analysed, so the lasting differences between people (age, build, starting level) drop out of the comparison.")),
                list("h", .('Why is the standard error smaller?')),
                list("p", .('The variance of a difference is Var(after − before) = σ²(before) + σ²(after) − 2ρ·σ(before)·σ(after). Independent groups have no covariance term. With equal SDs the paired standard error is √(1 − ρ) times the independent one: 29% smaller at ρ = 0.5, 45% at ρ = 0.7, 55% at ρ = 0.8.')),
                list("h", .('What does the wrong test do?')),
                list("p", .('Analysing paired data with an independent t-test gives the right mean difference but a standard error that is too large: the interval is too wide, a true change can be missed, and with no change the test gives fewer false alarms than α. Pairing is not a choice made at the analysis: it follows from how the data were collected.')),
                list("h", .('When the correlation is low')),
                list("p", .('With ρ close to 0 pairing gains nothing; the paired test even loses a little power, because it has n − 1 degrees of freedom instead of 2n − 2. A negative correlation (rare) makes the paired standard error larger.')),
                list("h", .('In practice (Akamedika decision rules)')),
                list("p", .('Two measurements of the same people: the paired t-test when the differences are normal or n ≥ 30 and there are no extreme values, otherwise the Wilcoxon signed-rank test. Two independent groups: the Welch t-test.')),
                list("h", .('Exercises')),
                list("l", c(
                    .('Add 1000 experiments with the default settings. How much more often does the paired test find the change?'),
                    .('Choose “No correlation”. Why do the two tests now have almost the same power?'),
                    .('Choose “Negative correlation”. Which test is stronger now, and why?'),
                    .('Choose “No difference” and add 1000 experiments. Do both tests keep α? What does the false alarm rate of the independent test tell you?'),
                    .('Note the power of the paired test with n = 12. Then increase n in the options panel until the independent test reaches the same power: that many people would each group of an independent design need.')))))
        })
)
