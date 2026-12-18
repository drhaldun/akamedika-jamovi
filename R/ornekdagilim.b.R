
ornekdagilimClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "ornekdagilimClass",
    inherit = ornekdagilimBase,
    public = list(initialize = akmInitialize),
    private = list(

        .run = function() {
            o <- self$options
            binary <- o$shape == "binary"
            stat <- if (binary) "prop" else o$stat
            level <- min(max(o$ciLevel, 50), 99.9) / 100
            z <- stats::qnorm(1 - (1 - level) / 2)
            n <- o$n
            nChoices <- sort(unique(c(2, 5, 10, 25, 50, 100, n)))
            maxN <- max(nChoices)
            digits <- if (binary) 3 else max(1, 1 - floor(log10(o$sigma)))
            medR <- stats::setNames(lapply(nChoices, aklMedianR, level = level), as.character(nChoices))
            # exact coverage of the median interval at each n (binomial; it cannot hit the level)
            medCov <- stats::setNames(lapply(nChoices, aklMedianCov, level = level), as.character(nChoices))

            cfg <- list(
                shape = o$shape, mu = o$mu, sigma = o$sigma, p = o$p, n = n, stat = stat,
                level = level, z = z, tq = c(NA, stats::qt(1 - (1 - level) / 2, seq_len(maxN - 1))),
                medR = medR, medCov = medCov, ciMethod = o$ciMethod, propCI = o$propCI,
                speed = switch(o$speed, slow = 1600, fast = 300, 800),
                showTheory = o$showTheory, showCI = o$showCI, showSEN = o$showSEN, zoom = o$zoom,
                digits = digits, nChoices = nChoices, locale = .('en-US'),
                help = if (o$showHelp) private$.help(stat, o, level, z) else list(),
                T = private$.texts(stat, o))
            json <- jsonlite::toJSON(cfg, auto_unbox = TRUE, digits = NA, na = "null")
            json <- gsub("</", "<\\/", json, fixed = TRUE)
            self$results$sim$setContent(paste0(
                "<div id='akml-sampling'></div><script>", aklScript("sampling.js"),
                "\nAkmLearn.sampling(document.getElementById('akml-sampling'), ", json, ");</script>"))

            if (o$showTable)
                private$.fillValues(stat, level, z)
            if (o$showNotes)
                self$results$notes$setContent(private$.notes(stat, level, z))
        },

        # plain-language explanation of each panel (option "Panel explanations")
        .help = function(stat, o, level, z) {
            pop <- if (stat == "prop")
                .("The population is the whole group we want to learn about. Here each person either has a feature (1) or not (0), for example being a smoker; the two bars show the true shares. In real research we never see the population; here it is shown so that every result can be checked against the truth. The orange ticks at the bottom mark the people drawn into the latest sample.")
            else
                .("The population is the whole group we want to learn about, for example the cholesterol levels of all adults. In real research we never see it; here it is shown so that every result can be checked against the truth. The black line is the true mean (μ) and the red bar shows how widely the individual values spread (± σ). The orange ticks at the bottom mark the values drawn into the latest sample.")
            if (o$shape %in% c("right", "left"))
                pop <- paste(pop, .('The purple dashed line is the true median.'))
            sampleStat <- switch(stat,
                mean = .('The black line is the mean of this sample, the orange dashed line the true mean.'),
                median = .('The black line is the median of this sample, the orange dashed line the true median.'),
                prop = .('The dots at 1 are people with the feature; the black line is the proportion in this sample, the orange dashed line the true proportion.'))
            distStat <- switch(stat,
                mean = .("Each sample's mean is added here as one small block."),
                median = .("Each sample's median is added here as one small block."),
                prop = .("Each sample's proportion is added here as one small block."))
            list(
                pop = pop,
                sample = paste(.('One study: n people are drawn at random from the population; each dot is one person.'), sampleStat,
                    .('The thick horizontal line is the confidence interval of this sample: green if it contains the true value, red if it misses it. The blue box below writes out the calculation step by step.')),
                dist = paste(distStat, jmvcore::format(
                    .('After many samples you see how these values scatter around the true value (orange dashed line): this is the sampling distribution. Its width is the standard error (SE): how far the result of a single study typically lies from the truth. The black curve, if shown, is what the formula predicts; if the bars follow it, the formula works. Most values fall between the grey dashed lines (true value ± {z} × SE).'),
                    z = akmlF(z, 2))),
                ci = jmvcore::format(
                    .('Each line is the confidence interval of one sample, as if many researchers had each done the same study. Green intervals contain the true value (orange dashed line), red ones miss it. A {level}% confidence interval means that in the long run about {level}% of such intervals contain the true value. In a single study you cannot know whether your interval is a green or a red one.'),
                    level = format(round(100 * level, 1))),
                sen = .('How does the sample size change the precision? The curve shows the standard error the formula predicts for each n; the points are the standard errors observed in the simulation at the sizes you tried (orange: the current n). Larger samples give a smaller standard error, but slowly: halving the error takes four times as many people. A study of 100 people has half the error of a study of 25, not a quarter.'))
        },

        # texts of the simulation (translated here, filled in by the script)
        .texts = function(stat, o) {
            shapeName <- switch(o$shape, normal = .('Normal'), right = .('Right-skewed'), left = .('Left-skewed'),
                                uniform = .('Uniform'), bimodal = .('Bimodal'), binary = .('Binary'))
            vn <- if (nzchar(o$varName)) paste0(" (", o$varName, ")") else ""
            list(
                one = .('Draw one sample'), auto = .('Auto'), stop = .('Stop'), reset = .('Reset'),
                helpSummary = .('What does this panel show?'),
                zoom = .('Zoom in'),
                start = .('Press “Draw one sample”: n values are drawn from the population, their statistic is computed and added to the sampling distribution below. Then add 100 or 1000 samples at once.'),
                popTitle = paste0(.('1. Population: the samples are drawn from here'), vn),
                sampleTitle = .('2. Latest sample (n = {n}): its statistic and its confidence interval'),
                distTitle = switch(stat,
                    mean = .('3. Sampling distribution of the mean: one observation per sample'),
                    median = .('3. Sampling distribution of the median: one observation per sample'),
                    prop = .('3. Sampling distribution of the proportion: one observation per sample')),
                ciTitle = .('4. {level}% confidence intervals of the last {k} samples (green: contains the true value, red: misses it)'),
                senTitle = .('5. Standard error and sample size'),
                medShort = .('median'),
                shapeName = shapeName,
                popStats = .('{shape} population: μ = {mu}, σ = {sigma}, median = {median}. The red bar shows μ ± σ, the spread of the individual values.'),
                popStatsProp = .('Binary population: p = {p} (proportion of 1s), σ = √(p(1−p)) = {sd}.'),
                ciShort = .('{level}% CI'),
                band = .('true value ± {z} SE'),
                distEmpty = .('No samples yet.'),
                distStats = switch(stat,
                    mean = .('Samples: {k} · mean of the sample means: {mean} · SD of the sample means (observed SE): {sd} · theoretical SE = {formula} = {se}'),
                    median = .('Samples: {k} · mean of the sample medians: {mean} · SD of the sample medians (observed SE): {sd} · theoretical SE ≈ {formula} = {se}'),
                    prop = .('Samples: {k} · mean of the sample proportions: {mean} · SD of the sample proportions (observed SE): {sd} · theoretical SE = {formula} = {se}')),
                seFormula = switch(stat, mean = "σ/√n", median = "1 / (2·f(M)·√n)", prop = "√(p(1−p)/n)"),
                bandStats = .('{pct}% of the sample statistics lie within the true value ± {z} × SE (expected: {level}%).'),
                ciEmpty = .('No intervals yet.'),
                ciStats = .('Intervals containing the true value: {c} of {k} ({pct}%); expected {level}%. Mean width of the intervals shown: {w}.'),
                seAxis = .('SE'),
                senStats = .('Curve: theoretical SE = {formula}. Points: observed SE (SD of the statistic) at each n you tried; orange = current n. Quadrupling n halves the SE.'),
                sayMeanT = .('This sample: x̄ = {m}, s = {s}. SE = s/√n = {s}/{sqrtn} = {se}. {level}% CI = x̄ ± t({df}) × SE = {m} ± {crit} × {se} = {lo} to {hi}. True mean μ = {mu}:'),
                sayMeanZ = .('This sample: x̄ = {m}. With σ known, SE = σ/√n = {sigma}/{sqrtn} = {se}. {level}% CI = x̄ ± z × SE = {m} ± {crit} × {se} = {lo} to {hi}. True mean μ = {mu}:'),
                sayMedian = .('This sample: median = {md}. {level}% CI (order statistics, binomial): x({k}) to x({k2}) = {lo} to {hi}. Population median = {mu}:'),
                sayPropWald = .('This sample: p̂ = {count}/{n} = {ph}. SE = √(p̂(1−p̂)/n) = {se}. {level}% CI (Wald) = p̂ ± {crit} × SE = {lo} to {hi}. True p = {p}:'),
                sayPropWilson = .('This sample: p̂ = {count}/{n} = {ph}. {level}% CI (Wilson score) = {lo} to {hi}. True p = {p}:'),
                covYes = .('inside the interval ✓'),
                covNo = .('outside the interval ✗ (expected in about {miss}% of samples)'),
                waldZero = .('With p̂ = 0 (or 1) the Wald SE is 0 and the interval shrinks to a single point, so it cannot contain p. This is why the Wald interval fails with small samples and rare events; compare with the Wilson interval.'),
                medSmall = .('With n = {n} no order-statistic interval reaches {level}%: the range (smallest to largest value) is used, which contains the median in {cov}% of samples.'),
                medExact = .('An order-statistic interval cannot have exactly {level}% coverage: at n = {n}, x({k}) to x({k2}) contains the median in {cov}% of samples, so this is the share to expect.'),
                bandApprox = .('With n < 10 the SE of the median above is a large-n approximation, so the share inside the band can differ from {level}%.'))
        },

        .fillValues = function(stat, level, z) {
            o <- self$options
            tb <- self$results$values
            n <- o$n
            lv <- round(100 * level, 1)
            SE <- .('SE')
            zLab <- jmvcore::format(.('z ({level}%)'), level = lv)
            clipped <- FALSE
            if (stat == "prop") {
                se <- sqrt(o$p * (1 - o$p) / n)
                # a proportion lies in [0, 1]: the normal range is cut at the limits
                lo <- o$p - z * se
                hi <- o$p + z * se
                clipped <- lo < 0 || hi > 1
                rows <- list(
                    list(.('Population proportion'), "p", akmlF(o$p, 3)),
                    list(.('Population SD'), "σ = √(p(1−p))", akmlF(sqrt(o$p * (1 - o$p)), 3)),
                    list(.('Sample size'), "n", as.character(n)),
                    list(.('Standard error'), paste0(SE, " = √(p(1−p)/n)"), akmlF(se, 4)),
                    list(.('Critical value'), zLab, akmlF(z, 3)),
                    list(.('Margin of error'), paste0("z × ", SE), akmlF(z * se, 4)),
                    list(.('Expected sample proportions'), paste0("p ± z × ", SE),
                         paste0(akmlF(max(0, lo), 3), " – ", akmlF(min(1, hi), 3))),
                    list(.('Sample size that halves the SE'), "4 × n", as.character(4 * n)))
            } else {
                d <- max(1, 1 - floor(log10(o$sigma))) + 1
                se <- o$sigma / sqrt(n)
                crit <- if (stat == "mean" && o$ciMethod == "t") stats::qt(1 - (1 - level) / 2, n - 1) else z
                useT <- stat == "mean" && o$ciMethod == "t"
                critLab <- if (useT) jmvcore::format(.('t({df}; {level}%)'), df = n - 1, level = lv) else zLab
                rows <- list(
                    list(.('Population mean'), "μ", akmlF(o$mu, d - 1)),
                    list(.('Population SD'), "σ", akmlF(o$sigma, d - 1)),
                    list(.('Sample size'), "n", as.character(n)),
                    list(.('Standard error of the mean'), paste0(SE, " = σ/√n"), akmlF(se, d)),
                    list(.('Critical value'), critLab, akmlF(crit, 3)),
                    list(.('Margin of error'), paste0(if (useT) "t" else "z", " × ", SE), akmlF(crit * se, d)),
                    list(.('Expected sample means'), paste0("μ ± z × ", SE),
                         paste0(akmlF(o$mu - z * se, d), " – ", akmlF(o$mu + z * se, d))),
                    list(.('Sample size that halves the SE'), "4 × n", as.character(4 * n)))
                if (stat == "median") {
                    # the median SE depends on the density at the median, f(M), so on the shape
                    pm <- aklPopMedian(o$shape, o$mu, o$sigma)
                    rows <- c(rows, list(
                        list(.('Population median'), "M", akmlF(pm$median, d - 1)),
                        list(.('Standard error of the median'), "≈ 1 / (2·f(M)·√n)",
                             akmlF(1 / (2 * pm$f * sqrt(n)), d))))
                }
            }
            for (i in seq_along(rows))
                tb$addRow(rowKey = i, values = list(item = rows[[i]][[1]], formula = rows[[i]][[2]], value = rows[[i]][[3]]))
            if (clipped)
                tb$setNote("clip", .('A proportion cannot be below 0 or above 1: where p ± z × SE crosses a limit the range is cut there. With so few expected events the normal approximation is poor.'))
            if (stat == "median")
                tb$setNote("med", .('The SE of the median is a large-n approximation; with small n compare it with the observed SE in panel 3.'))
            if (o$shape %in% c("right", "left", "bimodal", "uniform") && stat != "prop")
                tb$setNote("clt", .('For a non-normal population the sampling distribution approaches the normal distribution as n grows (central limit theorem); with small n compare the histogram with the curve.'))
        },

        .notes = function(stat, level, z) {
            o <- self$options
            lv <- round(100 * level, 1)
            n <- o$n
            # binary population: σ = √(p(1−p)), not the (hidden) σ option
            prop <- stat == "prop"
            sigma <- if (prop) sqrt(o$p * (1 - o$p)) else o$sigma
            d <- if (prop) 3 else max(1, 1 - floor(log10(o$sigma)))
            se <- sigma / sqrt(n)
            H <- function(x) paste0("<h4 style='margin:12px 0 4px;color:#1B1F3B'>", aklEsc(x), "</h4>")
            P <- function(x) paste0("<p style='margin:0 0 6px'>", aklEsc(x), "</p>")
            L <- function(x) paste0("<ol style='margin:0 0 6px 18px;padding:0'>",
                                    paste0("<li style='margin-bottom:3px'>", aklEsc(x), "</li>", collapse = ""), "</ol>")
            parts <- c(
                H(.('Standard deviation or standard error?')),
                P(jmvcore::format(.('The standard deviation (σ, or s in a sample) describes how much individual values vary. The standard error describes how much a statistic, such as the mean, varies from sample to sample: SE = σ/√n. Here SE = {sigma}/√{n} = {se}.'),
                                  sigma = akmlF(sigma, d), n = n, se = akmlF(se, d + 1))),
                P(.('Report the SD to describe the data (mean ± SD) and the SE, or better the confidence interval, to show how precisely the mean is estimated.')),
                H(.('The √n rule')),
                P(jmvcore::format(.('The SE shrinks with the square root of n: to halve it the sample must be four times larger (n = {n4} gives SE = {se2}).'),
                                  n4 = 4 * n, se2 = akmlF(se / 2, d + 1))),
                H(.('Central limit theorem')),
                P(.('Even when the population is skewed, the distribution of the sample means approaches a normal distribution as n grows. This is why the mean ± 1.96 SE rule works for large samples.')),
                H(jmvcore::format(.('What does a {level}% confidence interval mean?'), level = lv)),
                P(jmvcore::format(.('The method produces intervals that contain the true value in {level}% of samples: in the long run about {miss} of every 100 intervals miss it (red lines). A single interval either contains the true value or not, and we never know which.'),
                                  level = lv, miss = round(100 - lv, 1))),
                P(.('Wrong: “the true mean lies in this interval with 95% probability.” Right: “intervals constructed in this way contain the true mean in 95% of samples.”')),
                H(.('t or z?')),
                P(jmvcore::format(.('σ is almost never known, so the SE is estimated with s/√n and the critical value comes from the t distribution with n − 1 degrees of freedom. For small samples t is larger than z (t(4) = {t4}, z = {z}), giving wider intervals.'),
                                  t4 = akmlF(stats::qt(1 - (1 - level) / 2, 4), 2), z = akmlF(z, 2))),
                H(.('Proportions')),
                P(jmvcore::format(.('For a proportion SE = √(p(1−p)/n). The Wald interval p̂ ± {z} × SE contains the true p less often than promised when n is small or p is close to 0 or 1. The Wilson interval stays much closer to the promised level and fluctuates around it; with a very small n or p close to 0 or 1 it can also fall to about 90%.'),
                                  z = akmlF(z, 2))),
                H(.('Exercises')),
                L(c(.('Draw 1000 samples with n = 5 and with n = 20. How does the SD of the means change? Compare it with σ/√n in panel 3.'),
                    .('Choose the right-skewed population and look at the shape of the sampling distribution for n = 2, 10 and 50.'),
                    .('Set the confidence level to 90% and to 99%: compare the width of the intervals and the share of red intervals.'),
                    .('Choose the median as the statistic in a normal population: is its SE larger or smaller than that of the mean?'),
                    .('Binary population with p = 0.05 and n = 10: what percentage of the Wald intervals contain p? Repeat with the Wilson interval.'),
                    .('With n = 5, compare the coverage of the t interval (σ unknown) with that of the z interval (σ known). Why does the t interval need a larger critical value?'))))
            paste0("<div style='line-height:1.55;max-width:760px'>", paste(parts, collapse = ""), "</div>")
        })
)

