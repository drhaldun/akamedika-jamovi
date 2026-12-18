# Builds the example datasets in data/ (registered in jamovi/0000.yaml).
# All values are simulated with a fixed seed: no real patient data.
#   Rscript tools/make_datasets.R      (from the module root)
set.seed(20261218)

# 1. Clinical cohort: Table 1, comparisons, correlation, risk measures, sample size
n <- 160
group <- rep(c("Control", "Treatment"), each = n / 2)
trt <- group == "Treatment"
sex <- sample(c("Female", "Male"), n, TRUE)
age <- round(rnorm(n, 58, 12))
smoking <- sample(c("Current", "Ex", "Never"), n, TRUE, prob = c(.25, .25, .5))
stage <- sample(c("I", "II", "III"), n, TRUE, prob = c(.4, .35, .25))
bmi <- round(rnorm(n, 27, 4), 1)
crp <- round(exp(rnorm(n, log(12), 0.8) - 0.3 * trt), 1)           # right-skewed
sbp0 <- round(rnorm(n, 148, 15))
sbp1 <- round(sbp0 - rnorm(n, ifelse(trt, 12, 4), 8))                # paired measure
lp <- -1.2 + 0.03 * (age - 58) - 0.8 * trt + 0.5 * (stage == "III")
outcome <- ifelse(runif(n) < plogis(lp), "Yes", "No")
los <- pmax(1, round(rexp(n, 1 / ifelse(outcome == "Yes", 9, 5))))  # length of stay, days
age[c(7, 41)] <- NA
crp[c(15, 88, 120)] <- NA
cohort <- data.frame(id = seq_len(n), group, sex, age, smoking, stage, bmi, crp,
                     sbp_baseline = sbp0, sbp_week12 = sbp1, outcome, los_days = los)

# 2. Diagnostic test and agreement: ROC, sensitivity/specificity, kappa, ICC, Bland-Altman
m <- 120
disease <- ifelse(runif(m) < 0.35, "Present", "Absent")
marker <- round(rnorm(m, ifelse(disease == "Present", 62, 45), 11), 1)
test <- ifelse(marker >= 55, "Positive", "Negative")
truth <- rnorm(m, 100, 15)
method_a <- round(truth + rnorm(m, 0, 4), 1)
method_b <- round(truth + 1.5 + rnorm(m, 0, 5), 1)
sev <- cut(truth + rnorm(m, 0, 8), c(-Inf, 90, 110, Inf), c("Mild", "Moderate", "Severe"))
flip <- function(x, p) { i <- runif(length(x)) < p; x[i] <- sample(levels(x), sum(i), TRUE); as.character(x) }
diagnostic <- data.frame(id = seq_len(m), disease, marker, test, method_a, method_b,
                         rater1 = flip(sev, 0.15), rater2 = flip(sev, 0.25))

dir.create("data", showWarnings = FALSE)
write.csv(cohort, "data/akamedika_cohort.csv", row.names = FALSE, na = "")
write.csv(diagnostic, "data/akamedika_diagnostic.csv", row.names = FALSE, na = "")
cat("cohort", dim(cohort), " diagnostic", dim(diagnostic), "\n")
