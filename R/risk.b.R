
riskClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "riskClass",
    inherit = riskBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = c(akmRiskPrivate(), list(.mode = "data")))
