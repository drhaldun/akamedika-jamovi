
riskhesapClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "riskhesapClass",
    inherit = riskhesapBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = c(akmRiskPrivate(), list(.mode = "counts")))
