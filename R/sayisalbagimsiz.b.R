
sayisalbagimsizClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "sayisalbagimsizClass",
    inherit = sayisalbagimsizBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = c(akmSecimPrivate(), list(.aim = "compare", .design = "independent", .outcome = "numeric")))
