
kategorikbagimsizClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "kategorikbagimsizClass",
    inherit = kategorikbagimsizBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = c(akmSecimPrivate(), list(.aim = "compare", .design = "independent", .outcome = "categorical")))
