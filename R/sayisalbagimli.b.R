
sayisalbagimliClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "sayisalbagimliClass",
    inherit = sayisalbagimliBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = c(akmSecimPrivate(), list(.aim = "compare", .design = "paired", .outcome = "numeric")))
