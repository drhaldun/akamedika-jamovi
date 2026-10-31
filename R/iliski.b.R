
iliskiClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "iliskiClass",
    inherit = iliskiBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = c(akmSecimPrivate(), list(.aim = "relate", .design = "independent", .outcome = "any")))
