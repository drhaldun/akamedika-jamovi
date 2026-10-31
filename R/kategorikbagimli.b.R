
kategorikbagimliClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "kategorikbagimliClass",
    inherit = kategorikbagimliBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = c(akmSecimPrivate(), list(.aim = "compare", .design = "paired", .outcome = "categorical")))
