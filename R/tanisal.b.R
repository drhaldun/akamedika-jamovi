
tanisalClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "tanisalClass",
    inherit = tanisalBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = c(akmTanisalPrivate(), list(.mode = "data")))
