
tanisalhesapClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "tanisalhesapClass",
    inherit = tanisalhesapBase,
    public = list(initialize = akmInitialize, run = akmRun),
    private = c(akmTanisalPrivate(), list(.mode = "counts")))
