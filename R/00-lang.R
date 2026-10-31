
# Output language chosen inside the module (option `lang`).
#
# jmvcore translates column titles, notes and every `.()` string through the
# options' translator, which jamovi sets from its own language. Column titles
# are translated while the results object is being built, so the translator
# has to be swapped before the analysis base class is initialised. The options
# panel itself is translated by the jamovi client and keeps jamovi's language.
akmApplyLang <- function(options) {
    code <- tryCatch(options$lang, error = function(e) NULL)
    if (is.null(code) || !code %in% c("tr", "en"))
        return(invisible(FALSE))
    priv <- options$.__enclos_env__$private
    priv$.lang <- code
    priv$.translator <- jmvcore:::createTranslator("akamedika", code)
    invisible(TRUE)
}

# `initialize` shared by every analysis class of the module
akmInitialize <- function(options, data = NULL, datasetId = "", analysisId = "", revision = 0) {
    akmApplyLang(options)
    super$initialize(options = options, data = data, datasetId = datasetId,
                     analysisId = analysisId, revision = revision)
}
