.onLoad <- function(libname, pkgname) {
  methods::setOldClass("koma_estimate")
  if (requireNamespace("texreg", quietly = TRUE)) {
    methods::setMethod(
      f = texreg::extract, "koma_estimate",
      function(model, ...) extract.koma_estimate(model, ...)
    )
  }
}
