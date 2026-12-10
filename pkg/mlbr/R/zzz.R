# zzz.R - Package load hooks (S7 method registration)

#' @useDynLib mlbr, .registration = TRUE
.onLoad <- function(libname, pkgname) {
  S7::methods_register()
}
