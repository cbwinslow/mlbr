# zzz.R - Package load hooks (S7 method registration)

.onLoad <- function(libname, pkgname) {
  S7::methods_register()
}
