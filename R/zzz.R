.onLoad <- function(libname, pkgname) {
  # Translations are merged, so apps can register their own file afterwards.
  phr_translations_register("phrshiny")
}
