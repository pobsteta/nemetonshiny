# service_versions.R - Versions installees affichees dans la fenetre d'aide
# (mission 100). Aucune logique metier : lecture de `utils::packageVersion()`.

#' Installed versions of the app and of the core package
#'
#' @return Named character vector with `nemetonshiny` and `nemeton`; `NA` for
#'   a package that cannot be found (never an error).
#' @noRd
.versions_paquets <- function() {
  lire <- function(pkg) {
    tryCatch(
      as.character(utils::packageVersion(pkg)),
      error = function(e) NA_character_
    )
  }
  c(nemetonshiny = lire("nemetonshiny"), nemeton = lire("nemeton"))
}

#' Discreet help-modal line giving the installed versions
#'
#' @param i18n i18n object (`get_i18n(lang)`).
#' @param versions Result of [.versions_paquets()].
#' @return A `<p class="small text-muted">` tag.
#' @noRd
.aide_versions_tag <- function(i18n, versions = .versions_paquets()) {
  inconnue <- i18n$t("version_unknown")
  v <- ifelse(is.na(versions), inconnue, versions)
  shiny::p(
    class = "small text-muted",
    sprintf(i18n$t("help_versions"), v[["nemetonshiny"]], v[["nemeton"]])
  )
}
