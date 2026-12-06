#' @title Get Livelihoods Mapping
#' @description
#' Gets the project's livelihoods mapping, which links data variables (columns)
#' or specific values of them to livelihood categories. The mapping is stored
#' in the [PHRSession] (saved with the project) and falls back to
#' [phr_default_livelihoods_mapping()] when the user has not customized it.
#'
#' Each row maps one thing to one category:
#' \describe{
#'   \item{`dataset`}{Name of the dataset the row applies to, or `NA` for any
#'     dataset.}
#'   \item{`variable`}{Column (question) name.}
#'   \item{`value`}{A value of that column, or `NA` when the whole variable
#'     belongs to the category.}
#'   \item{`category`}{One of [phr_livelihoods_category_choices()].}
#' }
#'
#' @param session Shiny session object.
#' @return A data frame with columns `dataset`, `variable`, `value`, `category`.
#' @seealso [phr_set_livelihoods_mapping()], [phr_reset_livelihoods_mapping()],
#'   [mod_phr_livelihoods_server()]
#' @export
phr_get_livelihoods_mapping <- function(session = shiny::getDefaultReactiveDomain()) {
  phr_session <- phr_get_session(session)
  # Depend on the session version when called reactively; plain calls still work.
  tryCatch(phr_session$version_signal()(), error = function(e) NULL)
  mapping <- phr_session$get_livelihoods_mapping()
  if (is.null(mapping)) {
    return(phr_default_livelihoods_mapping())
  }
  phr_livelihoods_normalize(mapping)
}
