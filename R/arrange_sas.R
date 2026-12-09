#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre arrange_sas
#'  @description Cette fonction trie les données en imitant le comportement de 
#'               tri de SAS, en plaçant d'abord les valeurs non manquantes.
#'  @param data Un data.frame ou tibble à trier.
#'  @param ... Variables selon lesquelles trier les données.
#'  @return Un tibble trié avec les valeurs non manquantes placées en premier.
#' #############################################################################

arrange_sas <- function(data, ...) {
  vars <- enquos(...)
  ordering <- map(vars, ~ list(expr(!is.na(!!.x)), .x)) %>% unlist(recursive = FALSE)
  data_arranged <- data %>% arrange(!!!ordering)
  return(data_arranged)
}