#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre filter_table
#'  @description Cette fonction applique un filtre sur un tableau de données.
#'  @param table_filter Tableau de données à filtrer.
#'  @param filter_to_apply Expression de filtre sous forme de chaîne de caractères.
#'  @return Un tableau filtré selon l'expression fournie.
#'  ############################################################################

filter_table <- function(table_filter, filter_to_apply) {
  if (!is.null(filter_to_apply) && !is.na(filter_to_apply) && trimws(filter_to_apply) != "") {
    message("Application du filtre: ", filter_to_apply)
    filter_expr <- parse_expr(filter_to_apply)
    table_filtered <- table_filter %>% filter(!!filter_expr)
  } else {
    message("Filtre ", filter_to_apply, " non valide")
    table_filtered <- table_filter
  }
  return(table_filtered)
}
