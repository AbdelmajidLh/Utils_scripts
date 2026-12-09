#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre everything_except
#'  @description Cette fonction sélectionne toutes les colonnes sauf celles indiquées 
#'               en paramètre. Elle permet d'exclure des colonnes spécifiques par nom.
#'  @param vars Un vecteur de noms de colonnes à considérer. Si NULL, toutes les colonnes sont sélectionnées.
#'  @param except Un vecteur de noms de colonnes à exclure de la sélection.
#'  @return Un vecteur contenant les noms des colonnes sélectionnées après exclusion.
#' #############################################################################
#' 
everything_except <- function (vars = NULL, except = NULL) {

  vars <- vars %||% peek_vars(fn = "everything") %>% 
    setdiff(except)

  return(vars)
}
