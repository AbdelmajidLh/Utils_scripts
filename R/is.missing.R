#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre is.missing
#'  @description Cette fonction identifie les valeurs manquantes, incluant les NA, les chaînes vides 
#'               et toute valeur supplémentaire spécifiée via l’argument `extra`.  
#'  @param x Valeur ou expression à évaluer pour détecter les valeurs manquantes.
#'  @param extra Vecteur optionnel de valeurs considérées comme manquantes en plus des valeurs standard.
#'  @return Un vecteur logique indiquant TRUE pour les valeurs considérées comme manquantes, sinon FALSE.
#' #############################################################################

is.missing <- function(x, extra = NULL) {
  quo_x <- enquo(x)
  
  val <- tryCatch(
    rlang::eval_tidy(quo_x),
    error = function(e) structure(NA, notfound = TRUE)
  )
  
  if (isTRUE(attr(val, "notfound"))) return(NA)
  
  table_missing <- is.na(val) | val == ""
  if (!is.null(extra)) table_missing <- table_missing | val %in% extra
  
  dplyr::coalesce(table_missing, FALSE)
}