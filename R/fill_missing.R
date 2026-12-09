library(dplyr)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre fill_missing
#'  @description Cette fonction remplace une valeur manquante dans un vecteur par une valeur spécifiée.
#'  @param value_to_fill Valeur à contrôler et potentiellement manquante.
#'  @param value_fill Valeur utilisée pour remplacer une valeur manquante.
#'  @return La valeur d’origine si elle n’est pas manquante, sinon la valeur de remplacement.
#' #############################################################################


fill_missing <- function(value_to_fill, value_fill) {
  if_else(is.missing(value_to_fill), value_fill, value_to_fill)
}