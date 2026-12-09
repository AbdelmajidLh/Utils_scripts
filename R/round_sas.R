#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre round_sas
#'  @description
#'  Arrondit des valeurs numériques selon la règle d’arrondi de SAS, en utilisant
#'  une base spécifiée. Le comportement reproduit la fonction ROUND de SAS.
#'  @param x Un vecteur numérique à arrondir.
#'  @param base La base d’arrondi (par défaut 1).
#'  @return Un vecteur numérique contenant les valeurs arrondies selon la
#'          logique SAS.
#' #############################################################################

round_sas <- function(x, base = 1) { 
  result <- floor((x + base / 2) / base) * base 
  return(result) 
}
