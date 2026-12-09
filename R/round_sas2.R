#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre round_sas
#'  @description
#'  Arrondit des valeurs numériques selon la règle d’arrondi de SAS, en tenant
#'  compte du signe des valeurs. Cette implémentation reproduit fidèlement le
#'  comportement de la fonction ROUND de SAS pour les nombres positifs et négatifs.
#'  @param x Un vecteur numérique à arrondir.
#'  @param base La base d’arrondi (par défaut 1).
#'  @return Un vecteur numérique contenant les valeurs arrondies selon la
#'          logique SAS.
#' #############################################################################


round_sas <- function(x, base = 1) {
  
  sign_x <- sign(x)
  x_abs  <- abs(x)
  
  adjusted <- round((x_abs + base / 2) / base, digits = 10)
  result <- floor(adjusted) * base * sign_x
  
  return(result)
}