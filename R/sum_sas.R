#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre sum_sas
#'  @description Cette fonction effectue une somme similaire à celle utilisée en SAS :
#'               elle retourne NA si toutes les valeurs sont manquantes (NA),
#'               sinon elle retourne la somme en ignorant les NA.
#'  @param x Vecteur numérique à sommer.
#'  @return La somme des valeurs non manquantes, ou NA si toutes les valeurs sont NA.
#'  #############################################################################

sum_sas <- function(x, na.rm = TRUE) {
  if (all(is.na(x))) {
    result <- NA_real_
  } else {
    result <- sum(x, na.rm = na.rm)
  }
  return(result)
}
