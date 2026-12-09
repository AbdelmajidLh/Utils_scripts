#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre `%<%`
#'  @description Cet opérateur personnalisé reproduit le comportement de SAS pour 
#'               les comparaisons strictement inférieures, en considérant les valeurs 
#'               manquantes (NA) comme satisfaisant la condition.
#'  @param x Un vecteur numérique (ou logique) à comparer.
#'  @param y Une valeur ou un vecteur de comparaison.
#'  @return Un vecteur logique : TRUE si x est NA ou x < y, sinon FALSE.
#' #############################################################################
`%<%` <- function(x, y) {
  x <- coalesce(x, -Inf)
  y <- coalesce(y, -Inf)
  x < y
}

#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre `%<=%`
#'  @description Cet opérateur personnalisé reproduit le comportement de SAS pour
#'               les comparaisons strictement inférieures, en considérant les valeurs
#'               manquantes (NA) comme satisfaisant la condition.
#'  @param x Un vecteur numérique (ou logique) à comparer.
#'  @param y Une valeur ou un vecteur de comparaison.
#'  @return Un vecteur logique : TRUE si x est NA ou x <= y, sinon FALSE.
#' #############################################################################
`%<=%` <- function(x, y) {
  x <- coalesce(x, -Inf)
  y <- coalesce(y, -Inf)
  x <= y
}

#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre `%>>%`
#'  @description Cet opérateur personnalisé reproduit le comportement de SAS pour 
#'               les comparaisons strictement supérieures, en considérant les valeurs 
#'               manquantes (NA) comme ne satisfaisant pas la condition.
#'  @param x Un vecteur numérique (ou logique) à comparer.
#'  @param y Une valeur ou un vecteur de comparaison.
#'  @return Un vecteur logique : TRUE si x n'est pas NA et x > y, sinon FALSE.
#' #############################################################################
`%>>%` <- function(x, y) {
  x <- coalesce(x, Inf)
  y <- coalesce(y, Inf)
  x > y
}

#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre `%>=%`
#'  @description Cet opérateur personnalisé reproduit le comportement de SAS pour 
#'               les comparaisons supérieures ou égales, en considérant les valeurs 
#'               manquantes (NA) comme ne satisfaisant pas la condition.
#'  @param x Un vecteur numérique (ou logique) à comparer.
#'  @param y Une valeur ou un vecteur de comparaison.
#'  @return Un vecteur logique : TRUE si x n'est pas NA et x >= y, sinon FALSE.
#' #############################################################################
`%>=%` <- function(x, y) {
  x <- coalesce(x, Inf)
  y <- coalesce(y, Inf)
  x >= y
}

#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre `%divna%`
#'  @description Opérateur personnalisé qui réalise la division, mais retourne NA 
#'               au lieu de l’infini lorsque le diviseur est égal à zéro.
#'  @param x Numérateur (vecteur numérique).
#'  @param y Diviseur (vecteur numérique).
#'  @return Vecteur numérique contenant le résultat de la division ou NA si le diviseur vaut 0.
#' #############################################################################

`%/%` <- function(x, y) {
  if_else(y == 0, NA, x / y)
}
