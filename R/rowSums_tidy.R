#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre rowSums_tidy
#'  @description Cette fonction calcule la somme par ligne pour un ensemble de colonnes
#'               sélectionnées de manière tidy, avec gestion des valeurs NA.
#'  @param ... Colonnes sélectionnées (tidy selection) pour lesquelles calculer la somme.
#'  @param na.rm Booléen indiquant si les valeurs NA doivent être ignorées (par défaut FALSE).
#'  @param allNA Booléen. Si TRUE, retourne NA quand toutes les colonnes sont NA sur une ligne
#'  @return Vecteur numérique des sommes par ligne des colonnes sélectionnées.
#' #############################################################################

rowSums_tidy <- function(..., na.rm = FALSE, allNA = FALSE) {
  selected <- pick(...)

  if (!allNA) {
    sums <- rowSums(selected, na.rm = na.rm)
  } else {
    sums <- rowSums(selected, na.rm = TRUE)
    all_na_rows <- apply(selected, 1, function(row) all(is.na(row)))
    sums[all_na_rows] <- NA_real_
  }

  return(sums)
}
