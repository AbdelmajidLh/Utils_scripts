library(dplyr)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre na_replace
#'  @description Cette fonction remplace, dans un data.frame, les valeurs présentes dans `val_nas` 
#'               par NA. Si `cols = "all"`, toutes les colonnes du data.frame sont traitées.
#'  @param data Data.frame dans lequel effectuer les remplacements.
#'  @param cols Colonnes à traiter ; utiliser "all" pour appliquer à toutes les colonnes.
#'  @param val_nas Valeurs à considérer comme équivalentes à NA.
#'  @return Le data.frame avec les valeurs spécifiées remplacées par NA.
#' #############################################################################

na_replace <- function(data, cols = "all", val_nas = "") {
  if (cols %in% "all") {
    cols <- names(data)
  }
  
  data <- data %>%
    mutate(
      across(all_of(cols), ~ if_else(.x %in% val_nas, NA, .x))
    )
  
  return(data)
}