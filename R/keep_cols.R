library(dplyr)
library(rlang)

#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre keep_cols
#'  @description Cette fonction sélectionne des colonnes d’un data frame en utilisant
#'               la syntaxe tidyselect, tout en conservant leur ordre d’origine.
#'  @param .data Un data frame ou un tibble.
#'  @param ... Les colonnes à sélectionner, en utilisant la syntaxe tidyselect
#'             (par exemple, noms de colonnes sans guillemets).
#'  @return Un data frame contenant les colonnes sélectionnées dans leur ordre original.
#'  #############################################################################

keep_cols <- function(.data, ...) {
  # Capturer les expressions de colonnes tidyselect
  quos <- enquos(...)
  
  # Évaluer les noms de colonnes sélectionnés à l’aide de tidyselect
  selected <- tidyselect::vars_select(names(.data), !!!quos)
  
  # Préserver l’ordre original des colonnes
  ordered <- intersect(names(.data), selected)
  
  # Renvoyer le data frame avec les colonnes sélectionnées dans l’ordre original
  dplyr::select(.data, all_of(ordered))
}
