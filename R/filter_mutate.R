library(dplyr)
library(rlang)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre filter_mutate
#'  @description Cette fonction filtre un data frame selon une condition donnée,
#'               puis applique des modifications aux colonnes spécifiées via mutate.
#'               Elle utilise la syntaxe tidyverse pour une écriture fluide et intuitive.
#'  @param data Un data frame ou un tibble à traiter.
#'  @param filter_expr Une expression logique utilisée pour filtrer les lignes (ex. a > 1).
#'  @param ... Modifications à appliquer aux colonnes, sous forme de paires nom = valeur.
#'             Ces modifications sont passées à mutate.
#'  @return Un data frame filtré et modifié selon les paramètres fournis.
#'  #############################################################################

filter_mutate <- function(data, filter_expr, ...) {
  # Capture des modifications de colonnes sous forme de quosures
  mods <- enquos(...)
  
  # Appliquer le filter, puis utiliser mutate avec les modifications fournies
  data %>%
    filter({{ filter_expr }}) %>%
    mutate(!!!mods)
}
