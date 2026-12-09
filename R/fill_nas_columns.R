library(dplyr)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre fill_nas_columns
#'  @description Cette fonction remplace les valeurs manquantes de plusieurs colonnes d’un data.frame 
#'               en utilisant les valeurs d’autres colonnes correspondantes. Les vecteurs `cols_replace` 
#'               et `cols_fill` doivent avoir la même longueur, car les remplacements se font position par position.
#'  @param df Data.frame dans lequel effectuer les remplacements.
#'  @param cols_replace Noms des colonnes dont les valeurs manquantes doivent être remplacées.
#'  @param cols_fill Noms des colonnes fournissant les valeurs de remplacement, de même longueur que `cols_replace`.
#'  @return Le data.frame mis à jour avec les valeurs manquantes remplacées.
#' #############################################################################

fill_nas_columns <- function(df, cols_replace, cols_fill) {
  
  for (i in seq_along(cols_replace)) {
    
    df <- df %>% 
      mutate(
        !!sym(cols_replace[i]) := if_else(is.missing(!!sym(cols_replace[i])), !!sym(cols_fill[i]), !!sym(cols_replace[i]))
      )
  }
  
  return(df)
}