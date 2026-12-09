#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre include_row_imp
#'  @description Cette fonction insère une ligne vide dans un data.frame ou tibble
#'               après une ligne donnée, puis renseigne une colonne spécifique
#'               avec un texte fourni.
#'  @param df Un data.frame ou tibble dans lequel insérer la ligne.
#'  @param after Indice de la ligne après laquelle la nouvelle ligne est ajoutée.
#'  @param col Indice ou nom de la colonne à renseigner (par défaut la première).
#'  @param text_include Texte à insérer dans la cellule spécifiée.
#'  @return Un data.frame ou tibble avec une ligne ajoutée et modifiée.
#' #############################################################################


include_row_imp <- function(df, after, col = 1, text_include = "") {
  
  df <- df %>% 
    add_row(.after = after)
  
  for (col_name in names(df)) {
    df[[col_name]][after+1] <- ""
  }
  
  df[after+1, col] = text_include
  
  return(df)
}