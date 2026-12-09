library(knitr)
library(dplyr)
library(purrr)
library(data.table)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre print_sas
#'  @description
#'  Imprime une table ou un vecteur avec une mise en forme SAS-like en console,
#'  en gérant la pagination horizontale lorsque le nombre de colonnes dépasse
#'  une limite donnée et en ajoutant des titres de continuation.
#'  @param input_table Un data.frame, tibble ou vecteur à afficher.
#'  @param title Titre affiché au-dessus du tableau.
#'  @param sep_title Séparateur inséré après le titre.
#'  @return Rien (effet de bord : impression formatée en console).
#' #############################################################################

print_sas <- function(input_table, title = "", sep_title = "\n") {

  ncol_data <- if(!is.vector(input_table)) 1:ncol(input_table) else 1:length(input_table)
  max_size <- 20
  list_cols <- split_vector(ncol_data, max_size)

  walk(list_cols, function(columns_include) {
    if (1 %notin% columns_include) title <- paste0(title, " (continuation)")
    
      {if (!is.vector(input_table)) input_table %>% select(columns_include) else input_table} %>% 
      as.data.frame() %>% 
      kable() %>% 
      append(c("\n", title, sep_title), .) %>% 
      as_vector() %>% 
      paste0("\n") %>% 
      cat()
    cat("\n")
  })
  
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre split_vector
#'  @description
#'  Découpe un vecteur en sous-listes de taille fixe, utilisé notamment pour
#'  gérer la pagination horizontale d’un affichage tabulaire.
#'  @param x Un vecteur à découper.
#'  @param size Taille maximale de chaque sous-vecteur.
#'  @return Une liste de vecteurs découpés selon la taille spécifiée.
#' #############################################################################

split_vector <- function(x, size) {
  split(x, ceiling(seq_along(x) / size))
}
