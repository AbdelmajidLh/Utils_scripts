#' #############################################################################
#' @auteur Abdelmajid
#' @titre freq_sas
#' @description Cette fonction calcule la fréquence, le pourcentage, la fréquence cumulée
#'              et le pourcentage cumulé d'une ou plusieurs variables, en formatant
#'              les pourcentages avec un nombre fixe de décimales, similaire aux sorties SAS.
#' @param data Un data.frame ou tibble contenant les données à analyser.
#' @param vars Un vecteur de caractères spécifiant les noms des variables à compter.
#' @param round Un entier spécifiant le nombre de décimales pour formater les pourcentages (par défaut 2).
#' @param excludeNA Une valeur booléenne indiquant si les catégories NA sont supprimées.
#' @param title Titre des résultats.
#' @param noprint Variable pour indiquer de ne pas imprimer.
#' @return Un tibble avec les colonnes Frequency, Percent, Cumulative Frequency et Cumulative Percent.
#' #############################################################################

freq_sas <- function(data, vars, round = 2, excludeNA = FALSE, title,noprint = TRUE) {
  
  # calculer le nombre de valeurs manquantes (NA) dans les colonnes sélectionnées
  num_NAs <- data %>%
    summarise(across(all_of(vars), ~ sum(is.na(.)))) %>%
    rowSums()
  
  if(excludeNA){
    data <- data %>% filter(if_all(all_of(vars), ~ !is.na(.)))
  }
  
  freq <- data %>% 
    count(!!!syms(vars)) %>% 
    rename(Frequency = n) %>% 
    mutate(
      Percent = (Frequency * 100) / sum(Frequency, na.rm = TRUE),
      "Cumulative Frequency" = cumsum(Frequency),
      "Cumulative Percent" = cumsum(Percent),
      Percent = sprintf(paste0("%.", round, "f"), Percent),
      `Cumulative Percent` = sprintf(paste0("%.", round, "f"), `Cumulative Percent`)
    )
  
  # créer la table de sortie
  table_sortie <- kable(freq, digits = 2, format = "markdown", align = "l")
  
  # impression conditionnelle
  if(!noprint){
    cat("\n")
    print(ifelse(is.null(title),"",title))
    print("The FREQ Procedure")
    print(table_sortie)
    # afficher le nombre de valeurs manquantes uniquement si > 0
    if (num_NAs > 0) {
      cat("Frequency Missing:", num_NAs, "\n")
    }
    cat("\n")
    cat("\n")
    cat("\n")
  }
  
 return(freq)
}

