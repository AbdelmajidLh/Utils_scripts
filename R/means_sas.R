#'##############################################
#' @author Abdelmajid 
#' @title univariate_sas
#' @description Calcule des statistiques univariées pour une variable d'un tableau de données, avec des options de regroupement et des tests statistiques.
#' @param input_table Tableau de données à analyser.
#' @param var Variable pour laquelle les statistiques sont calculées.
#' @param by Variable de regroupement.
#' @param title Titre des résultats.
#' @param noprint Variable pour indiquer de ne pas imprimer.
#' @return Aucun retour, les résultats sont imprimés dans la console.
#' @example univariate_sas(data, "var1", by = "group")
#'##############################################

means_sas <- function(input_table, var, by = NULL, noprint = FALSE, title = NULL) {
  
  # appliquer group_by si l’argument by est fourni
  if (!is.null(by)) {
    if (length(by) == 1) {
      input_table <- input_table %>% group_by(!!sym(by))
    } else {
      input_table <- input_table %>% group_by(!!!syms(by))
    }
  }
  # appliquer group_by si l’argument by est fourni
  if (!is.null(by)) {
    if (length(by) == 1) {
      input_table <- input_table %>% group_by(!!sym(by))
    } else {
      input_table <- input_table %>% group_by(!!!syms(by))
    }
  }
  
  if (length(var) == 1) {
    # cas d’une seule variable : pas de colonne "Variable"
    calculs <- input_table %>%
      summarise(
        "N Obs"    = n(),                          # nombre d’observations
        N          = n(),                          # taille de l’échantillon
        Mean       = mean(.data[[var]], na.rm = TRUE) %>% sprintf("%.2f", .),   # moyenne
        "Std Dev"  = sd(.data[[var]], na.rm = TRUE) %>% sprintf("%.2f", .),     # écart-type
        Minimum    = min(.data[[var]], na.rm = TRUE) %>% sprintf("%.2f", .),    # minimum
        Maximum    = max(.data[[var]], na.rm = TRUE) %>% sprintf("%.2f", .),    # maximum
        .groups = "drop"
      ) %>%
      filter(if_all(all_of(by), ~ !is.na(.)))
    
    # ordonner par les variables de by seulement
    if (!is.null(by)) {
      calculs <- calculs %>% arrange(across(all_of(by)))
    }
    
  } else {
    # cas de plusieurs variables : ajouter colonne "Variable"
    calculs_list <- map(var, function(v) {
      input_table %>%
        summarise(
          "N Obs"    = n(),
          Variable   = v,
          N          = n(),
          Mean       = mean(.data[[v]], na.rm = TRUE) %>% sprintf("%.2f", .),
          "Std Dev"  = sd(.data[[v]], na.rm = TRUE) %>% sprintf("%.2f", .),
          Minimum    = min(.data[[v]], na.rm = TRUE) %>% sprintf("%.2f", .),
          Maximum    = max(.data[[v]], na.rm = TRUE) %>% sprintf("%.2f", .),
          .groups = "drop"
        )
    })
    
    calculs <- bind_rows(calculs_list) %>%
      filter(if_all(all_of(by), ~ !is.na(.))) %>%
      mutate(Variable = factor(Variable, levels = var))   # respecter l’ordre du vecteur var
    
    # ordonner par les variables de by puis par Variable
    if (!is.null(by)) {
      calculs <- calculs %>% arrange(across(all_of(by)), Variable)
    } else {
      calculs <- calculs %>% arrange(Variable)
    }
  }
  
  # créer la table de sortie
  table_sortie <- kable(calculs, digits = 2, format = "markdown", align = "l")
  
  # impression conditionnelle
  if(!noprint){
    cat("\n")
    print(ifelse(is.null(title),"",title))
    print("The MEANS Procedure")
    if(length(var)==1) {print(str_c("Analysis Variable : ", var))}
    print(table_sortie)
    
    cat("\n")
    cat("\n")
    cat("\n")
  }
  return(table_sortie)
}