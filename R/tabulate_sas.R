#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre summarise_with_totals
#'  @description
#'  Calcule des agrégations par groupe avec ajout automatique d’une ligne de
#'  totaux généraux, en reproduisant un comportement SAS-like de synthèse avec
#'  TOTAL. Les variables de regroupement sont conservées comme caractères afin
#'  de permettre l’insertion explicite du libellé "Total".
#'  @param df Un data.frame ou tibble contenant les données à agréger.
#'  @param by_vars Vecteur de caractères définissant les variables de regroupement.
#'  @param sum_vars Vecteur de caractères indiquant les variables numériques à sommer.
#'  @param new_names Noms personnalisés pour les colonnes de sommes. Si NULL,
#'                   des noms par défaut sont générés.
#'  @return Un data.frame contenant les sommes par groupe et une ligne de total.
#' #############################################################################

summarise_with_totals <- function(df, by_vars, sum_vars, new_names = NULL) {
  # --- Agrégation par variables de regroupement ---
  tab <- df %>%
    group_by(across(all_of(by_vars))) %>%
    summarise(across(all_of(sum_vars), ~ sum(.x, na.rm = TRUE)), .groups = "drop") %>%
    mutate(across(all_of(by_vars), as.character))
  
  # --- Ligne de totaux ---
  totals <- tab %>%
    summarise(across(all_of(sum_vars), ~ sum(.x, na.rm = TRUE))) %>%
    mutate(!!!setNames(rep("Total", length(by_vars)), by_vars))
  
  out <- bind_rows(tab, totals)
  
  # --- Renommage des colonnes de sommes ---
  sum_cols <- setdiff(names(out), by_vars)
  
  if (!is.null(new_names)) {
    # Si l’utilisateur fournit des noms, on les applique directement
    if (length(new_names) != length(sum_cols)) {
      stop("Le nombre de nouveaux noms doit correspondre au nombre de colonnes de sommes.")
    }
    names(out)[match(sum_cols, names(out))] <- new_names
  } else {
    # Sinon, créer des noms par défaut "Nombre_1", "Nombre_2", ...
    default_names <- paste0("Nom", seq_along(sum_cols))
    names(out)[match(sum_cols, names(out))] <- default_names
  }
  
  return(out)
}


#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre tabulate_sas
#'  @description
#'  Génère des tableaux récapitulatifs avec totaux en reproduisant le comportement
#'  de PROC TABULATE de SAS. La fonction permet le regroupement, la sommation,
#'  le découpage en sous-tableaux via une variable SPLIT, le recodage préalable
#'  des modalités et l’affichage optionnel des résultats.
#'  @param data Un data.frame ou tibble contenant les données à analyser.
#'  @param by_vars Vecteur de caractères indiquant les variables de regroupement.
#'  @param sum_vars Vecteur de caractères indiquant les variables numériques à sommer.
#'  @param split_var Variable optionnelle permettant de produire un tableau par modalité.
#'  @param new_names Noms personnalisés des colonnes de sommes. Si NULL, des noms
#'                   automatiques sont générés.
#'  @param format Liste optionnelle de recodage d’une variable, contenant :
#'                - var : nom de la variable à recoder
#'                - map : vecteur nommé de correspondance des modalités
#'  @param print_tables Booléen indiquant si les tableaux doivent être affichés
#'                      en console.
#'  @return Un tableau unique ou une liste de tableaux selon l’utilisation de
#'          split_var.
#' #############################################################################
tabulate_sas <- function(data,
                         by_vars,
                         sum_vars,
                         split_var = NULL,
                         new_names = NULL,
                         format = NULL,
                         print_tables = FALSE) {
  
  # --- Recodage éventuel si 'format' est fourni ---
  if (!is.null(format)) {
    var_name <- format$var
    map_vec  <- format$map
    
    # Recoder la variable selon le vecteur de mappage
    data <- data %>%
      mutate(
        !!sym(var_name) := recode(as.character(.data[[var_name]]), !!!map_vec),
        # Transformer en facteur avec niveaux ordonnés numériquement
        !!sym(var_name) := factor(.data[[var_name]],
                                  levels = unique(map_vec[order(as.numeric(names(map_vec)))]))
      )
  }
  
  
  # --- Cas avec variable de découpage ---
  if (!is.null(split_var)) {
    res <- data %>%
      split(data[[split_var]]) %>%
      map(~ summarise_with_totals(.x, by_vars, sum_vars, new_names))
    
    # --- Impression des tables si demandé ---
    if (print_tables) {
      iwalk(res, ~ {
        cat("\n", split_var, ":", .y, "\n")
        print(kable(.x, digits = 2, format = "markdown", align = "l"))
      })
    }
    return(res)
    
  } else {
    # --- Cas simple sans split_var ---
    res <- summarise_with_totals(data, by_vars, sum_vars, new_names)
    
    if (print_tables) {
      print(kable(res, digits = 2, format = "markdown", align = "l"))
    }
    return(res)
  }
}