#' ---- Chargement des packages ----
librarys <- c("dplyr", "dtplyr", "purrr")
invisible(lapply(librarys, function(pkg) library(pkg, character.only = TRUE)))

#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre proc_summary
#'  @description Cette fonction génère un tableau récapitulatif en agrégeant les
#'               données selon différentes combinaisons de variables de classification (proc summary de SAS).
#'  @param input_table Table de données à analyser.
#'  @param class Vecteur de variables utilisées pour le regroupement des données.
#'  @param var Variables numériques à sommer dans les agrégations.
#'  @param keepvars Variables à conserver dans le tableau final (dernière valeur observée).
#'  @param keep_freq Booléen indiquant si la colonne _FREQ_ est conservée
#'  @param nway Booléen indiquant si le PROC SUMMARY est NWAY ou non
#'  @param fast_nway Booléen indiquant si le PROC SUMMARY NWAY est calcule plus vite
#'  @param show_type Booléen indiquant si le Type est affiche
#'  @param operation Type d'opération d'agrégation à appliquer sur `var`.
#'          Options disponibles : "sum" (par défaut), "mean", "median".
#'          spécifiées, regroupées selon les différentes combinaisons de class.
#'  @return Une table récapitulative contenant les effectifs et les sommes des variables
#'  #############################################################################

summary_sas <- function(input_table, class, var, keepvars = NULL, keep_freq = FALSE,
                         nway = FALSE, fast_nway = FALSE, show_type = FALSE, operation = "sum") {
  
  # Définir la fonction d'agrégation selon le paramètre choisi
  agg_fun <- switch(operation,
                    "sum"    = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE),
                    "mean"   = function(x) if (all(is.na(x))) NA_real_ else sprintf("%.4f", round_sas(mean(x, na.rm = TRUE), base = 0.0001)) %>% as.numeric(),
                    "median" = function(x) if (all(is.na(x))) NA_real_ else sprintf("%.4f", round_sas(median(x, na.rm = TRUE), base = 0.0001)) %>% as.numeric(),
                    "max" = function(x) round_sas(max(x, na.rm = TRUE), base = 0.0001),
                    stop("Opération non supportée : utilisez 'sum', 'max', 'mean' ou 'median'")
  )
  
  if (!fast_nway) {
    # Déterminer si on garde la variable de fréquence
    if(isTRUE(keep_freq)) freq_var <-  "_FREQ_" else freq_var <- NULL
    if(isTRUE(show_type)) type_select <-  "Type" else type_select <- NULL
    
    # Créer toutes les combinaisons possibles des variables de classification
    vars <- map(1:length(class), ~ {
      combn(x = class, m = .x, simplify = FALSE)
    }) %>% unlist(recursive = FALSE)
    
    # Si plusieurs variables de classification, générer toutes les combinaisons
    if (length(class) > 1) {
      var_add <- c()
      vars_list <- list()
      for (i in length(class):1) {
        var_add <- c(var_add, class[i])
        vars_list[[as.character(i)]] <- class[i]
        if (length(var_add) > 1) {
          vars_list <- vars_list %>%
            append(map(2:length(var_add), ~ combn(var_add, m = .x, simplify = FALSE)))
        }
      }
      vars <- vars_list %>% unlist(recursive = FALSE) %>% unique
    }
    
    # Calculer les agrégations pour chaque combinaison
    summary <- map(1:length(vars), function(cols) {
      vars_name <- vars[[cols]]
      
      input_table %>%
        lazy_dt() %>% 
        group_by(!!!syms(vars_name)) %>%
        summarise(
          Freq = n(),
          across(c(var), agg_fun),
          across(c(keepvars), dplyr::last),
          .groups = "drop"
        ) %>%
        mutate(Type = cols) %>%
        ungroup() %>%
        as_tibble()
    }) %>%
      bind_rows() %>%
      bind_rows(
        reframe(input_table,
                Type = 0,
                Freq = n(),
                across(c(var), agg_fun),
                across(c(keepvars), dplyr::last)
        ) %>% as_tibble()
      ) %>%
      rename(`_FREQ_` = Freq) %>%
      arrange(Type, !!!syms(class), desc(`_FREQ_`)) %>%
      select(all_of(c(type_select, class, var, keepvars, freq_var)))
    
    # Supprimer les lignes avec valeurs manquantes si nway = TRUE
    if (nway) {
      for (v in class) {
        summary <- summary %>% filter(!is.na(!!sym(v)))
      }
    }
  } else {
    # Mode simplifié : une seule agrégation par variables de classification
    summary <- input_table %>% 
      lazy_dt() %>% 
      group_by(!!!syms(class)) %>%
      summarise(
        Freq = n(),
        across(c(var), agg_fun),
        across(c(keepvars), dplyr::last),
        .groups = "drop"
      ) %>% 
      ungroup() %>%
      as_tibble()
    
    # Supprimer les lignes avec valeurs manquantes
    for (v in class) {
      summary <- summary %>% filter(!is.na(!!sym(v)))
    }
  }
  
  return(summary)
}