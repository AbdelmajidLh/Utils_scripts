#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre proc_summary
#'  @description
#'  Reproduit le comportement de PROC SUMMARY de SAS en calculant des agrégations
#'  (sommes et fréquences) selon une ou plusieurs variables de classification.
#'  La fonction permet de gérer les niveaux de regroupement (Type), l’option NWAY,
#'  la conservation de variables supplémentaires et une exécution optimisée.
#'  @param input_table Un data.frame ou tibble contenant les données à agréger.
#'  @param class Vecteur de caractères indiquant les variables de classification.
#'  @param var Vecteur de caractères indiquant les variables numériques à sommer.
#'  @param keepvars Variables supplémentaires à conserver dans la sortie
#'                  (valeur conservée : dernière observation par groupe).
#'  @param keep_freq Booléen indiquant si la variable de fréquence _FREQ_ est conservée.
#'  @param nway Booléen indiquant si seules les combinaisons complètes des variables
#'              CLASS doivent être conservées (équivalent SAS NWAY).
#'  @param fast_nway Booléen indiquant si une version optimisée du calcul NWAY
#'                   doit être utilisée.
#'  @param show_type Booléen indiquant si la variable Type (niveau de regroupement)
#'                   doit être affichée.
#'  @return Un tibble contenant les statistiques résumées, structuré de manière
#'          SAS-like.
#' #############################################################################

proc_summary <- function(input_table, class, var, keepvars = NULL, keep_freq = F,
                        nway = FALSE, fast_nway = FALSE, show_type = FALSE) {
  
  if (!fast_nway) {
    if (isTRUE(keep_freq)) freq_var <- "_FREQ_" else freq_var <- NULL
    if (isTRUE(show_type)) type_select <- "Type" else type_select <- NULL
    
    vars <- purrr::map(1:length(class), ~ combn(x = class, m = .x, simplify = FALSE)) %>%
      unlist(recursive = FALSE)
    
    if (length(class) > 1) {
      var_add <- c()
      vars_list <- list()
      for (i in length(class):1) {
        var_add <- c(var_add, class[i])
        vars_list[[as.character(i)]] <- class[i]
        if (length(var_add) > 1) {
          vars_list <- vars_list %>%
            append(purrr::map(2:length(var_add), ~ combn(var_add, m = .x, simplify = FALSE)))
        }
      }
      vars <- vars_list %>% unlist(recursive = FALSE) %>% unique()
    }
    
    summary <- purrr::map(1:length(vars), function(cols) {
      
      vars_name <- vars[[cols]]
      
      input_table %>%
        dtplyr::lazy_dt() %>%
        dplyr::group_by(!!!rlang::syms(vars_name)) %>%
        dplyr::summarise(
          Freq = dplyr::n(),
          dplyr::across(dplyr::all_of(var), ~ dplyr::if_else(all(is.na(.x)), NA_real_, sum(.x, na.rm = TRUE))),
          dplyr::across(dplyr::all_of(keepvars), dplyr::last),
          .groups = "drop"
        ) %>%
        dplyr::mutate(Type = cols) %>%
        dplyr::ungroup() %>%
        tibble::as_tibble()
    }) %>%
      dplyr::bind_rows() %>%
      dplyr::bind_rows(
        dplyr::reframe(input_table,
                       Type = 0,
                       Freq = dplyr::n(),
                       dplyr::across(dplyr::all_of(var), ~ dplyr::if_else(all(is.na(.x)), NA_real_, sum(.x, na.rm = TRUE))),
                       dplyr::across(dplyr::all_of(keepvars), dplyr::last)
        ) %>% tibble::as_tibble()
      ) %>%
      dplyr::rename(`_FREQ_` = Freq) %>%
      dplyr::arrange(Type, !!!rlang::syms(class), dplyr::desc(`_FREQ_`)) %>%
      dplyr::select(dplyr::all_of(c(type_select, class, var, keepvars, freq_var)))
    
    if (nway) {
      for (v in class) summary <- summary %>% dplyr::filter(!is.na(!!rlang::sym(v)))
    }
    
  } else {
    
    summary <- input_table %>%
      dtplyr::lazy_dt() %>%
      dplyr::group_by(!!!rlang::syms(class)) %>%
      dplyr::summarise(
        Freq = dplyr::n(),
        dplyr::across(dplyr::all_of(var), ~ dplyr::if_else(all(is.na(.x)), NA_real_, sum(.x, na.rm = TRUE))),
        dplyr::across(dplyr::all_of(keepvars), dplyr::last),
        .groups = "drop"
      ) %>%
      dplyr::ungroup() %>%
      tibble::as_tibble()
    
    for (v in class) summary <- summary %>% dplyr::filter(!is.na(!!rlang::sym(v)))
  }
  
  summary
}
