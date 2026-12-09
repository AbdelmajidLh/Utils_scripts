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
#'  @return Une table récapitulative contenant les effectifs et les sommes des variables
#'          spécifiées, regroupées selon les différentes combinaisons de class.
#'  #############################################################################

summary_sas <- function(input_table, class, var, keepvars = NULL, keep_freq = F, nway = FALSE, fast_nway = FALSE, show_type = FALSE,
                        sas_type_correct = FALSE) {
  
  if (!fast_nway) {
    if(isTRUE(keep_freq)) freq_var <-  "_FREQ_" else freq_var <- NULL
    if(isTRUE(show_type)) type_select <-  "Type" else type_select <- NULL
    
    vars <- map(1:length(class), ~ {
      combn(x = class, m = .x, simplify = F)
    }) %>% unlist(recursive = F)
    
    if (length(class) > 1) {
      
      if (sas_type_correct) {
        vars <- sas_type_list(class)
      } else {
        var_add <- c()
        vars_list <- list()
        for (i in length(class):1) {
          var_add <- c(var_add, class[i])
          vars_list[[as.character(i)]] <- class[i]
          if (length(var_add) > 1) {
            vars_list <- vars_list %>%
              append(
                map(2:length(var_add), ~ combn(var_add, m = .x, simplify = F))
              )
          }
        }
        vars <- vars_list %>%
          unlist(recursive = FALSE) %>%
          unique
      }
    }
    
    summary <- map(1:length(vars), function(cols) {
      
      vars_name <- vars[[cols]]
      
      input_table %>%
        lazy_dt() %>%
        group_by(!!!syms(vars_name)) %>%
        summarise(
          Freq = n(),
          across(c(var), ~ if_else(all(is.na(.x)), NA, sum(.x, na.rm = TRUE))),
          across(c(keepvars), last),
          .groups = "drop"
        ) %>%
        mutate(
          Type = cols
        ) %>%
        ungroup %>%
        as_tibble()
    }) %>%
      bind_rows() %>%
      bind_rows(
        reframe(input_table,
                Type = 0,
                Freq = n(),
                across(c(var), ~ if_else(all(is.na(.x)), NA, sum(.x, na.rm = TRUE))),
                across(c(keepvars), last)
        ) %>% as_tibble()
      ) %>%
      rename(`_FREQ_` = Freq) %>%
      arrange(Type, !!!syms(class), desc(`_FREQ_`)) %>%
      select(all_of(c(type_select, class, var, keepvars, freq_var)))
    
    if (nway) {
      
      for (var in class) {
        summary <- summary %>%
          filter(
            !is.na(!!sym(var))
          )
      }
    }
  } else {
    
    summary <- input_table %>% 
      lazy_dt() %>%
      group_by(!!!syms(class)) %>%
      summarise(
        Freq = n(),
        across(c(var), ~ if_else(all(is.na(.x)), NA, sum(.x, na.rm = TRUE))),
        across(c(keepvars), last),
        .groups = "drop"
      ) %>% 
      ungroup %>%
      as_tibble()
    
    for (var in class) {
      summary <- summary %>%
        filter(
          !is.na(!!sym(var))
        )
    }
  }
  
  return(summary)
}

sas_type_list <- function(vars) {
  k <- length(vars)
  types <- 1:(2^k - 1)
  
  res <- lapply(types, function(t) {
    bits <- as.integer(intToBits(t))[1:k]
    bits <- rev(bits)
    vars[bits == 1]
  })
  
  names(res) <- as.character(types)
  res
}
