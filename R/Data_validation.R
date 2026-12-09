library(dplyr)
library(purrr)
library(stringr)
library(haven)
library(data.table)
library(knitr)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre data_validation
#'  @description Cette fonction permet de comparer deux tables (référence et comparaison)
#'               selon plusieurs critères : structure, contenu, types de colonnes et écarts
#'               numériques avec tolérance. Elle affiche un rapport détaillé des différences.
#'  @param ref_table_path Chemin vers la table de référence (optionnel).
#'  @param comp_table_path Chemin vers la table à comparer (optionnel).
#'  @param ref_table Table de référence déjà chargée (optionnel).
#'  @param comp_table Table à comparer déjà chargée (optionnel).
#'  @param all.equal_test Indique si la fonction all.equal doit être appliquée.
#'  @param testing Affiche des messages supplémentaires pour le debug.
#'  @param col_by_col_comparison Active la comparaison colonne par colonne.
#'  @param n_diff Nombre maximal de différences affichées par colonne.
#'  @param max_col_diff Nombre maximal de colonnes affichées avec différences.
#'  @param class_comparison Vérifie si les classes des colonnes sont identiques.
#'  @param diff_vars_numeric Compare les variables numériques avec tolérance.
#'  @param tol_diff_numeric Tolérance pour les comparaisons numériques.
#'  @param file_path Chemin de sortie pour sauvegarder le rapport (optionnel).
#'  @return Aucun retour. Affiche les résultats dans la console ou dans un fichier.
#' #############################################################################

data_validation <- function(ref_table_path = NULL, comp_table_path = NULL,
                            ref_table = NULL, comp_table = NULL, 
                            all.equal_test = TRUE, testing = FALSE,
                            col_by_col_comparison = TRUE, n_diff = 3, max_col_diff = 20,
                            class_comparison = TRUE, 
                            diff_vars_numeric = TRUE, tol_diff_numeric = 1e-6,
                            file_path = NULL) {
  
  # Lecture des données
  if (!is.null(ref_table_path)) ref_table <- read_data(ref_table_path)
  if (!is.null(comp_table_path)) comp_table <- read_data(comp_table_path)
  # comp_table <- comp_table %>% slice(-1)
  
  if (is.vector(ref_table)) ref_table <- as_tibble(ref_table)
  if (is.vector(comp_table)) comp_table <- as_tibble(comp_table)
  
  ref_table <- ref_table %>% 
    mutate(across(
      where(is.character), ~ if_else(.x == "", NA, .x)
    ))
  
  comp_table <- comp_table %>% 
    mutate(across(
      where(is.character), ~ if_else(.x == "", NA, .x)
    ))
  
  if(!is.null(file_path)){
    sink(file = file.path(file_path, "data_validation.txt"))
  }
  
  # Résumé des tables
  cat("\n<<<<<<<<<< Summary table >>>>>>>>>>")
  summary_tables <- tibble(
    "Summary" = c("N row", "N col"),
    "Reference table" = c(ref_table %>% nrow, ref_table %>% ncol),
    "Comparison table" = c(comp_table %>% nrow, comp_table %>% ncol),
    "Check" = if_else(!!sym("Reference table") == !!sym("Comparison table"), "OK", "KO") %>% 
      str_pad(8, "left")
  )
  
  print(kable(summary_tables, align = c("l", "c", "c", "c")))
  cat("\n")
  
  if (all(trimws(summary_tables[["Check"]]) == "OK")) {
    cat("\u2714\u2714 Test réussi \n\n")
  } else {
    cat("\u2716\u2716 Test échoué \n\n")
  }
  
  # Début de la comparaison. Si la fonction all.equal retourne TRUE, comp_table est validée.
  if (all.equal_test) {
    allqual <- all.equal(ref_table, comp_table, use.names = TRUE)
    cat("<<<<<<<<<< all.equal >>>>>>>>>>\n\n")
    
    if (isTRUE(allqual)) {
      cat("- La table de référence et la table comparée sont identiques\n")
      cat("\u2714\u2714 Test réussi \n\n")
    } else {
      map(allqual, ~ cat(str_c(.x, "\n")))
      cat("\n\u2716\u2716 Test échoué \n\n")
    }
  } 
  
  # Check  noms
  cat("<<<<<<<<<< Nom des colonnes >>>>>>>>>>\n\n")
  names_ref <- names(ref_table)
  names_comp <- names(comp_table)
  
  diff_names <- c(setdiff(names_ref, names_comp), setdiff(names_comp, names_ref))
  
  if (length(diff_names) == 0) {
    names_check <- "OK"
    cat("- Les noms des colonnes des deux tableaux sont identiques \n")
    cat("\n\u2714\u2714 Test réussi \n")
  } else {
    names_check <- "KO"
    
    # Noms différents
    names_ref <- toupper(names_ref)
    names_comp <- toupper(names_comp)
    
    names(ref_table) <- names_ref
    names(comp_table) <- names_comp
    
    diff_names <- c(setdiff(names_ref, names_comp), setdiff(names_comp, names_ref))
    
    # Différences de casse
    if (length(diff_names) == 0) {
      cat("- Les noms des colonnes sont identiques mais diffèrent par la casse !\n")
    } else {
      cat("- Les noms des colonnes sont diffèrent \n")
    }
  }
  
  if (!all(names_ref == names_comp)) {
    cat("- L'ordre  des colonnes diffère !\n")
  }
  
  if (names_check == "KO" || !all(names_ref == names_comp)) {
    cat("\n\u2716\u2716 Test échoué \n")
  }
  
  # Comparaison des types (caractère / numérique / logique)
  if (class_comparison) {
    results_type <- map(names_ref, ~ {
      class_ref <- class(ref_table[[.x]])
      class_comp <- class(comp_table[[.x]])
      
      class_check <- class_ref %in% class_comp
      
      if (!class_check) {
        class_compared <- c(class_ref, class_comp)
      } else {
        class_compared <- NULL
      }
      
      return(class_compared)
    }) %>% 
      setNames(names_ref) %>% 
      compact()
    
    cat("\n<<<<<<<<<< Class comparison >>>>>>>>>>\n\n")
    
    if (length(results_type) == 0) {
      cat("- La classe (caractère, numérique, booléen) est identique\n")
      cat("\n\u2714\u2714 Test réussi \n")
      
    } else {
      cat("- Il y a des différences dans la classe (caractère, numérique, booléen) de certaines variables : ")
      class_print <- tibble(
        Variable = names(results_type),
        "Class Ref" = map(results_type, ~ .x[1]) %>% unlist,
        "Class Comp" = map(results_type, ~ .x[2] %>% unlist)
      )
      
      print(kable(class_print))
      cat("\n\u2716\u2716 Test échoué \n")
    }
  }
  
  # Comparaison colonne par colonne
  if (col_by_col_comparison) {
    
    cat("\n")
    cat("<<<<<<<<<< Col by col comparison >>>>>>>>>>\n\n")
    
    results_comp_col <- map(names_ref, ~ {
      comp_vector <- case_when(
        is.na(as.character(ref_table[[.x]])) & is.na(as.character(comp_table[[.x]])) ~ TRUE,
        is.na(as.character(ref_table[[.x]])) | is.na(as.character(comp_table[[.x]])) ~ FALSE,
        TRUE ~ as.character(ref_table[[.x]]) == as.character(comp_table[[.x]]))
      
      if (!all(comp_vector)) {
        index_false <- which(comp_vector == FALSE)
        
        n_diff <- if_else(length(index_false) >= n_diff, n_diff, length(index_false))
        index_false <- index_false[1:n_diff]
        
        white_spaces <- rep(" ", nchar(str_c(
          .x, " (", index_false, ") ", " --"))[1]) %>% 
          str_c(collapse = "")
        
        comp <- str_c(
          .x, 
          " (", index_false, ") ",
          " --> ",
          "Ref :  ", if_else(is.na(as.character(ref_table[[.x]][index_false])), "NA", 
                             as.character(ref_table[[.x]][index_false])),
          "\n",
          white_spaces,
          "- Comp : ", if_else(is.na(as.character(comp_table[[.x]][index_false])), "NA", 
                               as.character(comp_table[[.x]][index_false]))
        ) %>% setNames(.x)
        
      } else {
        if(testing){
          cat(str_c("\n", .x, ": \u2714\u2714\n"))
        }
        comp <- NULL
      }
      
      return(comp)
    })
    
    cat("\n")
    
    if (length(results_comp_col %>% compact) == 0) {
      cat("- Les valeurs de la table de référence et la table comparée sont identiques\n")
      cat("\n\u2714\u2714 Test réussi\n")
    } else {
      
      results_comp_col <- results_comp_col %>% compact
      if (length(results_comp_col) > max_col_diff) {
        results_comp_col <- results_comp_col[1:max_col_diff]
      }
      
      cat("- Valeurs différentes : max", n_diff, "valeurs \n")
      map(results_comp_col %>% compact, ~  cat(str_c("\n", .x, "\n")))
      
      cat("\n \u2716\u2716 Test échoué \n")
    }
    
    cat("\n")
  }
  
  # Comparaison des variables numériques
  if (diff_vars_numeric) {
    vars_numeric_ref <- ref_table %>% map(class) %>% unlist
    vars_numeric_comp <- comp_table %>% map(class) %>% unlist
    
    vars_numeric <- unique(names(vars_numeric_ref)[vars_numeric_ref == "numeric"], 
                           names(vars_numeric_comp)[vars_numeric_comp == "numeric"])
    
    results_comp_col <- map(vars_numeric, ~ {
      
      diff_table <- tibble(
        diff = suppressWarnings({as.numeric(ref_table[[.x]]) - as.numeric(comp_table[[.x]])}),
        diff_calc = if_else(diff < tol_diff_numeric, "OK", "KO")
      ) %>% 
        filter(diff_calc == "KO") 
      
      if (nrow(diff_table) > 0) {
        diff_table <- diff_table %>% 
          reframe(
            mean_diff = mean(diff, na.rm = TRUE)
          ) %>% 
          pull(mean_diff)
      } else {
        diff_table <- NULL
      }
      
      return(diff_table)
    }) %>% 
      setNames(vars_numeric) %>% 
      compact() %>% 
      unlist()
    
    cat("<<<<<<<<<< Numeric comparison by tolerance >>>>>>>>>>\n\n")
    if (length(results_comp_col) == 0) {
      
      if (length(vars_numeric) > 0) {
        cat(str_c("- La différence entre les valeurs numériques est inférieure à la tolérance définie (", tol_diff_numeric, ")\n"))
        cat("\u2714\u2714 Test réussi \n")
      } else {
        cat("\u2714\u2714 Il n'y a pas de variables numériques")
      }
      
    } else {
      cat(str_c("- La différence entre les valeurs numériques est supérieur de certain variables à la tolérance définie (", tol_diff_numeric, ")"))
      
      diff_table_print <- tibble(
        Variable = names(results_comp_col),
        "Mean diff" = results_comp_col
      )
      
      print(kable(diff_table_print))
      cat("\n\u2716\u2716 Test échoué \n")
    }
  }
  
  
  
  if(!is.null(file_path)){
    sink(file = NULL)
  }
  
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre read_data
#'  @description Cette fonction lit une table à partir d’un fichier en détectant
#'               automatiquement son format (RDS, CSV, SAS, Excel, texte, etc.).
#'  @param path_table Chemin du fichier à lire.
#'  @return Une table sous forme d’objet R (data.frame, tibble ou vecteur).
#' #############################################################################

read_data <- function(path_table) {
  
  # rds
  if (str_detect(path_table, ".rds$")) {
    table <- readRDS(path_table)
    
    # csv
  } else if (str_detect(path_table, ".csv$")) {
    table <- read.table(path_table, sep = "|")
    
    # sas7bdat
  } else if (str_detect(path_table, ".sas7bdat$")) {
    table <- read_sas(path_table, encoding = "windows-1252")
    
    # excel
  }  else if (str_detect(path_table, ".xlsx")) {
    table <- openxlsx::read.xlsx(path_table)
    
    # excel xls
  }  else if (str_detect(path_table, ".xls")) {
    con <- file(path_table, open = "r", encoding = "windows-1252")
    table <- readLines(con)
    close(con)
    
    # text 
  } else if (str_detect(path_table, ".sas7bdat")) {
    table <- read_sas(path_table, encoding = "windows-1252")
    
  } else {
    con <- file(path_table, open = "r", encoding = "windows-1252")
    table <- readLines(con)
    close(con)
  } 
  
  return(table)
}