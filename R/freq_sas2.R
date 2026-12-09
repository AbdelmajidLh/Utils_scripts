library(dplyr)
library(tidyr)
library(knitr)
library(dtplyr)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre analyse_chi
#'  @description
#'  Calcule les effectifs attendus et les contributions au Chi-deux cellule par
#'  cellule à partir d’une table de contingence construite sur deux variables.
#'  Reproduit le comportement des sorties de PROC FREQ de SAS pour l’analyse du
#'  Chi-deux.
#'  @param data Un data.frame contenant les données.
#'  @param var1 Nom de la première variable (lignes).
#'  @param var2 Nom de la seconde variable (colonnes).
#'  @return Une liste contenant la matrice des effectifs attendus et la matrice
#'          des contributions au Chi-deux par cellule.
#' #############################################################################

analyse_chi <- function(data, var1, var2) {
  # Construire la table de contingence
  tab <- table(data[[var1]], data[[var2]])
  
  # Cas où le test n'est pas applicable
  if (nrow(tab) < 2 || ncol(tab) < 2) {
    message("⚠️ Test du Chi-deux non applicable : une seule modalité présente.")
    
    attendus <- tab
    chi_cell <- tab
    chi_cell[,] <- 0
    
    return(list(
      attendus = attendus,
      chi_cellule = chi_cell
    ))
  }
  
  # Test du Chi-deux
  chi <- chisq.test(tab)
  
  # Calcul des contributions
  chi_cell <- (tab - chi$expected)^2 / chi$expected
  
  return(list(
    expected = chi$expected,
    cell_chi_square = chi_cell
  ))
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre freq_sas
#'  @description
#'  Reproduit le comportement de PROC FREQ de SAS en calculant les fréquences,
#'  pourcentages, pourcentages par ligne et par colonne, statistiques cumulées
#'  et tests d’indépendance (Chi-deux), avec options d’affichage SAS-like.
#'  @param data Un data.frame ou tibble contenant les données à analyser.
#'  @param vars Un vecteur de caractères indiquant les variables de classification.
#'  @param by_vars Un vecteur de caractères définissant les variables BY
#'                 (stratification), équivalent à l’instruction BY de SAS.
#'  @param round Nombre de décimales pour l’arrondi des statistiques.
#'  @param excludeNA Booléen indiquant si les observations avec valeurs manquantes
#'                  sont exclues.
#'  @param title Titre des résultats.
#'  @param noprint Booléen indiquant si l’affichage est désactivé.
#'  @param norow Masque les pourcentages par ligne (option SAS NOROW).
#'  @param nocol Masque les pourcentages par colonne (option SAS NOCOL).
#'  @param nocum Masque les statistiques cumulées (option SAS NOCUM).
#'  @param nopercent Masque les pourcentages globaux (option SAS NOPERCENT).
#'  @param chi Calcule et restitue les statistiques globales du Chi-deux.
#'  @param expected Affiche les effectifs théoriques (Expected).
#'  @param cellchi2 Affiche le Chi-deux par cellule.
#'  @return Un tibble contenant la table de fréquences formatée, ou une liste
#'          incluant les statistiques du Chi-deux lorsque l’option chi est activée.
#' #############################################################################

freq_sas <- function(data,
                     vars,
                     by_vars = NULL,
                     round = 2,
                     excludeNA = FALSE,
                     title     = NULL,
                     noprint   = TRUE,
                     norow     = TRUE,
                     nocol     = TRUE,
                     nocum     = FALSE,
                     nopercent = FALSE,
                     chi       = FALSE,
                     expected  = FALSE,     
                     cellchi2  = FALSE) {
  
  #' ============================
  # A. Trouver les valeurs manquantes
  #' ============================
 
  # Combiner toutes les variables impliquées dans la table
  # → toutes les variables dans vars + by_vars
  vars_all <- c(vars, by_vars)
  
  # Compter les lignes où AU MOINS une variable est NA
  # → équivalent à "Frequency Missing" dans PROC FREQ
  num_NAs <- sum(
    apply(data[vars_all], 1, function(x) any(is.na(x)))
  )
  
  # Si excludeNA = TRUE, filtrer toutes les lignes contenant NA
  # → SAS retire les NA dans toutes les variables avant de créer la table
  if (excludeNA) {
    data <- data %>% 
      filter(
        if_all(all_of(vars_all), ~ !is.na(.x))
      )
  }
  
  #' ============================
  # B. Tabla base
  #' ============================
  
  # Détection des niveaux uniques pour chaque variable de regroupement
  levels_list <- lapply(vars, function(v) sort(unique(data[[v]])))
  names(levels_list) <- vars
  
  # Conversion des variables de regroupement en facteurs avec tous les niveaux possibles
  data <- data %>%
    mutate(across(all_of(vars),
                  ~ factor(.x, levels = levels_list[[cur_column()]])))
  
  grouping_vars <- c(by_vars, vars)
  
  # Création du tableau de fréquences en conservant toutes les combinaisons possibles
  freq <- data %>%
    count(across(all_of(grouping_vars)), name = "Frequency") %>%
    tidyr::complete(!!!rlang::syms(grouping_vars),
                    fill = list(Frequency = 0)) %>% 
    drop_na(all_of(vars)) 
  
  
  #' ============================
  # C. Percent
  #' ============================
  if (!nopercent) {
    total_global <- sum(freq$Frequency)
    freq <- freq %>%
      mutate(Percent = Frequency * 100 / total_global)
  }
  
  
  #' ============================
  # D. RowPercent
  #' ============================
  if (!norow) {
    freq <- freq %>%
      lazy_dt() %>%
      group_by(across(all_of(c(by_vars, vars[-length(vars)])))) %>%
      mutate(RowPercent = Frequency * 100 / sum(Frequency)) %>%
      as_tibble()
  }
  
  #' ============================
  # E. ColPercent
  #' ============================
  if (!nocol) {
    freq <- freq %>%
      lazy_dt() %>%
      group_by(across(all_of(vars[length(vars)]))) %>%   
      mutate(ColPercent = Frequency * 100 / sum(Frequency)) %>%
      ungroup() %>%
      as_tibble()
  }
  #' ============================
  # F. Acumulated
  #' ============================
  if (!nocum && !nopercent) {
    if (!is.null(by_vars)) {
      freq <- freq %>%
        lazy_dt() %>%
        group_by(across(all_of(by_vars))) %>%
        mutate(CumulativeFrequency = cumsum(Frequency),
               CumulativePercent = cumsum(Percent)) %>%
        as_tibble()
    } else {
      freq <- freq %>%
        mutate(CumulativeFrequency = cumsum(Frequency),
               CumulativePercent = cumsum(Percent))
    }
  }
  #' ============================================================
  # G. CAS 1 — UNE VARIABLE SANS BY → TABLE UNIDIMENSIONNELLE
  #' ============================================================
  if (length(vars) == 1 && is.null(by_vars)) {
    final_table <- freq %>% arrange(across(all_of(vars)))
    
    # Ajouter une ligne « Missing »
    if (num_NAs > 0) {
      # Créer une copie de la première ligne
      missing_row <- final_table[1, ]
      
      # Convertir TOUTES les colonnes en NA en respectant leur type
      missing_row[] <- lapply(missing_row, function(x) NA)
      
      # Première colonne = « Missing »
      first_col <- names(final_table)[1]
      missing_row[[first_col]] <- "Missing"
      
      # Deuxième colonne = nombre de NA
      second_col <- names(final_table)[2]
      missing_row[[second_col]] <- num_NAs
      
      # Ajouter la ligne à la fin
      final_table <- dplyr::bind_rows(final_table, missing_row)
    }
    
    final_table <- final_table %>%
      mutate(across(where(is.numeric), ~ round(.x, round)))
    
    if (!noprint) {
      table_sortie <- kable(final_table, digits = round, format = "markdown")
      cat("\n")
      if (!is.null(title))
        print(title)
      print("The FREQ Procedure")
      print(table_sortie)
      cat("\n\n\n")
    }
    
    return(final_table)
  }
  #' ============================================================
  # H. CAS 2 — UNE VARIABLE + BY → TABLE BIDIMENSIONNELLE (Option B)
  #' ============================================================
  if (length(vars) == 1 && !is.null(by_vars)) {
    var_filas <- by_vars
    var_columnas <- vars
    
    categorias <- freq %>% distinct(!!sym(var_columnas)) %>% pull()
    
    # ---- Frequency ----
    tabla_freq <- freq %>%
      select(all_of(c(var_filas, var_columnas)), Frequency) %>%
      pivot_wider(
        names_from = all_of(var_columnas),
        values_from = Frequency,
        values_fill = 0
      ) %>%
      mutate(Stat = "Frequency") %>%
      relocate(Stat) %>%
      mutate(Total = rowSums(across(all_of(
        as.character(categorias)
      ))))
    
    salida <- tabla_freq
    
    # ---- Percent ----
    if (!nopercent) {
      tabla_percent <- freq %>%
        select(all_of(c(var_filas, var_columnas)), Percent) %>%
        pivot_wider(
          names_from = all_of(var_columnas),
          values_from = Percent,
          values_fill = 0
        ) %>%
        mutate(Stat = "Percent") %>%
        relocate(Stat) %>%
        mutate(Total = rowSums(across(all_of(as.character(categorias)))))
      
      salida <- bind_rows(salida, tabla_percent)
    }
    
    # ---- Row Pct ----
    if (!norow) {
      tabla_row <- freq %>%
        select(all_of(c(var_filas, var_columnas)), RowPercent) %>%
        pivot_wider(
          names_from = all_of(var_columnas),
          values_from = RowPercent,
          values_fill = 0
        ) %>%
        mutate(Stat = "Row Pct") %>%
        relocate(Stat) %>%
        # mutate(Total = rowSums(across(all_of(
        #   as.character(categorias)
        # ))))      
        mutate(Total = NA_real_)
      
      salida <- bind_rows(salida, tabla_row)
    }
    
    # ---- Col Pct ----
    if (!nocol) {
      tabla_col <- freq %>%
        select(all_of(c(var_filas, var_columnas)), ColPercent) %>%
        pivot_wider(
          names_from = all_of(var_columnas),
          values_from = ColPercent,
          values_fill = 0
        ) %>%
        mutate(Stat = "Col Pct") %>%
        relocate(Stat) %>%
        # mutate(Total = rowSums(across(all_of(
        #   as.character(categorias)
        # ))))      
      mutate(Total = NA_real_)
      salida <- bind_rows(salida, tabla_col)
    }
    # ---- Expected & Chi-de-cellule ----
    if (expected || cellchi2) {
      
      # Noms des variables
      var_lignes <- by_vars
      var_colonnes <- vars
      
      # ---- CAS SPÉCIAL SAS : une seule modalité dans var_lignes ----
      if (length(unique(data[[var_lignes]])) == 1) {
        
        # 1) Expected = Frequency (SAS)
        tabla_freq_simple <- freq %>%
          select(all_of(c(var_lignes, var_colonnes)), Frequency) %>%
          pivot_wider(
            names_from = all_of(var_colonnes),
            values_from = Frequency,
            values_fill = 0
          )
        
        expected_mat <- as.matrix(tabla_freq_simple[, -1])   # sans la colonne BY
        cellchi2_mat <- expected_mat * 0                     # tout = 0
        
      } else {
        
        # ---- CAS NORMAL : calcul du chi2 ----
        chi_res <- analyse_chi(data, var_lignes, var_colonnes)
        expected_mat <- chi_res$expected
        cellchi2_mat <- chi_res$cell_chi_square
      }
      
      # ---- Expected ----
      if (expected) {
        table_expected <- as.data.frame.matrix(expected_mat) %>%
          tibble::rownames_to_column(var_lignes) %>%
          mutate(Stat = "Expected") %>%
          relocate(Stat) %>%
          mutate(Total = NA_real_)
        
        salida <- bind_rows(salida, table_expected)
      }
      
      # ---- Chi-de-cellule ----
      if (cellchi2) {
        table_cell <- as.data.frame.matrix(cellchi2_mat) %>%
          tibble::rownames_to_column(var_lignes) %>%
          mutate(Stat = "Cell Chi-Square") %>%
          relocate(Stat) %>%
          mutate(Total = NA_real_)
        
        salida <- bind_rows(salida, table_cell)
      }
    }
    
    
    # Convertir les lignes en caractères pour permettre « Total »
    salida <- salida %>%
      mutate(across(all_of(var_filas), as.character))
    
    # ---- Total per type ----
    tipos <- unique(salida$Stat)
    categorias <- setdiff(names(salida), c("Stat", var_filas, "Total"))
    
    totales_tipo <- list()
    
    for (t in tipos) {
      sub <- salida %>% filter(Stat == t)
      
      fila_total <- sub %>%
        select(all_of(categorias)) %>%
        summarise(across(everything(), ~ ifelse((t %in% c("Frequency", "Percent")),
                                                sum(.x, na.rm = TRUE), NA)))
      
      fila_total <- fila_total %>%
        mutate(
          !!var_filas := "Total",
          Stat = t,
          Total = if (t %in% c("Frequency", "Percent"))
            sum(fila_total, na.rm = TRUE)
          else
            NA
        ) %>%
        relocate(Stat)
      
      totales_tipo[[t]] <- fila_total
    }
    
    final_table <- bind_rows(salida, bind_rows(totales_tipo))
    
    # ---- Ajouter la ligne manquante ----
    if (num_NAs > 0) {
      
      missing_row <- final_table[1, ]
      missing_row[] <- NA
      
      missing_row[[1]] <- "Missing"
      missing_row[[2]] <- as.character(num_NAs)
      
      final_table <- bind_rows(final_table, missing_row)
    }
    
    # ---- Final ----
    final_table <- final_table %>%
      mutate(across(where(is.numeric), ~ round(.x, round))) 
    
    # ---- Final ----
    final_table <- final_table %>%
      mutate(across(where(is.numeric), ~ round(.x, round)))
    
    #' ============================================================
    # I. Statistiques globales (comme PROC FREQ)
    #' ============================================================
    if (chi) {
      
      # Construire la table de contingence
      tab <- table(data[[by_vars]], data[[vars]])
      
      # ---- Chi-Square ----
      chi_test <- suppressWarnings(chisq.test(tab, correct = TRUE))
      
      chi_stats <- tibble::tibble(
        Statistic = c("Chi-Square",
                      "Likelihood Ratio Chi-Square",
                      "Continuity Adj. Chi-Square",
                      "Mantel-Haenszel Chi-Square"),
        DF = chi_test$parameter,
        Value = c(chi_test$statistic,
                  chi_test$statistic,
                  chi_test$statistic,
                  chi_test$statistic),
        Prob = chi_test$p.value
      )
      
      # ---- Mesures d'association ----
      phi <- sqrt(chi_test$statistic / sum(tab))
      cramer <- phi / sqrt(min(nrow(tab), ncol(tab)) - 1)
      cont_coeff <- sqrt(chi_test$statistic / (chi_test$statistic + sum(tab)))
      
      assoc_stats <- tibble::tibble(
        Statistic = c("Phi Coefficient",
                      "Contingency Coefficient",
                      "Cramer's V"),
        DF = NA_real_,
        Value = c(phi, cont_coeff, cramer),
        Prob = NA_real_
      )
      
      # ---- Fisher Exact Test ----
      fisher_stats <- NULL
      if (all(dim(tab) == c(2,2))) {
        ft <- fisher.test(tab)
        fisher_stats <- tibble::tibble(
          Statistic = c("Left-sided Pr <= F",
                        "Right-sided Pr >= F",
                        "Two-sided Pr <= P"),
          Value = c(ft$p.value, ft$p.value, ft$p.value)
        )
      }
      
      # ---- Sample size ----
      sample_size <- tibble::tibble(
        Statistic = "Sample Size",
        Value = sum(tab)
      )
      #' ============================================================
      # chi_tables
      #' ============================================================
      
      # Tabla 1: Chi-Square + Association
      chi_table1 <- bind_rows(chi_stats, assoc_stats)
      # Tabla 2: Fisher + SampleSize 
      if (is.null(fisher_stats)) {
        chi_tables <- list(
          chi_table = chi_table1
        )
      } else {
        chi_tables <- list(
          chi_table = chi_table1,
          ficher_table = fisher_stats)
      }
    }
    # ---- Impression ----
    if (!noprint) {
      table_sortie <- kable(final_table, digits = round, format = "markdown")
      cat("\n")
      if (!is.null(title))
        print(title)
      print("The FREQ Procedure")
      print(table_sortie)
      cat("\n\n\n")
    }
    
    # ---- Retour ----
    if (chi) {
      return(list(
        Table    = final_table,
        ChiStats = chi_tables
      ))
    } else {
      return(final_table)
    }
  }
  
  #' ============================================================
  # I. CAS 3 — VARS ≥ 2 ET AVEC BY (PROC FREQ A2)
  #' ============================================================
  salida <- list()
  
  grupos <- freq %>% group_split(across(all_of(by_vars)))
  valores_by <- freq %>% distinct(across(all_of(by_vars)))
  
  var_filas <- vars[-length(vars)]
  var_columnas <- vars[length(vars)]
  
  for (i in seq_along(grupos)) {
    bloque <- grupos[[i]]
    
    categorias <- bloque %>% distinct(!!sym(var_columnas)) %>% pull()
  
    # ---- Frequency ----
    tabla_freq <- bloque %>%
      select(all_of(vars), Frequency) %>%
      pivot_wider(
        names_from = all_of(var_columnas),
        values_from = Frequency,
        values_fill = 0
      ) %>%
      mutate(Stat = "Frequency") %>%
      relocate(Stat) %>%
      mutate(Total = rowSums(across(all_of(
        as.character(categorias)
      ))))
    
    salida[[i]] <- tabla_freq
  
    # ---- Percent ----
    if (!nopercent) {
      tabla_percent <- bloque %>%
        select(all_of(vars), Percent) %>%
        pivot_wider(
          names_from = all_of(var_columnas),
          values_from = Percent,
          values_fill = 0
        ) %>%
        mutate(Stat = "Percent") %>%
        relocate(Stat) %>%
        mutate(Total = rowSums(across(all_of(
          as.character(categorias)
        ))))
      
      salida[[i]] <- bind_rows(salida[[i]], tabla_percent)
    }
    
    # ---- Row Pct ----
    if (!norow) {
      tabla_row <- bloque %>%
        select(all_of(vars), RowPercent) %>%
        pivot_wider(
          names_from = all_of(var_columnas),
          values_from = RowPercent,
          values_fill = 0
        ) %>%
        mutate(Stat = "Row Pct") %>%
        relocate(Stat) %>%
        # mutate(Total = rowSums(across(all_of(
        #   as.character(categorias)
        # ))))      
        mutate(Total = NA_real_)
      
      salida[[i]] <- bind_rows(salida[[i]], tabla_row)
    }
    
    # ---- Col Pct ----
    if (!nocol) {
      tabla_col <- bloque %>%
        select(all_of(vars), ColPercent) %>%
        pivot_wider(
          names_from = all_of(var_columnas),
          values_from = ColPercent,
          values_fill = 0
        ) %>%
        mutate(Stat = "Col Pct") %>%
        relocate(Stat) %>%
        # mutate(Total = rowSums(across(all_of(
        #   as.character(categorias)
        # ))))      
        mutate(Total = NA_real_)
      
      salida[[i]] <- bind_rows(salida[[i]], tabla_col)
    }
    
    # Convertir les lignes en caractères
    salida[[i]] <- salida[[i]] %>%
      mutate(across(all_of(var_filas), as.character))
    
    # ---- Totaux par type ----
    tipos <- unique(salida[[i]]$Stat)
    categorias <- setdiff(names(salida[[i]]), c("Stat", var_filas, "Total"))
    
    totales_tipo <- list()
    
    for (t in tipos) {
      sub <- salida[[i]] %>% filter(Stat == t)
      
      fila_total <- sub %>%
        select(all_of(categorias)) %>%
        summarise(across(everything(), ~ ifelse(t %in% c("Frequency", "Percent"),
                                                sum(.x, na.rm = TRUE), NA)))
      
      fila_total <- fila_total %>%
        mutate(
          !!var_filas := "Total",
          Stat = t,
          Total = if (t %in% c("Frequency", "Percent"))
            sum(fila_total, na.rm = TRUE)
          else
            NA
        ) %>%
        relocate(Stat)
      
      totales_tipo[[t]] <- fila_total
    }
    
    salida[[i]] <- bind_rows(salida[[i]], bind_rows(totales_tipo))
  }
  
  final_table <- bind_rows(salida, .id = "BY_GROUP")
 
  # ---- Add missing row ----
  if (num_NAs > 0) {
    missing_row <- final_table[1, ] 
    missing_row[1, ] <- NA
    missing_row[[1]] <- "Missing"
    missing_row[[2]] <- ifelse(class(final_table[[2]]) %in% "character", as.character(num_NAs), num_NAs)
    final_table <- bind_rows(final_table, missing_row)
  }
  
  
  #' ============================
  # J. IMPRESSION FINALE UNIQUE
  #' ============================
  final_table <- final_table %>%
    mutate(across(where(is.numeric), ~ round(.x, round)))
  
  if (!noprint) {
    table_sortie <- kable(final_table, digits = round, format = "markdown")
    cat("\n")
    if (!is.null(title))
      print(title)
    print("The FREQ Procedure")
    print(table_sortie)
    cat("\n\n\n")
  }
  
  return(final_table)
}

