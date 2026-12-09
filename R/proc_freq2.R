#' #############################################################################################
#' @auteur Abdelmajid 
#' @titre proc_freq
#' @description Cette fonction génère des tableaux de fréquences pour une ou deux variables
#' @param data data.frame contenant les données à analyser
#' @param tables vecteur de caractères contenant le(s) nom(s) de variable(s) à analyser
#' @param title titre pour l'affichage du tableau
#' @param wb Un objet workbook (créé par createWorkbook()) pour l'exportation Excel. Optionnel.
#' @param sheetname Nom de la feuille dans le classeur Excel où exporter les résultats. Requis si 'wb' est fourni.
#' @return Pour une variable: data.frame avec fréquences, pourcentages et cumuls.
#'          Pour deux variables: liste contenant le tableau croisé et les totaux marginaux.
#' @exemple proc_freq(data, "PREST", "Effectifs SASPA avantages servies - 2024 (trimestre 4)")
#' @exemple proc_freq(data, c("PREST", "S_CAR_AV_GRP"), "Effectifs SASPA avantages servies - 2024 (trimestre 4)")
#' ###############################################################################################

proc_freq <- function(data, tables, title = NULL, wb = NULL, sheetname = NULL) {
  
  # Afficher le titre si fourni
  if (!is.null(title)) {
    cat(paste0(title, "\n"))
    cat(rep("=", nchar(title)), "\n\n")
  }
  
  # S'assurer que 'tables' est un vecteur de caractères
  if (!is.character(tables)) {
    stop("L'argument 'tables' doit être un vecteur de caractères (ex: c('var1', 'var2')).")
  }
  
  # Initialiser la variable de résultat
  result_table <- NULL
  
  # Cas 1: Tableau de fréquences pour une seule variable
  if (length(tables) == 1) {
    var1_name <- tables[1]
    var1_sym <- rlang::sym(var1_name) # Utiliser rlang::sym
    
    cat(paste0("Tableau de fréquences pour ", var1_name, " :\n\n"))
    
    freq_table <- data %>%
      group_by(!!var1_sym) %>%
      summarise(
        Frequency = n(),
        .groups = "drop"
      ) %>%
      mutate(
        Percent = round_sas(100 * Frequency / sum(Frequency), unit = 0.01),
        `Cumulative Frequency` = cumsum(Frequency),
        `Cumulative Percent`   = round_sas(
          100 * `Cumulative Frequency` / sum(Frequency),
          unit = 0.01
        )
      )
    
    
    result_table <- freq_table
    print(result_table, row.names = FALSE) # Afficher le tableau pour le cas 1
    
    # Section d'exportation vers le classeur Excel (si fourni)
    if (!is.null(wb)) {
      if (!inherits(wb, "Workbook")) {
        warning("L'argument 'wb' doit être un objet createWorkbook(). Le tableau n'a pas été exporté.")
      } else if (is.null(sheetname)) {
        warning("Le nom de la feuille ('sheetname') est requis pour l'exportation Excel. Le tableau n'a pas été exporté.")
      } else {
        addWorksheet(wb, sheetname)
        
        # Styles harmonieux en bleu (définis une seule fois pour clarté)
        titleStyle <- createStyle(
          fontSize = 14,
          textDecoration = "bold",
          halign = "center",
          fontColour = "#FFFFFF",
          fgFill = "#1E3A8A" # Fond bleu foncé
        )
        
        headerStyle <- createStyle(
          fontSize = 11,
          textDecoration = "bold",
          wrapText = TRUE,
          border = "Bottom",
          halign = "center",
          valign = "center",
          fontColour = "#FFFFFF",
          fgFill = "#3B82F6", # Fond bleu moyen
          borderColour = "#1E3A8A" # Bordure bleu foncé
        )
        
        dataStyle <- createStyle(
          numFmt = "#,##0.00",
          halign = "right",
          fgFill = "#F0F9FF" # Fond bleu très clair
        )
        
        borderStyle <- createStyle(
          border = "TopBottomLeftRight",
          borderColour = "#60A5FA" # Bordure bleu moyen-clair
        )
        
        tab_len <- ncol(freq_table)
        
        # Écrire le titre
        writeData(wb, sheetname, title, startRow = 1, startCol = 1)
        mergeCells(wb, sheetname, cols = 1:tab_len, rows = 1)
        addStyle(wb, sheetname, titleStyle, rows = 1, cols = 1)
        
        # Écrire le tableau dans la feuille de calcul
        row_idx <- 5
        
        n_rows <- nrow(freq_table)
        
        writeData(wb, sheetname, freq_table, startRow = row_idx, startCol = 1, colNames = TRUE)
        addStyle(wb, sheetname, headerStyle, rows = row_idx, cols = 1:tab_len, gridExpand = TRUE)
        addStyle(wb, sheetname, dataStyle, rows = (row_idx + 1):(row_idx + n_rows), cols = 1:tab_len, gridExpand = TRUE)
        addStyle(wb, sheetname, borderStyle, rows = (row_idx + 1):(row_idx + n_rows), cols = 1:tab_len, gridExpand = TRUE)
        message(paste0("Le tableau de fréquences a été exporté vers la feuille '", sheetname, "' dans le classeur Excel."))
        
        setColWidths(wb, sheetname, cols = 1:tab_len, widths = rep(20, tab_len))
      }
    }
    
  } else if (length(tables) == 2) { # Cas 2: Tableau de contingence (croisé) pour deux variables
    var1_name <- tables[1]
    var2_name <- tables[2]
    var1_sym <- rlang::sym(var1_name) # Utiliser rlang::sym
    var2_sym <- rlang::sym(var2_name) # Utiliser rlang::sym
    
    title2 <- paste0("Tableau de fréquences pour ", var1_name, " par ", var2_name, " :\n\n")
    cat(title2)
    
    cross_tab <- data %>%
      # Important: Convertir var1 en caractère *avant* le regroupement et le pivotement
      # pour assurer la compatibilité avec la chaîne "Total" plus tard.
      mutate(!!var1_sym := as.character(!!var1_sym)) %>%
      group_by(!!var1_sym, !!var2_sym) %>%
      summarise(Frequency = n(), .groups = "drop") %>%
      pivot_wider(
        names_from = !!var2_sym,
        values_from = Frequency,
        values_fill = 0
      )
    
    # Ajouter une colonne 'Total' pour les sommes par ligne
    cross_tab <- cross_tab %>%
      mutate(Total = rowSums(select(., -!!var1_sym)))
    
    # Créer une ligne 'Total' pour les sommes par colonne
    total_row <- cross_tab %>%
      summarise(
        !!var1_sym := "Total", # Étiqueter la ligne "Total"
        across(-!!var1_sym, sum)
      )
    
    # Combiner le tableau croisé avec la ligne "Total"
    result_table <- bind_rows(cross_tab, total_row)
    
    print(result_table, row.names = FALSE)
    
    # Section d'exportation vers le classeur Excel (si fourni)
    if (!is.null(wb)) {
      if (!inherits(wb, "Workbook")) {
        warning("L'argument 'wb' doit être un objet createWorkbook(). Le tableau n'a pas été exporté.")
      } else if (is.null(sheetname)) {
        warning("Le nom de la feuille ('sheetname') est requis pour l'exportation Excel. Le tableau n'a pas été exporté.")
      } else {
        addWorksheet(wb, sheetname)
        
        # Styles harmonieux en bleu (définis une seule fois pour clarté)
        titleStyle <- createStyle(
          fontSize = 14,
          textDecoration = "bold",
          halign = "center",
          fontColour = "#FFFFFF",
          fgFill = "#1E3A8A" # Fond bleu foncé
        )
        
        headerStyle <- createStyle(
          fontSize = 11,
          textDecoration = "bold",
          wrapText = TRUE,
          border = "Bottom",
          halign = "center",
          valign = "center",
          fontColour = "#FFFFFF",
          fgFill = "#3B82F6", # Fond bleu moyen
          borderColour = "#1E3A8A" # Bordure bleu foncé
        )
        
        dataStyle <- createStyle(
          numFmt = "#,##0.00",
          halign = "right",
          fgFill = "#F0F9FF" # Fond bleu très clair
        )
        
        borderStyle <- createStyle(
          border = "TopBottomLeftRight",
          borderColour = "#60A5FA" # Bordure bleu moyen-clair
        )
        
        tab_len <- ncol(result_table)
        
        # Écrire le titre principal
        writeData(wb, sheetname, title, startRow = 1, startCol = 1)
        mergeCells(wb, sheetname, cols = 1:tab_len, rows = 1)
        addStyle(wb, sheetname, titleStyle, rows = 1, cols = 1)
        
        # Écrire le titre de la table
        writeData(wb, sheetname, title2, startRow = 3, startCol = 1)
        mergeCells(wb, sheetname, cols = 1:tab_len, rows = 3)
        addStyle(wb, sheetname, headerStyle, rows = 3, cols = 1)
        
        # Écrire la première variable (axe X)
        writeData(wb, sheetname, var1_name, startRow = 4, startCol = 1)
        mergeCells(wb, sheetname, cols = 1, rows = 4:5)
        addStyle(wb, sheetname, headerStyle, rows = 4, cols = 1)
        
        # Écrire la seconde variable (axe Y)
        writeData(wb, sheetname, var2_name, startRow = 4, startCol = 2)
        mergeCells(wb, sheetname, cols = 2:tab_len, rows = 4)
        addStyle(wb, sheetname, headerStyle, rows = 4, cols = 2)
        
        # Écrire le tableau dans la feuille de calcul
        row_idx <- 5
        
        n_rows <- nrow(result_table)
        
        writeData(wb, sheetname, result_table, startRow = row_idx, startCol = 1, colNames = TRUE)
        addStyle(wb, sheetname, dataStyle, rows = row_idx:(row_idx + n_rows), cols = 1:tab_len, gridExpand = TRUE)
        addStyle(wb, sheetname, borderStyle, rows = row_idx:(row_idx + n_rows), cols = 1:tab_len, gridExpand = TRUE)
        message(paste0("Le tableau de fréquences a été exporté vers la feuille '", sheetname, "' dans le classeur Excel."))
        
        setColWidths(wb, sheetname, cols = 1:tab_len, widths = rep(20, tab_len))
      }
    }
  } else {
    stop("L'argument 'tables' doit contenir un ou deux noms de variable.")
  }
  
  invisible(result_table)
}
round_sas <- function(x, unit = 0.01) {
  floor(x / unit + 0.5) * unit
}