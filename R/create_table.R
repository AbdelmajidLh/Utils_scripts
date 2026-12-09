library(openxlsx)
library(data.table)
library(purrr)
library(dplyr)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre create_table
#'  @description Cette fonction écrit un tableau dans une feuille Excel en appliquant
#'               des styles personnalisés, des titres, des fusions de cellules et
#'               des ajustements de largeur de colonnes. Elle utilise le package openxlsx.
#'  @param wb Un objet Workbook dans lequel écrire les données.
#'  @param df Un data frame à insérer dans la feuille.
#'  @param sheet Nom de la feuille cible.
#'  @param row_ini Ligne de départ pour l’écriture.
#'  @param col_ini Colonne de départ pour l’écriture.
#'  @param col_names Noms de colonnes personnalisés (optionnel).
#'  @param title Titre(s) à insérer au-dessus du tableau.
#'  @param title_style Style à appliquer au titre (Name in styles function).
#'  @param header_style Style à appliquer à l’en-tête du tableau (Name in styles function).
#'  @param gridLines Affichage des lignes de grille.
#'  @param default_style_cols Style par défaut pour toutes les colonnes (Name in styles function).
#'  @param cols_style Liste de styles spécifiques par colonne. The name of these styles must be included in styles function output.
#'                    Example: cols_style = list(header_style = c(1,2), numeric_style = c(3,4))
#'  @param merge_cols_by_values Colonnes sur lesquelles appliquer une fusion hiérarchique
#'                              verticale lorsque des valeurs répétées sont détectées.
#'  @param merge_rows Lignes à fusionner horizontalement.
#'                    Example: merge_rows = list(c(1,2,4))
#'  @param merge_cols Colonnes à fusionner verticalement.
#'                    Example: merge_cols = list(c(1,2,4))
#'  @param styles Liste de styles à utiliser.
#'  @param col_names_in_table Indique si les noms de colonnes doivent être écrits
#'                            dans le tableau.
#'  @param adjust_col_widths Indique si la largeur des colonnes doit être ajustée automatiquement.
#'  @return Rien (effet de bord : écrit dans le fichier Excel).
#' #############################################################################


create_table <- function(wb, df, sheet = "table", row_ini = 1, col_ini = 1, col_names = NULL, title = NULL, 
                         title_style = "title_style", header_style = "header_style",
                         gridLines = FALSE, default_style_cols = "numeric_style", cols_style = NULL,
                         merge_cols_by_values = NULL, merge_rows = NULL, merge_cols = NULL, styles = styles(),
                         col_names_in_table = TRUE, adjust_col_widths = TRUE) {
  
  if (sheet %notin% sheets(wb)) {
    addWorksheet(wb, sheet)
  }
  
  # Title
  if (!is.null(title)) {
    map(title, ~ {
      writeData(wb, sheet, .x, startCol = col_ini, startRow = row_ini)
      
      if (!is.null(title_style)) {
        addStyle(wb, sheet, styles[[title_style]], rows = row_ini, cols = col_ini)
      }
      
      row_ini <<- row_ini + 1
    }) %>% invisible()
    
    row_ini <- row_ini + 1
  }
  
  # Table
  writeData(wb, sheet, df, startCol = col_ini, startRow = row_ini, headerStyle = styles[[header_style]], colNames = col_names_in_table)
  
  if (!is.null(col_names)) {
    writeData(wb, sheet, rbind(col_names), startCol = col_ini, startRow = row_ini, headerStyle = styles[[header_style]], colNames = FALSE)
  }
  
  # Merge
  if (!is.null(merge_cols_by_values)) {
    merge_cols_by_values_function(wb, sheet, df, merge_cols_by_values, row_ini, col_ini)
  }
  
  if (!is.null(merge_rows)) {
    merge_raws_function(wb, sheet, merge_rows, row_ini, col_ini)
  }
  
  if (!is.null(merge_cols)) {
    merge_cols_function(wb, sheet, merge_cols, row_ini, col_ini)
  }

  # Default style
  if (!col_names_in_table) {
    addStyle(wb, sheet, styles[[default_style_cols]], rows = (row_ini):(row_ini+nrow(df)-1), col_ini:(ncol(df) + col_ini - 1), gridExpand = TRUE)
  } else {
    addStyle(wb, sheet, styles[[default_style_cols]], rows = (row_ini+1):(row_ini+nrow(df)), col_ini:(ncol(df) + col_ini - 1), gridExpand = TRUE)
  }
  
  if (!is.null(cols_style)) {
    
    map2(names(cols_style), cols_style, function(style_col, cols_position) {
      map(cols_position, function(col_position) {
        addStyle(wb, sheet, styles[[style_col]], rows = (row_ini+1):(row_ini+nrow(df)), col_position + col_ini - 1, gridExpand = TRUE)
      }) %>% invisible
    }) %>% invisible
  }
  
  if (adjust_col_widths)  adjust_column_widths(wb, sheet, df, col_ini, row_ini, col_names)
  showGridLines(wb, sheet, showGridLines = gridLines)
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre styles
#'  @description Définit et retourne une liste de styles personnalisés pour l’écriture
#'               dans des feuilles Excel avec le package openxlsx.
#'  @return Une liste contenant des objets de style : title_style, numeric_style, header_style.
#'  #############################################################################

styles <- function() {
  
  title_style <- createStyle(
    fontSize = 12, 
    textDecoration = c("bold", "italic"), 
    fontColour = "#00008B", 
    halign = "left",
    valign = "center"
  )
  
  numeric_style <- createStyle(
    border = c("bottom", "top", "left", "right"), 
    borderColour = "#D3D3D3",
    numFmt = "0.00",
    valign = "center",
    halign = "center"
  )
  
  numeric_style_4d <- createStyle(
    border = c("bottom", "top", "left", "right"), 
    borderColour = "#D3D3D3",
    numFmt = "0.0000",
    valign = "center",
    halign = "center"
  )
  
  numeric_style_3d <- createStyle(
    border = c("bottom", "top", "left", "right"), 
    borderColour = "#D3D3D3",
    numFmt = "0.000",
    valign = "center",
    halign = "center"
  )
  
  header_style <- createStyle(
    fgFill = "#E6F2FA",   
    textDecoration = "bold",
    fontColour = "#00008B",
    border = c("bottom", "top", "left", "right"), 
    borderColour = "#D3D3D3", 
    halign = "center",
    valign = "center"
  )
  
  numeric_style_no_decimals <- createStyle(
    border = c("bottom", "top", "left", "right"), 
    borderColour = "#D3D3D3",
    numFmt = "0",
    valign = "center",
    halign = "center"
  )
  
  title_style_center_underline <- createStyle(
    fontSize = 12,
    textDecoration = c("bold", "underline"),
    halign = "center",
    valign = "center",
    fontColour = "#00008B"
  )
  
  title_style_left_underline <- createStyle(
    fontSize = 12,
    textDecoration = c("bold", "underline"),
    halign = "left",
    valign = "center",
    fontColour = "#00008B"
  )
  
  numeric_thousands_int <- createStyle(
    border = c("bottom", "top", "left", "right"), 
    borderColour = "#D3D3D3",
    numFmt = "#,##0",
    valign = "center",
    halign = "right"
  )
  
  header_style_darker_left <- createStyle(
    fgFill = "#A1CAF1",   
    textDecoration = "bold",
    fontColour = "#00008B",
    border = c("bottom", "top", "left", "right"), 
    borderColour = "#D3D3D3", 
    halign = "left",
    valign = "center"
  )
  
  header_style_darker_center <- createStyle(
    fgFill = "#A1CAF1",   
    textDecoration = "bold",
    fontColour = "#00008B",
    border = c("bottom", "top", "left", "right"), 
    borderColour = "#D3D3D3", 
    halign = "center",
    valign = "center"
  )
  
  header_style_lighter <- createStyle(
    fgFill = "#EDF2F9",   
    textDecoration = "bold",
    fontColour = "#00008B",
    border = c("bottom", "top", "left", "right"), 
    borderColour = "#D3D3D3", 
    halign = "left",
    valign = "center"
  )
  
  style_bold_blue <- createStyle(
    fontColour    = "#0000FF",
    textDecoration = "bold",
    border = c("bottom", "top", "left", "right"), 
    borderColour = "#D3D3D3", 
    numFmt = "#,##0",
    halign = "right",
    valign = "center"
  )
  
  styles <- list(
    title_style   = title_style, 
    numeric_style = numeric_style, 
    header_style  = header_style,
    numeric_style_no_decimals    = numeric_style_no_decimals,
    title_style_center_underline = title_style_center_underline,
    title_style_left_underline   = title_style_left_underline,
    numeric_thousands_int        = numeric_thousands_int,
    header_style_darker_left     = header_style_darker_left,
    header_style_darker_center   = header_style_darker_center,
    header_style_lighter = header_style_lighter,
    style_bold_blue      = style_bold_blue,
    numeric_style_4d = numeric_style_4d,
    numeric_style_3d = numeric_style_3d
  )
  
  return(styles)
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre merge_cols_by_values_function
#'  @description Fusionne les cellules verticalement dans les colonnes spécifiées
#'               lorsque les valeurs sont identiques, après avoir concaténé les colonnes.
#'  @param wb Un objet Workbook.
#'  @param sheet Nom de la feuille cible.
#'  @param data Le data frame à traiter.
#'  @param cols Indices des colonnes à fusionner.
#'  @param row_ini Ligne de départ.
#'  @param col_ini Colonne de départ.
#'  @return Rien (effet de bord : fusionne les cellules dans le fichier Excel).
#'  #############################################################################

merge_cols_by_values_function <- function(wb, sheet, data, cols, row_ini, col_ini) {
  
  col_names <- names(data)[cols[1]:cols[2]]
  
  for (i in length(cols):1) {
    col_name <- names(data)[cols[i]]
    cols_merge <- names(data)[cols[1]:cols[i]]
    data <- data %>%
      rowwise() %>% 
      mutate(
        !!paste0(col_name) := paste0(!!!syms(c(cols_merge)), collapse = "-")
      ) %>% 
      ungroup()
  }
  
  map(cols, function(col_indexes) {
    
    values_tab <- data %>% 
      select(all_of(col_indexes)) %>% 
      setNames("values") %>% 
      mutate(
        index = row_number()
      )
    
    unique_values <- unique(values_tab$values)
    map(unique_values, ~ {
      rows_to_merge <- values_tab %>% 
        filter(values %in% .x) %>% 
        pull(index) + row_ini
      
      if (length(rows_to_merge) > 1) mergeCells(wb, sheet, col_indexes + col_ini - 1, rows_to_merge)
    }) %>% invisible()
  }) %>% invisible()
  
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre merge_raws_function
#'  @description Fusionne horizontalement les cellules sur une ligne donnée entre
#'               deux colonnes, selon les instructions fournies.
#'  @param wb Un objet Workbook.
#'  @param sheet Nom de la feuille cible.
#'  @param merge_cols Liste contenant les informations de fusion : ligne, colonne début, colonne fin.
#'  @param row_ini Ligne de départ.
#'  @param col_ini Colonne de départ.
#'  @return Rien (effet de bord : fusionne les cellules dans le fichier Excel).
#'  #############################################################################

merge_raws_function <- function(wb, sheet, merge_cols, row_ini, col_ini) {
  
  # Lire les données de la feuille pour connaître le nombre total de colonnes
  sheet_data <- openxlsx::readWorkbook(wb, sheet = sheet)
  max_col <- ncol(sheet_data)  # Nombre maximum de colonnes disponibles
  
  # Parcourir chaque élément de la liste 'rows_to_merge'
  for (merge_info in merge_cols) {
    
    # Extraire les informations : numéro de ligne, colonne de début, colonne de fin
    ligne <- merge_info[1]
    col_debut <- merge_info[2] + col_ini - 1
    col_fin <- merge_info[3] + col_ini - 1
    
    # Si la colonne de fin est infinie ou trop grande, on la remplace par la dernière colonne
    if (is.infinite(col_fin) || col_fin > max_col) {
      col_fin <- max_col + col_ini - 1
    }
    
    # Appliquer le merge sur la ligne spécifiée et les colonnes indiquées
    mergeCells(wb, sheet, cols = col_debut:col_fin, rows = ligne + row_ini)
  }
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre merge_cols_function
#'  @description Fusionne verticalement les cellules dans une colonne donnée entre
#'               deux lignes, selon les instructions fournies.
#'  @param wb Un objet Workbook.
#'  @param sheet Nom de la feuille cible.
#'  @param merge_cols Liste contenant les informations de fusion : colonne, ligne début, ligne fin.
#'  @param row_ini Ligne de départ.
#'  @param col_ini Colonne de départ.
#'  @return Rien (effet de bord : fusionne les cellules dans le fichier Excel).
#'  #############################################################################

merge_cols_function <- function(wb, sheet, merge_cols, row_ini, col_ini) {
  
  # Lire les données de la feuille pour connaître le nombre total de lignes
  sheet_data <- openxlsx::readWorkbook(wb, sheet = sheet)
  max_row <- nrow(sheet_data)  # Nombre maximum de lignes disponibles
  
  # Parcourir chaque élément de la liste 'merge_cols'
  for (merge_info in merge_cols) {
    
    # Extraire les informations : numéro de colonne, ligne de début, ligne de fin
    col <- merge_info[1] + col_ini - 1
    row_debut <- merge_info[2] + row_ini
    row_fin <- merge_info[3] + row_ini
    
    # Si la ligne de fin est infinie ou trop grande, on la remplace par la dernière ligne
    if (is.infinite(row_fin) || row_fin > max_row + row_ini) {
      row_fin <- max_row + row_ini - 1
    }
    
    # Appliquer la fusion sur la colonne spécifiée et les lignes indiquées
    mergeCells(wb, sheet, cols = col, rows = row_debut:row_fin)
  }
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre adjust_column_widths
#'  @description Ajuste automatiquement la largeur des colonnes dans une feuille Excel
#'               en fonction de la longueur maximale des données et des noms de colonnes.
#'  @param wb Un objet Workbook.
#'  @param sheet Nom de la feuille cible.
#'  @param data Le data frame dont les colonnes doivent être ajustées.
#'  @param col_ini Colonne de départ dans la feuille.
#'  @param row_ini Ligne de départ.
#'  @param col_names Noms de colonnes personnalisés à prendre en compte pour le
#'                   calcul des largeurs (optionnel).
#'  @return Rien (effet de bord : ajuste les colonnes dans le fichier Excel).
#' #############################################################################


adjust_column_widths <- function(wb, sheet, data, col_ini, row_ini, col_names = NULL) {
  
  for (i in seq_along(data)) {
    
    # Nom de la colonne
    col_name <- names(data)[i]
    
    if (!is.null(col_names) && !is.na(col_names[i])) {
      col_name <- col_names[i]
    }
    
    # Convertir toutes les données en texte pour mesurer leur longueur
    col_text <- as.character(data[[i]])
    
    # Calculer la longueur maximale entre le nom et les données
    max_len <- max(nchar(c(col_name, col_text)), na.rm = TRUE)
    
    # Estimer la largeur (ajuster le multiplicateur si nécessaire)
    est_width <- max_len * 1.2
    
    # Définir la largeur estimée pour la colonne correspondante
    openxlsx::setColWidths(wb, sheet = sheet, cols = i + col_ini - 1, widths = est_width)
  }
}
