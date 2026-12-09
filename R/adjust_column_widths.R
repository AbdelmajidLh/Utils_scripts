#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre adjust_column_widths
#'  @description Ajuste automatiquement la largeur des colonnes dans une feuille
#'               Excel (openxlsx) en fonction de la longueur des noms de colonnes et des données.
#'  @param wb Objet Workbook Excel créé avec openxlsx.
#'  @param sheet Nom de la feuille Excel où ajuster les largeurs de colonnes.
#'  @param data Data.frame contenant les données dont on veut ajuster les colonnes.
#' #############################################################################

adjust_column_widths <- function(wb, sheet, data) {
  for (i in seq_along(data)) {
    # Nom de la colonne
    col_name <- names(data)[i]
    
    # Convertir toutes les données en texte pour mesurer leur longueur
    col_text <- as.character(data[[i]])
    
    # Calculer la longueur maximale entre le nom et les données
    max_len <- max(nchar(c(col_name, col_text)), na.rm = TRUE)
    
    # Estimer la largeur (ajuster le multiplicateur si nécessaire)
    est_width <- max_len * 1.2
    
    # Définir la largeur estimée pour la colonne correspondante
    openxlsx::setColWidths(wb, sheet = sheet, cols = i, widths = est_width)
  }
}
