library(openxlsx)
library(purrr)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre proc_print
#'  @description
#'  Reproduit un équivalent de PROC PRINT de SAS dans un fichier Excel en écrivant
#'  un tableau formaté avec titres, en-têtes stylés et données, en utilisant le
#'  package openxlsx. La fonction applique des styles harmonisés et gère la mise
#'  en page de manière SAS-like.
#'  @param wb Un objet Workbook openxlsx dans lequel écrire les résultats.
#'  @param print_data Un data.frame contenant les données à imprimer.
#'  @param sheetname Nom de la feuille Excel cible.
#'  @param var Vecteur des variables à afficher dans le tableau.
#'  @param id Variable(s) identifiant(s) des lignes (équivalent ID de SAS).
#'  @param title Titre principal du tableau.
#'  @return Rien (effet de bord : écrit une feuille formatée dans le classeur Excel).
#' #############################################################################

proc_print <- function(
    wb,
    print_data,
    sheetname,
    var,
    id,
    title) {
  # ---- Créer le classeur et les styles ----
  addWorksheet(wb, sheetname)


  # Styles harmonieux en bleu
  titleStyle <- createStyle(
    fontSize = 14,
    textDecoration = "bold",
    halign = "center",
    fontColour = "#FFFFFF",
    fgFill = "#1E3A8A" # Fond bleu foncé
  )

  subtitleStyle <- createStyle(
    fontSize = 12,
    textDecoration = "bold",
    halign = "left",
    fontColour = "#1E3A8A", # Texte bleu foncé
    fgFill = "#DBEAFE" # Fond bleu clair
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

  sumStyle <- createStyle(
    numFmt = "#,##0.00",
    halign = "right",
    textDecoration = "bold",
    fontColour = "#1E3A8A", # Texte bleu foncé
    fgFill = "#BFDBFE" # Fond bleu clair
  )

  borderStyle <- createStyle(
    border = "TopBottomLeftRight",
    borderColour = "#60A5FA" # Bordure bleu moyen-clair
  )

  # ---- Ligne d'en-tête avec les étiquettes style SAS ----
  header_labels <- c(id, var)
  tab_len <- length(header_labels)

  # ---- Écrire le titre ----
  writeData(wb, sheetname, title, startRow = 1, startCol = 1)
  mergeCells(wb, sheetname, cols = 1:tab_len, rows = 1)
  addStyle(wb, sheetname, titleStyle, rows = 1, cols = 1)

  # Décommenter pour ajouter l'option des infos du programme avec :
  # if (rstudioapi::isAvailable()) {
  #   path <- rstudioapi::getSourceEditorContext()$path
  #   file_name <- basename(path)
  # }
  # prog_info <- paste(sprintf(
  #   "Programme R utilisé: %s; Lancé le %s par %s;  Année %d  ", file_name,
  #   format(Sys.Date(), "%d-%b-%Y"), Sys.info()["user"], annee
  # ))

  # writeData(wb, sheetname, prog_info, startRow = 3, startCol = 1) # Informations du programme
  # mergeCells(wb, sheetname, cols = 1:6, rows = 3)
  # addStyle(wb, sheetname, subtitleStyle, rows = 3, cols = 1)

  map2(header_labels, 1:tab_len, ~ {
    writeData(wb, sheetname, .x, startRow = 5, startCol = .y)
  }) %>% invisible()

  addStyle(wb, sheetname, headerStyle, rows = 5, cols = 1:tab_len, gridExpand = TRUE)

  # ---- Écrire les données groupées ----
  row_idx <- 6

  n_rows <- nrow(print_data)

  writeData(wb, sheetname, print_data, startRow = row_idx, startCol = 1, colNames = FALSE)

  addStyle(wb, sheetname, dataStyle, rows = row_idx:(row_idx + n_rows - 1), cols = 1:tab_len, gridExpand = TRUE)
  addStyle(wb, sheetname, borderStyle, rows = row_idx:(row_idx + n_rows - 1), cols = 1:tab_len, gridExpand = TRUE)

  # ---- Formatage final ----
  setColWidths(wb, sheetname, cols = 1:tab_len, widths = rep(20, tab_len))

  setColWidths(wb, sheetname, cols = 1:tab_len, widths = rep(20, tab_len))
}
