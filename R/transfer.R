#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre export_excel_like
#'  @description Fonction d'export. Programme de conversion d’une table R en fichier texte, simulant la macro SAS %excel
#'  Ce script écrit explicitement les noms de colonnes puis les lignes de données, séparées par.
#'  pgm :  OUTILS/X_COMMUN/TRANSFER.R
#'  @param entree : un data.frame à exporter
#'  @param fichier : chemin du fichier de sortie
#'  @return Un fichier texte contenant les noms de colonnes et les valeurs ligne par ligne, séparées par ";"
#' #############################################################################

export_excel_like <- function(entree, fichier) {
  
  con <- file(fichier, open = "w", encoding = "UTF-8")
  
  writeLines(paste(names(entree), collapse = ";"), con)
  
  apply(entree, 1, function(row) {
    writeLines(paste(row, collapse = ";"), con)
  })
  
  close(con)
}
