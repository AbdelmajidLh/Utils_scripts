#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre read_sas7bdat_rds_input
#'  @description
#'  Lit un fichier d’entrée au format SAS (.sas7bdat) ou R (.rds) et retourne
#'  les données sous forme de data.frame avec les noms de variables en majuscules,
#'  reproduisant le comportement courant des lectures SAS.
#'  @param file_path Chemin vers un fichier .sas7bdat ou .rds.
#'  @return Un data.frame contenant les données lues avec les noms de colonnes
#'          convertis en majuscules.
#' #############################################################################

read_sas7bdat_rds_input <- function(file_path) {
  # On vérifie d'abord si le fichier dispose d'une extention .sas7bdat
  if (grepl("\\.sas7bdat$", file_path, ignore.case = TRUE)) {
    # On charge la librarie haven dans ce cas
    if (!requireNamespace("haven", quietly = TRUE)) {
      stop("The 'haven' package is required to read SAS files but is not installed.")
    }
    library(haven) # Load the haven library
    # On lit le fichier .sas7bdat en utilisant read_sas
    data <- read_sas(file_path) %>% rename_with(toupper)
  } else if (grepl("\\.rds$", file_path, ignore.case = TRUE)) {
    # Sinon on vérifie que le fichier est bien un .rds
    # Et on le lit en utilisant la fonction readRDS
    data <- readRDS(file_path) %>% rename_with(toupper)
  } else {
    # Si le fichier n'est ni un .rds ou un .sas7bdat, on arrête le script
    stop("Input provided is neither a .rds nor a .sas7bdat file")
  }
  return(data)
}