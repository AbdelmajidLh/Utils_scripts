#' ############################################################################################# 
#'  @auteur Abdelmajid 
#'  @titre lance_version 
#'  @description Cette fonction retrouve la version désirée d'un fichier gdg
#'  @param paramgdg chaine de caractères contenant le nom de la variable a définir et
#'  le chemin vers le fichier gdg
#'  @param shell_dir chemin vers le shell
#'  @return créer dans l'environnement global une variable contenant le chemin vers la version 
#'  désiré du fichier gdg passé en paramètre
#'  @exemple exec("edition /opt/imsa/data/sprint2/cotisation/DONNEES/FICHIERS/Z_PRODUCTION/DMSASISA.RSAL.RSRETA0Q_anonym(0)")
#'  ###############################################################################################

btoutils <- Sys.getenv("BTOUTILS")
shell_dir <- file.path(btoutils, "shell")

exec <- function(paramgdg) {
  
  for (nbfic in 0:20) {
    
    if (nbfic == 0) {
      flogique <- strsplit(paramgdg, " ")[[1]][1]
      fic <- strsplit(strsplit(paramgdg, " ")[[1]], "\\(")[[1]][1]
      ver <- strsplit(strsplit(paramgdg, "\\)")[[1]], "\\(")[[1]][2]
    } else {
      if (nchar(paramgdg) == 0) {
        nbfic <- 21
      } else {
        flogique <- strsplit(paramgdg, " ")[[1]][1]
        fic <- strsplit(strsplit(paramgdg, " ")[[1]], "\\(")[[1]][1]
        ver <- strsplit(strsplit(paramgdg, "\\)")[[1]], "\\(")[[1]][2]
      }
    }
    
    shell_script <- file.path(shell_dir, "QNWC18.sh")
    cmd <- paste(shell_script, fic, ver)
    
    # mettre le chemin complet vers le shell
    filen <- system(cmd, intern = TRUE)
  }
  
  assign(flogique, filen, envir = .GlobalEnv)
}