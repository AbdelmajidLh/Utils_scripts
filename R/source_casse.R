#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre source_casse
#'  @description
#'  Recherche et exécute un fichier R sans tenir compte de la casse de son nom.
#'  Le chemin réel du répertoire est conservé afin de respecter la casse des
#'  dossiers.
#'  @param fichier Chemin complet du fichier R à exécuter.
#'  @return Exécute le fichier trouvé à l’aide de source(). Une erreur est
#'          générée si aucun fichier ou plusieurs fichiers correspondent.
#' #############################################################################

source_casse <- function(fichier) {
  
  dossier <- dirname(fichier)
  nom_fichier <- basename(fichier)
  
  fichiers <- list.files(
    path = dossier,
    full.names = TRUE
  )
  
  fichier_trouve <- fichiers[
    tolower(basename(fichiers)) == tolower(nom_fichier)
  ]
  
  if (length(fichier_trouve) == 0) {
    stop("Fichier introuvable : ", fichier)
  }
  
  if (length(fichier_trouve) > 1) {
    stop("Plusieurs fichiers correspondent à : ", nom_fichier)
  }
  
  source(fichier_trouve)
}