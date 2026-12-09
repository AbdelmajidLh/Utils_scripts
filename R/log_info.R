#' #############################################################################
#' @auteur   Abdelmajid 
#' @titre    log_info
#' @description
#'   Affiche un message d'information dans la console avec un horodatage.
#'   Permet de logguer des messages avec la date et l'heure actuelles.
#' @param ... Une ou plusieurs chaînes de caractères ou objets à concaténer dans le message.
#' @return Aucun retour, affiche simplement le message dans la console.
#' #############################################################################

log_info <- function(...) {
  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  message <- paste0(timestamp, " - ", paste(..., collapse = " "))
  
  # Affichage à l’écran
  cat(message, "\n")
}