#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre r_date_to_sas
#'  @description Cette fonction convertit une date R en entier SAS (nombre de jours depuis 1960-01-01).
#'  @param r_date Date en R ou chaîne de caractères.
#'  @param format Format optionnel pour convertir les chaînes en Date.
#'  @return Un entier correspondant au nombre de jours depuis l'époque SAS.
#' #############################################################################
r_date_to_sas <- function(r_date, format = NULL) {
  # Définir l'époque SAS (1er janvier 1960)
  sas_epoch <- as.Date("1960-01-01")
  
  # Si l'entrée est une chaîne de caractères et qu'un format est fourni,
  # la convertir d'abord en objet Date de R.
  if (is.character(r_date) && !is.null(format)) {
    # Gestion spéciale pour le format "%Y%m" afin de garantir la présence d'un jour pour as.Date
    if (format == "%Y%m") {
      # Ajouter "01" pour le traiter comme le premier jour du mois
      r_date <- paste0(r_date, "01")
      # Modifier le format pour inclure le jour
      format <- "%Y%m%d"
    }
    r_date <- as.Date(r_date, format = format)
  } else if (is.character(r_date) && is.null(format)) {
    # Si c'est une chaîne mais sans format fourni, as.Date tentera de deviner.
    # Cela peut donner NA si le format n'est pas standard.
    warning("La date fournie est une chaîne mais aucun 'format' n'a été donné.
            Tentative d'analyse avec le comportement par défaut de 'as.Date()', ce qui peut produire NA.")
    r_date <- as.Date(r_date)
  }
  # Si r_date est déjà un objet Date, ou s'il a été converti ci-dessus, poursuivre.
  
  # Calculer la différence en jours
  # as.numeric() convertit l'objet difftime en valeur numérique (en jours par défaut pour les dates)
  sas_integer <- as.numeric(r_date - sas_epoch)
  
  return(sas_integer)
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre sas_date_to_r
#'  @description Cette fonction convertit un entier SAS en date R.
#'  @param sas_integer Nombre de jours depuis l'époque SAS.
#'  @return Un objet Date en R.
#' #############################################################################
sas_date_to_r <- function(sas_integer) {
  # Définir l'époque SAS (1er janvier 1960)
  sas_epoch <- as.Date("1960-01-01")
  
  # Ajouter l'entier SAS (nombre de jours) à la date d'origine
  # as.Date() garantit que le résultat est un objet Date
  r_date <- sas_epoch + sas_integer
  
  return(r_date)
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre string_to_r_date
#'  @description Cette fonction convertit une chaîne de caractères en date R.
#'  @param date_string Chaîne contenant la date.
#'  @param format Format de la date.
#'  @return Un objet Date en R.
#' #############################################################################
string_to_r_date <- function(date_string, format = NULL) {
  # Créer une copie locale du format pour éventuellement le modifier
  current_format <- format
  current_date_string <- date_string
  
  if (!is.null(current_format)) {
    # Gestion spéciale pour le format "%Y%m" afin de garantir la présence d'un jour pour as.Date
    if (current_format == "%Y%m") {
      # Ajouter "01" pour le traiter comme le premier jour du mois
      current_date_string <- paste0(current_date_string, "01")
      # Modifier le format pour inclure le jour
      current_format <- "%Y%m%d"
    }
  } else {
    # Si aucun format n'est fourni, as.Date tentera de deviner.
    # Cela peut donner NA si le format n'est pas standard.
    warning("Aucun 'format' n'a été fourni. Tentative d'analyse avec le comportement par défaut de 'as.Date()', ce qui peut produire NA.")
  }
  
  # Tentative de conversion de la chaîne en utilisant le format (éventuellement modifié)
  r_date <- as.Date(current_date_string, format = current_format)
  
  return(r_date)
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre format_sas_date
#'  @description Cette fonction formate une date en chaîne de caractères adaptée aux noms de variables.
#'  @param date_obj Objet Date en R.
#'  @return Une chaîne de caractères formatée.
#' #############################################################################
# Formater les dates en chaînes adaptées pour les noms de data frame
format_sas_date <- function(date_obj) {
  format(date_obj, "%d%b%Y")
}
