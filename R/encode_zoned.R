#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre encode_zoned
#'  @description
#'  Encode un vecteur numérique en format zoned decimal SAS (overpunch).
#'  Cette fonction convertit des valeurs numériques en chaînes de caractères
#'  utilisant la notation overpunch de SAS, en tenant compte du signe, de la
#'  largeur totale et du nombre de décimales.
#'  @param x Un vecteur numérique à encoder.
#'  @param width Largeur totale du champ encodé (nombre de caractères).
#'  @param decimal_places Nombre de décimales à conserver lors de l’encodage.
#'  @return Un vecteur de caractères contenant les valeurs encodées en format
#'          zoned decimal SAS.
#' #############################################################################

encode_zoned <- function(x, width, decimal_places = 2) {
  # Nettoyage et gestion des NAs
  x[is.na(x)] <- 0
  
  # Étape 1 : Mise à l'échelle pour les décimales
  scaled <- round(x * 10^decimal_places)
  
  # Étape 2 : Extraire le dernier chiffre
  last_digit <- abs(scaled) %% 10
  
  # Étape 3 : Création du corps numérique
  body <- sprintf(paste0("%0", width, "d"), abs(scaled))
  
  # Étape 4 : Table de correspondance SAS overpunch
  overpunch_pos <- c("0" = "{", "1" = "A", "2" = "B", "3" = "C", "4" = "D",
                     "5" = "E", "6" = "F", "7" = "G", "8" = "H", "9" = "I")
  overpunch_neg <- c("0" = "}", "1" = "J", "2" = "K", "3" = "L", "4" = "M",
                     "5" = "N", "6" = "O", "7" = "P", "8" = "Q", "9" = "R")
  
  # Étape 5 : Substitution du dernier caractère
  # Correction: Appliquer la logique de signe pour chaque élément
  last_char <- character(length(scaled))
  for (i in seq_along(scaled)) {
    if (scaled[i] < 0) {
      last_char[i] <- overpunch_neg[as.character(last_digit[i])]
    } else {
      last_char[i] <- overpunch_pos[as.character(last_digit[i])]
    }
  }
  
  # Étape 6 : Insertion du caractère codé
  # Utiliser mapply pour gérer les vecteurs body et last_char
  result <- mapply(function(b, lc) {
    if (is.na(b) || is.null(b) || nchar(b) == 0) {
      return(NA_character_)
    }
    if (is.na(lc) || is.null(lc)) {
      return(NA_character_)
    }
    
    # S'assurer que la longueur de b est au moins 1
    if (nchar(b) < 1) {
      return(NA_character_)
    }
    
    # Remplacer le dernier caractère
    substr(b, nchar(b), nchar(b)) <- lc
    return(b)
  }, body, last_char, SIMPLIFY = TRUE)
  
  return(result)
}





