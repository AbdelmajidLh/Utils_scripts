#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre decode_zoned
#'  @description
#'  Décode une chaîne de caractères représentant un nombre en format zoned decimal
#'  SAS (overpunch). Cette fonction convertit la notation overpunch utilisée dans
#'  SAS en une valeur numérique en tenant compte du signe et du nombre de décimales.
#'  @param x Un vecteur de caractères contenant des nombres encodés en format zoneds
#'           decimal SAS.
#'  @param decimal_places Nombre de décimales à appliquer lors du décodage.
#'  @return Un vecteur numérique contenant les valeurs décodées.
#' #############################################################################

decode_zoned <- function(x, decimal_places = 2) {

  signs <- c("{" = "0", "A" = "1", "B" = "2", "C" = "3", "D" = "4",
             "E" = "5", "F" = "6", "G" 
             = "7", "H" = "8", "I" = "9",
             "}" = "0", "J" = "1", "K" = "2", "L" = "3", "M" = "4",
             "N" = "5", "O" = "6", "P" = "7", "Q" = "8", "R" = "9")
  
  negatives <- c("}", "J", "K", "L", "M", "N", "O", "P", "Q", "R")
  
  x <- trimws(toupper(x))
  last_char <- substr(x, nchar(x), nchar(x))
  base <- substr(x, 1, nchar(x) - 1)
  
  is_negative <- last_char %in% negatives
  last_digit <- if_else(last_char %in% names(signs), signs[last_char], last_char)
  
  decoded <- paste0(base, last_digit)
  
  result <- as.numeric(decoded) / (10^decimal_places)
  
  result[is_negative] <- -abs(result[is_negative])
  
  return(result)
}











