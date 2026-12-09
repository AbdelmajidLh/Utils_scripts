#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre output_format
#'  @description Formate un vecteur de caractères ou numériques à une largeur
#'               fixe avec troncature et remplissage (padding). Pour les
#'               numériques, permet la notation scientifique au-delà d'un seuil.
#'               Règle scientifique : utiliser 2 décimales dans la mantisse,
#'               sauf si le deuxième décimal est '0', auquel cas on utilise 1
#'               décimale (ex. 9.40 -> "9.4E6", 9.45 -> "9.45E6").
#'  @param x Vecteur à formater.
#'  @param width Largeur cible (entier) du champ formatté.
#'  @param type Type de format à appliquer : "char" (caractère) ou "num"
#'              (numérique).
#'  @param threshold Seuil absolu à partir duquel on bascule en notation
#'                   scientifique (par défaut 1e6).
#'  @param scientific Si TRUE, autorise la notation scientifique pour les
#'                    valeurs au-delà du seuil.
#'  @return Un vecteur de chaînes formatées à la largeur spécifiée, avec
#'          troncature et padding (à gauche pour numériques, à droite pour
#'          caractères). Les valeurs NA/NaN/Inf sont rendues par ".".
#'  ############################################################################

output_format <- function(x, width, type = c("char", "num"),
                          threshold = 1e6,
                          scientific = FALSE) {
  type  <- match.arg(type)
  width <- as.integer(width)
  out   <- character(length(x))
  
  #   TRAITEMENT CARACTÈRE
  if (type == "char") {
    out[is.na(x)]    <- ""
    out[!is.na(x)]   <- as.character(x[!is.na(x)])
    
    # troncature à droite + padding à droite
    too_long         <- nchar(out) > width
    out[too_long]    <- substr(out[too_long], 1, width)
    out[!too_long]   <- sprintf(paste0("%-", width, "s"), out[!too_long])
    return(out)
  }
  
  #   TRAITEMENT NUMÉRIQUE
  idx_na      <- is.na(x) | is.nan(x) | is.infinite(x)
  out[idx_na] <- "."
  
  idx <- which(!idx_na)
  if (length(idx) > 0) {
    vals <- x[idx]
    
    if (!scientific) {
      # format "normal" sans notation scientifique
      out[idx] <- format(vals, trim = TRUE, digits = 22)
      
    } else {
      small <- abs(vals) < threshold
      big   <- !small
      
      # --- petites valeurs → format "normal" ---
      if (any(small)) {
        out[idx[small]] <- format(vals[small],
                                  trim = TRUE, digits = 22)
      }
      
      # --- grandes valeurs → notation scientifique ---
      if (any(big)) {
        
        fmt_scientific <- function(v, width) {
          
          if (!is.finite(v)) return(".")
          if (v == 0)        return("0")
          
          sgn <- if (v < 0) "-" else ""
          av  <- abs(v)
          
          e <- floor(log10(av))
          m <- av / (10^e)     # mantisse positive
          
          # Mantisses arrondies à 2 et 1 décimales
          m2 <- round(m, 2)    # deux décimales
          m1 <- round(m, 1)    # une décimale
          
          # Conversion en chaîne pour inspecter le 2e décimal (ex. "9.40")
          m2_str <- formatC(m2, format = "f", digits = 2)
          
          # Règle : si le 2e décimal est '0' → utiliser 1 décimale ; sinon 2 décimales
          if (substring(m2_str, nchar(m2_str)) == "0") {
            candidate <- paste0(sgn, m1, "E", e)   # 1 décimale
          } else {
            candidate <- paste0(sgn, m2, "E", e)   # 2 décimales
          }
          
          # Si ça rentre dans la largeur → renvoyer
          if (nchar(candidate) <= width) return(candidate)
          
          # Sinon, version minimale sans décimales (ex. "9E6")
          min_form <- paste0(sgn, round(m), "E", e)
          if (nchar(min_form) <= width) return(min_form)
          
          # Sinon, troncature (garantie de ne pas dépasser width)
          substr(min_form, 1, width)
        }
        
        out[idx[big]] <- vapply(vals[big], fmt_scientific,
                                width = width,
                                FUN.VALUE = character(1))
      }
    }
  }
  
  # padding à gauche + troncature finale (sécurité)
  too_long       <- nchar(out) > width
  out[too_long]  <- substr(out[too_long], 1, width)
  out[!too_long] <- sprintf(paste0("%", width, "s"), out[!too_long])
  out
}