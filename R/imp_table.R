library(dplyr)
library(purrr)
library(stringr)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre imp_table
#'  @description
#'  Formate et imprime une table texte avec un rendu SAS-like, incluant la
#'  gestion des titres, séparateurs, fusions de cellules, alignements et lignes
#'  de total. La sortie est adaptée à un affichage console ou rapport texte.
#'  @param table Un data.frame ou tibble contenant la table à formater.
#'  @param title Titre affiché au-dessus de la table.
#'  @param n_row_colnames Nombre de lignes dédiées aux noms de colonnes.
#'  @param total_final Booléen indiquant si une ligne de séparation finale est ajoutée.
#'  @param move_right Chaîne utilisée pour décaler la table vers la droite.
#'  @param bind_cells Liste décrivant des fusions de cellules (ligne, col début, col fin).
#'  @param add_lines_sep Indices de lignes où ajouter des séparateurs partiels.
#'  @param add_full_lines_sep Indices de lignes où ajouter des séparateurs complets.
#'  @param fill_first_col Caractère utilisé pour remplir la première colonne.
#'  @param add_empty_lines Booléen indiquant si des lignes vides sont ajoutées
#'         entre les lignes de données.
#'  @return Un vecteur de caractères représentant la table formatée.
#' #############################################################################

imp_table <- function(table, title = "", n_row_colnames = 1, total_final = T, move_right = "", 
                      bind_cells = NULL, add_lines_sep = NULL, add_full_lines_sep = NULL,
                      fill_first_col = ".", add_empty_lines = TRUE) {
  
  move_right <- "  "
  
  # Correction des colonnes afin de diviser correctement les chaînes entre les colonnes mergées
  if (!is.null(bind_cells)) {
    
    total_char_by_col <- c()
    for (i_bind in bind_cells) {
      
      cols_bind <- names(table)[i_bind[2]:i_bind[3]]
      
      total_char <- table[i_bind[1], i_bind[2]:i_bind[3]] %>% 
        mutate(
          merged_cols = paste0(!!!syms(cols_bind), collapse = "")
        ) %>% 
        pull(merged_cols)
      
      total_char_by_col <- c(total_char_by_col, total_char)
      char_by_col <- ceiling(nchar(total_char)/length(i_bind[2]:i_bind[3]))
      
      if (char_by_col == 0) {
        new_cols <- rep("", length(i_bind[2]:i_bind[3]))
      } else {
        new_cols <- str_extract_all(total_char, paste0(".{1,", char_by_col, "}"))[[1]]
        if (length(new_cols) < length(i_bind[2]:i_bind[3])) {
          new_cols <- c(new_cols, rep("", length(i_bind[2]:i_bind[3]) - length(new_cols)))
        }
      }
      
      for (col_mod in 1:length(i_bind[2]:i_bind[3])) {
        table[i_bind[1], (i_bind[2]:i_bind[3])[col_mod]] <- new_cols[col_mod]
      }
    }
    nchar_by_col <- get_nchar_row(table)
    
  } else {
    nchar_by_col <- get_nchar_row(table)
  }
  
  table <- map_dfr(table, as.character)
  
  colnames <- table %>% slice(1:n_row_colnames) %>% 
    add_row() 
  
  rest_table <- table %>% slice(-c(1:n_row_colnames))
  
  if(add_empty_lines) {
    rest_table <- map_dfr(rest_table, ~ {
      c(rbind(.x, ""))
    }) %>% 
      slice(-nrow(.))
  }
  
  table <- bind_rows(
    colnames,
    rest_table
  )
  
  for (i in seq_along(nchar_by_col)) {
    
    col <- table %>% 
      pull(i)
    
    col[is.na(col)] <- ""
    
    if (i == 1) {
      
      col[1:(n_row_colnames+2)] <- add_character(
        col_table = col[1:(n_row_colnames+2)],
        character_add = " ",
        total_char = nchar_by_col[i],
        side = "center")
      
      col[(n_row_colnames+3):length(col)] <- add_character(
        col_table = col[(n_row_colnames+3):length(col)],
        character_add = fill_first_col,
        total_char = nchar_by_col[i],
        side = "right")
      
    } else {
      col <- add_character(
        col_table = col,
        character_add = " ",
        total_char = nchar_by_col[i],
        side = "center")
      
      if (!is.null(add_lines_sep)) {
        col[add_lines_sep] <- add_character_raw(
          row_value = col[add_lines_sep], 
          character_add = "-", 
          total_char = nchar_by_col[i], 
          col_n = i)
      }
      
    }
    
    table[[i]] <- col
  }
  
  table <- add_empty_points(table, n_row_colnames+1, nchar_by_col)
  
  npoints <- sum(nchar_by_col) + length(nchar_by_col) * 2 + 1
  points_add <- rep("-", npoints) %>% paste0(collapse = "")
  
  
  # bind_cells permet de fusionner des cellules. C'est une liste contenant des vecteurs avec : c(nrow, ncol1, ncol2)
  if (!is.null(bind_cells)) {
    for (i_cell in seq_along(bind_cells)) {
      
      cells_to_bind <- bind_cells[[i_cell]]
      initial <- table[cells_to_bind[1], cells_to_bind[2]:cells_to_bind[3]]
      total_char <- nchar(initial) %>% sum
      
      nchar_merged <- initial %>%
        str_replace_all("^.", " ") %>%
        str_replace_all("\\s+$", "") %>%
        str_replace_all("^\\s+", "") %>%
        paste0(collapse = " ") %>% 
        nchar
      
      merged <- str_pad(total_char_by_col[i_cell], nchar_merged, side = "both")
      
      char_add <- total_char - nchar(merged) - 1
      
      char_right <- round(char_add / 2, 0)
      char_left <- char_add - char_right
      
      merged <- c("!", rep(" ", char_left), merged, rep(" ", char_right)) %>% 
        paste0(collapse = "")
      
      nchar_row <- c(0, cumsum(nchar(initial)))
      table[cells_to_bind[1], cells_to_bind[2]] <- substr(merged, 1, nchar(initial[1]))
      
      cells_index_merge <- cells_to_bind[2]:cells_to_bind[3]
      for (i in 1:length(cells_index_merge)) {
        
        n_cell <- cells_index_merge[i]
        
        table[cells_to_bind[1], n_cell] <- substr(merged, nchar_row[i] + 1,  nchar_row[i + 1])
      }
    } 
  }
  
  if (total_final) table <- add_empty_points(table, nrow(table)-1, nchar_by_col, 1)
  
  if (!is.null(add_full_lines_sep)) {
    for (n in add_full_lines_sep) {
      
      table <- add_empty_points(table, n, nchar_by_col)
    }
  }
  
  table <- table %>% 
    mutate(
      last_col = "!"
    )
  
  table_lines <- map(1:nrow(table), ~ {
    table %>% slice(.x) %>% as.vector() %>% unlist() %>% paste0(collapse = "")
  }) %>% unlist
  
  title <- str_pad(title, npoints, side = "both")
  
  if (trimws(title) == "") {
    title <- NULL
  } else {
    title <- c("\n", title, "\n")
  }
  
  
  table_lines <- c(
    title,
    points_add,
    table_lines,
    points_add
  )
  
  table_lines <- map(table_lines, ~ {
    paste0(move_right, .x, collapse = "")
  }) %>% unlist
  
  return(table_lines)
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre get_nchar_row
#'  @description
#'  Calcule la largeur maximale (en nombre de caractères) pour chaque colonne
#'  d’une table afin d’aligner correctement l’affichage texte.
#'  @param table Un data.frame ou tibble.
#'  @return Un vecteur numérique des largeurs par colonne.
#' #############################################################################

get_nchar_row <- function(table) {
  
  nchar_table <- map(colnames(table), ~ {
    table %>% 
      pull(.x) %>% 
      nchar() %>% 
      max()
  }) %>% unlist
  
  nchar_table <- nchar_table + 1
  
  return(nchar_table)
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre add_character
#'  @description
#'  Ajoute des caractères de remplissage pour aligner les valeurs d’une colonne
#'  selon une largeur cible, avec alignement à droite ou centré.
#'  @param col_table Un vecteur de caractères représentant une colonne.
#'  @param character_add Caractère utilisé pour le remplissage.
#'  @param total_char Largeur totale cible.
#'  @param side Mode d’alignement ("right" ou "center").
#'  @return Un vecteur de caractères alignés.
#' #############################################################################

add_character <- function(col_table, character_add = ".", total_char, side = "right") {
  
  result_character <- map(col_table, ~ {
    
    diff_char <- total_char - nchar(.x) + 1
    
    if (trimws(.x) == "") {
      character_added <- paste0("!", .x, rep(" ", diff_char) %>% paste0(collapse = ""))
    } else if (side == "right") {
      character_added <- paste0("!", .x, rep(character_add, diff_char) %>% paste0(collapse = ""))
    } else if (side == "center") {
      
      right_add <- round(diff_char / 2, 0)
      left_add <- diff_char - right_add
      
      character_added <- paste0("!", rep(character_add, left_add) %>% paste0(collapse = ""), 
                                .x, 
                                rep(character_add, right_add) %>% paste0(collapse = ""))
    }
    
    return(character_added)
  }) %>% unlist
  return(result_character)
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre add_character_raw
#'  @description
#'  Génère une ligne de séparation composée de caractères répétés pour une
#'  colonne donnée, utilisée dans le rendu tabulaire texte.
#'  @param row_value Valeur de la ligne concernée.
#'  @param character_add Caractère utilisé pour la ligne de séparation.
#'  @param total_char Largeur totale cible.
#'  @param side Paramètre conservé pour compatibilité.
#'  @param col_n Indice de la colonne.
#'  @return Un vecteur de caractères représentant la ligne générée.
#' #############################################################################

add_character_raw <- function(row_value, character_add = ".", total_char, side = "right", col_n) {
  
  first_char <- if_else(col_n == 2, "!", "+")  
  character_added <- map(row_value, ~ {
    paste0(first_char, rep(character_add, total_char + 1) %>% paste0(collapse = ""))
  }) %>% unlist
  
  return(character_added)
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre add_empty_points
#'  @description
#'  Ajoute des lignes de séparation horizontales complètes ou partielles dans
#'  une table formatée, en respectant les largeurs de colonnes calculées.
#'  @param table Un data.frame représentant la table formatée.
#'  @param row_add Indice de la ligne où insérer la séparation.
#'  @param nchar_by_col Largeurs des colonnes.
#'  @param col_rem Colonnes à exclure de la séparation.
#'  @return La table modifiée avec les séparateurs ajoutés.
#' #############################################################################

add_empty_points <- function(table, row_add, nchar_by_col, col_rem = NA) {
  
  col_include <- 1:ncol(table) %>% setdiff(col_rem)
  
  table[row_add, col_include] <- map(1:length(col_include), ~ {
    value <- table[row_add, col_include] %>% 
      select(.x)
    first <- if_else(.x != 1, "+", "!")
    value[[1]] <- paste0(c(first, rep("-", nchar_by_col[col_include][.x] + 1)), collapse = "")
    
    return(value)
    
  }) %>% bind_cols()
  
  return(table)
}