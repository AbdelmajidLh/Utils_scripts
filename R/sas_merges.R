#' #############################################################################
#'  @author Abdelmajid
#'  @title left_join_sas
#'  @description Cette fonction effectue une jointure gauche personnalisée entre deux
#'               data frames, en gérant à la fois les lignes uniques et répétées, et en
#'               traitant optionnellement les noms de colonnes qui se chevauchent.
#'  @param df1 Premier data frame.
#'  @param df2 Second data frame.
#'  @param by Vecteur de caractères des noms de colonnes utilisées pour la jointure.
#'  @param reapeated_cols Logique indiquant si des colonnes qui se chevauchent
#'                        (hors clés) existent.
#'  @return Un data frame fusionné suivant un comportement de jointure de type SAS.
#'  #############################################################################
library(dplyr)
library(purrr)

left_join_sas <- function(df1, df2, by, reapeated_cols = FALSE) {
  
  if(reapeated_cols){
    overlap <- intersect(names(df1), names(df2))
    overlap <- overlap[!overlap %in% by]
    
    df1 <- df1 %>% rename_with(
      .fn = ~ paste0(.x, ".x"),
      .cols = overlap
    )
    df2 <- df2 %>% rename_with(
      .fn = ~ paste0(.x, ".y"),
      .cols = overlap
    )
  }
  
  df1 <- df1 %>% 
    mutate(
      order_merge = row_number()
    )
  
  counts <- df1 %>% 
    lazy_dt() %>% 
    group_by(!!!syms(by)) %>% 
    summarise(
      N_unique = n(),
      .groups = "drop"
    ) %>% 
    as_tibble()
  
  rows_unique <- counts %>% 
    filter(N_unique == 1)
  
  # Merge uniques lignes 
  if (nrow(rows_unique) > 0) {
    df1_unique <- df1 %>% 
      inner_join(rows_unique, by = by) %>% 
      select(-N_unique)
    
    names_df2 <- setdiff(names(df2), names(df1_unique) %>% setdiff(all_of(by)))
    df2_unique <- df2 %>% 
      inner_join(rows_unique, by = by) %>% 
      select(-N_unique) %>% 
      select(all_of(names_df2))
    
    df_merged_unique <- df1_unique %>% 
      full_join(df2_unique, by = by)
    
  } else {
    df_merged_unique <- NULL
  }
  
  # Fusionner plusieurs lignes
  rows_multiple <- counts %>% 
    filter(N_unique > 1)
  
  if (nrow(rows_multiple) > 0) {
    
    rows_multiple_iter <- split(rows_multiple, seq_len(nrow(rows_multiple)))
    
    df_multiple_merged <- map_dfr(rows_multiple_iter, ~ {
      
      df1_multiple <- df1 %>% 
        inner_join(.x, by = by) %>% 
        select(-N_unique)
      
      df2_multiple <- df2 %>% 
        inner_join(.x, by = by) %>% 
        select(-N_unique)
      
      diff_rows <- nrow(df2_multiple) - nrow(df1_multiple)
      if (diff_rows > 0) {
        df1_multiple_mod <- pad_last_row(df1_multiple, nrow(df1_multiple) + diff_rows)
        commons_cols_rem <- intersect(names(df1_multiple_mod), names(df2_multiple))
        df2_multiple_cols <- df2_multiple %>% select(-all_of(commons_cols_rem))
        df2_multiple_cols <- if (nrow(df2_multiple_cols) == 0) NULL else df2_multiple_cols
      } else if (diff_rows <= 0) {
        df1_multiple_mod <- df1_multiple
        
        df2_multiple_mod <- pad_last_row(df2_multiple, nrow(df2_multiple) - diff_rows)
        commons_cols_rem <- intersect(names(df1_multiple), names(df2_multiple))
        df2_multiple_cols <- df2_multiple_mod %>% select(-all_of(commons_cols_rem))
        if (nrow(df2_multiple_cols) == 0) {df2_multiple_cols <- NULL}
      }
      
      df_multiple_merged <- bind_cols(
        df1_multiple_mod, 
        df2_multiple_cols
      )
      
      return(df_multiple_merged)
    })
    
  } else {
    df_multiple_merged <- NULL
  }
  
  final_merge <- bind_rows(df_merged_unique, df_multiple_merged) %>% 
    arrange(order_merge) %>% 
    select(-order_merge)
  
  
  
  if(reapeated_cols){
    repeated_rows_y <- df2 %>% 
      lazy_dt() %>% 
      group_by(!!!syms(by)) %>% 
      summarise(
        N_unique = n(),
        .groups = "drop"
      ) %>% 
      as_tibble() %>% rename(N_y = N_unique)
    
    final_merge <- final_merge %>% 
      left_join(repeated_rows_y, by = by)
    
    
    for (col in overlap) {
      final_merge <- final_merge %>% lazy_dt() %>%
        group_by(!!!syms(by)) %>%
        mutate(
          !!col := if_else(row_number() > N_y,
                           .data[[paste0(col, ".x")]],
                           .data[[paste0(col, ".y")]])
        ) %>%
        ungroup() %>% as_tibble()
    }
    
    final_merge <- final_merge %>% 
      select(-any_of(c(paste0(overlap, ".x"), paste0(overlap, ".y"), "N_y")))
  }
  
  
  return(final_merge)
}


#' #############################################################################
#'  @author Abdelmajid
#'  @title left_join_sas2
#'  @description Identique à left_join_sas mais plus rapide.
#'  @param df1 Premier data frame.
#'  @param df2 Second data frame.
#'  @param by Vecteur de caractères des noms de colonnes utilisées pour la jointure.
#'  @param reapeated_cols Logique indiquant si des colonnes qui se chevauchent
#'                        (hors clés) existent.
#'  @return Un data frame fusionné suivant un comportement de jointure de type SAS.
#'  #############################################################################

left_join_sas2 <- function(df1, df2, by, reapeated_cols = FALSE) {
  
  if(reapeated_cols){
    overlap <- intersect(names(df1), names(df2))
    overlap <- overlap[!overlap %in% by]
    
    df1 <- df1 %>% rename_with(
      .fn = ~ paste0(.x, ".x"),
      .cols = overlap
    )
    df2 <- df2 %>% rename_with(
      .fn = ~ paste0(.x, ".y"),
      .cols = overlap
    )
  }
  
  df1 <- df1 %>% 
    mutate(
      order_merge = row_number()
    )
  
  counts1 <- df1 %>% 
    lazy_dt() %>% 
    group_by(!!!syms(by)) %>% 
    summarise(
      N_unique = n(),
      .groups = "drop"
    ) %>% 
    as_tibble()
  
  counts2 <- df2 %>% 
    lazy_dt() %>% 
    group_by(!!!syms(by)) %>% 
    summarise(
      N_unique = n(),
      .groups = "drop"
    ) %>% 
    as_tibble()
  
  rows_unique1 <- counts1 %>% 
    filter(N_unique == 1)
  
  rows_unique2 <- counts2 %>% 
    filter(N_unique == 1)
  
  rows_unique <- full_join(rows_unique1, rows_unique2, by = by) %>% 
    semi_join(counts1, by = by)
  
  # Merge uniques lignes 
  if (nrow(rows_unique) > 0) {
    df1_unique <- df1 %>% 
      inner_join(rows_unique, by = by) %>% 
      select(-c(N_unique.x, N_unique.y))
    
    names_df2 <- setdiff(names(df2), names(df1_unique) %>% setdiff(all_of(by)))
    df2_unique <- df2 %>% 
      inner_join(rows_unique, by = by) %>% 
      select(-c(N_unique.x, N_unique.y)) %>% 
      select(all_of(names_df2))
    
    df_merged_unique <- df1_unique %>% 
      left_join(df2_unique, by = by, relationship = "many-to-many")
    
  } else {
    df_merged_unique <- NULL
  }
  
  # Fusionner plusieurs lignes
  rows_multiple1 <- counts1 %>% 
    filter(N_unique > 1)
  
  rows_multiple2 <- counts2
  
  rows_multiple <- left_join(rows_multiple1, rows_multiple2, by = by) %>% 
    filter(is.na(N_unique.y) | N_unique.y > 1) %>% 
    select(-c(N_unique.x, N_unique.y))
  
  if (nrow(rows_multiple) > 0) {
    
    setDT(df1)
    setDT(df2)
    setDT(rows_multiple)
    
    setkeyv(df1, by)
    setkeyv(df2, by)
    
    commons_cols_rem <- intersect(names(df1), names(df2))
    
    df_multiple_merged <- rows_multiple[
      , {
        df1_multiple <- df1[.SD, nomatch = 0]
        df2_multiple <- df2[.SD, nomatch = 0]
        
        diff_rows <- nrow(df2_multiple) - nrow(df1_multiple)
        
        if (diff_rows > 0) {
          df1_multiple_mod <- pad_last_row2(df1_multiple, nrow(df1_multiple) + diff_rows)
          df2_multiple_cols <- df2_multiple[, !commons_cols_rem, with = FALSE]
        } else {
          df1_multiple_mod <- df1_multiple
          df2_multiple_mod <- pad_last_row2(df2_multiple, nrow(df2_multiple) - diff_rows)
          df2_multiple_cols <- df2_multiple_mod[, !commons_cols_rem, with = FALSE]
        }
        
        cbind(df1_multiple_mod, df2_multiple_cols)
      },
      by = seq_len(nrow(rows_multiple))
    ][, seq_len := NULL]
    
  } else {
    df_multiple_merged <- NULL
  }
  
  final_merge <- bind_rows(df_merged_unique, df_multiple_merged) %>% 
    arrange(order_merge) %>% 
    select(-order_merge)
  
  
  
  if(reapeated_cols){
    repeated_rows_y <- df2 %>% 
      lazy_dt() %>% 
      group_by(!!!syms(by)) %>% 
      summarise(
        N_unique = n(),
        .groups = "drop"
      ) %>% 
      as_tibble() %>% rename(N_y = N_unique)
    
    final_merge <- final_merge %>% 
      left_join(repeated_rows_y, by = by)
    
    final_merge <- final_merge %>% lazy_dt() %>%
      group_by(!!!syms(by)) %>%
      mutate(
        n_group = row_number()
      ) %>%
      ungroup() %>% as_tibble()
    
    for (col in overlap) {
      final_merge <- final_merge %>% 
        mutate(
          !!col := if_else(n_group > N_y,
                           !!sym(paste0(col, ".x")),
                           !!sym(paste0(col, ".y")))
        )
    }
    
    final_merge <- final_merge %>% 
      select(-any_of(c(paste0(overlap, ".x"), paste0(overlap, ".y"), "N_y", 
                       "n_group")))
  }
  
  
  return(final_merge)
}


#' #############################################################################
#'  @author Abdelmajid
#'  @title fusion_cols_x_y_merges
#'  @description Cette fonction résout les colonnes dupliquées générées lors d’une
#'               opération de jointure (avec les suffixes .x et .y). Elle fusionne
#'               les valeurs des deux côtés de la jointure selon un comportement
#'               de type SAS, en garantissant que les colonnes qui se chevauchent
#'               sont correctement consolidées.
#'  @param merged_data Data frame issu d’une jointure, contenant des colonnes
#'                     dupliquées avec les suffixes .x et .y.
#'  @param right_table Data frame de droite utilisé dans la jointure, requis pour
#'                     calculer les comptes de lignes répétées.
#'  @param by Vecteur de caractères des noms de colonnes utilisées comme clés de jointure.
#'  @return Un data frame nettoyé dans lequel les colonnes dupliquées sont fusionnées
#'          en colonnes uniques, selon des règles de fusion de type SAS.
#'  #############################################################################
fusion_cols_x_y_merges <- function(merged_data, right_table, by) {
  
  cols_x_duplicated <- str_subset(merged_data %>% names, ".x$")
  cols_y_duplicated <- str_subset(merged_data %>% names, ".y$")
  
  order_y <- match(cols_x_duplicated %>% str_replace_all(".x", ".y"), cols_y_duplicated)
  cols_y_duplicated <- cols_y_duplicated[order_y]
  
  repeated_rows_y <- right_table %>% 
    lazy_dt() %>% 
    group_by(!!!syms(by)) %>% 
    summarise(
      N_unique = n(),
      .groups = "drop"
    ) %>% 
    as_tibble() %>% rename(N_y = N_unique)
  
  merged_data <- merged_data %>% 
    left_join(repeated_rows_y, by = by) %>% 
    lazy_dt() %>%
    group_by(!!!syms(by)) %>%
    mutate(
      n_group = row_number()
    ) %>%
    ungroup() %>% 
    as_tibble()
  
  col_fusion <- str_replace_all(cols_x_duplicated, ".x$", "")

  for (col in col_fusion) {
    merged_data <- merged_data %>%
      mutate(
        !!col := case_when(
          !is.na(N_y) & n_group <= N_y ~ !!sym(paste0(col, ".y")),
          !is.na(N_y) & n_group >  N_y ~ !!sym(paste0(col, ".x")),
          is.na(N_y) ~ !!sym(paste0(col, ".x"))
        )
      )
  }
  
  
  merged_data <- merged_data %>% 
    select(-any_of(c(paste0(col_fusion, ".x"), paste0(col_fusion, ".y"), "N_y", "n_group")))
  
  return(merged_data)
}

#' #############################################################################
#'  @author Abdelmajid
#'  @title pad_last_row
#'  @description Cette fonction étend un data frame jusqu’à un nombre spécifié de lignes
#'               en répliquant sa dernière ligne jusqu’à ce que la taille cible soit atteinte.
#'               Utile pour aligner le nombre de lignes entre des data frames lors de fusions.
#'  @param df Data frame d’entrée à compléter.
#'  @param target_rows Entier spécifiant le nombre total de lignes souhaité.
#'  @return Un data frame avec le même contenu que l’entrée, complété par des copies
#'          répétées de la dernière ligne jusqu’à atteindre le nombre cible de lignes.
#'  #############################################################################
pad_last_row <- function(df, target_rows) {
  if (nrow(df) < target_rows) {
    last_row <- df %>% slice_tail(n = 1)
    df <- bind_rows(df, bind_rows(replicate(target_rows - nrow(df), last_row, simplify = FALSE)))
  }
  return(df)
}


#' #############################################################################
#'  @author Abdelmajid
#'  @title pad_last_row2
#'  @description Identique à pad_last_row mais plus rapide.
#'  @param target_rows Entier spécifiant le nombre total de lignes souhaité.
#'  @return Un data frame avec le même contenu que l’entrée, complété par des copies
#'          répétées de la dernière ligne jusqu’à atteindre le nombre cible de lignes.
#'  #############################################################################
pad_last_row2 <- function(df, target_rows) {
  if (nrow(df) < target_rows) {
    last_row <- df %>% slice_tail(n = 1)
    df <- rbind(df, rbindlist(replicate(target_rows - nrow(df), last_row, simplify = FALSE)))
  }
  return(df)
}
