#' #############################################################################
#'  @auteur abdelmajid
#'  @titre sas_merge
#'  @description
#'  Fusionne une liste de data.frames selon une ou plusieurs variables clés en
#'  reproduisant le comportement du MERGE de SAS. Toutes les observations sont
#'  conservées (jointure complète) et, pour les variables communes, la valeur
#'  provenant du dernier jeu de données de la liste prévaut.
#'  @param df_list Une liste non vide de data.frames à fusionner.
#'  @param by_var Un vecteur de caractères indiquant les variables clés de jointure.
#'  @return Un data.frame résultant de la fusion SAS-like des tables d’entrée.
#' #############################################################################
library(dplyr)
library(purrr)

sas_merge <- function(df_list, by_var) {
  # --- Validation des entrées ---
  if (!is.list(df_list) || length(df_list) == 0) {
    stop("L'entrée 'df_list' doit être une liste non vide de dataframes.")
  }
  if (!is.character(by_var) || length(by_var) == 0) {
    stop("L'entrée 'by_var' doit être un vecteur de caractères non vide pour les noms de colonnes.")
  }
  
  # Vérifier si toutes les colonnes de by_var existent dans tous les dataframes
  for (i in seq_along(df_list)) {
    if (!inherits(df_list[[i]], "data.frame")) {
      stop(paste0("L'élément ", i, " de 'df_list' n'est pas un dataframe."))
    }
    if (!all(by_var %in% names(df_list[[i]]))) {
      missing_cols <- setdiff(by_var, names(df_list[[i]]))
      stop(paste0("Colonne(s) clé(s) '", paste(missing_cols, collapse = ", "),
                  "' introuvable(s) dans le dataframe à l'index ", i, "."))
    }
    # Vérification optionnelle: l'utilisateur a confirmé que la clé est unique.
  }
  
  # --- Étape 1 : Effectuer des jointures complètes itératives avec des suffixes uniques ---
  # Initialiser le dataframe fusionné avec le premier dataframe de la liste
  merged_df_temp <- df_list[[1]]
  
  # Stocker les noms de colonnes originaux (excluant les clés de jointure) de tous les dataframes.
  # Cette liste sera utilisée pour identifier toutes les colonnes nécessitant une fusion.
  all_original_colnames <- unique(
    unlist(lapply(df_list, function(df) setdiff(names(df), by_var)))
  )
  
  # Parcourir les dataframes restants (à partir du second)
  for (i in 2:length(df_list)) {
    current_df <- df_list[[i]]
    # Générer un suffixe unique pour les colonnes provenant du dataframe actuel
    suffix_current <- paste0("_df", i)
    
    # Effectuer une jointure complète. Le côté gauche (merged_df_temp) conserve ses noms de colonnes
    # d'origine. Les nouvelles colonnes de current_df reçoivent le suffixe.
    # Cela garantit que si une colonne existe dans merged_df_temp et current_df,
    # nous obtenons deux colonnes distinctes (par exemple, 'nom_colonne' et 'nom_colonne_dfi').
    merged_df_temp <- merged_df_temp %>%
      dplyr::full_join(current_df, by = by_var, suffix = c("", suffix_current))
  }
  
  # --- Étape 2 : Fusionner les colonnes partagées pour imiter "la dernière valeur l'emporte" ---
  final_merged_df <- merged_df_temp
  
  # Parcourir chaque nom de colonne original qui pourrait être partagé
  for (col_name in all_original_colnames) {
    # Construire une liste de toutes les versions possibles suffixées de cette colonne,
    # ordonnées de la version du dernier dataframe (indice le plus élevé)
    # à la plus ancienne (originale, sans suffixe). Cet ordre est crucial pour coalesce().
    # Exemple : Si df_list a 4 dataframes, les suffixes sont _df2, _df3, _df4.
    # L'ordre pour 'VAR_X' devrait être : VAR_X_df4, VAR_X_df3, VAR_X_df2, VAR_X (original).
    possible_suffixed_versions <- paste0(col_name, "_df", length(df_list):2)
    # Combiner avec le nom de colonne original (non suffixé)
    cols_to_check <- c(possible_suffixed_versions, col_name)
    
    # Filtrer pour inclure uniquement les colonnes qui existent réellement dans le dataframe fusionné actuel
    existing_cols_for_coalesce <- cols_to_check[cols_to_check %in% names(final_merged_df)]
    
    # S'il y a plusieurs versions de cette colonne (c'est-à-dire une colonne partagée)
    if (length(existing_cols_for_coalesce) > 1) {
      # Utiliser `!!!syms()` pour passer dynamiquement les noms de colonnes à `coalesce`
      # `do.call(coalesce, ...)` applique coalesce à toutes les colonnes sélectionnées
      # `map(..., sym)` convertit les noms de chaînes en symboles pour `coalesce`
      final_merged_df <- final_merged_df %>%
        mutate(!!sym(col_name) := do.call(coalesce, map(existing_cols_for_coalesce, sym))) %>%
        # Supprimer toutes les versions suffixées temporaires, ne laissant que la colonne fusionnée finale
        select(-dplyr::one_of(setdiff(existing_cols_for_coalesce, col_name))) # Utiliser dplyr::one_of pour éviter les conflits
    } else if (length(existing_cols_for_coalesce) == 1 && existing_cols_for_coalesce[1] != col_name) {
      # Gérer les cas où une colonne n'existait que dans un dataframe ultérieur
      # (par exemple, est apparue comme 'VAR_E_df4' mais pas initialement comme 'VAR_E')
      # Nous devons la renommer à son nom de base
      final_merged_df <- final_merged_df %>%
        rename(!!sym(col_name) := !!sym(existing_cols_for_coalesce[1]))
    }
    # Si la longueur est 1 et qu'il s'agit déjà du nom de base, aucune action nécessaire.
  }
  
  return(final_merged_df)
}