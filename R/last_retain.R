library(dplyr)
library(data.table)

#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre last_retain
#'  @description Cette fonction ajoute à une table agrégée les dernières valeurs
#'               observées de variables spécifiées, en se basant sur les variables
#'               de regroupement fournies. Elle reproduit le comportement du
#'               RETAIN dans SAS.
#'
#'  @param df_grouped Table déjà agrégée à laquelle les variables retenues seront ajoutées.
#'  @param df Table source contenant les valeurs originales.
#'  @param retain_variables Vecteur de variables dont la dernière valeur observée
#'         doit être retenue.
#'  @param grouping_variables Vecteur de variables utilisées pour le regroupement
#'         (jointure entre df_grouped et df).
#'  @param na_is_zero Booléen indiquant si les valeurs manquantes doivent être
#'         remplacées par 0 dans les variables retenues.
#'
#'  @return Une table enrichie contenant les dernières valeurs observées des
#'          variables spécifiées, jointes selon les variables de regroupement.
#'  #############################################################################

last_retain <- function(df_grouped, df, retain_variables, grouping_variables, 
                        na_is_zero = FALSE){
  
  for(variable in retain_variables){
    df_grouped <- left_join(
      df_grouped, 
      df %>% 
        filter(!is.na(!!sym(variable))) %>% 
        lazy_dt() %>% 
        group_by(!!!syms(grouping_variables)) %>% 
        summarise(
          !!variable := last(!!sym(variable)),
          .groups = "drop"
          ) %>% 
        as_tibble(),
      by = c(grouping_variables)
      )
  }
  
  if(na_is_zero){
    df_grouped <- df_grouped %>% 
      mutate(
        across(all_of(retain_variables),
               ~ replace_na(., 0))
      )
  }
  
  return(df_grouped)
}
