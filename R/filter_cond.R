library(dplyr)
library(rlang)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre filter_cond
#'  @description Cette fonction applique un filtre conditionnel à un jeu de données,
#'               en évaluant une expression logique globale. Si la condition est
#'               vraie, le filtre est appliqué, sinon les données sont retournées
#'               sans modification.
#'  @param data Un data.frame ou tibble à filtrer.
#'  @param global_var_expr Une expression logique qui détermine si le filtre doit être appliqué.
#'  @param filter_condition Une condition de filtrage à appliquer si l'expression est vraie.
#'  @return Un tibble filtré si la condition est vraie, sinon le jeu de données original.
#' #############################################################################

filter_cond <- function(data, global_var_expr, filter_condition) {
  global_var_expr <- enquo(global_var_expr)
  filter_condition <- enquo(filter_condition)
  
  if (eval_tidy(global_var_expr)) {
    data %>% filter(!!filter_condition)
  } else {
    data
  }
}
