library(dplyr)
library(data.table)
library(purrr)
library(tibble)

#' #############################################################################
#'  @auteur Abdelmajid 
#'  @titre case_when_mult
#'  @description
#'  Applique plusieurs conditions de type case_when à un data.frame et affecte
#'  simultanément des valeurs à plusieurs variables selon des règles définies
#'  par des formules. Le comportement est inspiré des mises à jour conditionnelles
#'  multiples de SAS.
#'  @param data Un data.frame ou tibble à modifier.
#'  @param ... Une ou plusieurs formules décrivant les conditions et les valeurs
#'             à affecter sous la forme ~ c(var = valeur).
#'  @return Un data.frame avec les variables mises à jour selon les conditions.
#' #############################################################################

case_when_mult <- function(data, ...) {
  
  conditions <- list(...)
  
  case_when_build <- map(conditions, function(cond) {
    
    if (!inherits(cond, "formula")) {
      stop("Chaque argument doit être une formule avec `~`")
    }
    
    rhs <- (cond %>% as.character())[3]
    if (!str_detect(rhs, "^c\\(")) {
      stop("Toutes les conditions doivent avoir cette forme: ~ c(var = valeur)")
    }
    
    rhs <- rhs %>% strsplit("c\\(|,|)")
    
    rhs <- rhs[[1]] %>% trimws() %>% str_replace_all('"', "'")
    
    rhs[rhs == ""] <- NA
    rhs <- rhs %>% na.omit()
    
    vars   <- map(strsplit(rhs, "="), ~ .x[1] %>% trimws()) %>% unlist
    values <- map(strsplit(rhs, "="), ~ .x[2] %>% trimws()) %>% unlist
    
    condition <- as.character(cond)[2]
    
    result <- list(
      condition = condition,
      vars = vars,
      values = values
    )
    
    return(result)
  })
  
  all_vars <- case_when_build %>% map("vars") %>% unlist %>% unique
  
  for (col_missing in all_vars) {
    if (data[[col_missing]] %>% is.null()) {
      data[[col_missing]] <- NA
    }
  }
  
  all_conditions <- case_when_build %>% map("condition")
  
  compiled_conditions <- map2(all_conditions, seq_along(all_conditions), function(condition, position_cond) {
    str_c(condition, " ~ ",  position_cond) 
  }) %>% 
    unlist() %>% 
    str_c(collapse = ", ")
  
  case_when_var_mult <- str_c(
    "CONDITION_INDEX = case_when(", compiled_conditions, ")"
  )
  
  case_when_apply <- str_c(
    "data <- data %>% mutate(",  case_when_var_mult, ")"
  ) %>% 
    str_replace_all('"', "'")
  
  eval(parse(text = case_when_apply))
  
  all_conditions_ordered <- map(all_vars, function(var) {
    
    case_when_var <- map(case_when_build, function(case) {
      
      index <- which(case[["vars"]] %in% var)
      
      if (length(index) > 0) {
        value <- case[["values"]][index] %>% 
          str_replace_all('"', "'")
      } else {
        value <- NULL
      }
      return(value)
    })
  }) %>% 
    setNames(all_vars)
  for (var_index in seq_along(all_vars)) {
    
    current_var         <- all_vars[var_index]
    non_null_conditions <- which(!map(all_conditions_ordered[[current_var]], is.null) %>% unlist())
    
    if(class(data) == "arrow_dplyr_query"){
      
      all_conditions_ordered[[current_var]] <- all_conditions_ordered[[current_var]] %>% map(~ str_replace_all(.x, "'", '')) 
      
      lookup_arrow <- tibble(
        CONDITION_INDEX = non_null_conditions,
        replacement_value = all_conditions_ordered[[current_var]] %>% unlist()
      ) %>% arrow::Table$create()
      
      data <- data %>% 
        mutate(CONDITION_INDEX = arrow::cast(CONDITION_INDEX, arrow::int32())) %>% 
        left_join(
          lookup_arrow,
          by = "CONDITION_INDEX"
        )
      
      if(!current_var %in% names(data)){
        data <- data %>%
          mutate(
            !!current_var := ""
          )
      }
      
      data <- data %>%
        mutate(
          !!current_var := if_else(
            CONDITION_INDEX %in% non_null_conditions,
            replacement_value,
            !!sym(current_var)
          )
        ) %>% 
        select(-replacement_value)
      
    }else{
      
      if (class(data[[current_var]]) %in% "numeric") {
        all_conditions_ordered[[current_var]][non_null_conditions] <- as.numeric(all_conditions_ordered[[current_var]][non_null_conditions])
      } else {
        all_conditions_ordered[[current_var]] <- all_conditions_ordered[[current_var]] %>% map(~ str_replace_all(.x, "'", '')) 
      }
      
      data[[current_var]][data$CONDITION_INDEX %in% non_null_conditions] <- all_conditions_ordered[[current_var]][data$CONDITION_INDEX] %>% unlist
      
    }
    
  }
  
  data <- data %>% select(-all_of("CONDITION_INDEX"))
  
  return(data)
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre dt_case_when
#'  @description
#'  Implémente une version performante de case_when basée sur data.table::fcase,
#'  permettant l’évaluation vectorisée de conditions logiques avec gestion
#'  explicite des cas par défaut.
#'  @param ... Une ou plusieurs formules de type condition ~ valeur.
#'  @return Un vecteur contenant les valeurs assignées selon les conditions.
#' #############################################################################

dt_case_when <- function(...) {
  
  dots <- list(...)
  
  .check_dots(dots)
  
  n <- length(dots)
  conds <- conditions(dots)
  assigned_labels <- assigned_label(dots)
  
  forms = vector("list")
  for (i in seq_along(conds)){
    forms[[i]] = list(conds[[i]], assigned_labels[[i]])
  }
  
  calling = call("fcase", unlist(forms, recursive = FALSE))
  calling = deparse(calling)
  calling = gsub("list(", "", calling, fixed = TRUE)
  calling = gsub("\\)$", "", calling)
  if (isTRUE(conds[[n]]) && ! is.name(assigned_labels[[n]])) {
    calling = gsub("TRUE,", "default =", calling, fixed = TRUE)
  } else if (isTRUE(conds[[n]])) {
    last = assigned_labels[[n]] # nolint: object_usage_linter. Used (and hidden) in substitute().
    calling = gsub("TRUE", paste("rep(TRUE, length(", substitute(last), "))"), calling, fixed = TRUE)
  }

  calling = parse(text = calling)
  eval(calling, envir = parent.frame())
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre na_type_fun
#'  @description
#'  Retourne une valeur NA typée en fonction de la classe fournie.
#'  @param class Une chaîne de caractères représentant une classe R.
#'  @return Une valeur NA du type correspondant.
#' #############################################################################

na_type_fun <- function(class) {
  switch(class,
         "logical"   = NA,
         "complex"   = NA_complex_,
         "character" = NA_character_,
         "integer"   = NA_integer_,
         NA_real_
  )
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre conditions
#'  @description
#'  Extrait les conditions (partie gauche) d’une liste de formules.
#'  @param list Une liste de formules.
#'  @return Un vecteur des expressions de condition.
#' #############################################################################

conditions <- function(list) {
  unlist(lapply(list, function(x) x[[2]]))
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre assigned_label
#'  @description
#'  Extrait les valeurs assignées (partie droite) d’une liste de formules.
#'  @param list Une liste de formules.
#'  @return Un vecteur des valeurs associées aux conditions.
#' #############################################################################

assigned_label <- function(list) {
  unlist(lapply(list, function(x) x[[3]]))
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre is_formula
#'  @description
#'  Vérifie si un objet est une formule valide de type ~.
#'  @param x Un objet R.
#'  @return TRUE si l’objet est une formule, FALSE sinon.
#' #############################################################################

is_formula <- function(x) {
  is.call(x) && x[[1]] == quote(`~`)
}

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre .check_dots
#'  @description
#'  Vérifie que tous les arguments fournis sont des formules.
#'  @param dots Une liste d’arguments passés à une fonction.
#'  @return Rien. Déclenche une erreur si un argument n’est pas une formule.
#' #############################################################################

.check_dots <- function(dots) {
  forms <- all(unlist(lapply(dots, is_formula)))
  if (!forms) {
    stop("Not all arguments are formulas", call. = FALSE)
  }
}
