# sous-fonction de récupération des conditions du case_when
decode_condition <- function(cond) {
  
  if (!inherits(cond, "formula")) {
    stop("Chaque argument doit être une formule avec `~`")
  }
  
  # partie droite du ~ : ce qu'on alimente (forme : c(var1=valeur, var2=valeur))
  rhs <- cond %>% rlang::f_rhs() %>% as.list()
  rhs <- rhs[-1]  # le premier élément de la liste est "c". Aucun intérêt
  # les autres éléments de la liste sont des vecteurs nommés de longueurs 1
  
  # noms des variables à alimenter
  vars <- rhs %>% names()
  
  # valeurs associées, on ajoute des guillemets simples si c'est du texte
  values <- rhs %>% unname() %>% lapply(function(.x) ifelse(is.character(.x),
                                                            sQuote(.x, q=FALSE),
                                                            .x)
  ) %>% unlist() # devient un vecteur texte
  
  # condition à gauche du ~
  condition <- as.character(cond)[2]
  
  result <- list(
    condition = condition,
    vars = vars,
    values = values
  )
  
  return(result)
}

# variante de case_when pour alimenter N variables en fonction d'une condition
# version réécrite par rapport à la livraison du Consortium pour être exécutable
# via {dplyr}, {dbplyr} (base DuckDB) ou {dtplyr} (data.table avec lazy_dt)
case_when_mult2 <- function(data, ...) {
  
  conditions <- list(...)
  
  # extraction des éléments des cas : condition(s), variable(s) à alimenter, valeur(s)
  case_when_build <- lapply(conditions, decode_condition)
  names(case_when_build) <- as.character(1:length(case_when_build))
  
  # mise en data.frame du résultat
  todo <- lapply(case_when_build, data.frame) %>% 
              bind_rows(.id="condition_id") %>% 
              mutate(condition_id = as.integer(condition_id)) %>% 
              mutate(case = paste(condition, " ~ ", values)) %>% 
              distinct(condition, vars, .keep_all=TRUE)

  # on scinde les calculs en N blocs
  bloc1 <- todo %>% filter(condition_id %in%   1:100)
  bloc2 <- todo %>% filter(condition_id %in% 101:209)
  bloc3 <- todo %>% filter(condition_id   >      209)
  
# bloc 1
    # on repère les colonnes à alimenter
    vars_to_process <- unique(bloc1$vars)
    
    code1 <- list() # initialisation du code final à vide
    
    # préparation du code case_when à faire exécuter pour chaque colonne alimentée
    for(var in vars_to_process){
      cases <- paste(bloc1 %>%
                       filter(vars == {{var}}) %>%
                       pull(case),
                     collapse=",\n")
      
      code1[[var]] <- rlang::parse_expr(paste("case_when(",cases,")"))
    }
    
    drop_if_exists(bd, "TMP_BLOC1")
    calculs1 <- data %>% mutate(!!! code1) %>% 
      compute("TMP_BLOC1")
    
    # on récupère 2 tables : celle où CACT et consorts ont été calculés
    #                        et celle où il reste des calculs à faire
    #                        -> cette dernière servira à l'itération suivante de la boucle
    
    ok1            <- calculs1 %>% filter( ! is.na(cact) )  
    reste_a_faire1 <- calculs1 %>% filter(   is.na(cact) )  
  
    log_info("Bloc 1 - fait")
    
# bloc 2
    # on repère les colonnes à alimenter
    vars_to_process <- unique(bloc2$vars)
    
    code2 <- list() # initialisation du code final à vide
    
    # préparation du code case_when à faire exécuter pour chaque colonne alimentée
    for(var in vars_to_process){
      cases <- paste(bloc2 %>%
                       filter(vars == {{var}}) %>%
                       pull(case),
                     collapse=",\n")
      
      code2[[var]] <- rlang::parse_expr(paste("case_when(",cases,")"))
    }
    drop_if_exists(bd, "TMP_BLOC2")
    calculs2 <- reste_a_faire1 %>% mutate(!!! code2) %>% 
      compute("TMP_BLOC2")
    
    # on récupère 2 tables : celle où CACT et consorts ont été calculés
    #                        et celle où il reste des calculs à faire
    #                        -> cette dernière servira à l'itération suivante de la boucle
    
    ok2            <- calculs2 %>% filter( ! is.na(cact) )  
    reste_a_faire2 <- calculs2 %>% filter(   is.na(cact) )  

    log_info("Bloc 2 - fait")
    
# bloc 3
    # on repère les colonnes à alimenter
    vars_to_process <- unique(bloc3$vars)
    
    code3 <- list() # initialisation du code final à vide
    
    # préparation du code case_when à faire exécuter pour chaque colonne alimentée
    for(var in vars_to_process){
      cases <- paste(bloc3 %>%
                       filter(vars == {{var}}) %>%
                       pull(case),
                     collapse=",\n")
      
      code3[[var]] <- rlang::parse_expr(paste("case_when(",cases,")"))
    }
    drop_if_exists(bd, "TMP_BLOC3")
    calculs3 <- reste_a_faire1 %>% mutate(!!! code3) %>% 
      compute("TMP_BLOC3")
    
    # on récupère 2 tables : celle où CACT et consorts ont été calculés
    #                        et celle où il reste des calculs à faire
    #                        -> cette dernière servira à l'itération suivante de la boucle
    
    ok3            <- calculs3 %>% filter( ! is.na(cact) )  
    reste_a_faire3 <- calculs3 %>% filter(   is.na(cact) )  
    
    log_info("Bloc 3 - fait")
    
  # contrôle : reste_a_faire3 doit être vide
    reste_a_faire3 %>% count() %>% print()  
    
  # résultat final : on empile ok1, ok2 et ok3
  resultat <- union(ok1, ok2) %>% union(ok3) 
    
  return(resultat)
}
