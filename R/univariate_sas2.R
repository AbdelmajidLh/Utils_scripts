#'##############################################
#' @author Abdelmajid 
#' @title univariate_sas
#' @description Calcule des statistiques univariées pour une variable d'un tableau de données, avec des options de regroupement et des tests statistiques.
#' @param input_table Tableau de données à analyser.
#' @param var Variable pour laquelle les statistiques sont calculées.
#' @param by Variable de regroupement.
#' @param title Titre des résultats.
#' @param noprint Variable pour indiquer de ne pas imprimer.
#' @param formulas Vecteur de chaînes définissant les statistiques à calculer 
#'        (ex. "N", "MEAN", "STD", "SUM", "P99", "Q3", "MEDIAN", "Q1", "P1").
#'        Chaque élément suit la forme "nom_colonne = code", où le code indique
#'        la fonction appliquée à la variable. 
#'        Ex: formulas    = c("EFFRP = N","MRP = MEAN","ERP = STD","RP99 = P99",
#'        "RP75 = Q3","RP50 = MEDIAN","RP25 = Q1","RP1 = P1")
#' @return Aucun retour, les résultats sont imprimés dans la console.
#' @example univariate_sas(data, "var1", by = "group")
#'##############################################

univariate_sas <- function(input_table, var, by = NULL, pctlpre = NULL, 
                           pctlpts = NULL, title = "", noprint = FALSE,
                           formulas = NULL) {
  
  
  if (!is.null(formulas)) {
    
    #Effacer NAs dans le parametre var
    input_table <- input_table %>% filter(if_all(all_of(var), ~ !is.na(.)))  
    
    var_sym <- sym(var)
    
    input_table <- input_table %>% 
      filter(if_all(all_of(var_sym), ~ !is.na(.)))
    
    # séparer les formules en nom final et code
    parsed <- str_split(formulas, "=", n = 2)
    names_final <- sapply(parsed, function(x) str_trim(x[1]))
    codes       <- sapply(parsed, function(x) str_trim(x[2]))
    
    # construire les expressions dans une liste nommée
    exprs <- setNames(vector("list", length(formulas)), names_final)
    
    for (i in seq_along(formulas)) {
      code <- codes[i]
      if (code == "N") {
        exprs[[i]] <- expr(n())
      } else if (code == "MEAN") {
        exprs[[i]] <- expr(mean(!!var_sym, na.rm = TRUE))
      } else if (code == "STD") {
        exprs[[i]] <- expr(sd(!!var_sym, na.rm = TRUE))
      } else if (code == "SUM") {
        exprs[[i]] <- expr(sum(!!var_sym, na.rm = TRUE))
      } else if (code == "MEDIAN") {
        exprs[[i]] <- expr(median(!!var_sym, na.rm = TRUE))
      } else if (code == "Q1") {
        exprs[[i]] <- expr(quantile(!!var_sym, probs = 0.25, na.rm = TRUE, type = 2))
      } else if (code == "Q3") {
        exprs[[i]] <- expr(quantile(!!var_sym, probs = 0.75, na.rm = TRUE, type = 2))
      } else if (str_detect(code, "^P[0-9]+$")) {
        p <- as.numeric(str_remove(code, "P"))/100
        exprs[[i]] <- expr(quantile(!!var_sym, probs = !!p, na.rm = TRUE, type = 2))
      } else {
        stop(paste("Code non reconnu :", code))
      }
    }
    
    # ordre souhaité en termes de codes
    ordre_codes <- c("N","MEAN","STD","SUM","P99","P90","Q3","MEDIAN","Q1","P10","P1")
    idx <- match(ordre_codes, codes)
    idx <- idx[!is.na(idx)]   # effacer NA
    
    ordre_final <- names_final[idx]
    
    exprs <- exprs[ordre_final]
    
    exprs <- exprs[ordre_final]
    # appliquer group_by si l’argument by est fourni
    if (!is.null(by)) {
      if (length(by) == 1) {
        input_table <- input_table %>% group_by(!!sym(by))
      } else {
        input_table <- input_table %>% group_by(!!!syms(by))
      }
    }
    
    output <- input_table %>% summarise(!!!exprs, .groups = "drop")
    
    # trier par variables de regroupement avec NA en premier
    if (!is.null(by)) {
      order_exprs <- unlist(lapply(by, function(col) {
        list(expr(desc(is.na(!!sym(col)))), expr(!!sym(col)))
      }))
      output <- output %>% arrange(!!!order_exprs)
    }
    
    # Modifications
    idx_exclude <- which(codes %in% c("MEAN","STD"))
    exclude_vars <- c(by, names_final[idx_exclude])
    
    output <- output %>%
      # Formater MRP et ERP avec exactement 2 décimales
      mutate(across(intersect(names_final[idx_exclude], names(output)),
                    ~ ifelse(is.na(.x), ".", sprintf("%.6f", .x)))) %>%
      # Pour les autres colonnes : vérifier si la colonne contient des valeurs décimales
      # Si oui → afficher tous les nombres avec 1 décimale (ex. 466 devient 466.0)
      # Si non → garder les valeurs telles quelles
      mutate(across(setdiff(names(output), exclude_vars),
                    ~ {
                      if (is.numeric(.x) && any(.x %% 1 != 0, na.rm = TRUE)) {
                        ifelse(is.na(.x), ".", sprintf("%.2f", .x))
                      } else {
                        ifelse(is.na(.x), ".", as.character(.x))
                      }
                    }
      )) %>% 
      #Remplacer NA par ";"
      mutate(across(everything(), ~replace_na(as.character(.), "."))) 
    
    
    # créer une table formatée pour l’affichage
    table_sortie <- kable(output, digits = 2, format = "markdown", align = "l")
    
    if(!noprint){
      cat("\n")
      print(table_sortie)
    }
    
    return(output)
    
    
  } else {
    
    if (!is.null(by)) {
      input_table <- input_table %>% arrange(across(all_of(by)))
      distinct_val <- distinct(input_table, !!!syms(by))
      n_distinct_val <- nrow(distinct_val)
    } else {
      n_distinct_val <- 1
    }
    
    input_table$position <- 1:nrow(input_table)
    result_pct <- data.frame()
    
    result_pct <- map_dfr(1:n_distinct_val, function(var_by_filter) {
      
      if (!is.null(by)) {
        values_filter  <- distinct_val %>% slice(var_by_filter)
        input_table_by <- input_table %>% 
          inner_join(values_filter)
        
      } else {
        input_table_by <- input_table 
      }
      
      calculs <- input_table_by %>% 
        summarise(
          "N"                   = n(),
          "Sum Weights"         = n(),
          "Mean"                = mean(!!sym(var), na.rm = T) %>% format(nsmall = 4),
          "Sum Observations"    = sum(!!sym(var), na.rm = T) %>% format(nsmall = 2),
          "Std Deviation"       = sd(!!sym(var), na.rm = T) %>% format(nsmall = 4),
          "Variance"            = var(!!sym(var), na.rm = T) %>% format(nsmall = 2),
          "Skewness"            = e1071::skewness(!!sym(var), na.rm = T) %>% format(nsmall = 4),
          "Kurtosis"            = e1071::kurtosis(!!sym(var), na.rm = T) %>% format(nsmall = 4),
          "Uncorrected SS"      = sum((!!sym(var))^2, na.rm = T),
          "Corrected SS"        = sum((!!sym(var) - mean(!!sym(var), na.rm = T))^2, na.rm = T),
          "Coeff Variation"     = ((sd(!!sym(var), na.rm = T) / mean(!!sym(var), na.rm = T)) * 100) %>% format(nsmall = 4),
          "Std Error Mean"      = (sd(!!sym(var), na.rm = T) / sqrt(n())) %>% format(nsmall = 4),
          
          "Median"              = median(!!sym(var), na.rm = T),
          "Mode"                = mode_r(!!sym(var)),
          "Range"               = diff(range(!!sym(var), na.rm = TRUE)),
          "Interquartile Range" = IQR(!!sym(var), na.rm = T, type = 2)
        )
      
      moments <- tibble(
        Moments = names(calculs)[1:12],
        Value   = slice(calculs, 1) %>% select(1:12) %>% unlist
      )
      
      basic_measures <- tibble(
        Location    = c(str_c("Mean:     ", calculs$Mean %>% format(nsmall = 4)), 
                        str_c("Median:   ", calculs$Median %>% format(nsmall = 4)),
                        str_c("Mode:     ", calculs$Mode %>% format(nsmall = 4)),
                        str_c("")),
        
        Variability = c(str_c("Std Deviation:         ", calculs$`Std Deviation` %>% format(nsmall = 4)), 
                        str_c("Variance:              ", calculs$Variance %>% format(nsmall = 4)),
                        str_c("Range:                 ", calculs$Range %>% format(nsmall = 4)),
                        str_c("Interquartile Range:   ", calculs$`Interquartile Range` %>% format(nsmall = 4)))
      )
      
      if (sum(!is.na(input_table_by[[var]])) >= 2){
        t_student <- t.test(input_table_by[[var]])
        p_value_t <- ifelse(t_student$p.value < 0.0001, str_c("< 0.0001"), t_student$p.value)
        
        sign_test <- SIGN.test(input_table_by[[var]], md = 0)
        p_value_s <- ifelse(sign_test$p.value < 0.0001, str_c("< 0.0001"), sign_test$p.value)
        
        wilcox_test <- wilcox.test(input_table_by[[var]])
        p_value_w <- ifelse(wilcox_test$p.value < 0.0001, str_c("< 0.0001"), wilcox_test$p.value)
        
        test_position <- tibble(
          "Test"      = c("Student's t", "Sign", "Signed Rank"),
          "Statistic" = c(str_c("t  ", t_student$statistic %>% format(nsmall = 4)), str_c("M  ", sign_test$statistic/2), str_c("S  ", wilcox_test$statistic / 2)),
          "P value"   = c(str_c("Pr >  t:  ", p_value_t %>% format(nsmall = 4)), str_c("Pr >= M:  ", p_value_s %>% format(nsmall = 4)), str_c("Pr >= S:  ", p_value_w %>% format(nsmall = 4))),
        )
      } else{
        test_position <- tibble(
          "Test"      = c("Student's t", "Sign", "Signed Rank"),
          "Statistic" = c(str_c("t  ", "."), str_c("M  ", "0.5"), str_c("S  ", "0.5")),
          "P value"   = c(str_c("Pr >  t:  ", "."), str_c("Pr >= M:  ", "1"), str_c("Pr >= S:  ", ".")),
        )
      }
      
      
      levels <- c(1, 0.99, 0.95, 0.9, 0.75, 0.5, 0.25, 0.1, 0.05, 0.01, 0)
      quantiles_values <- quantile(input_table_by[[var]], probs = levels, na.rm = TRUE, type = 2)
      
      quantiles <- tibble(
        Level    = c("100% Máx", "99%", "95%", "90%", "75% Q3", "50% Median", "25% Q1", "10%", "5%", "1%", "0% Mín"),
        Quantile = quantiles_values
      )
      
      min_5 <- sort(input_table_by[[var]])[1:5]
      max_5 <- sort(input_table_by[[var]], decreasing = TRUE)[1:5]
      
      pos_inf <- map(unique(min_5), ~ which(input_table[[var]] %in% .x)) %>%
        unlist() %>%
        { .[order(input_table[[var]][.], -.)] } %>%
        head(5)
      
      pos_sup <- map(unique(max_5), ~ which(input_table[[var]] %in% .x)) %>%
        unlist() %>%
        tail(5)
      
      highest_table <- tibble(
        "Highest value" = input_table[[var]][pos_sup],
        "Obs highest"   = input_table$position[pos_sup]
      ) %>% 
        arrange(`Highest value`, `Obs highest`)
      
      lowest_table <- tibble(
        "Lowest value"  = input_table[[var]][pos_inf],
        "Obs lowest"    = input_table$position[pos_inf]
      )%>% 
        arrange(`Lowest value`, desc(`Obs lowest`))
      
      obs_extrem <- bind_cols(lowest_table, highest_table) %>% 
        mutate(across(contains("value"), ~ format(.x,nsmall = 2)))
      
      if(sum(is.na(input_table_by[[var]])) > 0){
        missing_values <- tibble("Missing Value" = ".",
                                 "Count" = sum(is.na(input_table_by[[var]])),
                                 "Percent Of All Obs" = 100*
                                   sum(is.na(input_table_by[[var]]))/
                                   length(input_table_by[[var]]),
                                 "Percent Of Missing Obs" = 100)
      }
      
      if (!is.null(pctlpts)){
        
        result <- as_tibble(t(quantile(input_table_by[[var]], probs = pctlpts / 100, na.rm = TRUE, type = 2)))
        names(result) <- paste0(pctlpre, pctlpts)
        
        if (!is.null(by)) {
          val_by <- input_table_by %>% 
            slice_head()%>%
            select(!!!syms(by))
          result <- bind_cols(val_by, result)
        }
        
        result_pct <- bind_rows(result_pct, result)
      }
      
      if(!noprint){
        cat("\n")
        print(title)
        print("The UNIVARIATE Procedure")
        print(str_c("Variable : ", var))
        if(n_distinct_val > 1) print(str_c(names(values_filter), " = ", values_filter, collapse = "  "))
        print(kable(moments, digits = 2, format = "markdown", align = "l"))
        
        cat("\n")
        cat("\n")
        print("Basic Statistical Measures")
        print(kable(basic_measures, digits = 2, format = "markdown", align = "l"))
        
        cat("\n")
        cat("\n")
        print("Tests for Location : Mu0=0")
        print(kable(test_position, digits = 2, format = "markdown", align = "l"))
        
        cat("\n")
        cat("\n")
        print("Quantiles (Définition 5)")
        print(kable(quantiles, digits = 2, format = "markdown", align = "l"))
        
        cat("\n")
        cat("\n")
        print("Extreme Observations")
        print(kable(obs_extrem, digits = 2, format = "markdown", align = "l"))
        
        if(sum(is.na(input_table_by[[var]])) > 0){
          cat("\n")
          cat("\n")
          print("Missing Values")
          print(kable(missing_values, digits = 2, format = "markdown", align = "l"))
        }
        
        cat("\n")
        cat("\n")
        cat("\n")
      }
      
      
      return(result_pct)
    })
    
    return(result_pct)
  }
}


#'##############################################
#' @author Abdelmajid 
#' @title mode_r
#' @description Cette fonction calcule la valeur modale (la plus fréquente) d'un vecteur. Elle renvoie la valeur la plus fréquemment observée dans le vecteur d'entrée.
#' @param x Vecteur de données pour lequel la valeur modale doit être calculée.
#' @return La valeur modale du vecteur d'entrée.
#' @example mode_r(c(1, 2, 2, 3, 3, 3, 4))
#'##############################################

mode_r <- function(x) {
  uniq <- na.omit(unique(x))
  uniq[which.max(tabulate(match(x, uniq)))]
}