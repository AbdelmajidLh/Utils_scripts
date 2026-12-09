#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre compare_sas
#'  @description Cette fonction compare deux tables en reproduisant le 
#'               comportement de PROC COMPARE de SAS, avec comparaison ligne à
#'               ligne, gestion SAS-like des valeurs manquantes et restitution
#'               d’un rapport de différences.
#'  @param base Un data.frame ou tibble de référence.
#'  @param compare Un data.frame ou tibble à comparer avec le jeu de base.
#'  @param vars Vecteur des variables à comparer (par défaut, variables communes).
#'  @param maxprint Nombre maximum de différences affichées.
#'  @param title1 Titre principal du rapport.
#'  @param title2 Titre secondaire du rapport.
#'  @param title3 Titre tertiaire du rapport.
#'  @param method Méthode de comparaison (par défaut "EXACT").
#'  @param base_label Libellé du jeu de données de base (format SAS).
#'  @param compare_label Libellé du jeu de données comparé (format SAS).
#'  @return Un objet de classe "compare_sas_result" contenant les statistiques
#'          de comparaison et les exemples de différences.
#' #############################################################################

compare_sas <- function(base,
                        compare,
                        vars = intersect(names(base), names(compare)),
                        maxprint = 5,
                        title1 = NULL,
                        title2 = NULL,
                        title3 = NULL,
                        method = "EXACT",
                        base_label = NULL,
                        compare_label = NULL) {
  stopifnot(is.data.frame(base), is.data.frame(compare))
  vars <- unique(vars)
  vars <- vars[vars %in% names(base) & vars %in% names(compare)]
  if (length(vars) == 0) stop("Aucune variable à comparer (vars vide ou non présentes).")
  
  # labels SAS-like
  if (is.null(base_label)) {
    base_label <- paste0("WORK.", toupper(deparse(substitute(base))))
  }
  if (is.null(compare_label)) {
    compare_label <- paste0("WORK.", toupper(deparse(substitute(compare))))
  }
  
  # alignement par position (comme PROC COMPARE sans ID)
  n <- min(nrow(base), nrow(compare))
  base2 <- base[seq_len(n), , drop = FALSE]
  comp2 <- compare[seq_len(n), , drop = FALSE]
  
  # factors -> character (stabilité)
  norm_col <- function(x) if (is.factor(x)) as.character(x) else x
  for (v in vars) {
    base2[[v]] <- norm_col(base2[[v]])
    comp2[[v]] <- norm_col(comp2[[v]])
  }
  
  # égalité SAS-like: NA==NA => égal
  eq_sas <- function(a, b) {
    out <- (a == b)
    out[is.na(a) & is.na(b)] <- TRUE
    out[is.na(out)] <- FALSE
    out
  }
  
  # per variable stats
  per_var <- lapply(vars, function(v) {
    a <- base2[[v]]
    b <- comp2[[v]]
    eq <- eq_sas(a, b)
    ndif <- sum(!eq)
    missdif <- sum((is.na(a) & !is.na(b)) | (!is.na(a) & is.na(b)))
    
    maxdiff <- NA_real_
    if (is.numeric(a) && is.numeric(b)) {
      d <- abs(a - b)
      d[is.na(d)] <- -Inf
      maxdiff <- if (all(d == -Inf)) NA_real_ else max(d)
    }
    
    list(
      variable = v,
      type = if (is.character(a)) "CHAR" else if (is.numeric(a)) "NUM" else toupper(class(a)[1]),
      len = if (is.character(a)) max(nchar(a), na.rm = TRUE) else NA_integer_,
      ndif = ndif,
      maxdiff = maxdiff,
      missdif = missdif,
      unequal_idx = which(!eq)
    )
  })
  
  unequal_rows <- sort(unique(unlist(lapply(per_var, `[[`, "unequal_idx"))))
  first_unequal <- if (length(unequal_rows)) min(unequal_rows) else NA_integer_
  last_unequal  <- if (length(unequal_rows)) max(unequal_rows) else NA_integer_
  
  n_obs_some_unequal <- length(unequal_rows)
  n_obs_all_equal <- n - n_obs_some_unequal
  
  n_vars_all_equal <- sum(vapply(per_var, \(x) x$ndif == 0, logical(1)))
  n_vars_some_unequal <- sum(vapply(per_var, \(x) x$ndif > 0, logical(1)))
  n_vars_with_missing_dif <- sum(vapply(per_var, \(x) x$missdif > 0, logical(1)))
  total_values_unequal <- sum(vapply(per_var, \(x) x$ndif, numeric(1)))
  
  var_table <- do.call(rbind, lapply(per_var, \(x) {
    data.frame(
      Variable = x$variable,
      Type = x$type,
      Len = ifelse(is.na(x$len), NA_integer_, x$len),
      Ndif = x$ndif,
      MaxDif = ifelse(is.na(x$maxdiff), NA_real_, x$maxdiff),
      MissDif = x$missdif,
      stringsAsFactors = FALSE
    )
  }))
  var_table_unequal <- var_table[var_table$Ndif > 0, , drop = FALSE]
  
  # examples (SAS-like)
  ex_rows <- head(unequal_rows, maxprint)
  
  examples <- do.call(rbind, lapply(vars, function(v) {
    a <- base2[[v]][ex_rows]
    b <- comp2[[v]][ex_rows]
    eq <- eq_sas(a, b)
    keep <- which(!eq)
    if (!length(keep)) return(NULL)
    data.frame(
      Obs = ex_rows[keep],
      BaseValue = a[keep],
      CompareValue = b[keep],
      Var = v,
      stringsAsFactors = FALSE
    )
  }))
  
  if (!is.null(examples) && nrow(examples) > maxprint) {
    examples <- examples[seq_len(maxprint), , drop = FALSE]
    examples_maxprint_hit <- TRUE
  } else {
    examples_maxprint_hit <- FALSE
  }
  
  res <- list(
    title1 = title1, title2 = title2, title3 = title3,
    method = method,
    
    # store SAS-like dataset labels here
    base_name = base_label,
    compare_name = compare_label,
    
    dataset_summary = list(
      base_nvar = length(vars),
      compare_nvar = length(vars),
      base_nobs = nrow(base),
      compare_nobs = nrow(compare),
      nvars_in_common = length(vars),
      nobs_in_common = n
    ),
    observation_summary = list(
      first_obs = 1L,
      first_unequal = first_unequal,
      last_unequal = last_unequal,
      last_obs = n,
      n_obs_common = n,
      n_obs_read_base = nrow(base),
      n_obs_read_compare = nrow(compare),
      n_obs_some_unequal = n_obs_some_unequal,
      n_obs_all_equal = n_obs_all_equal
    ),
    values_comparison_summary = list(
      n_vars_all_equal = n_vars_all_equal,
      n_vars_some_unequal = n_vars_some_unequal,
      n_vars_with_missing_dif = n_vars_with_missing_dif,
      total_values_unequal = total_values_unequal
    ),
    var_table_unequal = var_table_unequal,
    examples = examples,
    examples_maxprint_hit = examples_maxprint_hit,
    maxprint = maxprint
  )
  class(res) <- "compare_sas_result"
  res
}

print.compare_sas_result <- function(x, ...) {
  # Titles (like SAS)
  if (!is.null(x$title1)) cat(x$title1, "\n")
  if (!is.null(x$title2)) cat(x$title2, "\n")
  if (!is.null(x$title3)) cat(x$title3, "\n")
  if (!is.null(x$title1) || !is.null(x$title2) || !is.null(x$title3)) cat("\n")
  
  cat("The COMPARE Procedure\n\n")
  cat(sprintf("Comparison of %s with %s\n", x$base_name, x$compare_name))
  cat(sprintf("(Method=%s)\n\n", x$method))
  
  cat("Data Set Summary\n\n")
  cat(sprintf("%-20s %10s %10s\n", "Dataset", "NVar", "NObs"))
  cat(sprintf("%-20s %10d %10d\n", x$base_name, x$dataset_summary$nvars_in_common, x$dataset_summary$base_nobs))
  cat(sprintf("%-20s %10d %10d\n\n", x$compare_name, x$dataset_summary$nvars_in_common, x$dataset_summary$compare_nobs))
  
  cat("Variables Summary\n\n")
  cat(sprintf("Number of Variables in Common: %d.\n\n", x$dataset_summary$nvars_in_common))
  
  o <- x$observation_summary
  cat("Observation Summary\n\n")
  cat(sprintf("%-18s %8s %8s\n", "", "Base", "Compare"))
  cat(sprintf("%-18s %8d %8d\n", "First Obs", o$first_obs, o$first_obs))
  cat(sprintf("%-18s %8s %8s\n", "First Unequal",
              ifelse(is.na(o$first_unequal), "-", o$first_unequal),
              ifelse(is.na(o$first_unequal), "-", o$first_unequal)))
  cat(sprintf("%-18s %8s %8s\n", "Last  Unequal",
              ifelse(is.na(o$last_unequal), "-", o$last_unequal),
              ifelse(is.na(o$last_unequal), "-", o$last_unequal)))
  cat(sprintf("%-18s %8d %8d\n\n", "Last  Obs", o$last_obs, o$last_obs))
  
  cat(sprintf("Number of Observations in Common: %d.\n", o$n_obs_common))
  cat(sprintf("Total Number of Observations Read from %s: %d.\n", x$base_name, o$n_obs_read_base))
  cat(sprintf("Total Number of Observations Read from %s: %d.\n\n", x$compare_name, o$n_obs_read_compare))
  cat(sprintf("Number of Observations with Some Compared Variables Unequal: %d.\n", o$n_obs_some_unequal))
  cat(sprintf("Number of Observations with All Compared Variables Equal:   %d.\n\n", o$n_obs_all_equal))
  
  v <- x$values_comparison_summary
  cat("Values Comparison Summary\n\n")
  cat(sprintf("Number of Variables Compared with All Observations Equal: %d.\n", v$n_vars_all_equal))
  cat(sprintf("Number of Variables Compared with Some Observations Unequal: %d.\n", v$n_vars_some_unequal))
  cat(sprintf("Number of Variables with Missing Value Differences: %d.\n", v$n_vars_with_missing_dif))
  cat(sprintf("Total Number of Values which Compare Unequal: %d.\n\n", v$total_values_unequal))
  
  cat("Variables with Unequal Values\n\n")
  if (nrow(x$var_table_unequal) == 0) {
    cat("None\n\n")
  } else {
    cat(sprintf("%-10s %-6s %5s %6s %8s %7s\n",
                "Variable", "Type", "Len", "Ndif", "MaxDif", "MissDif"))
    for (i in seq_len(nrow(x$var_table_unequal))) {
      r <- x$var_table_unequal[i, ]
      cat(sprintf("%-10s %-6s %5s %6d %8s %7d\n",
                  r$Variable,
                  r$Type,
                  ifelse(is.na(r$Len), "", r$Len),
                  r$Ndif,
                  ifelse(is.na(r$MaxDif), "", format(r$MaxDif, scientific = FALSE, trim = TRUE)),
                  r$MissDif))
    }
    cat("\n")
  }
  
  # --- repeat header like SAS page break (your screenshot 2) ---
  if (!is.null(x$examples) && nrow(x$examples) > 0) {
    cat("The COMPARE Procedure\n\n")
    cat(sprintf("Comparison of %s with %s\n", x$base_name, x$compare_name))
    cat(sprintf("(Method=%s)\n\n", x$method))
    
    cat("Value Comparison Results for Variables\n\n")
    
    for (vv in unique(x$examples$Var)) {
      exv <- x$examples[x$examples$Var == vv, , drop = FALSE]
      
      cat(sprintf("---- %s ----\n", vv))
      
      # 2-line header: DPT under Base/Compare, like SAS
      cat(sprintf("%6s | %-20s | %-20s\n", "", "Base Value", "Compare Value"))
      cat(sprintf("%6s | %-20s | %-20s\n", "Obs", vv, vv))
      cat(strrep("-", 55), "\n", sep = "")
      
      for (i in seq_len(nrow(exv))) {
        cat(sprintf("%6d | %-20s | %-20s\n",
                    exv$Obs[i],
                    ifelse(is.na(exv$BaseValue[i]), "", as.character(exv$BaseValue[i])),
                    ifelse(is.na(exv$CompareValue[i]), "", as.character(exv$CompareValue[i]))))
      }
      cat("\n")
    }
    
    if (x$examples_maxprint_hit) {
      cat(sprintf("NOTE: The MAXPRINT=(%d, %d) printing limit has been reached. No more values will be printed.\n",
                  x$maxprint, x$maxprint))
    }
  }
  
  invisible(x)
}
