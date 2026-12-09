library(DT)
library(htmltools)

#' #############################################################################
#'  @auteur Abdelmajid
#'  @titre viewer_output
#'
#'  @description
#'  Cette fonction affiche un data frame dans le Viewer de RStudio sous forme
#'  d’un tableau interactif DataTables (package DT), incluant :
#'    - un titre personnalisé,
#'    - un style d’en-tête configurable,
#'    - une taille de police ajustable,
#'    - un défilement horizontal,
#'    - une hauteur personnalisée dans le Viewer,
#'    - une première colonne figée (optionnel),
#'    - des boutons d’exportation (csv, excel, copier),
#'    - un menu dynamique « Show N entries » incluant l’option « All ».
#'
#'  @param df Un data frame R à afficher dans le Viewer.
#'  @param title Chaîne de caractères : titre affiché au-dessus du tableau.
#'  @param fontsize Taille de police des cellules (en px).
#'  @param header_fontsize Taille de police des noms de colonnes (en px).
#'  @param page_length Nombre de lignes affichées par défaut dans le tableau.
#'  @param length_menu Vecteur numérique définissant les choix dans
#'                     « Show N entries ». Le symbole -1 correspond à « All ».
#'                     Exemple : c(50, 100, 500, -1)
#'  @param scroll_x Booléen : active/désactive le défilement horizontal.
#'  @param filter Position des filtres par colonne.
#'         Valeurs possibles :
#'         - "none"   : aucun filtre
#'         - "top"    : filtres au-dessus des colonnes
#'         - "bottom" : filtres en-dessous des colonnes
#'  @param header_bg Couleur de fond de l’en-tête (CSS valid).
#'  @param header_color Couleur du texte de l’en-tête.
#'  @param table_height Hauteur du tableau dans le Viewer (ex. "700px", "85vh").
#'  @param freeze_first_column Booléen : fige la première colonne si TRUE.
#'  @param export_buttons Booléen : affiche les boutons d’exportation si TRUE.
#'
#'  @return
#'  Aucun retour. La fonction produit un affichage dans le Viewer de RStudio.
#'
#'  #############################################################################
viewer_output <- function(
    df,
    title = "Resultats",
    fontsize = 12,
    header_fontsize = 12,
    page_length = 50,
    length_menu = c(50, 100, 500, -1), # -1 = show all
    scroll_x = TRUE,
    filter = "top",
    header_bg = "#E6F2FA",
    header_color = "#00008B",
    table_height = "700px",
    freeze_first_column = TRUE,
    export_buttons = TRUE
) {
  # ---- Conversion du menu Show Entries ----
  # Remplace -1 par le libellé "All"
  length_labels <- ifelse(length_menu == -1, "All", as.character(length_menu))
  
  # ---- CSS principal ----
  # Inclut :
  #  - style de l’en-tête
  #  - ajustement de la hauteur dans le Viewer
  #  - réduction automatique de la taille des boutons d’exportation
  css <- sprintf(
    "
    /* -------- Style de l’en-tête -------- */
    table.dataTable thead th {
      background-color: %s !important;
      color: %s !important;
      font-size: %spx !important;
    }

    /* -------- Hauteur du tableau dans le Viewer -------- */
    div.dataTables_scrollBody {
      max-height: %s !important;
      height: %s !important;
    }
    
    /* -------- Titre  -------- */
    h2.viewer-title {
      font-size: 14px !important;
      margin-bottom: 8px !important;
      font-weight: bold;
    }


    /* -------- Boutons d’exportation (réduction automatique) -------- */
    div.dt-buttons button.dt-button,
    div.dt-buttons a.dt-button {
      font-size: 11px !important;
      padding: 2px 6px !important;
      line-height: 1.2 !important;
      border-radius: 2px !important;
    }

    /* Boutons type Bootstrap (si présents) */
    div.dt-buttons .btn {
      font-size: 11px !important;
      padding: 2px 6px !important;
      line-height: 1.2 !important;
      border-radius: 2px !important;
    }

    /* Espacement sous la barre de boutons */
    div.dt-buttons {
      margin-bottom: 6px !important;
    }
    ",
    header_bg, header_color, header_fontsize,
    table_height, table_height
  )
  
  # ---- Options DataTables ----
  # Important : on n’utilise PAS scrollY pour conserver le menu "Show Entries".
  dt_opt <- list(
    pageLength = page_length,
    lengthMenu = list(length_menu, length_labels),
    autoWidth = TRUE,
    scrollX = scroll_x,
    scrollCollapse = FALSE
  )
  
  # ---- Figer la première colonne ----
  if (freeze_first_column) {
    dt_opt$fixedColumns <- list(leftColumns = 1)
  }
  
  # ---- Boutons d’exportation ----
  # dom = "Blfrtip" => B = buttons, l = show entries
  if (export_buttons) {
    dt_opt$dom <- "Blfrtip"
    dt_opt$buttons <- c("copy", "csv", "excel")
  } else {
    dt_opt$dom <- "lfrtip"
  }
  
  # ---- Construction du tableau DataTables ----
  dt_table <- datatable(
    df,
    filter = filter,
    extensions = c("FixedColumns", "Buttons"),
    options = dt_opt,
    class = "stripe hover compact"   # compact : réduit l’espace entre lignes
  ) %>%
    # Application de la taille de police aux cellules
    formatStyle(
      names(df),
      fontSize = paste0(fontsize, "px")
    )
  
  # ---- Construction du contenu pour le Viewer ----
  output <- tagList(
    tags$head(tags$style(HTML(css))), # injection CSS
    tags$h2(
      class = "viewer-title",
      HTML(gsub("\n", "<br>", title))
    ), # titre du tableau
    dt_table
  )
  
  # ---- Affichage final ----
  html_print(output)
}
