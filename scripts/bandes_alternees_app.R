# ==============================================================================
# Bandes alternées à une échelle choisie : calcul, carte et interface
#
# Paquets : install.packages(c("sf", "ggplot2", "ggspatial", "shiny"))
# Utilisation : source("bandes_alternees_app.R") ouvre l'interface.
# Sans interface : voir creer_bandes_alternees() et carte_bandes().
# ==============================================================================
library(sf)
library(ggplot2)
library(ggspatial)
library(grid)

PALETTE <- c("#D9A03F", "#9CC25B", "#2F6B3C", "#E9DFC9",
             "#6FA8C9", "#C0675C", "#8E7BB0", "#8C8C8C")
PAPIERS <- list(A4 = c(29.7, 21), A3 = c(42, 29.7), A2 = c(59.4, 42),
                A1 = c(84.1, 59.4), A0 = c(118.9, 84.1))       # cm, paysage

fr <- function(x, d = 1) {
  format(round(x, d), big.mark = "\u00a0", decimal.mark = ",", scientific = FALSE, trim = TRUE)
}
arreter <- function(...) stop(..., call. = FALSE)

# ------------------------------------------------------------------------------
# 1. CALCUL DES BANDES
# ------------------------------------------------------------------------------
# Lit la couche, la met en mètres et calcule les parts et l'étendue de chaque zone
preparer <- function(carte, champs, crs_proj = NULL, orientation = "vertical") {
  zones <- if (is.character(carte)) st_read(carte, quiet = TRUE) else carte
  if (!inherits(zones, "sf")) arreter("'carte' doit être un objet sf ou un chemin de fichier.")
  if (!orientation %in% c("vertical", "horizontal")) {
    arreter("'orientation' doit être \"vertical\" ou \"horizontal\".")
  }
  manquants <- setdiff(champs, names(zones))
  if (length(manquants)) {
    arreter("Champ(s) introuvable(s) dans la carte : ", paste(manquants, collapse = ", "))
  }
  if (is.na(st_crs(zones))) arreter("La couche n'a pas de système de coordonnées.")

  if (st_is_longlat(zones)) {
    if (is.null(crs_proj)) {                      # zone UTM du centre de la couche
      bb <- st_bbox(st_transform(st_as_sfc(st_bbox(zones)), 4326))
      lon <- (bb[["xmin"]] + bb[["xmax"]]) / 2
      lat <- (bb[["ymin"]] + bb[["ymax"]]) / 2
      crs_proj <- (if (lat >= 0) 32600 else 32700) + floor((lon + 180) / 6) + 1
    }
    zones <- st_transform(zones, crs_proj)
  }
  if (!identical(st_crs(zones)$units_gdal, "metre")) {
    arreter("La couche doit être dans un système de coordonnées en mètres.")
  }
  invalides <- !(st_is_valid(zones) %in% TRUE)
  if (any(invalides)) {
    g <- st_geometry(zones)
    g[invalides] <- st_make_valid(g[invalides])
    st_geometry(zones) <- g
  }

  vals <- vapply(champs, function(ch) as.numeric(zones[[ch]]), numeric(nrow(zones)))
  vals <- matrix(vals, ncol = length(champs))
  vals[is.na(vals) | vals < 0] <- 0
  bb <- matrix(vapply(st_geometry(zones), function(g) as.numeric(st_bbox(g)), numeric(4)),
               ncol = 4, byrow = TRUE)            # xmin, ymin, xmax, ymax
  utiles <- which(rowSums(vals) > 0 & !st_is_empty(zones))
  if (!length(utiles)) arreter("Aucune zone n'a de valeur à représenter.")
  largeur <- if (orientation == "vertical") bb[, 3] - bb[, 1] else bb[, 4] - bb[, 2]
  parts <- vals / rowSums(vals)
  list(zones = zones, champs = champs, vals = vals, parts = parts, bb = bb, utiles = utiles,
       largeur = largeur, orientation = orientation,
       etroit = utiles[which.min(largeur[utiles])],
       part_min = min(parts[utiles, ][parts[utiles, ] > 0]),
       etendue = c(max(bb[, 3], na.rm = TRUE) - min(bb[, 1], na.rm = TRUE),
                   max(bb[, 4], na.rm = TRUE) - min(bb[, 2], na.rm = TRUE)))
}

# Place disponible pour les zones, en cm, une fois l'habillage de la carte déduit
place_papier <- function(papier, portrait = FALSE, n_classes = 4) {
  if (!papier %in% names(PAPIERS)) {
    arreter("Papier inconnu : ", papier, ". Choix : ", paste(names(PAPIERS), collapse = ", "))
  }
  page <- PAPIERS[[papier]]
  if (portrait) page <- rev(page)
  lignes <- ceiling(n_classes / 4)
  cadre <- c(page[1] - 3.4, page[2] - 6.2 - 0.7 * (lignes - 1))
  list(page = page, cadre = cadre, zones = cadre - c(1, 3))   # 3 cm : échelle et nord
}

# Contrôle d'une échelle. Renvoie la base (règle du cours) et les problèmes trouvés.
controler_echelle <- function(p, echelle, place = NULL, bande_min_mm = 0.5) {
  l_cm <- p$largeur[p$etroit] / echelle * 100
  base <- if (l_cm <= 2) 1 else if (l_cm <= 4) 2 else 4
  fine <- p$part_min * base * 10
  pb <- NULL
  if (l_cm <= base * (1 + 1e-9)) {
    pb <- paste0("la zone la plus étroite (n° ", p$etroit, ") mesure ", fr(l_cm, 2),
                 " cm sur la carte pour un cycle de ", base,
                 " cm : les bandes ne peuvent pas s'y répéter.")
  } else if (fine < bande_min_mm * (1 - 1e-9)) {
    pb <- paste0("la bande la plus fine mesurerait ", fr(fine, 2),
                 " mm (minimum : ", fr(bande_min_mm, 2), " mm).")
  }
  if (is.null(pb) && !is.null(place)) {
    taille <- p$etendue / echelle * 100
    if (any(taille > place$zones * (1 + 1e-9))) {
      pb <- paste0("la carte mesurerait ", fr(taille[1]), " x ", fr(taille[2]),
                   " cm, pour ", fr(place$zones[1]), " x ", fr(place$zones[2]),
                   " cm disponibles sur la feuille.")
    }
  }
  list(l_cm = l_cm, base_cm = base, bande_mm = fine, probleme = pb)
}

# Échelles « rondes » qui conviennent (dénominateurs croissants)
echelles_possibles <- function(p, place = NULL, bande_min_mm = 0.5) {
  rondes <- sort(as.vector(outer(c(1, 1.25, 1.5, 2, 2.5, 3, 4, 5, 6, 7.5, 8), 10^(2:7))))
  ok <- vapply(rondes, function(e) {
    is.null(controler_echelle(p, e, place, bande_min_mm)$probleme)
  }, logical(1))
  rondes[ok]
}

verifier_echelle <- function(p, echelle, place = NULL, bande_min_mm = 0.5) {
  if (!is.numeric(echelle) || length(echelle) != 1 || !is.finite(echelle) || echelle <= 1) {
    arreter("L'échelle doit être un nombre supérieur à 1, ex. 750000 pour 1/750 000.")
  }
  ctl <- controler_echelle(p, echelle, place, bande_min_mm)
  if (!is.null(ctl$probleme)) {
    ok <- echelles_possibles(p, place, bande_min_mm)
    conseil <- if (length(ok)) {
      paste0("Échelle convenable la plus proche : 1/",
             fr(ok[which.min(abs(log(ok / echelle)))], 0), ".")
    } else if (!is.null(place)) {
      "Aucune échelle ne convient sur cette feuille : prenez un papier plus grand."
    } else {
      "Aucune échelle ne convient : réduisez 'bande_min_mm'."
    }
    arreter("Échelle 1/", fr(echelle, 0), " non appropriée : ", ctl$probleme, "\n", conseil)
  }
  ctl
}

calculer_bandes <- function(p, base_m, libelles = p$champs) {
  crs <- st_crs(p$zones)
  geoms <- st_geometry(p$zones)
  vertical <- p$orientation == "vertical"
  n_max <- sum(ceiling(p$largeur[p$utiles] / base_m)) * length(p$champs)
  if (n_max > 50000) {
    arreter("Cette échelle produirait environ ", fr(n_max, 0), " bandes : choisissez-en une plus petite.")
  }

  rectangle <- function(a, b, c1, c2) {
    m <- cbind(c(a, b, b, a, a), c(c1, c1, c2, c2, c1))
    st_polygon(list(if (vertical) m else m[, 2:1]))
  }

  # Toutes les bandes d'une zone sont découpées en un seul appel
  decouper <- function(i) {
    bb <- p$bb[i, ]
    debut   <- if (vertical) bb[1] else bb[2]
    travers <- if (vertical) bb[c(2, 4)] else bb[c(1, 3)]
    larg <- p$largeur[i]
    k <- which(p$parts[i, ] > 0)
    bornes <- c(0, cumsum(p$parts[i, k]))
    bornes[length(bornes)] <- 1
    n <- ceiling(larg / base_m - 1e-9)
    cycle <- rep(seq_len(n), each = length(k))
    de <- (cycle - 1 + rep(bornes[-length(bornes)], n)) * base_m
    a  <- pmin((cycle - 1 + rep(bornes[-1], n)) * base_m, larg)
    garder <- a - de > base_m * 1e-9                # au-delà de la zone : rien
    k <- rep(k, n)[garder]
    cycle <- cycle[garder]

    rects <- st_sfc(Map(rectangle, debut + de[garder], debut + a[garder],
                        travers[1], travers[2]), crs = crs)
    b <- st_intersection(geoms[i], rects)
    j <- attr(b, "idx")[, 2]
    for (m in which(st_is(b, "GEOMETRYCOLLECTION"))) {
      b[m] <- st_union(suppressWarnings(st_collection_extract(b[m], "POLYGON")))
    }
    ok <- st_dimension(b) %in% 2                    # ni lignes, ni points
    list(id = rep(i, sum(ok)), k = k[j[ok]], cycle = cycle[j[ok]],
         geom = st_cast(b[ok], "MULTIPOLYGON"))
  }

  res <- lapply(p$utiles, decouper)
  id <- unlist(lapply(res, `[[`, "id"))
  k  <- unlist(lapply(res, `[[`, "k"))
  st_sf(id_zone  = id,
        classe   = factor(libelles[k], levels = libelles),
        valeur   = p$vals[cbind(id, k)],
        pourcent = round(p$parts[cbind(id, k)] * 100, 2),
        cycle    = unlist(lapply(res, `[[`, "cycle")),
        geometry = do.call(c, lapply(res, `[[`, "geom")))
}

noms_des_champs <- function(champs_vars) {
  if (!is.null(names(champs_vars)) && all(names(champs_vars) != "")) names(champs_vars)
  else as.character(champs_vars)
}

# carte       : objet sf ou chemin de fichier
# echelle     : dénominateur, ex. 750000 pour 1/750 000
# champs_vars : c("Champ1", "Champ2") ou c(Champ1 = "#E6B800", Champ2 = "#99CC00")
# crs_proj    : système en mètres si la couche est en degrés (NULL = zone UTM automatique)
creer_bandes_alternees <- function(carte, echelle, champs_vars, crs_proj = NULL,
                                   orientation = "vertical", bande_min_mm = 0.5) {
  p <- preparer(carte, noms_des_champs(champs_vars), crs_proj, orientation)
  ctl <- verifier_echelle(p, echelle, bande_min_mm = bande_min_mm)
  base_m <- ctl$base_cm * echelle / 100
  message("Zone la plus étroite : ", fr(ctl$l_cm, 2), " cm au 1/", fr(echelle, 0),
          " -> base 100 % = ", ctl$base_cm, " cm (", fr(base_m / 1000, 2), " km)")
  bandes <- calculer_bandes(p, base_m)
  attr(bandes, "base_cm")    <- ctl$base_cm
  attr(bandes, "base_100_m") <- base_m
  attr(bandes, "echelle")    <- echelle
  bandes
}

# ------------------------------------------------------------------------------
# 2. CARTE À L'ÉCHELLE EXACTE
# ------------------------------------------------------------------------------
# Prépare la carte. Les cm sont exacts si le PDF est imprimé à 100 % (« taille réelle »).
# echelle  : NULL = la plus grande échelle ronde qui tient sur la feuille
# couleurs : NULL = celles de champs_vars si ce sont des couleurs, sinon palette
carte_bandes <- function(carte, echelle = NULL, champs_vars, libelles = NULL, couleurs = NULL,
                         champ_nom = NULL, titre = "Utilisation du sol",
                         source = NULL, auteur = NULL, date = format(Sys.Date(), "%d/%m/%Y"),
                         papier = "A4", portrait = FALSE, orientation = "vertical",
                         fichier = NULL, gpkg = NULL, crs_proj = NULL, bande_min_mm = 0.5) {
  champs <- noms_des_champs(champs_vars)
  if (is.null(libelles)) libelles <- champs
  if (is.null(couleurs)) {
    couleurs <- if (!is.null(names(champs_vars)) && all(grepl("^#", champs_vars))) {
      unname(champs_vars)
    } else if (length(champs) <= length(PALETTE)) {
      PALETTE[seq_along(champs)]
    } else {
      hcl.colors(length(champs), "Set 2")
    }
  }
  if (length(libelles) != length(champs) || length(couleurs) != length(champs)) {
    arreter("Il faut un libellé et une couleur par variable.")
  }
  if (anyDuplicated(libelles)) arreter("Deux variables ont le même texte de légende.")

  p <- preparer(carte, champs, crs_proj, orientation)
  if (!is.null(champ_nom) && !champ_nom %in% names(p$zones)) {
    arreter("Champ introuvable : ", champ_nom)
  }
  place <- place_papier(papier, portrait, length(champs))
  if (is.null(echelle)) {
    ok <- echelles_possibles(p, place, bande_min_mm)
    if (!length(ok)) arreter("Aucune échelle ne convient sur cette feuille : ",
                             "prenez un papier plus grand.")
    echelle <- ok[1]
  }
  ctl <- verifier_echelle(p, echelle, place, bande_min_mm)
  bandes <- calculer_bandes(p, ctl$base_cm * echelle / 100, libelles)
  if (!is.null(champ_nom)) bandes$zone <- as.character(p$zones[[champ_nom]])[bandes$id_zone]

  m <- list(bandes = bandes, contours = p$zones, echelle = echelle, base_cm = ctl$base_cm,
            place = place, champ_nom = champ_nom, titre = titre, source = source,
            auteur = auteur, date = date, libelles = libelles, couleurs = couleurs)
  class(m) <- "carte_bandes"
  if (!is.null(gpkg)) enregistrer_gpkg(m, gpkg, if (is.character(carte)) carte)
  if (!is.null(fichier)) enregistrer_carte(m, fichier)
  m
}

dessin_ggplot <- function(m) {
  bb <- st_bbox(m$contours)
  taille <- m$place$cadre * m$echelle / 100         # emprise du cadre, en mètres
  cx <- (bb[["xmin"]] + bb[["xmax"]]) / 2
  cy <- (bb[["ymin"]] + bb[["ymax"]]) / 2 - 1 * m$echelle / 100    # place en bas
  degres <- function(pos, neg) function(x) {
    ifelse(is.na(x), NA, paste0(format(abs(x), decimal.mark = ",", trim = TRUE,
                                       drop0trailing = TRUE), "°", ifelse(x < 0, neg, pos)))
  }
  pied <- c(if (length(m$source)) paste("Source :", m$source),
            if (length(m$date))   paste("Date :", m$date),
            if (length(m$auteur)) paste("Auteur :", m$auteur))

  g <- ggplot() +
    geom_sf(data = m$bandes, aes(fill = classe), colour = "grey35", linewidth = 0.15) +
    geom_sf(data = m$contours, fill = NA, colour = "black", linewidth = 0.8) +
    scale_fill_manual(values = setNames(m$couleurs, m$libelles), name = "Légende",
                      drop = FALSE, guide = guide_legend(ncol = 4, byrow = TRUE)) +
    scale_x_continuous(labels = degres("E", "O")) +
    scale_y_continuous(labels = degres("N", "S")) +
    coord_sf(crs = st_crs(m$bandes), expand = FALSE,
             xlim = cx + c(-0.5, 0.5) * taille[1], ylim = cy + c(-0.5, 0.5) * taille[2]) +
    annotation_scale(location = "bl", width_hint = 0.25, height = unit(2.5, "mm"),
                     text_cex = 0.85, pad_x = unit(5, "mm"), pad_y = unit(4, "mm")) +
    annotation_north_arrow(location = "br", which_north = "true",   # nord géographique
                           height = unit(17, "mm"), width = unit(13, "mm"),
                           pad_x = unit(4, "mm"), pad_y = unit(3, "mm"),
                           style = north_arrow_fancy_orienteering(text_size = 11)) +
    labs(title = m$titre, x = NULL, y = NULL,
         subtitle = paste0("Échelle : 1/", fr(m$echelle, 0), "   |   Base : ",
                           m$base_cm, " cm = 100 %"),
         caption = paste(pied, collapse = "   |   ")) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold", size = 17, hjust = 1),
          plot.subtitle = element_text(colour = "grey25", size = 10.5, hjust = 1),
          plot.caption = element_text(colour = "grey30", size = 9, hjust = 1),
          legend.position = "bottom", legend.justification = "left",
          legend.title = element_text(face = "bold"),
          legend.key = element_rect(colour = "grey35", linewidth = 0.3),
          panel.grid = element_line(colour = "grey88", linewidth = 0.25),
          panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.5),
          axis.text = element_text(colour = "grey40", size = 8),
          plot.margin = margin(0, 0, 0, 0))
  if (!is.null(m$champ_nom)) {
    pts <- st_sf(nom = as.character(m$contours[[m$champ_nom]]),
                 geometry = st_point_on_surface(st_geometry(m$contours)))
    g <- g + geom_sf_label(data = pts, aes(label = nom), fontface = "bold", size = 4,
                           fill = "white", alpha = 0.85)
  }
  g
}

# Dessine la page : le cadre de la carte a une taille fixée en cm, d'où l'échelle exacte
dessiner_page <- function(m) {
  t <- ggplotGrob(dessin_ggplot(m))
  panneau <- t$layout[t$layout$name == "panel", ]
  t$widths[panneau$l]  <- unit(m$place$cadre[1], "cm")
  t$heights[panneau$t] <- unit(m$place$cadre[2], "cm")
  grid.newpage()
  grid.rect(width = unit(1, "npc") - unit(1.2, "cm"), height = unit(1, "npc") - unit(1.2, "cm"),
            gp = gpar(fill = NA, lwd = 2.5))
  grid.draw(t)
  invisible(t)
}
print.carte_bandes <- function(x, ...) { dessiner_page(x); invisible(x) }

enregistrer_carte <- function(m, fichier, dpi = 300) {
  pouces <- m$place$page / 2.54
  ext <- tolower(tools::file_ext(fichier))
  if (ext == "pdf") {
    cairo_pdf(fichier, width = pouces[1], height = pouces[2])
  } else if (ext == "png") {
    png(fichier, width = pouces[1], height = pouces[2], units = "in", res = dpi, type = "cairo")
  } else {
    arreter("'fichier' doit finir par .pdf ou .png")
  }
  on.exit(dev.off())
  dessiner_page(m)
  invisible(fichier)
}

enregistrer_gpkg <- function(m, gpkg, origine = NULL) {
  if (tolower(tools::file_ext(gpkg)) != "gpkg") arreter("'gpkg' doit finir par .gpkg")
  if (!is.null(origine) &&
      normalizePath(gpkg, mustWork = FALSE) == normalizePath(origine, mustWork = FALSE)) {
    arreter("Choisissez un autre nom que celui du fichier source, pour ne pas le modifier.")
  }
  st_write(m$bandes,   gpkg, layer = "bandes",   delete_layer = TRUE, quiet = TRUE)
  st_write(m$contours, gpkg, layer = "contours", delete_layer = TRUE, quiet = TRUE)
  invisible(gpkg)
}

# ------------------------------------------------------------------------------
# 3. INTERFACE
# ------------------------------------------------------------------------------
# Prépare les fichiers envoyés (Shapefile en plusieurs fichiers, archive .zip…)
fichier_principal <- function(envoi) {
  dossier <- tempfile("couche")
  dir.create(dossier)
  chemins <- file.path(dossier, basename(envoi$name))
  file.copy(envoi$datapath, chemins)
  for (z in chemins[grepl("\\.zip$", chemins, ignore.case = TRUE)]) utils::unzip(z, exdir = dossier)
  tous <- list.files(dossier, recursive = TRUE, full.names = TRUE)
  ok <- tous[grepl("\\.(gpkg|shp|geojson|json|kml|sqlite)$", tous, ignore.case = TRUE)]
  if (!length(ok)) arreter("Aucune couche reconnue. Pour un Shapefile, sélectionnez ensemble ",
                           "les fichiers .shp, .shx, .dbf et .prj, ou un .zip.")
  shp <- ok[grepl("\\.shp$", ok, ignore.case = TRUE)]
  if (length(shp) && !any(grepl("\\.shx$", tous, ignore.case = TRUE))) {
    arreter("Shapefile incomplet : sélectionnez ensemble les fichiers .shp, .shx, .dbf et .prj.")
  }
  ok[1]
}

interface_bandes <- function() {
  library(shiny)
  options(shiny.maxRequestSize = 300 * 1024^2)

  ui <- fluidPage(
    lang = "fr",
    tags$head(tags$title("Bandes alternées"), tags$style(HTML("
      body { padding-top: 12px; }
      h4 { margin: 14px 0 8px; font-weight: 600; font-size: 15px; }
      .well { padding: 6px 16px 14px; }
      .form-group { margin-bottom: 10px; }
      #fichier_progress { height: 5px; margin-bottom: 0; }
      #fichier_progress .progress-bar { font-size: 0; }
      #variables table { width: 100%; }
      #variables td { padding: 2px 4px 2px 0; vertical-align: middle; }
      #variables .form-group, #variables .checkbox { margin: 0; }
      #variables .shiny-input-container { width: 100% !important; }
      #variables input[type=color] { width: 40px; height: 32px; padding: 2px; }
      .info { background: #eef4ee; border-left: 4px solid #2F6B3C; padding: 8px 10px; }
      .probleme { background: #fbeceb; border-left: 4px solid #b3362b; padding: 8px 10px;
                  white-space: pre-line; }
      #apercu img { width: 100%; height: auto; border: 1px solid #ccc; }"))),
    sidebarLayout(
      sidebarPanel(
        width = 5,
        h4("1. Couche de polygones"),
        fileInput("fichier", NULL, multiple = TRUE, buttonLabel = "Charger un fichier…",
                  placeholder = "GeoPackage, Shapefile, GeoJSON…", width = "100%"),
        uiOutput("choix_couche"),
        h4("2. Variables à représenter"),
        uiOutput("variables"),
        h4("3. Échelle de la représentation"),
        fluidRow(
          column(6, numericInput("echelle", "Échelle 1/…", value = NA, min = 2, step = 50000)),
          column(6, selectInput("papier", "Feuille", names(PAPIERS), selectize = FALSE))),
        fluidRow(
          column(6, radioButtons("page", "Page", c("Paysage" = "l", "Portrait" = "p"), inline = TRUE)),
          column(6, radioButtons("sens", "Bandes", c("Verticales" = "vertical",
                                                     "Horizontales" = "horizontal"), inline = TRUE))),
        uiOutput("echelles"),
        actionButton("conseil", "Utiliser l'échelle conseillée"),
        h4("4. Carte"),
        selectInput("nom", "Nom des zones", c("(aucun)" = ""), width = "100%", selectize = FALSE),
        textInput("titre", "Titre", "Utilisation du sol", width = "100%"),
        fluidRow(column(6, textInput("source", "Source")), column(6, textInput("auteur", "Auteur")))
      ),
      mainPanel(
        width = 7,
        uiOutput("etat"),
        br(),
        imageOutput("apercu", height = "auto"),
        br(),
        uiOutput("telecharger")
      )
    )
  )

  server <- function(input, output, session) {
    lignes <- reactiveVal(NULL)       # une ligne par champ : champ, actif, libelle, couleur

    essai <- function(expr) tryCatch(expr, error = function(e) {
      structure(list(message = conditionMessage(e)), class = "echec")
    })
    rate <- function(x) inherits(x, "echec")

    chemin <- reactive({ req(input$fichier); essai(fichier_principal(input$fichier)) })
    couches <- reactive({
      req(!rate(chemin()))
      essai({
        l <- st_layers(chemin())
        type <- vapply(l$geomtype, function(t) paste(t, collapse = " "), "")
        l$name[!grepl("Point|Line", type) & type != "NA" & type != ""]
      })
    })
    output$choix_couche <- renderUI({
      req(!rate(couches()), length(couches()) > 1)
      selectInput("couche", "Couche du fichier", couches(), width = "100%", selectize = FALSE)
    })
    zones <- reactive({
      if (rate(chemin())) return(chemin())
      if (rate(couches())) return(couches())
      essai({
        if (!length(couches())) arreter("Ce fichier ne contient aucune couche de polygones.")
        nom <- if (length(couches()) == 1) couches() else req(input$couche)
        req(nom %in% couches())
        z <- st_read(chemin(), layer = nom, quiet = TRUE)
        if (!all(st_dimension(z) %in% c(2, NA))) arreter("Cette couche ne contient pas que des polygones.")
        z
      })
    })

    # --- Variables
    observeEvent(zones(), {
      if (rate(zones())) return(lignes(NULL))
      t <- st_drop_geometry(zones())
      num <- names(t)[vapply(t, is.numeric, TRUE)]
      num <- num[!tolower(num) %in% c("fid", "id", "ogc_fid", "objectid", "gid")]
      lignes(if (length(num)) data.frame(
        champ = num, actif = length(num) <= length(PALETTE), libelle = gsub("_", " ", num),
        couleur = rep_len(PALETTE, length(num))))
      texte <- setdiff(names(t), names(t)[vapply(t, is.numeric, TRUE)])
      updateSelectInput(session, "nom", choices = c("(aucun)" = "", names(t)),
                        selected = if (length(texte)) texte[1] else "")
    })
    output$variables <- renderUI({
      l <- lignes()
      if (is.null(l)) {
        return(p(if (is.null(input$fichier)) "Chargez d'abord une couche."
                 else "Aucun champ numérique dans cette couche."))
      }
      tagList(
        tags$table(lapply(seq_len(nrow(l)), function(i) {
          maj <- function(quoi) sprintf(
            "Shiny.setInputValue('modif', {ligne: %d, quoi: '%s', valeur: %s, n: Math.random()})",
            i, quoi, if (quoi == "actif") "this.checked" else "this.value")
          bouton <- function(signe, sens, nom) tags$button(
            type = "button", class = "btn btn-default btn-sm", title = nom, `aria-label` = nom,
            onclick = sprintf("Shiny.setInputValue('ordre', {ligne: %d, sens: %d, n: Math.random()})",
                              i, sens), signe)
          tags$tr(
            tags$td(tags$label(style = "font-weight: normal; margin: 0;",
              tags$input(type = "checkbox", checked = if (l$actif[i]) NA, onchange = maj("actif")),
              l$champ[i])),
            tags$td(tags$input(type = "text", class = "form-control", value = l$libelle[i],
                               `aria-label` = "Texte de la légende", onchange = maj("libelle"))),
            tags$td(tags$input(type = "color", value = l$couleur[i], `aria-label` = "Couleur",
                               onchange = maj("couleur"))),
            tags$td(style = "white-space: nowrap;", bouton("↑", -1, "Monter"), bouton("↓", 1, "Descendre")))
        })),
        helpText("Texte de la légende, couleur et ordre des bandes."))
    })
    observeEvent(input$modif, {
      l <- lignes(); m <- input$modif
      req(m$ligne <= nrow(l))
      l[m$ligne, m$quoi] <- if (m$quoi == "libelle" && !nzchar(trimws(m$valeur))) l$champ[m$ligne] else m$valeur
      lignes(l)
    })
    observeEvent(input$ordre, {
      l <- lignes(); i <- input$ordre$ligne; j <- i + input$ordre$sens
      if (j >= 1 && j <= nrow(l)) { l[c(i, j), ] <- l[c(j, i), ]; rownames(l) <- NULL; lignes(l) }
    })

    # --- Échelle
    actifs <- reactive({ l <- lignes(); req(l); l[l$actif, ] })
    champs_actifs <- reactive(actifs()$champ)
    prep <- reactive({
      req(zones(), !rate(zones()), length(champs_actifs()) > 0)
      essai(preparer(zones(), champs_actifs(), orientation = input$sens))
    })
    possibles <- reactive({
      req(!rate(prep()))
      echelles_possibles(prep(), place_papier(input$papier, input$page == "p", length(champs_actifs())))
    })
    output$echelles <- renderUI({
      e <- possibles()
      if (!length(e)) return(div(class = "probleme", "Aucune échelle ne convient sur cette feuille : ",
                                 "prenez un papier plus grand."))
      p(paste0(if (length(e) == 1) paste0("Échelle possible : 1/", fr(e, 0))
               else paste0("Échelles possibles : du 1/", fr(e[1], 0), " au 1/", fr(e[length(e)], 0)),
               ". Conseillée : 1/", fr(e[1], 0), "."))
    })
    observeEvent(input$conseil, {
      req(length(possibles()) > 0)
      updateNumericInput(session, "echelle", value = possibles()[1])
    })
    observeEvent(zones(), {           # échelle conseillée au chargement d'une couche
      e <- essai(possibles())
      if (!rate(e) && length(e)) updateNumericInput(session, "echelle", value = e[1])
    }, priority = -1)

    # --- Carte
    reglages <- debounce(reactive(list(
      l = actifs(), echelle = input$echelle, papier = input$papier, portrait = input$page == "p",
      sens = input$sens, nom = input$nom, titre = input$titre,
      source = trimws(input$source), auteur = trimws(input$auteur))), 600)
    carte <- reactive({
      req(input$fichier)
      if (rate(zones())) return(zones())
      r <- reglages()
      essai({
        if (!nrow(r$l)) arreter("Cochez au moins une variable.")
        carte_bandes(zones(), if (is.null(r$echelle)) NA_real_ else r$echelle, r$l$champ,
                     r$l$libelle, r$l$couleur,
                     champ_nom = if (nzchar(r$nom) && r$nom %in% names(zones())) r$nom,
                     titre = r$titre, source = if (nzchar(r$source)) r$source,
                     auteur = if (nzchar(r$auteur)) r$auteur,
                     papier = r$papier, portrait = r$portrait, orientation = r$sens)
      })
    })
    output$etat <- renderUI({
      if (is.null(input$fichier)) return(div(class = "info", "Chargez une couche pour voir la carte."))
      m <- carte()
      if (rate(m)) return(div(class = "probleme", m$message))
      div(class = "info", paste0(
        "Échelle 1/", fr(m$echelle, 0), " : ", m$base_cm, " cm = 100 %, soit ",
        fr(m$base_cm * m$echelle / 1e5, 2), " km sur le terrain. ", nrow(m$bandes), " bandes."))
    })
    output$apercu <- renderImage({
      m <- carte()
      req(!rate(m))
      f <- tempfile(fileext = ".png")
      enregistrer_carte(m, f, dpi = 1500 / (max(m$place$page) / 2.54))
      list(src = f, alt = "Aperçu de la carte des bandes alternées")
    }, deleteFile = TRUE)
    output$telecharger <- renderUI({
      req(!rate(carte()))
      tagList(downloadButton("pdf", "Carte PDF"), downloadButton("png", "Carte PNG"),
              downloadButton("gpkg", "Couches GeoPackage"),
              helpText("Imprimez le PDF à 100 % (« taille réelle ») : les centimètres seront exacts."))
    })
    output$pdf  <- downloadHandler("carte_bandes.pdf", function(f) enregistrer_carte(carte(), f))
    output$png  <- downloadHandler("carte_bandes.png", function(f) enregistrer_carte(carte(), f))
    output$gpkg <- downloadHandler("bandes_alternees.gpkg", function(f) enregistrer_gpkg(carte(), f))
  }
  shinyApp(ui, server)
}

if (interactive()) print(interface_bandes())
