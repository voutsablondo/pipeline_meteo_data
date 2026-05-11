# SCRIPT 7 - Génération des animations GIF pour l'application Shiny
# Objectif : produire les animations affichées dans l'application Shiny
#            à partir des données calculées par le script 7.
#
# Flux de travail :
#   1. PNGs générés dans ../data/carte_temperature/ et ../data/images_station/
#   2. GIFs assemblés dans ../data/
#   3. GIFs copiés vers ../App shiny température/www/
#
# Ce script s'exécute après le script 7 (les objets data_stations,
# data_climat et france_canton doivent être en mémoire).
#
# Output : ../App shiny température/www/Evolution_carte_temperature.gif
#          ../App shiny température/www/Evolution_stations.gif

library(tmap)
library(magick)
library(av)
library(geodata)
library(sf)
library(tidyverse)
library(data.table)


# PARAMÈTRES ----

# Dossiers de travail intermédiaires (pipeline)
DIR_CARTES_TEMP    <- file.path("..", "data", "carte_temperature")
DIR_CARTES_STATION <- file.path("..", "data", "images_station")

# Chemins des GIFs dans le dossier data/ (zone de production pipeline)
PATH_GIF_TEMP    <- file.path("..", "data", "Evolution_carte_temperature.gif")
PATH_GIF_STATION <- file.path("..", "data", "Evolution_stations.gif")
PATH_IMAGES_CARTES <- file.path("..", "data", "carte_temperature")

# Dossier www/ de la Shiny (destination finale après copie)
DIR_WWW <- file.path("..", "App shiny température", "www")

# Plage temporelle des animations
ANNEES <- 1950:2022

# CHARGEMENT DES DONNÉES ----
# Chargement explicite des objets nécessaires aux deux GIFs.
# Si le script 08 est exécuté à la suite du script 07 dans la même session,
# ces objets sont déjà en mémoire et le chargement est quasi-instantané.

PATH_STRATE  <- file.path("..", "data", "donnees_temperature_par_strate.Rdata")
PATH_SHINY   <- file.path("..", "data", "data_a_charger.Rdata")

stopifnot("donnees_temperature_par_strate.Rdata introuvable. Lancer le script 07 d'abord." =
            file.exists(PATH_STRATE))
stopifnot("data_a_charger.Rdata introuvable. Lancer le script 07 d'abord." =
            file.exists(PATH_SHINY))

load(PATH_STRATE)   # -> data_climat (liste 5 strates, nécessaire pour GIF 1)
load(PATH_SHINY)    # -> data_stations, france_canton (nécessaires pour les deux GIFs)

message("Données chargées.")

# GIF 1 — ÉVOLUTION DE LA TEMPÉRATURE ANNUELLE EN FRANCE ----
# Une carte par année avec la température moyenne par station.
# Flux : PNG dans data/carte_temperature/ → GIF dans data/ → copie vers www/

if (!file.exists(PATH_GIF_TEMP)) {
  
  dir.create(DIR_CARTES_TEMP, recursive = TRUE, showWarnings = FALSE)
  
  ## Génération des cartes PNG ----
  # Ignorée si les PNGs sont déjà tous présents dans data/carte_temperature/
  
  pngs_existants <- list.files(DIR_CARTES_TEMP, pattern = "carte_temperature.*.png")
  
  if (length(pngs_existants) < length(ANNEES)) {
    
    message("Génération des ", length(ANNEES), " cartes PNG de température...")
    
    # La fonction carte_temperature_date() est définie dans fonctions pour shiny.R
    source(file.path("..", "App shiny température", "R", "fonctions pour shiny.R"))
    
    # Agrégation annuelle des températures par station
    data_climat_annuel <- data_climat$Station |>
      mutate(annee = year(date)) |>
      summarise(tmoy = mean(tmoy), .by = c(NUM_POSTE, annee)) |>
      as.data.table()
    
    t1 <- Sys.time()
    
    ANNEES |> lapply(function(date) {
      p <- carte_temperature_date(
        date          = date,
        france_carte  = france_canton,
        data_climat   = data_climat_annuel,
        data_stations = data_stations
      )
      ggsave(
        filename = file.path(DIR_CARTES_TEMP, paste0("carte_temperature", date, ".png")),
        plot     = p,
        width    = 8,
        height   = 6,
        dpi      = 300
      )
    })
    
    message("PNGs générés en ", round(difftime(Sys.time(), t1, units = "mins"), 1), " min")
    
  } else {
    message(length(pngs_existants), " PNGs déjà présents dans data/carte_temperature/")
    message("Assemblage du GIF directement depuis les PNGs existants...")
  }
  
  ## Assemblage du GIF dans data/ ----
  
  t0    <- Sys.time()
  imgs  <- image_read(
    list.files(DIR_CARTES_TEMP, pattern = "carte_temperature.*.png", full.names = TRUE)
  )
  animation <- image_animate(imgs, fps = 2)
  image_write(animation, PATH_GIF_TEMP)
  message("GIF température assemblé en ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
  
} else {
  message("GIF température déjà présent dans data/ : ", PATH_GIF_TEMP)
}

## Copie du GIF 1 vers www/ ----

if (!dir.exists(DIR_WWW)) {
  dir.create(DIR_WWW)
}

if (dir.exists(DIR_WWW)) {
  file.copy(PATH_GIF_TEMP, DIR_WWW, overwrite = TRUE)
  file.copy(PATH_IMAGES_CARTES, DIR_WWW, overwrite = TRUE, recursive = TRUE)
  message("GIF température copié vers ", DIR_WWW)
} else {
  warning("Dossier www/ introuvable : ", DIR_WWW)
}


# GIF 2 — ÉVOLUTION DE LA RÉPARTITION DES STATIONS ----
# Une carte par année du nombre de stations actives par département.
# Flux : PNG dans data/images_station/ → GIF dans data/ → copie vers www/

if (!file.exists(PATH_GIF_STATION)) {
  
  dir.create(DIR_CARTES_STATION, recursive = TRUE, showWarnings = FALSE)
  
  ## Chargement du fond de carte départemental ----
  # Objet dédié à l'animation : distinct de france_dep chargé depuis
  # data_a_charger.Rdata car tmap nécessite un objet sf minimal.
  
  dir.create(file.path("..", "data", "gadm"), recursive = TRUE, showWarnings = FALSE)
  
  france_dep_anim <- gadm(country = "FRA", level = 2,
                          path = file.path("..", "data", "gadm")) |>
    st_as_sf() |>
    mutate(
      departement = ifelse(CC_2 %in% c("2A", "2B"), 20, CC_2) |> as.numeric(),
      geometry    = case_when(
        departement == 20 ~ st_union(geometry[departement == 20]),
        TRUE              ~ geometry
      )
    )
  
  tmap_mode("plot")
  
  ## Comptage des stations actives par département et par année ----
  
  valeur <- ANNEES |> lapply(function(annee_seuil) {
    data_stations |>
      filter(year(premiere_activite) <= annee_seuil &
               year(derniere_activite) >= annee_seuil) |>
      group_by(departement) |>
      reframe(
        annee_seuil = annee_seuil,
        nbre_stat   = n_distinct(NUM_POSTE)
      )
  })
  valeur <- rbindlist(valeur)
  
  france_dep_anim <- merge(france_dep_anim, valeur, by = "departement")
  
  ## Préparation des points de stations par année ----
  
  station <- ANNEES |> lapply(function(annee_seuil) {
    data_stations |>
      mutate(
        statut      = ifelse(
          year(premiere_activite) <= annee_seuil & year(derniere_activite) >= annee_seuil,
          "Station météo", "Station inactive"
        ),
        annee_seuil = annee_seuil
      ) |>
      filter(year(premiere_activite) <= annee_seuil) |>
      select(NUM_POSTE, NOM_USUEL, departement, LON, LAT, ALTI, annee_seuil, statut)
  })
  
  station <- rbindlist(station) |>
    st_as_sf(coords = c("LON", "LAT"), crs = 4326)
  
  # Bilan annuel (effectif actif/inactif pour les annotations de légende)
  data_station <- station |>
    group_by(annee_seuil) |>
    reframe(
      station_inactive = sum(statut == "Station inactive"),
      station_meteo    = sum(statut == "Station météo")
    )
  
  station <- station |> filter(statut == "Station météo")
  
  ## Génération des cartes PNG ----
  # Ignorée si les PNGs sont déjà tous présents dans data/images_station/
  
  pngs_existants <- list.files(DIR_CARTES_STATION, pattern = "carte.*.png")
  
  if (length(pngs_existants) < length(ANNEES)) {
    
    message("Génération des ", length(ANNEES), " cartes PNG des stations...")
    t1 <- Sys.time()
    
    sort(unique(france_dep_anim$annee_seuil)) |> sapply(function(annee_seuil) {
      
      n_actives <- data_station |>
        filter(annee_seuil == !!annee_seuil) |>
        pull(station_meteo)
      
      n_inactives <- data_station |>
        filter(annee_seuil == !!annee_seuil) |>
        pull(station_inactive)
      
      france_dep_annee <- france_dep_anim |> filter(annee_seuil == !!annee_seuil)
      station_annee    <- station         |> filter(annee_seuil == !!annee_seuil)
      
      p <- tm_shape(france_dep_annee) +
        tm_polygons(
          fill        = "nbre_stat",
          fill.scale  = tm_scale(breaks = c(0, 10, 30, 50, 80, 90)),
          fill.legend = tm_legend(title = "N Stations")
        ) +
        tm_shape(station_annee) +
        tm_symbols(
          fill        = "statut",
          fill.scale  = tm_scale_categorical(
            values = c("Station météo" = "darkgreen", "Station inactive" = "red")
          ),
          size        = 0.04,
          fill.legend = tm_legend(title = "Légende")
        ) +
        tm_add_legend(
          type   = "symbols",
          labels = paste0(c("Actives : ", "Inactives : "), c(n_actives, n_inactives)),
          title  = "Global",
          fill    = c("darkgreen", "red")
        ) +
        tm_compass(type = "rose", position = c("right", "top")) +
        tm_title(paste0("Répartition des stations en ", annee_seuil)) +
        tm_layout(
          bg.color      = "ivory",
          inner.margins = c(0.1, 0.025, 0.1, 0.25)
        )
      
      
      tmap_save(
        tm       = p,
        filename = file.path(DIR_CARTES_STATION, paste0("carte", annee_seuil, ".png")),
        width    = 2250,
        height   = 1960
      )
    })
    
    message("PNGs stations générés en ", round(difftime(Sys.time(), t1, units = "mins"), 1), " min")
    
  } else {
    message(length(pngs_existants), " PNGs déjà présents dans data/images_station/")
    message("Assemblage du GIF directement depuis les PNGs existants...")
  }
  
  ## Assemblage du GIF dans data/ ----
  
  t0    <- Sys.time()
  imgs  <- image_read(
    list.files(DIR_CARTES_STATION, pattern = "carte.*.png", full.names = TRUE)
  )
  animation <- image_animate(imgs, fps = 4)
  image_write(animation, PATH_GIF_STATION)
  message("GIF stations assemblé en ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
  
} else {
  message("GIF stations déjà présent dans data/ : ", PATH_GIF_STATION)
}

## Copie du GIF 2 vers www/ ----

if (dir.exists(DIR_WWW)) {
  file.copy(PATH_GIF_STATION, DIR_WWW, overwrite = TRUE)
  message("GIF stations copié vers ", DIR_WWW)
} else {
  warning("Dossier www/ introuvable : ", DIR_WWW)
}


# VÉRIFICATION FINALE ----
# Liste les GIFs présents dans www/ pour confirmer que l'export est complet.

if (dir.exists(DIR_WWW)) {
  gifs <- list.files(DIR_WWW, pattern = "\\.gif$|\\.mp4$", full.names = TRUE)
  if (length(gifs) > 0) {
    message("GIFs disponibles dans ", DIR_WWW, " :")
    message(paste0("  - ", basename(gifs), collapse = "\n"))
  } else {
    warning("Aucun GIF trouvé dans ", DIR_WWW,
            ". Vérifier que les blocs de génération ont bien été exécutés.")
  }
}