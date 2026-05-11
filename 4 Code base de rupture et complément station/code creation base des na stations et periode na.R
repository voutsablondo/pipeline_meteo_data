# SCRIPT 5 - Calcul des ruptures et périodes de valeurs manquantes par station
# Objectif : enrichir la base des stations avec des statistiques de qualité
#            des données (ruptures, taux de NA, périodes manquantes)
#
# Input  : ../data/donnees base station.Rdata               (base_station, script 4)
#          ../data/donnees temperatures par station.Rdata    (base, script 2)
#
# Output : ../data/donnees_info_station_et_na.Rdata
#          -> data_stations   : une ligne par station, infos + stats NA
#          -> base_periode_na : une ligne par période de NA (TX et TN)

library(tidyverse)
library(data.table)

# chargement fonctions utiles
source(file.path("..", "App shiny température", "R", "fonctions pour shiny.R"))

# PARAMÈTRES ----

DATE_LIMITE  <- as.Date("2024-01-01")
PATH_STATION <- file.path("..", "data", "donnees base station.Rdata")
PATH_BASE    <- file.path("..", "data", "donnees temperatures par station.Rdata")
PATH_OUTPUT  <- file.path("..", "data", "donnees_info_station_et_na.Rdata")


# FONCTIONS UTILITAIRES ----------

## periode_rupture_date() 
# Détecte les discontinuités dans un vecteur de dates trié sans doublons.
# Retourne une liste avec le début et la fin de chaque période manquante.

periode_rupture_date <- function(date) {
  rupture <- diff(date) != 1
  list(
    debut = date[-length(date)][rupture] + 1,
    fin   = date[-1][rupture] - 1
  )
}

## periode_na() ---
# Détecte les plages de valeurs manquantes dans un vecteur numérique ou logique.
# Retourne une liste avec les indices de début et de fin de chaque plage de NA.

periode_na <- function(variable) {
  manquant <- is.na(variable)
  n        <- length(manquant)
  
  if (n == 0) return(list(debut = integer(0), fin = integer(0)))
  
  if (n == 1) {
    if (manquant) return(list(debut = 1L, fin = 1L))
    else          return(list(debut = integer(0), fin = integer(0)))
  }
  
  # Cas général : détection des transitions non-NA -> NA et NA -> non-NA
  debut <- c(
    manquant[1],
    !manquant[-c(n-1, n)] & manquant[-c(1, n)],
    !manquant[n-1] & manquant[n]
  )
  fin <- c(
    manquant[-n] & !manquant[-1],
    manquant[n]
  )
  
  list(debut = which(debut), fin = which(fin))
}


# CHARGEMENT DES DONNÉES ----

load(PATH_STATION)  # -> base_station
load(PATH_BASE)     # -> base
gc()

t0 <- Sys.time()

setDT(base)
base <- base[, .(NUM_POSTE, date, TX, TN)]


# PARTIE A — EXPANSION DU CALENDRIER PAR STATION ----
# Insertion des jours manquants (ruptures de série) pour que les périodes
# de NA soient continues et détectables par periode_na()

data_jours <- base[, .(date = seq(min(date), max(date), by = "day")), by = NUM_POSTE]
base       <- merge(data_jours, base, by = c("NUM_POSTE", "date"), all.x = TRUE)
rm(data_jours)
gc()


# PARTIE B — DÉTECTION DES PÉRIODES DE VALEURS MANQUANTES ----

## Périodes de NA pour TN ----

don_na_TN <- base[, {
  idx <- periode_na(TN)
  .(debut_na = date[idx$debut],
    fin_na   = date[idx$fin],
    variable = "TN")
}, by = NUM_POSTE]

## Périodes de NA pour TX ----

don_na_TX <- base[, {
  idx <- periode_na(TX)
  .(debut_na = date[idx$debut],
    fin_na   = date[idx$fin],
    variable = "TX")
}, by = NUM_POSTE]

## Périodes où TX et TN sont simultanément manquants ----

don_na_TX_ou_TN <- base[, {
  idx <- periode_na(TX + TN)
  .(debut_na = date[idx$debut],
    fin_na   = date[idx$fin],
    variable = "TXouTN")
}, by = NUM_POSTE]

gc()

# Base consolidée TX + TN (restreinte aux stations validées en script 4)
base_periode_na <- rbind(don_na_TN, don_na_TX) |>
  filter(NUM_POSTE %in% base_station$NUM_POSTE)
rm(don_na_TN, don_na_TX)
gc()


# PARTIE C — STATISTIQUES DE RUPTURE PAR STATION ----
# Résumé des périodes où TX et TN sont simultanément absents :
# nombre de ruptures, durée totale, première et dernière rupture.

base_rupture <- don_na_TX_ou_TN[, .(
  nbre_rupture     = sum(!is.na(debut_na)),
  premiere_rupture = as.Date(min(debut_na)),
  derniere_rupture = as.Date(max(fin_na)),
  duree_rupture    = sum(as.numeric(fin_na - debut_na + 1))
), by = NUM_POSTE]

# Filtrage des stations actives avant DATE_LIMITE
base_station_filtre <- base_station |>
  filter(premiere_activite < DATE_LIMITE) |>
  mutate(
    derniere_activite = as.Date(ifelse(
      derniere_activite < DATE_LIMITE,
      derniere_activite,
      as.Date("2023-12-31")
    ))
  )

setDT(base_station_filtre)
base_rupture <- merge(
  base_rupture,
  base_station_filtre[, .(NUM_POSTE, premiere_activite, derniere_activite)],
  by = "NUM_POSTE"
)

# Calcul des durées relatives avant et après la dernière rupture
base_rupture[, `:=`(
  duree_avant_rupture    = as.numeric(premiere_rupture - premiere_activite + 1),
  duree_derniere_rupture = as.numeric(derniere_activite - derniere_rupture + 1)
)]


# PARTIE D — TAUX DE NA ANNUELS PAR STATION ----
# Stockés sous forme de listes (une valeur par an) pour l'affichage Shiny

donnees_na_annuelles <- base[, .(
  TX_na = mean(is.na(TX)),
  TN_na = mean(is.na(TN))
), by = .(NUM_POSTE, annee = year(date))]

donnees_na_stations <- donnees_na_annuelles[, .(
  TX_na_an = list(round(TX_na, 2)),
  TN_na_an = list(round(TN_na, 2))
), by = NUM_POSTE]


# PARTIE E — TAUX DE NA GLOBAUX PAR STATION ----

base_na_station <- base[, .(
  taux_na_TX         = mean(is.na(TX)),
  taux_na_TN         = mean(is.na(TN)),
  taux_na_inter_temp = mean(is.na(TX) & is.na(TN)),
  taux_na_union_temp = mean(is.na(TX) | is.na(TN))
), by = NUM_POSTE]


# PARTIE F — ASSEMBLAGE FINAL DE data_stations ----

cols_rupture <- c("NUM_POSTE", "nbre_rupture", "premiere_rupture",
                  "derniere_rupture", "duree_rupture",
                  "duree_avant_rupture", "duree_derniere_rupture")

data_stations <- merge(
  base_station_filtre,
  base_rupture[, ..cols_rupture],
  by = "NUM_POSTE", all.x = TRUE
)

# Stations sans rupture détectée : nbre_rupture = 0
data_stations[is.na(nbre_rupture), nbre_rupture := 0]

# Durée totale d'activité
data_stations[, duree_activite := as.numeric(derniere_activite - premiere_activite + 1)]

# Jointure taux de NA annuels et globaux
data_stations <- merge(data_stations, donnees_na_stations, by = "NUM_POSTE")
data_stations <- merge(data_stations, base_na_station,     by = "NUM_POSTE")

# Restriction aux stations présentes dans la base temporelle
data_stations <- data_stations[NUM_POSTE %in% unique(base$NUM_POSTE)]

# Tri et réorganisation des colonnes
setorder(data_stations, departement, premiere_activite, NUM_POSTE)
setcolorder(data_stations, c(setdiff(names(data_stations), "nom_commune"), "nom_commune"))

gc()


# SAUVEGARDE ----

save(data_stations, base_periode_na, file = PATH_OUTPUT)
message("Sauvegardé : ", PATH_OUTPUT)
message("Durée totale : ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")