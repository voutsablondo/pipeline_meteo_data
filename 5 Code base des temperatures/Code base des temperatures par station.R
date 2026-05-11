# SCRIPT 6 - Imputation des valeurs manquantes de température par kNN
# Objectif : produire une base de températures complète (sans NA) par
#            imputation kNN spatiale pondérée par la distance géographique
#
# Méthode  : pour chaque jour, les stations voisines les plus proches
#            (en LAT/LON) sont utilisées pour imputer TX et TN manquants.
#            L'imputation est parallélisée par date via future.apply.
#
# Input    : ../data/donnees base station.Rdata               (base_station, script 4)
#            ../data/donnees temperatures par station.Rdata    (base, script 2)
#
# Output   : ../data/base de données temperature imputée.Rdata (base_temperature)
#
# Temps d'exécution estimé : ~40 min (parallélisé, tous coeurs - 1)

library(data.table)
library(VIM)
library(laeken)       # pour weightedMean utilisé dans kNN
library(future.apply)


# PARAMÈTRES ----

NBRE_VOISIN  <- 5L
PATH_STATION <- file.path("..", "data", "donnees base station.Rdata")
PATH_BASE    <- file.path("..", "data", "donnees temperatures par station.Rdata")
PATH_OUTPUT  <- file.path("..", "data", "base de données temperature imputée.Rdata")


# FONCTION : imputation kNN spatiale sur un sous-ensemble journalier ----
# Pour un data.table correspondant à un seul jour, impute TX et TN
# manquants en cherchant les k stations les plus proches géographiquement.
# La pondération par distance (weightDist = TRUE) favorise les voisins proches.

impute_knn <- function(sub_data, k) {
  sub_data[,
           c("TN2", "TX2") := VIM::kNN(
             .SD,
             variable   = c("TN", "TX"),
             dist_var   = c("LON", "LAT"),
             k          = k,
             weightDist = TRUE,
             numFun     = weightedMean,
             imp_var    = FALSE
           )[, c("TN", "TX")],
           .SDcols = c("LON", "LAT", "TN", "TX")
  ]
  return(sub_data)
}


# CHARGEMENT ET PRÉPARATION DES DONNÉES ----

load(PATH_STATION)  # -> base_station
load(PATH_BASE)     # -> base
gc()

setDT(base)

# Conservation des seules colonnes nécessaires à l'imputation
base[, c("NOM_USUEL", "departement", "LAT", "LON", "ALTI") := NULL]

# Restriction aux stations validées en script 4
base <- base[NUM_POSTE %in% base_station$NUM_POSTE]

## Expansion du calendrier par station ----
# Les ruptures de série deviennent des NA explicites, nécessaires pour kNN

data_jours <- base[, .(date = seq(min(date), max(date), by = "day")), by = NUM_POSTE]
base       <- merge(data_jours, base, by = c("NUM_POSTE", "date"), all.x = TRUE)
rm(data_jours)
gc()

## Réintégration des coordonnées spatiales ----
# LON et LAT sont nécessaires pour le calcul de distance dans kNN

setDT(base_station)
base <- merge(
  base,
  base_station[, .(NUM_POSTE, LON, LAT, ALTI)],
  by = "NUM_POSTE"
)
gc()


# IMPUTATION kNN PARALLÉLISÉE PAR DATE ----
# Chaque worker traite un jour indépendamment.
# Protégé par un cache : ce calcul (~40 min) ne tourne qu'une seule fois.

if (!file.exists(PATH_OUTPUT)) {
  
  plan(multisession, workers = parallel::detectCores() - 1)
  
  message("Démarrage de l'imputation kNN (k = ", NBRE_VOISIN, ")...")
  t0 <- Sys.time()
  
  base_temperature <- rbindlist(
    future_lapply(
      split(base, by = "date"),
      function(sub) impute_knn(sub, k = NBRE_VOISIN)
    )
  )
  
  message("Imputation terminée en ",
          round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
  
  # Remplacement de TX/TN par les valeurs imputées et calcul de tmoy
  # Note : dans un même [:=], les colonnes sont évaluées séquentiellement,
  # donc tmoy = (TX + TN) / 2 utilise bien les valeurs imputées TN2 et TX2.
  
  base_temperature <- base_temperature |>
    mutate(
      TN = TN2,
      TX = TX2,
      TN2 = NULL,
      TX2 = NULL,
      tmoy = (TX + TN)/2
    )
  
  save(base_temperature, file = PATH_OUTPUT)
  message("Base imputée sauvegardée : ", PATH_OUTPUT)
  
} else {
  message("Fichier imputé trouvé, chargement...")
  load(PATH_OUTPUT)
}