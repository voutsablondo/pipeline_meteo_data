# Pipeline de données météorologiques - France

Pipeline de traitement des données Météo France produisant les fichiers
nécessaires à l'application Shiny d'analyse des températures.

## Lien avec l'application Shiny

Ce pipeline alimente le repo [shiny_temperature](https://github.com/voutsablondo/shiny_temperature).
Les scripts doivent être exécutés **avant** de lancer l'application.

## Prérequis

- R >= 4.2
- Les packages listés dans `global.R` de l'application Shiny

## Structure

Construction pipeline data/
```
├── 1 Code importation des données/     # Téléchargement API Météo France
├── 2 Code assemblage des bases/        # Assemblage par département
├── 3 Code creation base des stations/  # Géoréférencement des stations
├── 4 Code base de rupture/             # Calcul des NA et ruptures
├── 5 Code base des températures/       # Imputation kNN (~40 min)
├── 6 Code température par strate/      # Agrégation géographique
└── 7 Code création médias/             # Génération des GIFs
```

## Ordre d'exécution

Exécuter les scripts **dans l'ordre numérique**, un par un :

| Script | Rôle | Durée estimée |
|--------|------|---------------|
| 1 - importation | Téléchargement des données brutes | 5-10 min |
| 2 - assemblage | Construction de la base temporelle | 10-15 min |
| 3 - stations | Géoréférencement IGN + La Poste | 5 min |
| 4 - ruptures | Calcul des NA et ruptures | 5 min |
| 5 - températures | Imputation kNN | ~40 min |
| 6 - strates | Agrégation + export vers Shiny | 15-20 min |
| 7 - médias | Génération des GIFs | 5-10 min |

## Données produites

Les scripts 6 et 7 exportent automatiquement les fichiers nécessaires
vers le dossier `data/` et `www/` de l'application Shiny.

## Source des données

- Météo France : [data.gouv.fr](https://www.data.gouv.fr/fr/datasets/6569b51ae64326786e4e8e1a)
- Shapefile IGN : [geoservices.ign.fr](https://geopf.fr)
- Codes postaux La Poste : [datanova.laposte.fr](https://datanova.laposte.fr)
- Contours de France : package geodata de R

## Auteur

Blondo VOUTSA - [LinkedIn](https://www.linkedin.com/in/blondovoutsa) || 
Développé chez LinkPact
