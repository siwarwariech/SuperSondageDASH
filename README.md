# SuperSondage - Application d'Échantillonnage Statistique

Application Shiny développée en R pour la génération d'échantillons statistiques.

## 🚀 Fonctionnalités

- Importation de données (CSV, Excel)
- Deux méthodes d'échantillonnage :
  - Aléatoire Simple (SAS)
  - Stratification Proportionnelle
- Calcul automatique de la taille d'échantillon
- Analyses statistiques comparatives
- Visualisations interactives
- Export des résultats

## 📦 Installation

```r
# Installer les dépendances
source("requirements.R")

# Lancer l'application
shiny::runApp()