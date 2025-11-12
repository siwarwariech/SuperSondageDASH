# Packages requis pour SuperSondage
required_packages <- c(
  "shiny", "dplyr", "ggplot2", "DT", "readxl", 
  "shinythemes", "tidyr", "purrr", "leaflet", "sf"
)

# Installation des packages manquants
install_if_missing <- function(pkg) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# Charger tous les packages
invisible(lapply(required_packages, install_if_missing))
cat("✅ Tous les packages sont installés et chargés!\n")
