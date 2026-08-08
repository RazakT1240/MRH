# ==============================================================================
# scripts/install_packages.R  -  a lancer une seule fois
# ==============================================================================
packages <- c(
  # Coeur data / manipulation
  "data.table", "dplyr", "tidyr", "scales",
  # Modelisation actuarielle
  "MASS",        # glm.nb (binomiale negative)
  "ranger",      # Random Forest rapide
  "gbm",         # Gradient Boosting
  # Interpretabilite (Phase 3 : SHAP / PDP / ICE)
  "pdp", "iml",
  # Shiny + dashboard (Phases 2-3)
  "shiny", "bs4Dash", "shinyWidgets", "fresh",
  # Visualisation
  "plotly", "DT", "leaflet", "RColorBrewer",
  # Utilitaires projet
  "here",        # chemins relatifs robustes (indispensable pour GitHub)
  "renv"         # gestion reproductible des dependances
)

a_installer <- packages[!packages %in% rownames(installed.packages())]
if (length(a_installer)) {
  cat("Installation de :", paste(a_installer, collapse = ", "), "\n")
  install.packages(a_installer)
} else {
  cat("Tous les packages sont deja installes.\n")
}

# Verification
cat("\n--- Verification ---\n")
invisible(lapply(packages, function(p)
  cat(sprintf("%-14s : %s\n", p,
      if (requireNamespace(p, quietly = TRUE)) "OK" else "MANQUANT")))) 
