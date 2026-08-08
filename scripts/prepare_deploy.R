# ==============================================================================
# scripts/prepare_deploy.R  -  Prepare l'app pour le deploiement (shinyapps.io)
#   Copie les modules R/ necessaires et les donnees .rds DANS le dossier app/,
#   pour que l'app soit autonome (shinyapps.io n'a pas acces aux dossiers
#   situes en dehors de app/).
#
#   A lancer APRES generate_data.R et generate_models.R.
#   Lancer :  source("scripts/prepare_deploy.R")
# ==============================================================================

.root <- tryCatch(here::here(), error = function(e) getwd())

# --- 1. Copier les modules R/ utilises par l'app dans app/R/ ------------------
dir.create(file.path(.root, "app", "R"), showWarnings = FALSE, recursive = TRUE)
modules_app <- c("00_config.R", "utils.R", "04_metrics.R",
                 "01_simulation.R", "02_glm.R", "03_ml_challengers.R",
                 "05_prime.R", "06_impact_tarifaire.R", "07_controle_recette.R",
                 "08_selection_modele.R")
for (m in modules_app) {
  src <- file.path(.root, "R", m)
  if (file.exists(src)) file.copy(src, file.path(.root, "app", "R", m), overwrite = TRUE)
}
cat("1/2  Modules R copies dans app/R/\n")

# --- 2. Copier les donnees .rds dans app/data/ -------------------------------
dir.create(file.path(.root, "app", "data"), showWarnings = FALSE, recursive = TRUE)
rds <- list.files(file.path(.root, "data", "processed"), pattern = "\\.rds$", full.names = TRUE)
for (f in rds) file.copy(f, file.path(.root, "app", "data", basename(f)), overwrite = TRUE)
cat("2/2  Donnees .rds copiees dans app/data/ (", length(rds), "fichiers)\n")

cat("\nApp prete pour le deploiement.\n")
cat("Verifier que app/global.R utilise la version 'deployable' (cherche app/R et app/data).\n")
cat("Puis :  rsconnect::deployApp('app')\n")
