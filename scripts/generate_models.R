# ==============================================================================
# scripts/generate_models.R  -  Modeles reutilisables pour l'app (SHAP, PDP)
#   Complete generate_data.R : sauve les modeles bruts + un echantillon, pour
#   permettre le calcul du vrai SHAP (iml) et des PDP/ICE dans le dashboard.
#
#   Lancer APRES generate_data.R :  source("scripts/generate_models.R")
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table); library(MASS); library(ranger); library(gbm)
  library(dplyr); library(scales); library(statmod); library(tweedie)
})
options(scipen = 999)

.root <- tryCatch(here::here(), error = function(e) getwd())
.mods <- c("00_config.R","utils.R","01_simulation.R","02_glm.R",
           "03_ml_challengers.R","04_metrics.R","05_prime.R","08_selection_modele.R")
invisible(lapply(file.path(.root, "R", .mods), source))

dir_out <- file.path(.root, "data", "processed")
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

cat("1/5  Rechargement du portefeuille...\n")
dt <- readRDS(file.path(dir_out, "portefeuille.rds"))

# --- Echantillon commun (leger) pour SHAP / PDP -------------------------------
cat("2/5  Echantillon d'explication (SHAP/PDP)...\n")
set.seed(2026)
VARS_EXPL <- c("statut","type_log","surface","nb_pieces","anciennete","etage",
               "zone","densite","residence","capital_mob","formule","alarme",
               "antecedents","exposure")
idx <- sample(nrow(dt), 8000)
d_expl <- as.data.frame(dt[idx, c(VARS_EXPL, "cout_total"), with = FALSE])
d_expl$cout_total <- as.numeric(d_expl$cout_total)

# --- GBM pour SHAP (sur cout_total) -------------------------------------------
cat("3/5  Entrainement GBM (pour SHAP/PDP)...\n")
f_ml <- as.formula(paste("cout_total ~", paste(VARS_EXPL, collapse = " + ")))
gbm_expl <- gbm(f_ml, data = d_expl, distribution = "gaussian",
                n.trees = 400, interaction.depth = 4, shrinkage = 0.05,
                n.minobsinnode = 50, bag.fraction = 0.8, verbose = FALSE)
best_iter <- gbm.perf(gbm_expl, plot.it = FALSE, method = "OOB")

# --- GLM de reference (cout_total) pour comparaison PDP -----------------------
cat("4/5  GLM de reference...\n")
f_glm <- as.formula(paste("cout_total ~",
           paste(setdiff(VARS_EXPL, "exposure"), collapse = " + "),
           "+ offset(log(exposure))"))
glm_ref <- glm(f_glm, family = quasipoisson(log), data = d_expl)

# --- GLM frequence par peril (coefficients pour l'onglet coef) ----------------
cat("5/5  GLM frequence par peril + Tweedie...\n")
glm_freq <- lapply(PERILS, function(p) {
  m <- glm(.form_freq(p), family = poisson(log), data = dt)
  list(peril = p, coef = coef(m),
       expbeta = exp(coef(m)),
       ci = tryCatch(exp(confint.default(m)), error = function(e) NULL))
})
names(glm_freq) <- PERILS

tw <- tryCatch(glm_tweedie_prime(dt, n_sub = 25000), error = function(e) NULL)

saveRDS(list(gbm = gbm_expl, best_iter = best_iter, glm_ref = glm_ref,
             d_expl = d_expl, vars = VARS_EXPL),
        file.path(dir_out, "models_expl.rds"))
saveRDS(list(glm_freq = glm_freq, tweedie = tw),
        file.path(dir_out, "glm_detail.rds"))

cat("\nTermine. Ajout de models_expl.rds et glm_detail.rds dans data/processed/\n")
cat("L'app peut maintenant calculer le vrai SHAP (iml) et les PDP/ICE.\n")
