# ==============================================================================
# scripts/generate_data.R  -  PRE-CALCUL des donnees pour le dashboard
#   Simule le portefeuille, ajuste les modeles, calcule prime / impact /
#   controle, et sauve le tout dans data/processed/*.rds.
#   L'app se contente ensuite de CHARGER ces objets (demarrage instantane).
#
# Lancer depuis la racine du projet :  source("scripts/generate_data.R")
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table); library(MASS); library(ranger); library(gbm)
  library(dplyr); library(scales)
})
options(scipen = 999)

.root <- tryCatch(here::here(), error = function(e) getwd())
.modules <- c("00_config.R", "utils.R", "01_simulation.R", "02_glm.R",
              "03_ml_challengers.R", "04_metrics.R", "05_prime.R",
              "06_impact_tarifaire.R", "07_controle_recette.R")
invisible(lapply(file.path(.root, "R", .modules), function(f) source(f)))

dir_out <- file.path(.root, "data", "processed")
dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)

# --- Taille : plus modeste pour l'app (rapidite + poids .rds raisonnable) -----
N_APP <- 120000

cat("1/6  Simulation du portefeuille (n =", format(N_APP, big.mark = " "), ")...\n")
dt <- simuler_portefeuille(N_APP, seed = SEED_DEFAUT)

cat("2/6  Ajustement des GLM par peril...\n")
glm_all <- ajuster_glm_tous(dt)

cat("3/6  Prime pure multi-peril...\n")
pp <- prime_pure_multiperil(dt, glm_all$frequence, glm_all$severite)
dt[, prime_pure_glm  := pp$prime_pure]
dt[, prime_comm_glm  := pp$prime_commerciale]

cat("4/6  Challengers ML (RF + GBM)...\n")
ml  <- challengers_ml(dt)
cmp <- comparer_modeles(ml)

cat("5/6  Impact tarifaire + controle recette/production...\n")
impact <- impact_tarifaire(dt, pp$prime_commerciale)
controle <- controle_recette_prod(dt)

cat("6/6  Sauvegarde des .rds...\n")
# On sauve des objets legers et cibles (pas les gros modeles ranger/gbm bruts)
saveRDS(dt,       file.path(dir_out, "portefeuille.rds"))
saveRDS(pp,       file.path(dir_out, "prime.rds"))
saveRDS(list(comparaison = cmp,
             imp_rf  = head(ml$imp_rf, 12),
             imp_gbm = head(ml$imp_gbm, 12),
             y_test  = ml$y_test,
             pred    = ml$pred),
        file.path(dir_out, "modeles.rds"))
saveRDS(impact,   file.path(dir_out, "impact.rds"))
saveRDS(controle, file.path(dir_out, "controle.rds"))
saveRDS(list(frequence = lapply(glm_all$frequence, function(g)
               list(peril = g$peril, dispersion = g$dispersion,
                    theta = g$theta, coef = coef(if (!is.null(g$nb)) g$nb else g$pois))),
             severite = names(Filter(Negate(is.null), glm_all$severite))),
        file.path(dir_out, "glm_meta.rds"))

cat("\nTermine. Fichiers ecrits dans data/processed/ :\n")
print(list.files(dir_out))
cat("\nL'app peut maintenant demarrer instantanement (app/global.R lit ces .rds).\n")
