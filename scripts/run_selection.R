# ==============================================================================
# scripts/run_selection.R  -  POINT D'ENTREE Phase 1b (version finale)
#
# Lancer depuis la racine du projet :
#   source("scripts/run_selection.R")
#   sel <- run_selection_mrh(n = 150000, rapide = TRUE, peril_test = "vol")
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table); library(MASS); library(ranger); library(gbm)
  library(dplyr); library(scales); library(statmod); library(tweedie)
})
options(scipen = 999)

.root <- tryCatch(here::here(), error = function(e) getwd())
.modules <- c("00_config.R", "utils.R", "01_simulation.R", "02_glm.R",
              "03_ml_challengers.R", "04_metrics.R", "05_prime.R",
              "06_impact_tarifaire.R", "07_controle_recette.R", "08_selection_modele.R")
invisible(lapply(file.path(.root, "R", .modules), function(f) {
  if (!file.exists(f)) stop("Module introuvable : ", f); source(f)
}))

run_selection_mrh <- function(n = 150000, seed = SEED_DEFAUT, rapide = TRUE,
                              peril_test = "vol") {

  titre(paste0("PHASE 1b : SELECTION & OPTIMISATION DE MODELES  (n = ", fmt_n(n), ")"))
  cat("Mode :", if (rapide) "RAPIDE (grilles reduites)" else "COMPLET", "\n\n")
  dt <- simuler_portefeuille(n, seed)

  # --- A + B ----------------------------------------------------------------
  cat(">> A/B. SELECTION DE VARIABLES (stepAIC) + CHOIX DE LOI PAR PERIL\n")
  sel_vars <- list(); loi <- list()
  for (p in PERILS) {
    sv <- tryCatch(selection_variables_glm(dt, p, n_sub = 60000), error = function(e) NULL)
    lo <- tryCatch(choix_loi_frequence(dt, p), error = function(e) NULL)
    sel_vars[[p]] <- sv; loi[[p]] <- lo
    if (!is.null(sv) && !is.null(lo)) {
      cat(sprintf("\n   [%s]\n", toupper(p)))
      cat(sprintf("     Loi retenue    : %s (disp=%.2f, theta=%s, LR=%.1f, p=%s)\n",
          lo$loi_retenue, lo$dispersion, ifelse(is.na(lo$theta),"NA",lo$theta),
          lo$lr_stat %||% NA, lo$p_value %||% NA))
      cat(sprintf("     AIC full=%s | stepAIC=%s | expert=%s\n",
          sv$aic_full, sv$aic_step, sv$aic_expert))
      cat(sprintf("     Variables eliminees : %s\n",
          if (length(sv$vars_eliminees)) paste(sv$vars_eliminees, collapse=", ") else "aucune"))
    }
  }
  cat("\n")

  # --- C : Tweedie ----------------------------------------------------------
  cat(">> C. GLM TWEEDIE SUR LA PRIME PURE\n")
  tw <- tryCatch(glm_tweedie_prime(dt, n_sub = if (rapide) 25000 else 40000), error = function(e) NULL)
  if (!is.null(tw)) {
    cat(sprintf("   p estime : %.3f", tw$p_optimal))
    if (length(tw$p_intervalle) == 2 && all(!is.na(tw$p_intervalle)))
      cat(sprintf("  [%.3f ; %.3f]", tw$p_intervalle[1], tw$p_intervalle[2]))
    cat(sprintf("\n   AIC Tweedie : %s  (n=%s)\n", tw$aic %||% "NA", fmt_n(tw$n_used)))
    cat("   -> p dans [1,2] confirme une loi Poisson-Gamma composee (standard non-vie).\n")
  } else cat("   Tweedie non estimable.\n")
  cat("\n")

  # --- D : RF ----------------------------------------------------------------
  cat(">> D. TUNING RANDOM FOREST (importance permutation)\n")
  rf <- tuning_rf(dt, rapide = rapide)
  cat("   Meilleurs hyperparametres :\n"); print(rf$best)
  cat("\n   Top 6 variables (permutation) :\n"); print(head(rf$importance, 6)); cat("\n")

  # --- E : GBM ---------------------------------------------------------------
  cat(">> E. TUNING GBM (early stopping CV)\n")
  gb <- tuning_gbm(dt, rapide = rapide, cv_folds = if (rapide) 3 else 5)
  cat("   Meilleurs hyperparametres :\n"); print(gb$best); cat("\n")

  # --- F : comparaison cout total agrege ------------------------------------
  cat(">> F. COMPARAISON  (validation croisee, sur le COUT TOTAL agrege)\n")
  comp <- comparaison_cv(dt, rf_best = rf$best, gbm_best = gb, k = if (rapide) 3 else 5)
  print(comp)
  cat("   (CalibErr = ecart moyen |O/P - 1| par decile ; plus petit = mieux)\n\n")

  # --- F-bis : comparaison sur la frequence d'un peril ----------------------
  cat(sprintf(">> F-bis. COMPARAISON SUR LA FREQUENCE DU PERIL '%s'\n", peril_test))
  cat("   (la structure de risque n'est PAS diluee ici : le ML peut capter\n")
  cat("    les interactions/non-linearites que le GLM a effets principaux rate)\n")
  comp_p <- tryCatch(comparaison_cv_peril(dt, peril = peril_test, k = if (rapide) 3 else 5),
                     error = function(e) NULL)
  if (!is.null(comp_p)) print(comp_p) else cat("   Non calculable.\n")
  cat("\n")

  # --- G : decision metier ---------------------------------------------------
  cat(">> G. DECISION METIER  -  RECOMMANDATION\n")
  dec <- decision_metier(comp, rf, comp_peril = comp_p)
  cat(sprintf("   Champion OPERATIONNEL (prod) : %s\n", dec$champion_operationnel))
  cat("     -> interpretabilite (exp(beta)), stabilite, conformite regulateur.\n")

  if (isTRUE(dec$bat_glm_agrege))
    cat(sprintf("   Sur le cout total agrege : %s bat le GLM (Gini +%.1f%%)\n",
                dec$champion_benchmark, dec$ecart_agrege_pct))
  else
    cat(sprintf("   Sur le cout total agrege : GLM et ML au coude-a-coude (%s a %.1f%% du GLM)\n",
                dec$champion_benchmark, dec$ecart_agrege_pct))

  if (!is.na(dec$bat_glm_peril)) {
    if (isTRUE(dec$bat_glm_peril))
      cat(sprintf("   Sur la frequence '%s' : le ML PREND l'avantage (Gini +%.1f%% vs GLM)\n",
                  peril_test, dec$ecart_peril_pct))
    else
      cat(sprintf("   Sur la frequence '%s' : GLM reste devant (ML a %.1f%%)\n",
                  peril_test, dec$ecart_peril_pct))
  }
  cat("     -> le ML sert de benchmark et revele interactions/non-linearites\n")
  cat("        a reintegrer dans le GLM (ex. interaction zone x statut).\n")
  cat(sprintf("   Meilleure calibration : %s\n", dec$champion_calibration))
  cat(sprintf("   Top variables (RF) : %s\n", paste(dec$top_variables_rf, collapse=", ")))
  cat(sprintf("   Structure de risque vraie retrouvee : %s\n",
              if (dec$recouvre_structure) "OUI" else "partiellement"))

  titre("FIN DE LA SELECTION")
  invisible(list(dt = dt, selection = sel_vars, loi = loi, tweedie = tw,
                 rf = rf, gbm = gb, comparaison = comp, comparaison_peril = comp_p,
                 decision = dec))
}

cat("Module de selection charge. Lancer :\n")
cat("  sel <- run_selection_mrh(n = 150000, rapide = TRUE, peril_test = \"vol\")\n")
