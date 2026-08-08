# ==============================================================================
# scripts/run_controls.R  -  POINT D'ENTREE Phase 1
#   Charge les modules R/, simule le portefeuille, ajuste les modeles,
#   et imprime tous les controles chiffres pour validation.
#
# Lancer depuis la racine du projet :
#   source("scripts/run_controls.R")
#   res <- run_controls_mrh(n = 200000)
# ==============================================================================

# --- Packages ----------------------------------------------------------------
suppressPackageStartupMessages({
  library(data.table); library(MASS); library(ranger)
  library(gbm); library(dplyr); library(scales)
})
options(scipen = 999)

# --- Chargement des modules R/ (chemins robustes) ----------------------------
.root <- tryCatch(here::here(), error = function(e) getwd())
.modules <- c("00_config.R", "utils.R", "01_simulation.R", "02_glm.R",
              "03_ml_challengers.R", "04_metrics.R", "05_prime.R",
              "06_impact_tarifaire.R", "07_controle_recette.R")
invisible(lapply(file.path(.root, "R", .modules), function(f) {
  if (!file.exists(f)) stop("Module introuvable : ", f,
                            "\n-> lance ce script depuis la racine du projet.")
  source(f)
}))

# ==============================================================================
# ORCHESTRATEUR DE CONTROLE
# ==============================================================================
run_controls_mrh <- function(n = N_DEFAUT, seed = SEED_DEFAUT) {

  titre(paste0("SIMULATION PORTEFEUILLE MRH  (n = ", fmt_n(n), ")"))
  dt <- simuler_portefeuille(n, seed)

  # --- 1. Frequences observees par peril ------------------------------------
  cat(">> FREQUENCES OBSERVEES PAR PERIL\n")
  for (p in PERILS) {
    fr <- sum(dt[[paste0("nb_", p)]]) / sum(dt$exposure)
    k  <- sum(dt[[paste0("nb_", p)]])
    sv <- if (k > 0) sum(dt[[paste0("cout_", p)]]) / k else 0
    cat(sprintf("   %-12s  freq = %6.4f | sev.moy = %7.0f EUR | pp = %6.1f EUR\n",
                p, fr, sv, fr * sv))
  }
  cat(sprintf("\n   Taux de polices sinistrees : %s\n", fmt_pct(mean(dt$sinistre))))
  cat(sprintf("   Cout total portefeuille    : %s\n\n", fmt_eur(sum(dt$cout_total))))

  # --- 2. GLM par peril ------------------------------------------------------
  cat(">> AJUSTEMENT GLM PAR PERIL (frequence + severite)\n")
  glm_all <- ajuster_glm_tous(dt)
  for (p in PERILS) {
    gf <- glm_all$frequence[[p]]; gs <- glm_all$severite[[p]]
    cat(sprintf("   %-12s  dispersion = %5.2f | theta BN = %s | sev GLM = %s\n",
        p, gf$dispersion,
        ifelse(is.na(gf$theta), "NA", sprintf("%.2f", gf$theta)),
        ifelse(is.null(gs), "n/a (rare)", "ok")))
  }
  cat("\n")

  # --- 3. Prime pure multi-peril --------------------------------------------
  pp <- prime_pure_multiperil(dt, glm_all$frequence, glm_all$severite)
  cat(">> PRIME PURE MULTI-PERIL (GLM freq x GLM sev)\n")
  cat(sprintf("   Prime pure moyenne     : %.1f EUR\n", mean(pp$prime_pure)))
  cat(sprintf("   Prime pure mediane     : %.1f EUR\n", median(pp$prime_pure)))
  cat(sprintf("   Prime commerciale moy. : %.1f EUR (chargement %.0f%%)\n",
              mean(pp$prime_commerciale), 100 * CHARGEMENT))
  cat("   Part de chaque peril dans la prime pure :\n")
  parts <- parts_perils(pp)
  for (p in PERILS) cat(sprintf("      %-12s : %4.1f %%\n", p, parts[[p]]))
  cat("\n")

  # --- 4. Challengers ML + comparaison --------------------------------------
  cat(">> CHALLENGERS ML (GLM global vs Random Forest vs GBM)\n")
  ml  <- challengers_ml(dt)
  cmp <- comparer_modeles(ml)
  print(cmp)
  cat("\n   Top 5 variables (Random Forest, impurete) :\n")
  print(head(ml$imp_rf, 5))
  cat("\n")

  # --- 5. Impact tarifaire (ancien -> nouveau) ------------------------------
  cat(">> IMPACT TARIFAIRE  (ancien -> prime commerciale GLM)\n")
  imp <- impact_tarifaire(dt, pp$prime_commerciale)
  cat(sprintf("   Gagnants (baisse)       : %s\n", fmt_pct(imp$pct_gagnants/100)))
  cat(sprintf("   Perdants (hausse)       : %s\n", fmt_pct(imp$pct_perdants/100)))
  cat(sprintf("   Hausses fortes (>15%%)   : %s\n", fmt_pct(imp$pct_hausse_forte/100)))
  cat(sprintf("   Baisses fortes (<-15%%)  : %s\n", fmt_pct(imp$pct_baisse_forte/100)))
  cat(sprintf("   CA ancien  : %s\n", fmt_eur(imp$ca_ancien)))
  cat(sprintf("   CA nouveau : %s  (%+.1f %%)\n", fmt_eur(imp$ca_nouveau), imp$delta_ca_pct))
  cat(sprintf("   S/P ancien : %.1f %%  ->  nouveau : %.1f %%\n\n",
              100 * imp$sp_ancien, 100 * imp$sp_nouveau))

  # --- 6. Controle recette / production -------------------------------------
  cat(">> CONTROLE RECETTE / PRODUCTION\n")
  ctrl <- controle_recette_prod(dt)
  cat(sprintf("   Taux de non-regression : %.2f %%\n", ctrl$taux_non_regression))
  cat(sprintf("   Polices en ecart       : %s\n", fmt_n(ctrl$n_polices_ecart)))
  cat(sprintf("   Montant materiel       : %s\n", fmt_eur(ctrl$montant_materiel)))
  cat(sprintf("   Statut mise en prod    : %s\n", ctrl$go_nogo))
  cat(sprintf("   Diagnostic             : %s\n", ctrl$diagnostic))
  cat("   Localisation par zone (ecart attendu concentre sur zones 7-8) :\n")
  print(ctrl$localisation_zone)

  titre("FIN DES CONTROLES")

  invisible(list(dt = dt, glm = glm_all, pp = pp, ml = ml,
                 comparaison = cmp, impact = imp, controle = ctrl))
}

cat("Modules charges. Lancer :  res <- run_controls_mrh(n = 200000)\n")
