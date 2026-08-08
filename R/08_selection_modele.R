# ==============================================================================
# 08_selection_modele.R  -  Phase 1b : SELECTION & OPTIMISATION DE MODELES
#
#   A) stepAIC : selection de variables GLM frequence (par peril)
#   B) Choix de loi : Poisson vs Binomiale Negative (test LR + AIC)
#   C) GLM Tweedie sur la prime pure (p estime par profil)
#   D) Tuning Random Forest (grille + OOB, importance permutation)
#   E) Tuning GBM (grille + early stopping CV)
#   F) Comparaison en validation croisee sur le COUT TOTAL agrege
#   F-bis) Comparaison sur la FREQUENCE d'un peril (structure non diluee)
#   G) Decision metier (champion operationnel vs benchmark)
#
#   Depend de : 00_config.R, utils.R, 04_metrics.R (charges par le script).
# ==============================================================================

# ------------------------------------------------------------------------------
# A. SELECTION DE VARIABLES GLM (stepAIC)
# ------------------------------------------------------------------------------
selection_variables_glm <- function(dt, peril, n_sub = 80000, seed = 42) {
  set.seed(seed)
  idx <- if (nrow(dt) > n_sub) sample(nrow(dt), n_sub) else seq_len(nrow(dt))
  d   <- dt[idx]

  y <- paste0("nb_", peril)
  vars_all <- c("statut", "type_log", "surface", "anciennete", "etage", "zone",
                "I(log(densite))", "residence", "capital_mob", "formule",
                "alarme", "antecedents")

  f_full <- as.formula(paste0(y, " ~ offset(log(exposure)) + ",
                              paste(vars_all, collapse = " + ")))
  f_null <- as.formula(paste0(y, " ~ offset(log(exposure)) + 1"))
  m_full <- glm(f_full, family = poisson(log), data = d)

  m_step <- tryCatch(
    suppressWarnings(MASS::stepAIC(m_full, direction = "both",
                                   scope = list(lower = f_null, upper = f_full),
                                   trace = FALSE)),
    error = function(e) m_full)

  vars_retenues <- setdiff(attr(terms(m_step), "term.labels"), "offset(log(exposure))")
  vars_elimin   <- setdiff(vars_all, vars_retenues)

  vars_expert <- c("statut", "type_log", "surface", "anciennete", "zone",
                   "formule", "alarme", "antecedents")
  f_expert <- as.formula(paste0(y, " ~ offset(log(exposure)) + ",
                                paste(vars_expert, collapse = " + ")))
  m_expert <- glm(f_expert, family = poisson(log), data = d)

  f_step_final <- formula(m_step)
  m_step_full  <- glm(f_step_final, family = poisson(log), data = dt)

  list(
    peril = peril, formule_retenue = deparse1(f_step_final),
    vars_retenues = vars_retenues, vars_eliminees = vars_elimin,
    aic_full = round(AIC(m_full)), aic_step = round(AIC(m_step)),
    aic_expert = round(AIC(m_expert)), bic_step = round(BIC(m_step)),
    model_full = m_step_full
  )
}

# ------------------------------------------------------------------------------
# B. CHOIX DE LA LOI : Poisson vs Binomiale Negative
# ------------------------------------------------------------------------------
choix_loi_frequence <- function(dt, peril, formule = NULL) {
  y <- paste0("nb_", peril)
  f <- if (is.null(formule))
    as.formula(paste0(y, " ~ offset(log(exposure)) + statut + type_log +",
      " surface + anciennete + zone + I(log(densite)) + formule + alarme + antecedents"))
  else as.formula(formule)

  m_pois <- glm(f, family = poisson(log), data = dt)
  disp   <- sum(residuals(m_pois, "pearson")^2) / df.residual(m_pois)
  m_nb   <- tryCatch(suppressWarnings(MASS::glm.nb(f, data = dt)),
                     error = function(e) NULL)

  if (is.null(m_nb)) {
    return(list(peril = peril, loi_retenue = "Poisson", dispersion = round(disp, 3),
                theta = NA, aic_pois = round(AIC(m_pois)), aic_nb = NA,
                lr_stat = NA, p_value = NA, raison = "BN non estimable -> Poisson"))
  }

  ll_p <- as.numeric(logLik(m_pois)); ll_nb <- as.numeric(logLik(m_nb))
  lr   <- 2 * (ll_nb - ll_p)
  pval <- 0.5 * pchisq(max(lr, 0), df = 1, lower.tail = FALSE)
  gain_aic <- AIC(m_pois) - AIC(m_nb)
  retient_bn <- (disp > 1.10) && (gain_aic > 10) && (pval < 0.05)

  list(
    peril = peril,
    loi_retenue = if (retient_bn) "Binomiale Negative" else "Poisson",
    dispersion = round(disp, 3), theta = round(m_nb$theta, 3),
    aic_pois = round(AIC(m_pois)), aic_nb = round(AIC(m_nb)),
    lr_stat = round(lr, 2), p_value = signif(pval, 3),
    raison = if (retient_bn)
      sprintf("Surdispersion (%.2f) + gain AIC (%.0f) + LR significatif -> BN", disp, gain_aic)
    else sprintf("Pas de surdispersion notable (%.2f) -> Poisson", disp)
  )
}

# ------------------------------------------------------------------------------
# C. GLM TWEEDIE sur la prime pure
# ------------------------------------------------------------------------------
glm_tweedie_prime <- function(dt, n_sub = 40000, seed = 42,
                              p_grid = seq(1.3, 1.7, by = 0.05)) {
  set.seed(seed)
  idx <- if (nrow(dt) > n_sub) sample(nrow(dt), n_sub) else seq_len(nrow(dt))
  d <- dt[idx]

  f <- cout_total ~ statut + type_log + surface + anciennete + zone +
       I(log(densite)) + capital_mob + formule + alarme + antecedents +
       offset(log(exposure))

  prof <- tryCatch(
    tweedie::tweedie_profile(f, data = d, p.vec = p_grid,
                             do.plot = FALSE, method = "series", verbose = FALSE),
    error = function(e) tryCatch(
      tweedie::tweedie.profile(f, data = d, p.vec = p_grid,
                               do.plot = FALSE, method = "series", verbose = FALSE),
      error = function(e2) NULL))
  p_opt <- if (!is.null(prof) && !is.null(prof$p.max) && is.finite(prof$p.max))
             prof$p.max else 1.5

  m_tw <- tryCatch(
    glm(f, data = d, family = statmod::tweedie(var.power = p_opt, link.power = 0)),
    error = function(e) NULL)

  aic <- if (!is.null(m_tw))
    tryCatch(round(tweedie::tweedie_AIC(m_tw)),
             error = function(e) tryCatch(round(tweedie::AICtweedie(m_tw)),
                                          error = function(e2) NA))
    else NA

  ci <- if (!is.null(prof) && !is.null(prof$ci) &&
            length(prof$ci) == 2 && diff(prof$ci) > 1e-4) round(prof$ci, 3) else NA

  list(p_optimal = round(p_opt, 3), p_intervalle = ci,
       aic = aic, model = m_tw, n_used = length(idx))
}

# ------------------------------------------------------------------------------
# Helper : folds partages
# ------------------------------------------------------------------------------
make_folds <- function(n, k = 5, seed = 42) {
  set.seed(seed); sample(rep(seq_len(k), length.out = n))
}

# ------------------------------------------------------------------------------
# D. TUNING RANDOM FOREST (importance de permutation)
# ------------------------------------------------------------------------------
tuning_rf <- function(dt, target = "cout_total", n_sub = 60000, seed = 42,
                      grille = NULL, rapide = TRUE) {
  set.seed(seed)
  vars <- c("statut","type_log","surface","nb_pieces","anciennete","etage",
            "zone","densite","residence","capital_mob","formule","alarme",
            "antecedents","exposure")
  idx <- sample(nrow(dt), min(n_sub, nrow(dt)))
  d <- as.data.frame(dt[idx, c(vars, target), with = FALSE])
  d[[target]] <- as.numeric(d[[target]])
  f <- as.formula(paste(target, "~", paste(vars, collapse = " + ")))

  if (is.null(grille)) {
    grille <- if (rapide) expand.grid(mtry = c(3, 5, 7), min.node.size = c(50, 200), num.trees = 300)
              else expand.grid(mtry = c(2, 3, 5, 7, 9), min.node.size = c(20, 50, 100, 200), num.trees = c(300, 500))
  }

  res <- data.table()
  for (i in seq_len(nrow(grille))) {
    g <- grille[i, ]
    m <- ranger(f, data = d, num.trees = g$num.trees, mtry = g$mtry,
                min.node.size = g$min.node.size, num.threads = 2)
    res <- rbind(res, data.table(mtry = g$mtry, min.node.size = g$min.node.size,
                                 num.trees = g$num.trees, oob_rmse = sqrt(m$prediction.error)))
  }
  res <- res[order(oob_rmse)]; best <- res[1]

  m_best <- ranger(f, data = d, num.trees = best$num.trees, mtry = best$mtry,
                   min.node.size = best$min.node.size, importance = "permutation",
                   num.threads = 2)
  list(grille = res, best = best, model = m_best,
       importance = sort(ranger::importance(m_best), decreasing = TRUE))
}

# ------------------------------------------------------------------------------
# E. TUNING GBM (early stopping par CV)
# ------------------------------------------------------------------------------
tuning_gbm <- function(dt, target = "cout_total", n_sub = 40000, seed = 42,
                       grille = NULL, cv_folds = 5, rapide = TRUE) {
  set.seed(seed)
  vars <- c("statut","type_log","surface","nb_pieces","anciennete","etage",
            "zone","densite","residence","capital_mob","formule","alarme",
            "antecedents","exposure")
  idx <- sample(nrow(dt), min(n_sub, nrow(dt)))
  d <- as.data.frame(dt[idx, c(vars, target), with = FALSE])
  d[[target]] <- as.numeric(d[[target]])
  f <- as.formula(paste(target, "~", paste(vars, collapse = " + ")))

  if (is.null(grille)) {
    grille <- if (rapide) expand.grid(shrinkage = c(0.05, 0.1), interaction.depth = c(3, 5), n.minobsinnode = 50)
              else expand.grid(shrinkage = c(0.01, 0.05, 0.1), interaction.depth = c(2, 4, 6), n.minobsinnode = c(30, 50, 100))
  }

  res <- data.table(); best_model <- NULL; best_score <- Inf; best_iter <- NA
  for (i in seq_len(nrow(grille))) {
    g <- grille[i, ]
    m <- tryCatch(
      gbm(f, data = d, distribution = "gaussian", n.trees = 800,
          interaction.depth = g$interaction.depth, shrinkage = g$shrinkage,
          n.minobsinnode = g$n.minobsinnode, bag.fraction = 0.8,
          cv.folds = cv_folds, verbose = FALSE, n.cores = 2),
      error = function(e) NULL)
    if (is.null(m)) next
    it <- gbm.perf(m, plot.it = FALSE, method = "cv"); cv_err <- sqrt(min(m$cv.error))
    res <- rbind(res, data.table(shrinkage = g$shrinkage, interaction.depth = g$interaction.depth,
                                 n.minobsinnode = g$n.minobsinnode, best_iter = it, cv_rmse = cv_err))
    if (cv_err < best_score) { best_score <- cv_err; best_model <- m; best_iter <- it }
  }
  res <- res[order(cv_rmse)]
  list(grille = res, best = res[1], model = best_model, best_iter = best_iter,
       importance = if (!is.null(best_model)) summary(best_model, plotit = FALSE) else NULL)
}

# ------------------------------------------------------------------------------
# F. COMPARAISON k-fold sur le COUT TOTAL agrege
# ------------------------------------------------------------------------------
comparaison_cv <- function(dt, rf_best, gbm_best, target = "cout_total",
                           n_sub = 60000, k = 5, seed = 42) {
  set.seed(seed)
  vars <- c("statut","type_log","surface","nb_pieces","anciennete","etage",
            "zone","densite","residence","capital_mob","formule","alarme",
            "antecedents","exposure")
  idx <- sample(nrow(dt), min(n_sub, nrow(dt)))
  d <- as.data.frame(dt[idx, c(vars, target), with = FALSE])
  d[[target]] <- as.numeric(d[[target]])
  folds <- make_folds(nrow(d), k, seed)

  f_ml  <- as.formula(paste(target, "~", paste(vars, collapse = " + ")))
  f_glm <- as.formula(paste(target, "~", paste(setdiff(vars, "exposure"), collapse = " + "),
                            "+ offset(log(exposure))"))

  acc <- list(GLM = list(), RandomForest = list(), GBM = list())
  for (kk in seq_len(k)) {
    tr <- which(folds != kk); te <- which(folds == kk); yte <- d[[target]][te]

    m_glm <- glm(f_glm, family = quasipoisson(log), data = d[tr, ])
    p_glm <- predict(m_glm, d[te, ], type = "response")

    m_rf <- ranger(f_ml, data = d[tr, ], num.trees = rf_best$num.trees,
                   mtry = rf_best$mtry, min.node.size = rf_best$min.node.size, num.threads = 2)
    p_rf <- predict(m_rf, d[te, ])$predictions

    m_gb <- gbm(f_ml, data = d[tr, ], distribution = "gaussian",
                n.trees = gbm_best$best_iter %||% 400,
                interaction.depth = gbm_best$best$interaction.depth,
                shrinkage = gbm_best$best$shrinkage,
                n.minobsinnode = gbm_best$best$n.minobsinnode,
                bag.fraction = 0.8, verbose = FALSE)
    p_gb <- predict(m_gb, d[te, ], n.trees = gbm_best$best_iter %||% 400)

    for (nm in names(acc)) {
      pr <- switch(nm, GLM = p_glm, RandomForest = p_rf, GBM = p_gb)
      cal <- calibration_deciles(yte, pr)
      acc[[nm]][[kk]] <- c(RMSE = rmse_fn(yte, pr), MAE = mae_fn(yte, pr),
                           Gini = gini_fn(yte, pr),
                           CalibErr = mean(abs(cal$Ratio - 1), na.rm = TRUE))
    }
  }
  tab <- rbindlist(lapply(names(acc), function(nm) {
    M <- do.call(rbind, acc[[nm]])
    data.table(Modele = nm, RMSE = round(mean(M[, "RMSE"]), 1),
               MAE = round(mean(M[, "MAE"]), 1), Gini = round(mean(M[, "Gini"]), 4),
               CalibErr = round(mean(M[, "CalibErr"]), 3))
  }))
  tab[order(-Gini)]
}

# ------------------------------------------------------------------------------
# F-bis. COMPARAISON sur la FREQUENCE d'un peril (structure non diluee)
# ------------------------------------------------------------------------------
comparaison_cv_peril <- function(dt, peril = "vol", n_sub = 80000, k = 5, seed = 42) {
  set.seed(seed)
  y <- paste0("nb_", peril)
  vars <- c("statut","type_log","surface","nb_pieces","anciennete","etage",
            "zone","densite","residence","capital_mob","formule","alarme","antecedents")
  idx <- sample(nrow(dt), min(n_sub, nrow(dt)))
  d <- as.data.frame(dt[idx, c(vars, y, "exposure"), with = FALSE])
  d$expo <- d$exposure
  folds <- make_folds(nrow(d), k, seed)

  f_glm <- as.formula(paste(y, "~", paste(vars, collapse = "+"), "+ offset(log(expo))"))
  f_ml  <- as.formula(paste(y, "~", paste(vars, collapse = "+")))

  acc <- list(GLM = c(), GBM = c(), RandomForest = c())
  for (kk in seq_len(k)) {
    tr <- which(folds != kk); te <- which(folds == kk); yte <- d[[y]][te]

    m_glm <- glm(f_glm, family = poisson(log), data = d[tr, ])
    p_glm <- predict(m_glm, d[te, ], type = "response")

    m_gb <- gbm(f_ml, data = d[tr, ], distribution = "poisson",
                n.trees = 300, interaction.depth = 5, shrinkage = 0.05,
                n.minobsinnode = 50, bag.fraction = .8, verbose = FALSE)
    p_gb <- predict(m_gb, d[te, ], n.trees = 300, type = "response") * d$expo[te]

    m_rf <- ranger(f_ml, data = d[tr, ], num.trees = 300, min.node.size = 100, num.threads = 2)
    p_rf <- predict(m_rf, d[te, ])$predictions

    acc$GLM          <- c(acc$GLM,          gini_fn(yte, p_glm))
    acc$GBM          <- c(acc$GBM,          gini_fn(yte, p_gb))
    acc$RandomForest <- c(acc$RandomForest, gini_fn(yte, p_rf))
  }
  data.table(Modele = names(acc),
             Gini_freq = round(sapply(acc, mean), 4))[order(-Gini_freq)]
}

# ------------------------------------------------------------------------------
# G. DECISION METIER (bug +0.0% corrige)
# ------------------------------------------------------------------------------
decision_metier <- function(comp_tab, rf_tuning, comp_peril = NULL,
    structure_vraie = c("zone", "antecedents", "statut", "type_log")) {

  gini_glm <- comp_tab[Modele == "GLM", Gini]
  ml_tab   <- comp_tab[Modele != "GLM"]
  champ_ml <- ml_tab[which.max(Gini), Modele]
  gini_ml  <- ml_tab[, max(Gini)]
  bat_glm_agrege <- gini_ml > gini_glm
  ecart_agrege   <- round(100 * (gini_ml - gini_glm) / gini_glm, 1)

  champ_calib <- comp_tab[which.min(CalibErr), Modele]
  top_vars <- names(head(rf_tuning$importance, 6))

  bat_glm_peril <- NA; ecart_peril <- NA
  if (!is.null(comp_peril)) {
    g_glm_p <- comp_peril[Modele == "GLM", Gini_freq]
    g_ml_p  <- comp_peril[Modele != "GLM", max(Gini_freq)]
    bat_glm_peril <- g_ml_p > g_glm_p
    ecart_peril <- round(100 * (g_ml_p - g_glm_p) / g_glm_p, 1)
  }

  list(
    champion_operationnel = "GLM",
    champion_benchmark = champ_ml,
    bat_glm_agrege = bat_glm_agrege, ecart_agrege_pct = ecart_agrege,
    bat_glm_peril = bat_glm_peril, ecart_peril_pct = ecart_peril,
    champion_calibration = champ_calib, top_variables_rf = top_vars,
    recouvre_structure = length(intersect(structure_vraie,
      gsub("I\\(log\\(|\\)\\)", "", top_vars))) >= 2
  )
}
