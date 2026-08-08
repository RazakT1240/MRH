# ==============================================================================
# 03_ml_challengers.R  -  Challengers Machine Learning (GBM + Random Forest)
#   GLM global, RF et GBM sont ajustes sur le MEME split train/test afin
#   d'etre compares equitablement (cible : cout_total annuel par police).
# ==============================================================================

VARS_ML <- c("statut", "type_log", "surface", "nb_pieces", "anciennete", "etage",
             "zone", "densite", "residence", "capital_mob", "formule", "alarme",
             "antecedents", "exposure")

# --- Preparation d'un split partage ------------------------------------------
preparer_split <- function(dt, target = "cout_total", n_sub = 60000, seed = 42) {
  set.seed(seed)
  idx <- sample(nrow(dt), min(n_sub, nrow(dt)))
  d <- as.data.frame(dt[idx, c(VARS_ML, target), with = FALSE])
  d[[target]] <- as.numeric(d[[target]])
  n_tr <- floor(.8 * nrow(d))
  list(data = d, target = target, tr = seq_len(n_tr), te = (n_tr + 1):nrow(d))
}

# --- Entrainement des trois modeles sur le split -----------------------------
entrainer_modeles <- function(sp) {
  d <- sp$data; target <- sp$target; tr <- sp$tr; te <- sp$te
  f_ml <- as.formula(paste(target, "~", paste(VARS_ML, collapse = " + ")))

  # (a) GLM global : quasi-Poisson avec offset exposure  (reference actuarielle)
  f_glm <- as.formula(paste(target, "~",
             paste(setdiff(VARS_ML, "exposure"), collapse = " + "),
             "+ offset(log(exposure))"))
  glm_g <- glm(f_glm, family = quasipoisson(log), data = d[tr, ])
  pred_glm <- predict(glm_g, newdata = d[te, ], type = "response")

  # (b) Random Forest
  rf <- ranger(f_ml, data = d[tr, ], num.trees = 300, importance = "impurity",
               min.node.size = 50, num.threads = 2)
  pred_rf <- predict(rf, d[te, ])$predictions

  # (c) GBM
  gb <- gbm(f_ml, data = d[tr, ], distribution = "gaussian",
            n.trees = 400, interaction.depth = 4, shrinkage = .05,
            n.minobsinnode = 50, bag.fraction = .8, verbose = FALSE)
  best <- gbm.perf(gb, plot.it = FALSE, method = "OOB")
  pred_gb <- predict(gb, d[te, ], n.trees = best)

  list(
    glm = glm_g, rf = rf, gbm = gb, best_iter = best,
    y_test  = d[[target]][te],
    pred    = list(GLM = pred_glm, RandomForest = pred_rf, GBM = pred_gb),
    imp_rf  = sort(ranger::importance(rf), decreasing = TRUE),
    imp_gbm = summary(gb, plotit = FALSE)
  )
}

# --- Wrapper haut niveau -----------------------------------------------------
challengers_ml <- function(dt, target = "cout_total", n_sub = 60000, seed = 42) {
  sp <- preparer_split(dt, target, n_sub, seed)
  entrainer_modeles(sp)
}
