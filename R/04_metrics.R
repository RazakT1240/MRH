# ==============================================================================
# 04_metrics.R  -  Metriques d'evaluation et comparaison des modeles
# ==============================================================================

rmse_fn <- function(y, yh) sqrt(mean((y - yh)^2))
mae_fn  <- function(y, yh) mean(abs(y - yh))

# Gini normalise (pouvoir discriminant)
gini_fn <- function(y, yh) {
  o  <- order(yh, decreasing = TRUE)
  ly <- cumsum(y[o]) / sum(y)
  n  <- length(y); lx <- seq_len(n) / n
  auc <- sum(diff(c(0, lx)) * (c(0, ly[-n]) + ly) / 2)
  2 * auc - 1
}

# Points de la courbe de Lorenz (pour Phase 3)
lorenz_points <- function(y, yh) {
  o  <- order(yh)
  lx <- seq(0, 1, length.out = length(y) + 1)
  ly <- c(0, cumsum(y[o]) / sum(y))
  list(x = lx, y = ly)
}

# Calibration par decile (ratio observe / predit)
calibration_deciles <- function(y, yh, k = 10) {
  br <- unique(quantile(yh, seq(0, 1, length.out = k + 1), na.rm = TRUE))
  dec <- cut(yh, br, include.lowest = TRUE, labels = FALSE)
  data.table(decile = dec, obs = y, pred = yh)[!is.na(decile),
    .(Obs = mean(obs), Pred = mean(pred), n = .N), by = decile][order(decile)][
    , Ratio := round(Obs / Pred, 3)][]
}

# --- Tableau comparatif GLM / RF / GBM sur le meme test set ------------------
comparer_modeles <- function(ml) {
  y <- ml$y_test
  mods <- names(ml$pred)
  data.table(
    Modele = mods,
    RMSE = sapply(mods, function(m) round(rmse_fn(y, ml$pred[[m]]), 1)),
    MAE  = sapply(mods, function(m) round(mae_fn(y, ml$pred[[m]]), 1)),
    Gini = sapply(mods, function(m) round(gini_fn(y, ml$pred[[m]]), 4))
  )
}
