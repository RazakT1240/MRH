# ==============================================================================
# 06_impact_tarifaire.R  -  MODULE DIFFERENCIANT n1
#   Impact du passage ancien -> nouveau tarif :
#   gagnants / perdants, mouvements extremes, transferts par segment,
#   effet sur le chiffre d'affaires et sur le S/P (loss ratio).
# ==============================================================================

impact_tarifaire <- function(dt, prime_nouveau, seuil = 0.15) {
  ancien  <- dt$prime_ancien
  nouveau <- prime_nouveau
  var_abs <- nouveau - ancien
  var_rel <- ifelse(ancien > 0, var_abs / ancien, NA_real_)

  # --- Gagnants / perdants ---------------------------------------------------
  gagnants      <- mean(var_rel < 0,     na.rm = TRUE)
  perdants      <- mean(var_rel > 0,     na.rm = TRUE)
  hausse_fortes <- mean(var_rel > seuil, na.rm = TRUE)
  baisse_fortes <- mean(var_rel < -seuil, na.rm = TRUE)

  # --- Chiffre d'affaires et S/P --------------------------------------------
  ca_ancien  <- sum(ancien,  na.rm = TRUE)
  ca_nouveau <- sum(nouveau, na.rm = TRUE)
  sp_ancien  <- sum(dt$cout_total) / ca_ancien
  sp_nouveau <- sum(dt$cout_total) / ca_nouveau

  # --- Transferts par segment (formule x macro-zone) ------------------------
  z <- as.integer(as.character(dt$zone))
  seg <- data.table(
    formule    = dt$formule,
    zone_macro = cut(z, c(0, 3, 6, 8), labels = c("Z_faible", "Z_moyen", "Z_eleve")),
    var_rel    = var_rel
  )
  transfert <- seg[, .(var_moy_pct = round(mean(var_rel, na.rm = TRUE) * 100, 1),
                       n = .N),
                   by = .(formule, zone_macro)][order(formule, zone_macro)]

  list(
    var_rel          = var_rel,
    pct_gagnants     = round(100 * gagnants, 1),
    pct_perdants     = round(100 * perdants, 1),
    pct_hausse_forte = round(100 * hausse_fortes, 1),
    pct_baisse_forte = round(100 * baisse_fortes, 1),
    ca_ancien        = round(ca_ancien),
    ca_nouveau       = round(ca_nouveau),
    delta_ca_pct     = round(100 * (ca_nouveau / ca_ancien - 1), 1),
    sp_ancien        = round(sp_ancien, 3),
    sp_nouveau       = round(sp_nouveau, 3),
    transferts       = transfert
  )
}
