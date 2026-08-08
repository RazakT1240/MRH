# ==============================================================================
# 07_controle_recette.R  -  MODULE DIFFERENCIANT n2
#   Controle de non-regression recette vs production :
#   taux de polices identiques, localisation de l'ecart, materialite,
#   statut GO / NO-GO de mise en production, diagnostic de la cause.
# ==============================================================================

controle_recette_prod <- function(dt, tol = 0.01) {
  ecart_abs <- dt$prime_production - dt$prime_recette
  en_ecart  <- abs(ecart_abs) > pmax(tol * dt$prime_recette, 0.01)
  taux_nonreg <- mean(!en_ecart)

  # --- Localisation de l'ecart par zone -------------------------------------
  z   <- as.integer(as.character(dt$zone))
  loc <- data.table(zone = z, ecart = ecart_abs, en_ecart = en_ecart)
  loc_zone <- loc[, .(pct_en_ecart  = round(100 * mean(en_ecart), 1),
                      ecart_moyen   = round(mean(ecart), 2),
                      montant_total = round(sum(ecart), 0),
                      n = .N),
                  by = zone][order(zone)]

  list(
    taux_non_regression = round(100 * taux_nonreg, 2),
    n_polices_ecart     = sum(en_ecart),
    montant_materiel    = round(sum(ecart_abs[en_ecart]), 0),
    localisation_zone   = loc_zone,
    diagnostic          = attr(dt, "ecart_desc") %||% "Aucun ecart injecte.",
    go_nogo             = if (taux_nonreg > .999) "GO"
                          else "NO-GO (ecart a corriger avant deploiement)"
  )
}
