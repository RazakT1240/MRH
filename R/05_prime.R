# ==============================================================================
# 05_prime.R  -  Prime pure multi-peril (nouveau tarif GLM)
#   Prime pure = somme sur les perils de (frequence predite x severite predite)
#   Prime commerciale = prime pure x (1 + chargement)
# ==============================================================================

prime_pure_multiperil <- function(dt, glm_freq_list, glm_sev_list) {
  pp <- numeric(nrow(dt))
  detail <- list()
  
  # Predit en neutralisant les niveaux de facteurs inconnus du modele.
  # Pour toute modalite absente des donnees d'entrainement, on retombe sur
  # la severite/frequence moyenne du peril plutot que de planter.
  predire_sur <- function(modele, newdata, fallback) {
    out <- tryCatch(
      suppressWarnings(predict(modele, newdata = newdata, type = "response")),
      error = function(e) NULL)
    if (is.null(out)) return(rep(fallback, nrow(newdata)))
    out[is.na(out)] <- fallback
    out
  }
  
  for (p in PERILS) {
    gf <- glm_freq_list[[p]]
    gs <- glm_sev_list[[p]]
    
    mod_f <- if (!is.null(gf$nb)) gf$nb else gf$pois
    fr <- predire_sur(mod_f, dt, fallback = BASE_FREQ[[p]] * mean(dt$exposure))
    
    sv <- if (!is.null(gs))
      predire_sur(gs$gamma, dt, fallback = SEV_MEAN[[p]])
    else rep(SEV_MEAN[[p]], nrow(dt))
    
    pp_p <- fr * sv
    detail[[p]] <- pp_p
    pp <- pp + pp_p
  }
  
  list(prime_pure = pp,
       prime_commerciale = pp * (1 + CHARGEMENT),
       detail = detail)
}

# --- Part de chaque peril dans la prime pure totale (en %) -------------------
parts_perils <- function(pp) {
  total_peril <- sapply(pp$detail, sum)
  round(100 * total_peril / sum(total_peril), 1)
}