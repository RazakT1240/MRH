# ==============================================================================
# 02_glm.R  -  Modeles GLM par peril
#   Frequence : Poisson (offset log-exposure) + Binomiale Negative si surdispersion
#   Severite  : Gamma (lien log) sur le cout moyen par sinistre
# ==============================================================================

# --- Formules ----------------------------------------------------------------
.form_freq <- function(peril) {
  as.formula(paste0("nb_", peril,
    " ~ offset(log(exposure)) + statut + type_log + surface + anciennete +",
    " etage + zone + I(log(densite)) + residence + capital_mob + formule +",
    " alarme + antecedents"))
}
.form_sev <- function() {
  cout_moyen ~ statut + type_log + surface + anciennete + zone + formule + antecedents
}

# --- GLM frequence -----------------------------------------------------------
glm_frequence <- function(dt, peril) {
  f <- .form_freq(peril)
  m_pois <- glm(f, family = poisson(log), data = dt)
  disp <- sum(residuals(m_pois, "pearson")^2) / df.residual(m_pois)
  m_nb <- tryCatch(suppressWarnings(glm.nb(f, data = dt)),
                   error = function(e) NULL)
  list(peril     = peril,
       pois      = m_pois,
       nb        = m_nb,
       dispersion = disp,
       aic_pois  = AIC(m_pois),
       aic_nb    = if (!is.null(m_nb)) AIC(m_nb) else NA_real_,
       theta     = if (!is.null(m_nb)) m_nb$theta else NA_real_)
}

# --- GLM severite ------------------------------------------------------------
glm_severite <- function(dt, peril) {
  sub <- dt[get(paste0("nb_", peril)) > 0]
  if (nrow(sub) < 200) return(NULL)
  sub <- copy(sub)
  sub[, cout_moyen := get(paste0("cout_", peril)) / get(paste0("nb_", peril))]
  sub <- sub[cout_moyen > 0]
  
  # Aligner les niveaux de facteurs sur le portefeuille COMPLET (dt),
  # pour que predict() sur dt ne rencontre jamais de niveau inconnu.
  for (v in c("statut","type_log","zone","formule","antecedents")) {
    if (v %in% names(sub))
      sub[[v]] <- factor(sub[[v]], levels = levels(dt[[v]]))
  }
  
  m_gamma <- tryCatch(glm(.form_sev(), family = Gamma(log), data = sub),
                      error = function(e) NULL)
  if (is.null(m_gamma)) return(NULL)
  list(peril = peril, gamma = m_gamma, n = nrow(sub),
       aic = AIC(m_gamma), sev_moyenne = mean(sub$cout_moyen))
}

# --- Ajustement frequence + severite pour tous les perils --------------------
ajuster_glm_tous <- function(dt) {
  list(
    frequence = setNames(lapply(PERILS, glm_frequence, dt = dt), PERILS),
    severite  = setNames(lapply(PERILS, glm_severite,  dt = dt), PERILS)
  )
}