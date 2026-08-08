# ==============================================================================
# 01_simulation.R  -  Generateur de portefeuille MRH Occupant
# Produit : variables tarifantes + sinistralite multi-peril (freq x sev) +
#           ancien tarif (grossier) + variantes recette / production.
# La structure de risque "vraie" est explicite (coefficients log-lineaires),
# donc verifiable : les GLM doivent la retrouver.
# ==============================================================================

simuler_portefeuille <- function(n = N_DEFAUT, seed = SEED_DEFAUT,
                                 ecart_recette_prod = TRUE) {
  set.seed(seed)

  # ---------------------------------------------------------------------------
  # ETAPE 1 : variables tarifantes
  # ---------------------------------------------------------------------------
  statut   <- sample(c("proprietaire", "locataire"), n, TRUE, prob = c(.58, .42))
  type_log <- ifelse(statut == "proprietaire",
                     sample(c("maison", "appartement"), n, TRUE, prob = c(.62, .38)),
                     sample(c("maison", "appartement"), n, TRUE, prob = c(.25, .75)))
  surface   <- pmin(round(pmax(12, rgamma(n, shape = 6, scale = 15))), 300)
  nb_pieces <- pmax(1, pmin(9, round(surface / 25 + rnorm(n, 0, .8))))
  anciennete <- round(pmin(120, rgamma(n, shape = 2.2, scale = 16)))
  etage     <- ifelse(type_log == "appartement", pmin(15, rpois(n, 2)), 0L)
  zone      <- sample(1:8, n, TRUE, prob = c(.10, .14, .16, .15, .13, .12, .11, .09))
  densite   <- round(exp(rnorm(n, log(zone * 350 + 100), .6)))
  residence <- sample(c("principale", "secondaire"), n, TRUE, prob = c(.88, .12))
  capital_mob <- round(pmax(3000, rgamma(n, shape = 2.5, scale = 9000)))
  formule   <- sample(c("Eco", "Confort", "Excellence"), n, TRUE, prob = c(.30, .50, .20))
  alarme    <- rbinom(n, 1, prob = ifelse(statut == "proprietaire", .28, .12))
  antecedents <- sample(0:2, n, TRUE, prob = c(.78, .17, .05))
  exposure  <- pmin(1, pmax(.05, rbeta(n, 9, 1.2)))

  dt <- data.table(
    id_police = seq_len(n),
    statut = factor(statut), type_log = factor(type_log),
    surface, nb_pieces, anciennete, etage,
    zone = factor(zone), densite, residence = factor(residence),
    capital_mob,
    formule = factor(formule, levels = c("Eco", "Confort", "Excellence")),
    alarme = factor(alarme), antecedents = factor(antecedents),
    exposure
  )

  # ---------------------------------------------------------------------------
  # ETAPE 2 : structure de risque VRAIE (predicteurs lineaires par peril)
  # ---------------------------------------------------------------------------
  z      <- as.integer(as.character(dt$zone))
  anc_c  <- (dt$anciennete - 20) / 20
  surf_c <- (dt$surface - 90) / 50
  cap_c  <- (dt$capital_mob - 22000) / 20000
  z_c    <- (z - 4.5) / 2.5
  maison <- as.integer(dt$type_log == "maison")
  appart <- as.integer(dt$type_log == "appartement")
  
  lin_freq <- list(
    # NON-LINEARITE : effet surface en U (petits ET grands logements plus risques)
    degats_eaux = 0.45*anc_c + 0.25*(surf_c^2) - 0.10*surf_c +
      0.30*appart + 0.20*(dt$etage>0) +
      0.45*(dt$antecedents=="1") + 0.90*(dt$antecedents=="2"),
    incendie    = 0.35*anc_c + 0.40*maison +
      0.30*(dt$formule=="Excellence") + 0.60*(dt$antecedents=="2"),
    # INTERACTION : le vol depend de zone x statut (locataire en zone dense)
    vol         = 0.70*z_c + 0.55*(dt$statut=="locataire") - 0.80*(dt$alarme=="1") +
      0.35*(dt$residence=="secondaire") + 0.25*cap_c +
      0.40*z_c*(dt$statut=="locataire"),
    bris_glace  = 0.15*surf_c + 0.30*z_c + 0.15*maison,
    # INTERACTION : une maison en zone climatique exposee = sur-risque
    climatique  = 0.75*z_c + 0.45*maison + 0.20*(dt$residence=="secondaire") +
      0.55*z_c*maison,
    catnat      = 1.00*z_c + 0.30*maison + 0.40*z_c*maison
  )

  # ---------------------------------------------------------------------------
  # ETAPE 3 : sinistralite (frequence Poisson x severite Gamma) par peril
  #   Chaque predicteur lineaire est NORMALISE pour que E[exp(lp)] = 1 :
  #   BASE_FREQ reste exactement la frequence moyenne du peril, quelle que
  #   soit la force du signal. Cout borne a 1 EUR si sinistre (Gamma exige >0).
  # ---------------------------------------------------------------------------
  for (p in PERILS) {
    elp <- exp(lin_freq[[p]])
    elp <- elp / mean(elp)                       # normalisation -> freq moy = BASE_FREQ
    lambda <- BASE_FREQ[[p]] * elp * dt$exposure
    nbi <- rpois(n, lambda)
    set(dt, j = paste0("nb_", p), value = nbi)   # set() supprime le warning shallow-copy
    sc  <- SEV_MEAN[[p]] / SEV_SHAPE[[p]]
    tot <- vapply(nbi, function(k)
      if (k == 0) 0 else sum(rgamma(k, SEV_SHAPE[[p]], scale = sc)),
      numeric(1))
    set(dt, j = paste0("cout_", p),
        value = ifelse(nbi > 0, pmax(round(tot), 1), 0))
  }

  # ---------------------------------------------------------------------------
  # ETAPE 4 : agregats sinistralite
  # ---------------------------------------------------------------------------
  dt[, nb_total   := rowSums(.SD), .SDcols = paste0("nb_", PERILS)]
  dt[, cout_total := rowSums(.SD), .SDcols = paste0("cout_", PERILS)]
  dt[, sinistre := as.integer(nb_total > 0)]

  # ---------------------------------------------------------------------------
  # ETAPE 5 : ANCIEN TARIF (segmentation grossiere, volontairement imparfaite)
  #   base par formule x tranche de surface x macro-zone (3 classes).
  #   ignore alarme, antecedents, anciennete fine -> moins precis que le GLM.
  # ---------------------------------------------------------------------------
  tranche_surf <- cut(dt$surface, c(0, 50, 90, 150, 400),
                      labels = c("<50", "50-90", "90-150", ">150"))
  macro_zone <- cut(z, c(0, 3, 6, 8), labels = c("Z_faible", "Z_moyen", "Z_eleve"))
  base_form <- c(Eco = 165, Confort = 215, Excellence = 290)
  m_surf <- c("<50"=0.80, "50-90"=1.00, "90-150"=1.30, ">150"=1.75)
  m_zone <- c("Z_faible"=0.90, "Z_moyen"=1.05, "Z_eleve"=1.30)
  dt[, prime_ancien := round(base_form[as.character(formule)] *
                             m_surf[as.character(tranche_surf)] *
                             m_zone[as.character(macro_zone)] * exposure, 2)]

  # ---------------------------------------------------------------------------
  # ETAPE 6 : variantes RECETTE / PRODUCTION (ecart injecte localisable)
  #   Bug metier realiste : la surprime zonier (+12%) sur les zones 7-8 est
  #   presente en recette mais N'A PAS ete deployee en production.
  # ---------------------------------------------------------------------------
  dt[, prime_recette    := prime_ancien]
  dt[, prime_production := prime_ancien]
  if (ecart_recette_prod) {
    idx_bug <- which(z >= 7)
    dt[idx_bug, prime_recette := round(prime_ancien * 1.12, 2)]   # surprime en recette
    # prime_production reste sans surprime -> ecart a detecter
    setattr(dt, "ecart_desc",
            "Surprime zonier +12% sur zones 7-8 : presente en recette, absente en production.")
    setattr(dt, "ecart_idx", idx_bug)
  }

  setattr(dt, "lin_freq_struct", "Structure de risque vraie : coefficients log-lineaires par peril.")
  dt[]
}
