# ==============================================================================
# 00_config.R  -  Constantes du projet (source unique de verite)
# Parametres metier MRH + palette Habitat + seed. Aucune logique ici.
# ==============================================================================

# --- Reproductibilite ---------------------------------------------------------
SEED_DEFAUT <- 2026
N_DEFAUT    <- 200000        # taille test rapide ; 400000 pour version finale

# --- Perils modelises ---------------------------------------------------------
PERILS <- c("degats_eaux", "incendie", "vol", "bris_glace", "climatique", "catnat")

# Libelle et couleur de reference par peril (source unique pour l'app Shiny) ---
PERIL_LABELS <- c(degats_eaux = "Degats eaux", incendie = "Incendie", vol = "Vol",
                  bris_glace = "Bris glace", climatique = "Climatique", catnat = "CatNat")
PERIL_COULEURS <- c(degats_eaux = "#2DD4BF", incendie = "#FB7185", vol = "#E58A3E",
                    bris_glace = "#A78BFA", climatique = "#38BDF8", catnat = "#FBBF24")

# --- STRUCTURE DE RISQUE "VRAIE" : frequences de reference (profil moyen) ------
# Ordres de grandeur marche MRH francais (a documenter dans docs/hypotheses).
#   DDE      : garantie n1, frequence elevee, cout modere
#   incendie : rare, cout eleve (queue lourde)
#   vol      : depend zone / statut / alarme
#   bris     : frequent, cout faible
#   climatique : depend zone climatique
#   catnat   : tres rare, catastrophique
BASE_FREQ <- c(
  degats_eaux = 0.065,
  incendie    = 0.0018,
  vol         = 0.012,
  bris_glace  = 0.028,
  climatique  = 0.014,   # abaisse (etait 0.020)
  catnat      = 0.0020   # abaisse (etait 0.0025)
)

# --- Severite : moyenne (EUR) et shape Gamma (petit shape = queue lourde) ------
SEV_MEAN <- c(
  degats_eaux = 1200,
  incendie    = 9000,
  vol         = 2500,
  bris_glace  = 350,
  climatique  = 1600,
  catnat      = 6000
)
SEV_SHAPE <- c(
  degats_eaux = 1.8,
  incendie    = 0.7,     # queue lourde
  vol         = 1.4,
  bris_glace  = 3.0,     # peu disperse
  climatique  = 1.2,
  catnat      = 0.6      # queue extreme
)

# --- Tarification -------------------------------------------------------------
CHARGEMENT       <- 0.28    # chargement commercial (frais + marge) sur prime pure
LOSS_RATIO_CIBLE <- 0.68    # S/P cible implicite du tarif commercial

# --- Palette "Habitat" (Phases 2-3 : dashboard) -------------------------------
COL <- list(
  encre      = "#0E1522",
  ardoise    = "#131C2E",
  carte      = "#1A2740",
  terracotta = "#E58A3E",   # prime / foyer
  terracotta2= "#CC7031",
  teal       = "#2DD4BF",   # modeles / data science
  teal2      = "#14B8A6",
  corail     = "#FB7185",   # ecart / risque / perdants
  corail2    = "#E11D48",
  vert       = "#4ADE80",   # gagnants / validation / GO
  vert2      = "#22C55E",
  violet     = "#A78BFA",   # segmentation secondaire
  ambre      = "#FBBF24",   # alerte
  texte      = "#ECEEF3",
  texte2     = "#94A0B8"
)
