# ==============================================================================
# app/tabs/tab_modelisation.R  -  Paquet 3+4 : Modelisation + Interpretabilite (UI)
# ==============================================================================

.sel_peril <- function(id) selectInput(id, "Peril :",
  choices = c("Degats des eaux"="degats_eaux","Incendie"="incendie","Vol"="vol",
              "Bris de glace"="bris_glace","Climatique"="climatique","CatNat"="catnat"),
  selected = "degats_eaux")

# --- GLM FREQUENCE ------------------------------------------------------------
ui_glm_freq <- function() bs4TabItem("glm_freq",
  HERO("GLM FREQUENCE", "Poisson / Binomiale Negative par garantie.", "code-branch", "#2DD4BF"),
  fluidRow(
    box(title = "Peril", status = "info", width = 3, .sel_peril("glmf_peril")),
    valueBoxOutput("glmf_disp", width = 3),
    valueBoxOutput("glmf_loi", width = 3),
    valueBoxOutput("glmf_freq", width = 3)),
  fluidRow(
    DBOX(title = "Effets multiplicatifs exp(beta)", icon_fa = "code-branch", status = "info", width = 7,
         plotlyOutput("glmf_coef", height = "380px")),
    DBOX(title = "Frequence observee par modalite", icon_fa = "chart-bar", status = "primary", width = 5,
         plotlyOutput("glmf_obs", height = "380px"))),
  fluidRow(column(12, uiOutput("glmf_interp"))))

# --- GLM SEVERITE -------------------------------------------------------------
ui_glm_sev <- function() bs4TabItem("glm_sev",
  HERO("GLM SEVERITE", "Gamma (lien log) sur le cout moyen par sinistre.", "coins", "#E58A3E"),
  fluidRow(
    box(title = "Peril", status = "primary", width = 3, .sel_peril("glms_peril")),
    valueBoxOutput("glms_n", width = 3),
    valueBoxOutput("glms_sev", width = 3),
    valueBoxOutput("glms_aic", width = 3)),
  fluidRow(
    DBOX(title = "Distribution des couts (log)", icon_fa = "coins", status = "primary", width = 6,
         plotlyOutput("glms_dist", height = "340px")),
    DBOX(title = "Severite moyenne par variable", icon_fa = "chart-bar", status = "info", width = 6,
         plotlyOutput("glms_byvar", height = "340px"))),
  fluidRow(column(12, uiOutput("glms_interp"))))

# --- TWEEDIE ------------------------------------------------------------------
ui_tweedie <- function() bs4TabItem("tweedie",
  HERO("GLM TWEEDIE", "Modele unifie prime pure : masse en zero + partie continue.", "layer-group", "#A78BFA"),
  fluidRow(
    valueBoxOutput("tw_p", width = 4),
    valueBoxOutput("tw_aic", width = 4),
    valueBoxOutput("tw_interpret", width = 4)),
  fluidRow(
    DBOX(title = "Distribution du cout total (masse en zero)", icon_fa = "layer-group", status = "secondary", width = 7,
         plotlyOutput("tw_dist", height = "340px")),
    DBOX(title = "Positionnement du parametre p", icon_fa = "sliders", status = "info", width = 5,
         plotlyOutput("tw_pgauge", height = "340px"))),
  fluidRow(column(12, uiOutput("tw_interp"))))

# --- GBM & RANDOM FOREST ------------------------------------------------------
ui_ml <- function() bs4TabItem("ml",
  HERO("GBM & RANDOM FOREST", "Challengers machine learning du GLM.", "bolt", "#FBBF24"),
  fluidRow(
    DBOX(title = "Importance - Random Forest", icon_fa = "chart-bar", status = "primary", width = 6,
         plotlyOutput("ml_imp_rf", height = "380px")),
    DBOX(title = "Importance - GBM", icon_fa = "bolt", status = "warning", width = 6,
         plotlyOutput("ml_imp_gbm", height = "380px"))),
  fluidRow(column(12, uiOutput("ml_interp"))))

# --- COMPARAISON --------------------------------------------------------------
ui_comparaison <- function() bs4TabItem("comparaison",
  HERO("COMPARAISON DES MODELES", "GLM vs Random Forest vs GBM.", "trophy", "#E58A3E"),
  fluidRow(
    DBOX(title = "Metriques comparees", icon_fa = "table", status = "primary", width = 12,
         DTOutput("comp_table"))),
  fluidRow(
    DBOX(title = "Courbes de Lorenz", icon_fa = "chart-area", status = "info", width = 6,
         plotlyOutput("comp_lorenz", height = "340px")),
    DBOX(title = "Gini par modele", icon_fa = "trophy", status = "warning", width = 6,
         plotlyOutput("comp_gini", height = "340px"))),
  fluidRow(column(12, uiOutput("comp_interp"))))

# --- COEFFICIENTS GLM ---------------------------------------------------------
ui_coef <- function() bs4TabItem("coef",
  HERO("COEFFICIENTS GLM", "exp(beta) comme multiplicateurs de prime.", "list-check", "#2DD4BF"),
  fluidRow(
    box(title = "Peril", status = "info", width = 3, .sel_peril("coef_peril")),
    column(9, div(style="padding-top:14px;color:#94A0B8;font-size:.85rem;",
      "Un exp(beta) > 1 augmente la frequence attendue, < 1 la reduit. ",
      "La barre de reference (1,0) marque le profil neutre."))),
  fluidRow(
    DBOX(title = "Multiplicateurs de frequence", icon_fa = "list-check", status = "info", width = 12,
         plotlyOutput("coef_plot", height = "460px"))),
  fluidRow(column(12, uiOutput("coef_interp"))))

# --- IMPORTANCE ---------------------------------------------------------------
ui_importance <- function() bs4TabItem("importance",
  HERO("IMPORTANCE DES VARIABLES", "Hierarchie des drivers (RF permutation + GBM).", "chart-bar", "#A78BFA"),
  fluidRow(
    DBOX(title = "Comparaison RF vs GBM", icon_fa = "chart-bar", status = "secondary", width = 12,
         plotlyOutput("imp_compare", height = "440px"))),
  fluidRow(column(12, uiOutput("imp_interp"))))

# --- PDP & ICE ----------------------------------------------------------------
ui_pdp <- function() bs4TabItem("pdp",
  HERO("PDP & ICE", "Effets partiels : comment une variable influe sur la prime.", "chart-line", "#38BDF8"),
  fluidRow(
    box(title = "Variable", status = "info", width = 3,
      selectInput("pdp_var", "Variable :",
        choices = c("Surface"="surface","Anciennete"="anciennete",
                    "Capital mobilier"="capital_mob","Densite"="densite"),
        selected = "surface")),
    column(9, div(style="padding-top:14px;color:#94A0B8;font-size:.85rem;",
      "La courbe PDP montre l'effet moyen de la variable sur la prediction GBM, ",
      "toutes choses egales par ailleurs. Un profil non lineaire (en U, en seuil) ",
      "signale ce qu'un GLM a effets principaux ne capte pas."))),
  fluidRow(
    DBOX(title = "Partial Dependence (GBM)", icon_fa = "chart-line", status = "info", width = 12,
         plotlyOutput("pdp_plot", height = "420px"))),
  fluidRow(column(12, uiOutput("pdp_interp"))))

# --- SHAP ---------------------------------------------------------------------
ui_shap <- function() bs4TabItem("shap",
  HERO("SHAP", "Contribution de chaque variable a la prediction (valeurs de Shapley).", "eye", "#E58A3E"),
  fluidRow(
    DBOX(title = "Importance SHAP globale", icon_fa = "eye", status = "primary", width = 6,
         plotlyOutput("shap_global", height = "400px")),
    DBOX(title = "Effet SHAP par variable (beeswarm)", icon_fa = "braille", status = "info", width = 6,
         plotlyOutput("shap_beeswarm", height = "400px"))),
  fluidRow(column(12, uiOutput("shap_interp"))))

# --- INTERACTIONS -------------------------------------------------------------
ui_interactions <- function() bs4TabItem("interactions",
  HERO("INTERACTIONS DETECTEES", "Ce que le GBM capte et que le GLM rate.", "diagram-project", "#FB7185"),
  fluidRow(
    DBOX(title = "GLM vs ML sur la frequence d'un peril", icon_fa = "trophy", status = "danger", width = 5,
         box(title = NULL, width = 12, .sel_peril("inter_peril")),
         plotlyOutput("inter_gini", height = "260px")),
    DBOX(title = "Surface de prediction (interaction)", icon_fa = "diagram-project", status = "warning", width = 7,
         plotlyOutput("inter_surface", height = "340px"))),
  fluidRow(column(12, uiOutput("inter_interp"))))
