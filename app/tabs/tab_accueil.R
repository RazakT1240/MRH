# ==============================================================================
# app/tabs/tab_accueil.R  -  Paquet 1 : Accueils + Tableau de bord (UI)
#   Chaque fonction ui_<tab>() renvoie un bs4TabItem, appelee par ui.R.
# ==============================================================================

# Le bandeau hero (HERO()) est defini une seule fois dans app/global.R.

# --- ACCUEIL ACTUAIRE ---------------------------------------------------------
ui_acc_actuaire <- function() bs4TabItem("acc_actuaire",
  HERO("ESPACE ACTUAIRE PRODUIT",
        "Modelisation multi-peril, challengers ML, interpretabilite et validation.",
        "calculator", "#2DD4BF"),
  fluidRow(
    valueBoxOutput("kpi_polices", width = 3),
    valueBoxOutput("kpi_prime", width = 3),
    valueBoxOutput("kpi_sp", width = 3),
    valueBoxOutput("kpi_gini", width = 3)),
  fluidRow(
    DBOX(title = "Frequence par peril", icon_fa = "layer-group", status = "info", width = 6,
         plotlyOutput("acc_freq_peril", height = "300px")),
    DBOX(title = "Decomposition de la prime pure", icon_fa = "euro-sign", status = "primary", width = 6,
         plotlyOutput("acc_prime_donut", height = "300px"))),
  fluidRow(column(12,
    INTERP(paste0("Le portefeuille simule compte <strong>", fmt_n(nrow(DT_PF)),
      " polices</strong> reparties sur <strong>6 garanties</strong>. Conformement a la ",
      "realite MRH, les <em>degats des eaux</em> dominent la sinistralite en frequence ",
      "et concentrent la plus grande part de la prime pure, tandis que l'incendie et les ",
      "catastrophes naturelles restent rares mais couteux (queue lourde). Cette structure ",
      "multi-peril est le socle de toute la tarification qui suit."),
      type = "teal", icon_fa = "layer-group",
      title = "LECTURE ACTUAIRE"))))

# --- ACCUEIL COMITE -----------------------------------------------------------
ui_acc_comite <- function() bs4TabItem("acc_comite",
  HERO("ESPACE COMITE TARIFAIRE",
        "Synthese de l'impact tarifaire et decision de mise en production.",
        "building-columns", "#E58A3E"),
  fluidRow(
    valueBoxOutput("kpi_gagnants", width = 3),
    valueBoxOutput("kpi_perdants", width = 3),
    valueBoxOutput("kpi_ca", width = 3),
    valueBoxOutput("kpi_gonogo", width = 3)),
  fluidRow(
    DBOX(title = "Impact du nouveau tarif", icon_fa = "scale-balanced", status = "primary", width = 7,
         plotlyOutput("acc_impact", height = "300px")),
    DBOX(title = "Controle recette / production", icon_fa = "traffic-light", status = "danger", width = 5,
         plotlyOutput("acc_controle", height = "300px"))),
  fluidRow(column(12,
    uiOutput("acc_comite_interp"))))

# --- TABLEAU DE BORD ----------------------------------------------------------
ui_dashboard <- function() bs4TabItem("dashboard",
  HERO("TABLEAU DE BORD", "Vue consolidee : sinistralite, modeles, impact, controle.",
        "gauge-high", "#E58A3E"),
  fluidRow(
    valueBoxOutput("db_kpi1", width = 3), valueBoxOutput("db_kpi2", width = 3),
    valueBoxOutput("db_kpi3", width = 3), valueBoxOutput("db_kpi4", width = 3)),
  fluidRow(
    DBOX(title = "S/P nouveau tarif", icon_fa = "fire", status = "danger", width = 3,
         plotlyOutput("db_gauge_sp", height = "200px")),
    DBOX(title = "Gini meilleur modele", icon_fa = "trophy", status = "info", width = 3,
         plotlyOutput("db_gauge_gini", height = "200px")),
    DBOX(title = "Non-regression", icon_fa = "code-compare", status = "success", width = 3,
         plotlyOutput("db_gauge_reg", height = "200px")),
    DBOX(title = "Gagnants", icon_fa = "scale-balanced", status = "primary", width = 3,
         plotlyOutput("db_gauge_gagnants", height = "200px"))),
  fluidRow(
    DBOX(title = "Frequence exposee par peril", icon_fa = "layer-group", status = "info", width = 6,
         plotlyOutput("db_freq", height = "300px")),
    DBOX(title = "Courbes de Lorenz (3 modeles)", icon_fa = "chart-area", status = "primary", width = 6,
         plotlyOutput("db_lorenz", height = "300px"))),
  fluidRow(column(12,
    INTERP(paste0("Vue d'ensemble : le nouveau tarif GLM ramene le S/P a un niveau maitrise, ",
      "le meilleur modele affiche un pouvoir discriminant mesure par le Gini, et le controle ",
      "recette/production signale son statut de deploiement. Les courbes de Lorenz comparent ",
      "la capacite des trois modeles (GLM, Random Forest, GBM) a concentrer le risque."),
      type = "terra", icon_fa = "gauge-high", title = "SYNTHESE"))))
