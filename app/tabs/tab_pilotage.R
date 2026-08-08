# ==============================================================================
# app/tabs/tab_pilotage.R  -  Paquet 5+6+7 (UI)
#   Prime & Tarification, Impact tarifaire, Controle recette/prod, Validation.
# ==============================================================================


# --- PRIME PURE ---------------------------------------------------------------
ui_prime <- function() bs4TabItem("prime",
  HERO("PRIME PURE MULTI-PERIL", "Agregation frequence x severite et prime commerciale.", "euro-sign", "#E58A3E"),
  fluidRow(
    valueBoxOutput("pr_pp", width = 3), valueBoxOutput("pr_comm", width = 3),
    valueBoxOutput("pr_med", width = 3), valueBoxOutput("pr_charge", width = 3)),
  fluidRow(
    DBOX(title = "Distribution de la prime pure", icon_fa = "euro-sign", status = "primary", width = 7,
         plotlyOutput("pr_dist", height = "340px")),
    DBOX(title = "Decomposition par peril", icon_fa = "layer-group", status = "info", width = 5,
         plotlyOutput("pr_decomp", height = "340px"))),
  fluidRow(column(12, uiOutput("pr_interp"))))

# --- PROFILS TYPE -------------------------------------------------------------
ui_profils <- function() bs4TabItem("profils",
  HERO("PROFILS TYPE", "Prime de quelques profils MRH contrastes.", "users", "#2DD4BF"),
  fluidRow(
    DBOX(title = "Prime commerciale par profil", icon_fa = "users", status = "info", width = 12,
         plotlyOutput("prof_bars", height = "360px"))),
  fluidRow(column(12, uiOutput("prof_interp"))))

# --- IMPACT : ANCIEN VS NOUVEAU -----------------------------------------------
ui_impact_global <- function() bs4TabItem("impact_global",
  HERO("IMPACT : ANCIEN VS NOUVEAU", "Distribution des variations de prime.", "arrow-right-arrow-left", "#E58A3E"),
  fluidRow(
    valueBoxOutput("ig_gagnants", width = 3), valueBoxOutput("ig_perdants", width = 3),
    valueBoxOutput("ig_hausse", width = 3), valueBoxOutput("ig_baisse", width = 3)),
  fluidRow(
    DBOX(title = "Variations de prime (gagnants / perdants)", icon_fa = "scale-balanced", status = "primary", width = 12,
         plotlyOutput("ig_hist", height = "380px"))),
  fluidRow(column(12, uiOutput("ig_interp"))))

# --- IMPACT : GAGNANTS/PERDANTS -----------------------------------------------
ui_impact_gp <- function() bs4TabItem("impact_gp",
  HERO("GAGNANTS / PERDANTS", "Transferts de prime par segment.", "scale-balanced", "#22C55E"),
  fluidRow(
    DBOX(title = "Repartition gagnants / perdants", icon_fa = "scale-balanced", status = "success", width = 5,
         plotlyOutput("gp_donut", height = "340px")),
    DBOX(title = "Variation moyenne par segment", icon_fa = "table-cells", status = "primary", width = 7,
         plotlyOutput("gp_heatmap", height = "340px"))),
  fluidRow(column(12, uiOutput("gp_interp"))))

# --- IMPACT : DERIVE & S/P ----------------------------------------------------
ui_impact_sp <- function() bs4TabItem("impact_sp",
  HERO("DERIVE & S/P", "Effet sur le chiffre d'affaires et le ratio S/P.", "chart-line", "#FB7185"),
  fluidRow(
    valueBoxOutput("isp_ca_a", width = 3), valueBoxOutput("isp_ca_n", width = 3),
    valueBoxOutput("isp_sp_a", width = 3), valueBoxOutput("isp_sp_n", width = 3)),
  fluidRow(
    DBOX(title = "Chiffre d'affaires ancien vs nouveau", icon_fa = "euro-sign", status = "primary", width = 6,
         plotlyOutput("isp_ca", height = "320px")),
    DBOX(title = "S/P ancien vs nouveau", icon_fa = "percent", status = "danger", width = 6,
         plotlyOutput("isp_sp", height = "320px"))),
  fluidRow(column(12, uiOutput("isp_interp"))))

# --- CONTROLE : RECONCILIATION ------------------------------------------------
ui_ctrl_reco <- function() bs4TabItem("ctrl_reco",
  HERO("RECONCILIATION RECETTE / PRODUCTION", "Non-regression police par police.", "code-compare", "#2DD4BF"),
  fluidRow(
    valueBoxOutput("cr_nonreg", width = 4), valueBoxOutput("cr_ecart", width = 4),
    valueBoxOutput("cr_montant", width = 4)),
  fluidRow(
    DBOX(title = "Recette vs Production (echantillon)", icon_fa = "code-compare", status = "info", width = 12,
         plotlyOutput("cr_scatter", height = "380px"))),
  fluidRow(column(12, uiOutput("cr_interp"))))

# --- CONTROLE : ECARTS & LOCALISATION -----------------------------------------
ui_ctrl_ecart <- function() bs4TabItem("ctrl_ecart",
  HERO("ECARTS & LOCALISATION", "Ou se concentre l'ecart recette / production.", "magnifying-glass-location", "#FBBF24"),
  fluidRow(
    DBOX(title = "% de polices en ecart par zone", icon_fa = "magnifying-glass-location", status = "warning", width = 7,
         plotlyOutput("ce_zone", height = "360px")),
    DBOX(title = "Montant de l'ecart par zone", icon_fa = "coins", status = "danger", width = 5,
         plotlyOutput("ce_montant", height = "360px"))),
  fluidRow(column(12, uiOutput("ce_interp"))))

# --- CONTROLE : GO / NO-GO ----------------------------------------------------
ui_ctrl_gonogo <- function() bs4TabItem("ctrl_gonogo",
  HERO("DECISION GO / NO-GO", "Statut de mise en production.", "traffic-light", "#E11D48"),
  fluidRow(column(12, uiOutput("cg_banner"))),
  fluidRow(
    DBOX(title = "Diagnostic de l'ecart", icon_fa = "clipboard-check", status = "primary", width = 12,
         uiOutput("cg_diag"))),
  fluidRow(column(12, uiOutput("cg_interp"))))

# --- VALIDATION : CALIBRATION -------------------------------------------------
ui_calibration <- function() bs4TabItem("calibration",
  HERO("CALIBRATION", "Ratio observe / predit par decile de risque.", "bullseye", "#2DD4BF"),
  fluidRow(
    DBOX(title = "Calibration par decile (3 modeles)", icon_fa = "bullseye", status = "info", width = 12,
         plotlyOutput("cal_plot", height = "400px"))),
  fluidRow(column(12, uiOutput("cal_interp"))))

# --- VALIDATION : BACKTESTING -------------------------------------------------
ui_backtest <- function() bs4TabItem("backtest",
  HERO("BACKTESTING", "Observe vs predit par variable.", "clock-rotate-left", "#A78BFA"),
  fluidRow(
    box(title = "Variable", status = "secondary", width = 3,
      selectInput("bt_var", "Variable :",
        choices = c("Zone"="zone","Formule"="formule","Type"="type_log",
                    "Antecedents"="antecedents","Statut"="statut"), selected = "zone")),
    column(9, div(style="padding-top:14px;color:#94A0B8;font-size:.85rem;",
      "Un bon modele suit la sinistralite observee sur chaque modalite."))),
  fluidRow(
    DBOX(title = "Prime pure observee vs predite", icon_fa = "clock-rotate-left", status = "secondary", width = 12,
         plotlyOutput("bt_plot", height = "380px"))),
  fluidRow(column(12, uiOutput("bt_interp"))))

# --- VALIDATION : QCRD --------------------------------------------------------
ui_qcrd <- function() bs4TabItem("qcrd",
  HERO("SYNTHESE QCRD", "Question - Constat - Resultat - Decision.", "check-double", "#E58A3E"),
  fluidRow(column(12, uiOutput("qcrd_table"))))

# --- VALIDATION : RAPPORT -----------------------------------------------------
ui_rapport <- function() bs4TabItem("rapport",
  HERO("RAPPORT PREMIUM", "Export des livrables.", "file-pdf", "#FB7185"),
  fluidRow(
    DBOX(title = "Exports disponibles", icon_fa = "download", status = "primary", width = 6,
      div(style="padding:10px;",
        p(style="color:#94A0B8;font-size:.88rem;line-height:1.7;",
          "Telechargez le portefeuille tarife (CSV) et le rapport de synthese (HTML autonome). ",
          "Le rapport reprend portefeuille, modeles, prime, impact tarifaire et controle."),
        br(),
        downloadButton("dl_csv", "Portefeuille tarife (CSV)",
          style="background:linear-gradient(135deg,#E58A3E,#CC7031);border:none;color:#0E1522;font-weight:700;margin-bottom:12px;width:100%;"),
        br(), br(),
        downloadButton("dl_html", "Rapport de synthese (HTML)",
          style="background:linear-gradient(135deg,#2DD4BF,#14B8A6);border:none;color:#0E1522;font-weight:700;width:100%;"))),
    DBOX(title = "Apercu de la synthese", icon_fa = "file-lines", status = "info", width = 6,
         uiOutput("rapport_preview"))),
  fluidRow(column(12, uiOutput("rapport_interp"))))
