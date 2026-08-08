# ==============================================================================
# app/tabs/tab_portefeuille.R  -  Paquet 2 : Portefeuille MRH + Zonier (UI)
# ==============================================================================



# --- VUE PORTEFEUILLE ---------------------------------------------------------
ui_pf_vue <- function() bs4TabItem("pf_vue",
  HERO("VUE PORTEFEUILLE", "Distribution des variables tarifantes MRH.", "chart-bar", "#2DD4BF"),
  fluidRow(
    DBOX(title = "Statut d'occupation", icon_fa = "user", status = "info", width = 4,
         plotlyOutput("pf_statut", height = "260px")),
    DBOX(title = "Type de logement", icon_fa = "house", status = "primary", width = 4,
         plotlyOutput("pf_type", height = "260px")),
    DBOX(title = "Formule de garantie", icon_fa = "shield-halved", status = "secondary", width = 4,
         plotlyOutput("pf_formule", height = "260px"))),
  fluidRow(
    DBOX(title = "Surface habitable (m2)", icon_fa = "ruler-combined", status = "info", width = 6,
         plotlyOutput("pf_surface", height = "260px")),
    DBOX(title = "Anciennete du logement", icon_fa = "clock", status = "primary", width = 6,
         plotlyOutput("pf_anciennete", height = "260px"))),
  fluidRow(
    DBOX(title = "Antecedents sinistres", icon_fa = "triangle-exclamation", status = "warning", width = 6,
         plotlyOutput("pf_antecedents", height = "240px")),
    DBOX(title = "Zonier (1-8)", icon_fa = "grip", status = "danger", width = 6,
         plotlyOutput("pf_zone", height = "240px"))),
  fluidRow(column(12, uiOutput("pf_vue_interp"))))

# --- ANALYSE PAR PERIL --------------------------------------------------------
ui_pf_peril <- function() bs4TabItem("pf_peril",
  HERO("ANALYSE PAR PERIL", "Frequence, severite et prime pure des 6 garanties.", "layer-group", "#E58A3E"),
  fluidRow(
    DBOX(title = "Frequence x Severite par peril", icon_fa = "layer-group", status = "info", width = 7,
         plotlyOutput("peril_bubble", height = "360px")),
    DBOX(title = "Prime pure par peril", icon_fa = "euro-sign", status = "primary", width = 5,
         plotlyOutput("peril_pp", height = "360px"))),
  fluidRow(
    box(title = "Focus sur un peril", status = "primary", width = 12, collapsible = TRUE,
      column(3, selectInput("peril_sel", "Peril :",
        choices = c("Degats des eaux"="degats_eaux","Incendie"="incendie","Vol"="vol",
                    "Bris de glace"="bris_glace","Climatique"="climatique","CatNat"="catnat"),
        selected = "degats_eaux")),
      column(9, plotlyOutput("peril_severite_dist", height = "280px")))),
  fluidRow(column(12, uiOutput("pf_peril_interp"))))

# --- SINISTRALITE & S/P -------------------------------------------------------
ui_pf_sp <- function() bs4TabItem("pf_sp",
  HERO("SINISTRALITE & S/P", "Charge sinistres et ratio S/P decomposes par garantie.", "fire", "#FB7185"),
  fluidRow(
    valueBoxOutput("sp_kpi_charge", width = 4),
    valueBoxOutput("sp_kpi_sinistres", width = 4),
    valueBoxOutput("sp_kpi_ratio", width = 4)),
  fluidRow(
    DBOX(title = "Charge sinistres par peril", icon_fa = "coins", status = "danger", width = 6,
         plotlyOutput("sp_charge_peril", height = "320px")),
    DBOX(title = "Contribution au S/P par peril", icon_fa = "chart-pie", status = "warning", width = 6,
         plotlyOutput("sp_contrib", height = "320px"))),
  fluidRow(column(12, uiOutput("pf_sp_interp"))))

# --- CORRELATIONS -------------------------------------------------------------
ui_pf_corr <- function() bs4TabItem("pf_corr",
  HERO("CORRELATIONS", "Structure de dependance entre variables numeriques.", "table-cells", "#A78BFA"),
  fluidRow(
    DBOX(title = "Matrice de correlation", icon_fa = "table-cells", status = "secondary", width = 7,
         plotlyOutput("corr_heatmap", height = "420px")),
    DBOX(title = "Surface vs Prime pure", icon_fa = "chart-line", status = "info", width = 5,
         plotlyOutput("corr_scatter", height = "420px"))),
  fluidRow(column(12, uiOutput("pf_corr_interp"))))

# --- ZONIER -------------------------------------------------------------------
ui_zonier <- function() bs4TabItem("zonier",
  HERO("ZONIER & SEGMENTATION", "Effet du zonier 1-8 et interactions de segmentation.", "grip", "#38BDF8"),
  fluidRow(
    DBOX(title = "Frequence par zone et par peril", icon_fa = "grip", status = "info", width = 7,
         plotlyOutput("zon_heatmap", height = "360px")),
    DBOX(title = "Prime pure moyenne par zone", icon_fa = "euro-sign", status = "primary", width = 5,
         plotlyOutput("zon_prime", height = "360px"))),
  fluidRow(
    DBOX(title = "Interaction zone x statut (vol)", icon_fa = "diagram-project", status = "danger", width = 6,
         plotlyOutput("zon_inter_statut", height = "300px")),
    DBOX(title = "Interaction zone x type (climatique)", icon_fa = "diagram-project", status = "warning", width = 6,
         plotlyOutput("zon_inter_type", height = "300px"))),
  fluidRow(column(12, uiOutput("zonier_interp"))))
