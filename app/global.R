# ==============================================================================
# app/global.R  -  Chargement au demarrage (version LOCAL + DEPLOIEMENT)
#   Cherche les modules et les donnees d'abord dans app/ (deploye sur
#   shinyapps.io) puis a la racine du projet (execution locale).
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny); library(bs4Dash); library(shinyWidgets)
  library(plotly); library(DT); library(data.table); library(dplyr)
  library(scales); library(leaflet); library(RColorBrewer); library(fresh)
  library(MASS); library(ranger); library(gbm)
})
options(scipen = 999)

# --- Localisation robuste des ressources (local OU deploye) -------------------
# En local : les modules sont dans ../R et les donnees dans ../data/processed.
# Deploye  : ils ont ete copies dans app/R et app/data (via prepare_deploy.R).
.app_dir <- getwd()   # shinyapps.io lance depuis le dossier de l'app (= ce dossier app/)

find_dir <- function(sub_app, sub_local) {
  cand_app   <- file.path(.app_dir, sub_app)
  cand_local <- tryCatch(file.path(here::here(), sub_local), error = function(e) NULL)
  if (dir.exists(cand_app)) return(cand_app)
  if (!is.null(cand_local) && dir.exists(cand_local)) return(cand_local)
  # dernier recours : chemin relatif au dossier app
  file.path(dirname(.app_dir), sub_local)
}

R_DIR   <- find_dir("R", "R")
DATA_DIR <- find_dir("data", file.path("data", "processed"))

# --- Modules --------------------------------------------------------------
# Charges au complet (comme les scripts/) : l'app utilise en direct .form_freq()
# (02_glm.R) et comparaison_cv_peril() (08_selection_modele.R) pour l'onglet
# Interactions ; les autres modules ne coutent rien a charger (definitions pures).
MODULES <- c("00_config.R", "utils.R", "01_simulation.R", "02_glm.R",
             "03_ml_challengers.R", "04_metrics.R", "05_prime.R",
             "06_impact_tarifaire.R", "07_controle_recette.R", "08_selection_modele.R")
invisible(lapply(file.path(R_DIR, MODULES), source))

# --- Donnees pre-calculees ----------------------------------------------------
rds_path <- function(f) file.path(DATA_DIR, f)
if (!file.exists(rds_path("portefeuille.rds"))) {
  stop("Donnees absentes dans ", DATA_DIR,
       ". En local : source('scripts/generate_data.R'). ",
       "Pour deployer : source('scripts/prepare_deploy.R').")
}
DT_PF    <- readRDS(rds_path("portefeuille.rds"))
PRIME    <- readRDS(rds_path("prime.rds"))
MODELES  <- readRDS(rds_path("modeles.rds"))
IMPACT   <- readRDS(rds_path("impact.rds"))
CONTROLE <- readRDS(rds_path("controle.rds"))

# --- Mot de passe Comite (valide COTE SERVEUR uniquement) ---------------------
COMITE_PWD <- "MRH2026"

# ==============================================================================
# THEME bs4Dash (palette Habitat)
# ==============================================================================
habitat_theme <- create_theme(
  bs4dash_vars(
    navbar_dark_bg            = "#0E1522",
    sidebar_dark_bg           = "#0E1522",
    sidebar_dark_color        = "#94A0B8",
    sidebar_dark_hover_color  = "#ECEEF3",
    sidebar_dark_active_color = "#0E1522"
  ),
  bs4dash_status(
    primary   = "#E58A3E",
    info      = "#2DD4BF",
    success   = "#22C55E",
    warning   = "#FBBF24",
    danger    = "#E11D48",
    secondary = "#A78BFA"
  )
)

# ==============================================================================
# CSS (dark luxury Habitat)
# ==============================================================================
CSS <- paste0(
"@import url('https://fonts.googleapis.com/css2?family=Bebas+Neue&family=Outfit:wght@300;400;500;600;700;800&family=JetBrains+Mono:wght@400;600&display=swap');",
":root{",
"--encre:#0E1522;--ardoise:#131C2E;--carte:#1A2740;",
"--terra:#E58A3E;--terra2:#CC7031;--teal:#2DD4BF;--teal2:#14B8A6;",
"--corail:#FB7185;--corail2:#E11D48;--vert:#4ADE80;--vert2:#22C55E;",
"--violet:#A78BFA;--ambre:#FBBF24;--texte:#ECEEF3;--texte2:#94A0B8;",
"--border:rgba(229,138,62,.16);--radius:14px;}",
"*{box-sizing:border-box;}",
"body,.wrapper{background:var(--ardoise)!important;color:var(--texte)!important;font-family:'Outfit',sans-serif!important;}",
".wrapper{visibility:hidden;opacity:0;transition:opacity .3s ease;}",
"h1,h2,h3{font-family:'Bebas Neue',sans-serif!important;letter-spacing:1.5px!important;}",
".main-header .navbar{background:rgba(14,21,34,.96)!important;border-bottom:1px solid var(--border)!important;}",
".main-sidebar{background:linear-gradient(180deg,#0E1522,#131C2E)!important;border-right:1px solid var(--border)!important;}",
".brand-link{background:rgba(229,138,62,.08)!important;border-bottom:1px solid var(--border)!important;}",
".brand-text{font-family:'Bebas Neue'!important;color:var(--terra)!important;letter-spacing:3px!important;}",
".nav-sidebar .nav-link{color:#7B8AA6!important;font-size:.84rem!important;border-radius:8px!important;margin:2px 10px!important;padding:9px 14px!important;}",
".nav-sidebar .nav-link:hover{color:var(--texte)!important;background:rgba(229,138,62,.08)!important;}",
".nav-sidebar .nav-link.active{color:#0E1522!important;background:linear-gradient(135deg,var(--terra),var(--terra2))!important;font-weight:700!important;}",
".nav-header{color:rgba(229,138,62,.6)!important;font-size:.6rem!important;letter-spacing:2.5px!important;font-weight:800!important;text-transform:uppercase!important;padding:14px 18px 5px!important;}",
".content-wrapper,.main-content{background:var(--ardoise)!important;}",
".content-header h1{font-family:'Bebas Neue'!important;font-size:1.1rem!important;color:var(--terra)!important;letter-spacing:2px!important;}",
".card,.box{background:var(--carte)!important;border:1px solid var(--border)!important;border-radius:var(--radius)!important;box-shadow:0 4px 24px rgba(0,0,0,.35)!important;}",
".card-header,.box-header{background:rgba(255,255,255,.02)!important;border-bottom:1px solid var(--border)!important;}",
".small-box{border-radius:var(--radius)!important;overflow:hidden!important;}",
".small-box .inner h3{font-family:'Bebas Neue'!important;font-size:2rem!important;}",
".small-box .inner p{font-size:.68rem!important;letter-spacing:2px!important;text-transform:uppercase!important;}",
".bg-terra{background:linear-gradient(135deg,#7A4A1E,var(--terra))!important;color:#fff!important;}",
".bg-teal2{background:linear-gradient(135deg,#0C5E56,var(--teal))!important;color:#fff!important;}",
".bg-vert{background:linear-gradient(135deg,#146C36,var(--vert2))!important;color:#fff!important;}",
".bg-corail{background:linear-gradient(135deg,#7A122A,var(--corail2))!important;color:#fff!important;}",
".bg-violet{background:linear-gradient(135deg,#4B319E,var(--violet))!important;color:#fff!important;}",
".interp-panel{background:linear-gradient(135deg,rgba(229,138,62,.08),rgba(45,212,191,.05));border:1px solid rgba(229,138,62,.2);border-left:4px solid var(--terra);border-radius:10px;padding:14px 16px;margin-top:12px;}",
".interp-panel.teal{border-left-color:var(--teal);}",
".interp-panel.corail{border-left-color:var(--corail);}",
".interp-panel.vert{border-left-color:var(--vert2);}",
".interp-title{font-family:'Bebas Neue';font-size:.95rem;letter-spacing:1.5px;color:var(--terra);margin-bottom:8px;display:flex;align-items:center;gap:8px;}",
".interp-title.teal{color:var(--teal);}",
".interp-title.corail{color:var(--corail);}",
".interp-title.vert{color:var(--vert2);}",
".interp-body{font-size:.83rem;color:var(--texte2);line-height:1.75;}",
".interp-body strong{color:var(--texte);}",
".interp-body em{color:var(--terra);}",
"#landing-overlay{position:fixed;inset:0;z-index:99999;display:flex;flex-direction:column;align-items:center;justify-content:center;overflow:hidden;background:linear-gradient(135deg,#0E1522 0%,#1A1230 50%,#0E1522 100%);}",
"#landing-canvas{position:absolute;inset:0;}",
".landing-content{position:relative;z-index:10;text-align:center;max-width:900px;padding:20px;}",
".landing-logo{width:80px;height:80px;border-radius:20px;background:linear-gradient(135deg,var(--terra),var(--terra2));display:flex;align-items:center;justify-content:center;margin:0 auto 20px;box-shadow:0 0 50px rgba(229,138,62,.5);}",
".landing-logo i{font-size:2.2rem;color:#0E1522;}",
".landing-tag{font-size:.75rem;letter-spacing:5px;color:rgba(229,138,62,.7);text-transform:uppercase;margin-bottom:16px;}",
".landing-title{font-family:'Bebas Neue';font-size:clamp(3rem,7vw,6rem);letter-spacing:4px;color:#fff;line-height:1;margin-bottom:16px;}",
".landing-title span{background:linear-gradient(90deg,var(--terra),#F0B27A,#fff,var(--terra));-webkit-background-clip:text;-webkit-text-fill-color:transparent;}",
".landing-desc{font-size:1rem;color:rgba(236,238,243,.65);line-height:1.8;max-width:640px;margin:0 auto 28px;}",
".landing-stats{display:flex;gap:32px;justify-content:center;margin-bottom:32px;flex-wrap:wrap;}",
".landing-stat-val{font-family:'Bebas Neue';font-size:2.2rem;background:linear-gradient(90deg,var(--terra),#F0B27A);-webkit-background-clip:text;-webkit-text-fill-color:transparent;}",
".landing-stat-lbl{font-size:.62rem;color:rgba(255,255,255,.4);letter-spacing:2px;text-transform:uppercase;}",
".landing-btn{display:inline-flex;align-items:center;gap:10px;background:linear-gradient(135deg,var(--terra),var(--terra2));color:#0E1522;border:none;border-radius:50px;padding:16px 36px;font-size:1rem;font-weight:800;font-family:'Outfit';cursor:pointer;box-shadow:0 8px 30px rgba(229,138,62,.45);}",
".landing-btn:hover{transform:translateY(-3px);}",
".landing-team{position:absolute;bottom:24px;left:0;right:0;text-align:center;font-size:.72rem;color:rgba(255,255,255,.3);letter-spacing:2px;}",
"#space-selector{position:fixed;inset:0;background:linear-gradient(135deg,#0E1522,#131C2E);z-index:9998;display:none;flex-direction:column;align-items:center;justify-content:center;}",
".sel-title{font-family:'Bebas Neue';font-size:3rem;letter-spacing:4px;color:#fff;margin-bottom:8px;}",
".sel-sub{font-size:.8rem;color:var(--texte2);letter-spacing:3px;text-transform:uppercase;margin-bottom:40px;}",
".space-card{cursor:pointer;background:var(--carte);border:2px solid var(--border);border-radius:16px;padding:32px 24px;text-align:center;transition:all .3s;width:280px;}",
".space-card:hover{border-color:var(--terra);box-shadow:0 0 40px rgba(229,138,62,.2);transform:translateY(-4px);}",
".space-card-icon{font-size:3rem;margin-bottom:14px;}",
".space-card-title{font-family:'Bebas Neue';font-size:1.8rem;letter-spacing:2px;color:var(--terra);margin-bottom:6px;}",
".space-card-desc{font-size:.83rem;color:var(--texte2);line-height:1.6;}",
".space-badge{display:inline-block;margin-top:14px;padding:4px 16px;border-radius:20px;font-size:.7rem;font-weight:700;letter-spacing:1px;text-transform:uppercase;}",
".space-badge.actuaire{background:rgba(45,212,191,.15);color:var(--teal);}",
".space-badge.comite{background:rgba(229,138,62,.15);color:var(--terra);}",
"#login-dialog{position:fixed;inset:0;background:linear-gradient(135deg,#0E1522,#1A1230);z-index:9997;display:none;align-items:center;justify-content:center;}",
".login-box{background:var(--carte);border:1px solid var(--border);border-radius:20px;padding:48px 40px;width:420px;text-align:center;box-shadow:0 0 80px rgba(229,138,62,.2);}",
".login-title{font-family:'Bebas Neue';font-size:2.2rem;letter-spacing:3px;color:var(--terra);margin-bottom:6px;}",
".login-sub{font-size:.8rem;color:var(--texte2);letter-spacing:2px;text-transform:uppercase;margin-bottom:28px;}",
".login-input{width:100%;padding:12px 16px;border-radius:10px;background:rgba(255,255,255,.04);border:1.5px solid rgba(229,138,62,.2);color:var(--texte);font-family:'Outfit';font-size:.95rem;outline:none;text-align:center;letter-spacing:4px;margin-bottom:14px;}",
"::-webkit-scrollbar{width:6px;height:6px;}",
"::-webkit-scrollbar-thumb{background:rgba(229,138,62,.3);border-radius:3px;}",
".tab-pane{animation:fadeUp .4s ease both;}",
"@keyframes fadeUp{from{opacity:0;transform:translateY(12px);}to{opacity:1;}}",
".sidebar-hidden .main-sidebar,.sidebar-hidden .main-header{display:none!important;}",
".sidebar-hidden .content-wrapper{margin-left:0!important;}"
)

# ==============================================================================
# COMPOSANTS STYLES
# ==============================================================================

VBOX <- function(value, subtitle, icon_fa, couleur = "teal") {
  bs4_col <- switch(couleur,
    terra = "primary", teal = "info", vert = "success",
    corail = "danger", violet = "secondary", ambre = "warning", "info")
  valueBox(value = value, subtitle = subtitle,
           icon = icon(icon_fa), color = bs4_col, width = NULL)
}

DBOX <- function(..., title, icon_fa, status = "primary", width = 6,
                 collapsible = TRUE, maximizable = TRUE) {
  pal <- list(
    primary   = list(bg = "rgba(229,138,62,.1)",  col = "#E58A3E"),
    info      = list(bg = "rgba(45,212,191,.1)",   col = "#2DD4BF"),
    success   = list(bg = "rgba(34,197,94,.1)",    col = "#22C55E"),
    danger    = list(bg = "rgba(225,29,72,.1)",    col = "#FB7185"),
    warning   = list(bg = "rgba(251,191,36,.1)",   col = "#FBBF24"),
    secondary = list(bg = "rgba(167,139,250,.1)",  col = "#A78BFA")
  )[[status]] %||% list(bg = "rgba(229,138,62,.1)", col = "#E58A3E")

  title_html <- span(
    style = paste0("display:inline-flex;align-items:center;gap:8px;background:",
      pal$bg, ";border:1px solid ", pal$col, "44;border-radius:8px;padding:3px 10px;",
      "font-size:.68rem;font-weight:700;letter-spacing:1.5px;text-transform:uppercase;",
      "color:", pal$col, ";font-family:'Outfit';"),
    tags$i(class = paste0("fas fa-", icon_fa), style = paste0("color:", pal$col, ";")),
    title)
  box(title = title_html, status = status, solidHeader = FALSE, width = width,
      collapsible = collapsible, maximizable = maximizable, ...)
}

INTERP <- function(text, type = "terra", icon_fa = "lightbulb", title = "INTERPRETATION") {
  cls <- if (type != "terra") paste0(" ", type) else ""
  div(class = paste0("interp-panel", cls),
    div(class = paste0("interp-title", cls),
      tags$i(class = paste0("fas fa-", icon_fa)), title),
    div(class = "interp-body", HTML(text)))
}

# Bandeau hero reutilisable en tete de chaque paquet d'onglets (app/tabs/*.R)
HERO <- function(titre, sous_titre, icone, couleur = "#E58A3E") {
  div(style = paste0("background:linear-gradient(135deg,rgba(229,138,62,.12),rgba(45,212,191,.06));",
        "border:1px solid var(--border);border-left:4px solid ", couleur,
        ";border-radius:14px;padding:22px 26px;margin-bottom:18px;"),
    div(style = "display:flex;align-items:center;gap:16px;",
      div(style = paste0("width:52px;height:52px;border-radius:12px;background:", couleur,
            "22;display:flex;align-items:center;justify-content:center;"),
        tags$i(class = paste0("fas fa-", icone), style = paste0("font-size:1.5rem;color:", couleur, ";"))),
      div(
        div(style = "font-family:'Bebas Neue';font-size:1.7rem;letter-spacing:2px;color:#ECEEF3;", titre),
        div(style = "font-size:.85rem;color:#94A0B8;margin-top:2px;", sous_titre))))
}

PT <- function(p, ...) {
  p %>% layout(
    paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
    font = list(family = "Outfit", color = "#94A0B8", size = 11),
    xaxis = list(gridcolor = "rgba(255,255,255,.05)", tickfont = list(color = "#7B8AA6")),
    yaxis = list(gridcolor = "rgba(255,255,255,.05)", tickfont = list(color = "#7B8AA6")),
    legend = list(font = list(color = "#94A0B8", size = 11), orientation = "h",
                  y = -0.22, x = 0.5, xanchor = "center"),
    margin = list(t = 24, b = 60, l = 60, r = 20),
    hoverlabel = list(bgcolor = "#1A2740", bordercolor = "rgba(229,138,62,.5)",
                      font = list(family = "Outfit", color = "#ECEEF3", size = 12)),
    ...
  ) %>% config(displayModeBar = TRUE, displaylogo = FALSE,
               modeBarButtonsToRemove = c("pan2d","select2d","lasso2d","autoScale2d"))
}

make_gauge <- function(val, min_v, max_v, label, suffix = "", thresholds = NULL) {
  col_fill <- if (!is.null(thresholds)) {
    if (val >= thresholds[2]) "#22C55E" else if (val >= thresholds[1]) "#FBBF24" else "#E11D48"
  } else "#E58A3E"
  zlo  <- if (!is.null(thresholds)) thresholds[1] else min_v + (max_v-min_v)*0.33
  zmid <- if (!is.null(thresholds)) thresholds[2] else min_v + (max_v-min_v)*0.66
  plot_ly() %>% add_trace(
    type = "indicator", mode = "gauge+number", value = val,
    number = list(suffix = suffix, font = list(size = 28, color = col_fill, family = "Bebas Neue")),
    title = list(text = paste0("<span style='font-size:11px;color:#94A0B8'>", label, "</span>")),
    gauge = list(
      axis = list(range = list(min_v, max_v), tickcolor = "#334155",
                  tickfont = list(size = 8, color = "#64748B")),
      bar = list(color = col_fill, thickness = 0.25), bgcolor = "rgba(0,0,0,0)",
      steps = list(
        list(range = list(min_v, zlo),  color = "rgba(225,29,72,.18)"),
        list(range = list(zlo, zmid),   color = "rgba(251,191,36,.18)"),
        list(range = list(zmid, max_v), color = "rgba(34,197,94,.18)")),
      threshold = list(line = list(color = col_fill, width = 4), thickness = 0.9, value = val))
  ) %>% layout(paper_bgcolor = "rgba(0,0,0,0)", font = list(color = "#94A0B8"),
               margin = list(t = 30, b = 10, l = 20, r = 20)) %>%
    config(displayModeBar = FALSE)
}
