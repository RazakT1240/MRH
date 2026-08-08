# ==============================================================================
# app/ui.R  -  Interface MRH (architecture adossee aux donnees reelles)
#   Structure : landing -> selecteur -> dashboard. Sidebar repensee.
#   Le contenu des onglets est source depuis app/tabs/*.R (Phase 3, par paquets).
# ==============================================================================

# --- JavaScript (landing, selecteur, login, particules) -----------------------
APP_JS <- tags$script(HTML("
function showSelector(){var lo=document.getElementById('landing-overlay');
 lo.style.opacity='0';lo.style.transition='opacity .5s';
 setTimeout(function(){lo.style.display='none';
  document.getElementById('space-selector').style.display='flex';},500);}
function selectSpace(sp){if(sp==='actuaire'){enterApp('actuaire');}
 else{document.getElementById('space-selector').style.display='none';
  document.getElementById('login-dialog').style.display='flex';
  setTimeout(function(){document.getElementById('pwd-input').focus();},150);}}
function submitPwd(){var pwd=document.getElementById('pwd-input').value;
 Shiny.setInputValue('pwd_try',{pwd:pwd,ts:Date.now()},{priority:'event'});}
function backToSelector(){document.getElementById('login-dialog').style.display='none';
 document.getElementById('space-selector').style.display='flex';
 document.getElementById('pwd-input').value='';
 document.getElementById('pwd-error').style.display='none';}
function enterApp(sp){document.getElementById('landing-overlay').style.display='none';
 document.getElementById('space-selector').style.display='none';
 document.getElementById('login-dialog').style.display='none';
 var w=document.querySelector('.wrapper');if(w){w.style.visibility='visible';w.style.opacity='1';}
 document.body.classList.remove('sidebar-hidden');
 Shiny.setInputValue('enter_app',{space:sp,ts:Date.now()},{priority:'event'});}
function goHome(){document.body.classList.add('sidebar-hidden');
 var w=document.querySelector('.wrapper');if(w){w.style.visibility='hidden';w.style.opacity='0';}
 document.getElementById('landing-overlay').style.display='flex';
 document.getElementById('landing-overlay').style.opacity='1';
 Shiny.setInputValue('go_home',Date.now(),{priority:'event'});}
Shiny.addCustomMessageHandler('pwd_result',function(ok){if(ok){enterApp('comite');}
 else{var e=document.getElementById('pwd-error');if(e){e.style.display='block';}
  document.getElementById('pwd-input').value='';}});
document.addEventListener('DOMContentLoaded',function(){document.body.classList.add('sidebar-hidden');
 var c=document.getElementById('landing-canvas');if(!c)return;var x=c.getContext('2d');
 c.width=innerWidth;c.height=innerHeight;
 addEventListener('resize',function(){c.width=innerWidth;c.height=innerHeight;});
 var cols=['rgba(229,138,62,','rgba(45,212,191,','rgba(167,139,250,'];var ps=[];
 for(var i=0;i<70;i++)ps.push({x:Math.random()*c.width,y:Math.random()*c.height,
  r:Math.random()*3+1,dx:(Math.random()-.5)*.5,dy:-(Math.random()*.6+.2),
  col:cols[Math.floor(Math.random()*cols.length)],a:Math.random()*.25+.05});
 (function draw(){x.clearRect(0,0,c.width,c.height);ps.forEach(function(p){x.beginPath();
  x.arc(p.x,p.y,p.r,0,7);x.fillStyle=p.col+p.a+')';x.fill();p.x+=p.dx;p.y+=p.dy;
  if(p.y+p.r<0){p.y=c.height+p.r;p.x=Math.random()*c.width;}});requestAnimationFrame(draw);})();});
"))

# --- Landing ------------------------------------------------------------------
LANDING <- div(id = "landing-overlay",
  tags$canvas(id = "landing-canvas"),
  div(class = "landing-content",
    div(class = "landing-logo", tags$i(class = "fas fa-house-chimney-window")),
    div(class = "landing-tag", "Projet Data Science * Actuariat Non-Vie * 2026"),
    div(class = "landing-title", "TARIFICATION", tags$br(), span("MRH OCCUPANT")),
    div(class = "landing-desc",
      "Modelisation multi-peril GLM, challenge GBM & Random Forest, GLM Tweedie, ",
      "impact tarifaire ancien vs nouveau et controle recette / production. ",
      "Portefeuille MRH simule, structure de risque connue."),
    div(class = "landing-stats",
      div(div(class = "landing-stat-val", fmt_n(nrow(DT_PF))), div(class = "landing-stat-lbl", "Polices")),
      div(div(class = "landing-stat-val", "6"), div(class = "landing-stat-lbl", "Perils")),
      div(div(class = "landing-stat-val", "3"), div(class = "landing-stat-lbl", "Modeles")),
      div(div(class = "landing-stat-val", paste0(round(mean(PRIME$prime_commerciale)), "\u20AC")),
          div(class = "landing-stat-lbl", "Prime moy."))),
    tags$button(class = "landing-btn", onclick = "showSelector()",
      tags$i(class = "fas fa-arrow-right"), "Acceder a la plateforme")),
  div(class = "landing-team", "TIDJANI Razak * MRH Occupant * GLM / GBM / RF / Tweedie"))

# --- Selecteur d'espace -------------------------------------------------------
SELECTOR <- div(id = "space-selector",
  div(class = "sel-title", "CHOISISSEZ VOTRE ESPACE"),
  div(class = "sel-sub", "Espace technique ou pilotage"),
  div(style = "display:flex;gap:28px;flex-wrap:wrap;justify-content:center;",
    div(class = "space-card", onclick = "selectSpace('actuaire')",
      div(class = "space-card-icon", tags$i(class = "fas fa-calculator", style="color:#2DD4BF;")),
      div(class = "space-card-title", "ACTUAIRE PRODUIT"),
      div(class = "space-card-desc", "Modelisation multi-peril, challengers ML, XAI, calibration."),
      div(class = "space-badge actuaire", "Acces libre")),
    div(class = "space-card", onclick = "selectSpace('comite')",
      div(class = "space-card-icon", tags$i(class = "fas fa-building-columns", style="color:#E58A3E;")),
      div(class = "space-card-title", "COMITE TARIFAIRE"),
      div(class = "space-card-desc", "Impact tarifaire, controle recette/prod, decision Go/No-Go."),
      div(class = "space-badge comite", "Acces securise"),
      div(style = "margin-top:10px;font-size:.72rem;color:rgba(229,138,62,.5);",
        tags$i(class = "fas fa-lock"), " Mot de passe requis"))))

# --- Login Comite -------------------------------------------------------------
LOGIN <- div(id = "login-dialog",
  div(class = "login-box",
    div(style = "font-size:2.5rem;margin-bottom:8px;", tags$i(class="fas fa-lock", style="color:#E58A3E;")),
    div(class = "login-title", "COMITE TARIFAIRE"),
    div(class = "login-sub", "Authentification requise"),
    tags$input(id = "pwd-input", type = "password", class = "login-input",
      placeholder = "Mot de passe...", onkeydown = "if(event.key==='Enter') submitPwd()"),
    div(id = "pwd-error", style = "color:#FB7185;font-size:.78rem;margin-bottom:12px;display:none;",
      "Mot de passe incorrect"),
    div(style = "display:flex;gap:12px;",
      tags$button(class = "landing-btn", style = "flex:1;justify-content:center;padding:12px;",
        onclick = "submitPwd()", tags$i(class="fas fa-unlock"), " Acceder"),
      tags$button(style = "flex:1;padding:12px;border-radius:50px;background:rgba(255,255,255,.06);border:1.5px solid rgba(255,255,255,.15);color:#fff;cursor:pointer;",
        onclick = "backToSelector()", tags$i(class="fas fa-arrow-left"), " Retour"))))

# --- Sidebar (architecture MRH revisee) ---------------------------------------
SIDEBAR <- bs4DashSidebar(skin = "dark", status = "primary",
  bs4SidebarMenu(id = "menu",
    bs4SidebarHeader("ACCUEIL"),
    bs4SidebarMenuItem("Accueil Actuaire", tabName = "acc_actuaire", icon = icon("calculator")),
    bs4SidebarMenuItem("Accueil Comite",   tabName = "acc_comite",   icon = icon("building-columns")),
    bs4SidebarMenuItem("Tableau de bord",  tabName = "dashboard",    icon = icon("gauge-high")),
    bs4SidebarHeader("PORTEFEUILLE MRH"),
    bs4SidebarMenuItem("Vue portefeuille", tabName = "pf_vue",       icon = icon("chart-bar")),
    bs4SidebarMenuItem("Analyse par peril",tabName = "pf_peril",     icon = icon("layer-group")),
    bs4SidebarMenuItem("Sinistralite & S/P",tabName = "pf_sp",       icon = icon("fire")),
    bs4SidebarMenuItem("Correlations",     tabName = "pf_corr",      icon = icon("table-cells")),
    bs4SidebarHeader("ZONIER & SEGMENTATION"),
    bs4SidebarMenuItem("Zonier (1-8)",     tabName = "zonier",       icon = icon("grip")),
    bs4SidebarHeader("MODELISATION"),
    bs4SidebarMenuItem("GLM Frequence",    tabName = "glm_freq",     icon = icon("code-branch")),
    bs4SidebarMenuItem("GLM Severite",     tabName = "glm_sev",      icon = icon("coins")),
    bs4SidebarMenuItem("GLM Tweedie",      tabName = "tweedie",      icon = icon("layer-group")),
    bs4SidebarMenuItem("GBM & Random Forest", tabName = "ml",        icon = icon("bolt")),
    bs4SidebarMenuItem("Comparaison",      tabName = "comparaison",  icon = icon("trophy")),
    bs4SidebarHeader("INTERPRETABILITE"),
    bs4SidebarMenuItem("Coefficients GLM", tabName = "coef",         icon = icon("list-check")),
    bs4SidebarMenuItem("Importance",       tabName = "importance",   icon = icon("chart-bar")),
    bs4SidebarMenuItem("PDP & ICE",        tabName = "pdp",          icon = icon("chart-line")),
    bs4SidebarMenuItem("SHAP",             tabName = "shap",         icon = icon("eye")),
    bs4SidebarMenuItem("Interactions",     tabName = "interactions", icon = icon("diagram-project")),
    bs4SidebarHeader("PRIME & TARIFICATION"),
    bs4SidebarMenuItem("Prime pure",       tabName = "prime",        icon = icon("euro-sign")),
    bs4SidebarMenuItem("Profils type",     tabName = "profils",      icon = icon("users")),
    bs4SidebarHeader("IMPACT TARIFAIRE"),
    bs4SidebarMenuItem("Ancien vs Nouveau",tabName = "impact_global",icon = icon("arrow-right-arrow-left")),
    bs4SidebarMenuItem("Gagnants/Perdants",tabName = "impact_gp",    icon = icon("scale-balanced")),
    bs4SidebarMenuItem("Derive & S/P",     tabName = "impact_sp",    icon = icon("chart-line")),
    bs4SidebarHeader("CONTROLE RECETTE/PROD"),
    bs4SidebarMenuItem("Reconciliation",   tabName = "ctrl_reco",    icon = icon("code-compare")),
    bs4SidebarMenuItem("Ecarts & localisation", tabName = "ctrl_ecart", icon = icon("magnifying-glass-location")),
    bs4SidebarMenuItem("Go / No-Go",       tabName = "ctrl_gonogo",  icon = icon("traffic-light")),
    bs4SidebarHeader("VALIDATION & RAPPORT"),
    bs4SidebarMenuItem("Calibration",      tabName = "calibration",  icon = icon("bullseye")),
    bs4SidebarMenuItem("Backtesting",      tabName = "backtest",     icon = icon("clock-rotate-left")),
    bs4SidebarMenuItem("Synthese QCRD",    tabName = "qcrd",         icon = icon("check-double")),
    bs4SidebarMenuItem("Rapport premium",  tabName = "rapport",      icon = icon("file-pdf"))
  ))

# --- Placeholder (remplace paquet par paquet en Phase 3) ----------------------
ph <- function(txt) bs4TabItem(txt,
  fluidRow(column(12, div(style = "padding:60px;text-align:center;color:#94A0B8;",
    div(style = "font-family:'Bebas Neue';font-size:2rem;letter-spacing:3px;color:#E58A3E;margin-bottom:10px;",
        toupper(gsub("_", " ", txt))),
    div(style = "font-size:.9rem;", "Contenu a venir en Phase 3.")))))

# --- Chargement des onglets deja construits (Phase 3) -------------------------
# Chaque fichier app/tabs/tab_*.R doit definir une fonction ui_<tab>() renvoyant
# un bs4TabItem. Tant qu'un onglet n'est pas construit, on utilise ph().
.tab_dir <- file.path(.app_dir, "tabs")
if (dir.exists(.tab_dir))
  invisible(lapply(list.files(.tab_dir, pattern = "\\.R$", full.names = TRUE), source))

# helper : renvoie l'onglet construit s'il existe, sinon le placeholder
TAB <- function(name) {
  fn <- paste0("ui_", name)
  if (exists(fn, mode = "function")) get(fn)() else ph(name)
}

TABS <- bs4TabItems(
  TAB("acc_actuaire"), TAB("acc_comite"), TAB("dashboard"),
  TAB("pf_vue"), TAB("pf_peril"), TAB("pf_sp"), TAB("pf_corr"),
  TAB("zonier"),
  TAB("glm_freq"), TAB("glm_sev"), TAB("tweedie"), TAB("ml"), TAB("comparaison"),
  TAB("coef"), TAB("importance"), TAB("pdp"), TAB("shap"), TAB("interactions"),
  TAB("prime"), TAB("profils"),
  TAB("impact_global"), TAB("impact_gp"), TAB("impact_sp"),
  TAB("ctrl_reco"), TAB("ctrl_ecart"), TAB("ctrl_gonogo"),
  TAB("calibration"), TAB("backtest"), TAB("qcrd"), TAB("rapport")
)

# --- Assemblage (bs4Dash 2.3.5) -----------------------------------------------
ui <- tagList(
  LANDING, SELECTOR, LOGIN, APP_JS,
  bs4DashPage(
    title = "MRH Occupant",
    freshTheme = habitat_theme, dark = TRUE, help = FALSE, scrollToTop = TRUE,
    header = bs4DashNavbar(skin = "dark", title = "MRH OCCUPANT",
      rightUi = tags$li(class = "nav-item dropdown", style = "list-style:none;",
        tags$a(class = "nav-link", href = "#",
          tags$button(onclick = "goHome();return false;",
            style = "background:rgba(225,29,72,.12);border:1px solid rgba(225,29,72,.3);color:#FB7185;border-radius:20px;padding:5px 14px;font-size:.72rem;font-weight:700;cursor:pointer;",
            tags$i(class = "fas fa-home"), " ACCUEIL")))),
    sidebar = SIDEBAR,
    body = bs4DashBody(
      tags$head(
        tags$link(rel = "stylesheet",
          href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.4.0/css/all.min.css"),
        tags$style(HTML(CSS))),
      uiOutput("badge_espace_holder"),
      TABS)))
