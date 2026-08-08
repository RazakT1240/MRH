# ==============================================================================
# app/server.R  -  Logique serveur MRH
#   Navigation + securite (mdp Comite cote serveur) + filtrage sidebar.
#   La logique de chaque paquet d'onglets est source depuis app/logic/*.R.
# ==============================================================================

server <- function(input, output, session) {

  espace <- reactiveVal("none")

  # --- Securite : validation mot de passe COTE SERVEUR -----------------------
  observeEvent(input$pwd_try, {
    ok <- identical(input$pwd_try$pwd, COMITE_PWD)
    session$sendCustomMessage("pwd_result", ok)
    if (ok) espace("comite")
  })

  # --- Entree dans l'app -----------------------------------------------------
  observeEvent(input$enter_app, {
    sp <- input$enter_app$space
    espace(sp)
    updatebs4TabItems(session, "menu",
      selected = if (sp == "comite") "acc_comite" else "acc_actuaire")
    session$sendCustomMessage("filtre_sidebar", list(space = sp))
  })

  observeEvent(input$go_home, { espace("none") })

  # --- Filtrage sidebar par espace -------------------------------------------
  output$badge_espace_holder <- renderUI({
    tags$script(HTML("
      Shiny.addCustomMessageHandler('filtre_sidebar',function(m){
        var sp=m.space;
        var comiteOnly=['acc_comite'];
        // le Comite ne voit PAS la modelisation technique detaillee
        var actuaireOnly=['acc_actuaire','pf_vue','pf_peril','pf_corr','zonier',
          'glm_freq','glm_sev','tweedie','ml','comparaison',
          'coef','importance','pdp','shap','interactions',
          'prime','profils','backtest'];
        document.querySelectorAll('.nav-sidebar .nav-link').forEach(function(l){
          var t=l.getAttribute('data-value'); if(!t)return; var hide=false;
          if(sp==='actuaire' && comiteOnly.indexOf(t)>=0) hide=true;
          if(sp==='comite'   && actuaireOnly.indexOf(t)>=0) hide=true;
          l.parentElement.style.display = hide ? 'none' : 'block';
        });
      });
    "))
  })

  # --- Chargement de la logique des onglets construits (Phase 3) -------------
  # Chaque app/logic/logic_*.R doit definir une fonction du type
  # server_<paquet>(input, output, session) ; on l'appelle si elle existe.
  .logic_dir <- file.path(.app_dir, "logic")
  if (dir.exists(.logic_dir)) {
    # source dans l'environnement GLOBAL pour que les fonctions server_* soient trouvables
    lf <- list.files(.logic_dir, pattern = "\\.R$", full.names = TRUE)
    invisible(lapply(lf, function(f) sys.source(f, envir = globalenv())))
    # appeler toutes les fonctions server_* definies au global
    fns <- ls(envir = globalenv(), pattern = "^server_")
    for (fn in fns) {
      f <- get(fn, envir = globalenv())
      if (is.function(f)) {
        message("Appel logique : ", fn)
        f(input, output, session)
      }
    }
  }

  # --- Rendu de tous les onglets des la connexion --------------------------
  # Les donnees sont deja pre-calculees (RDS) : le cout de calculer tous les
  # graphiques d'un coup est negligeable, et cela evite qu'un plotly reste
  # vide tant que son onglet n'a pas ete visite (suspension par defaut de
  # Shiny sur les elements caches au moment du chargement de la page).
  # NB : names(output) n'expose pas les ids reels (objet "shinyoutput" interne),
  # d'ou la liste explicite (generee depuis les xxxOutput() de app/tabs/*.R).
  OUTPUT_IDS <- c(
    "acc_comite_interp", "acc_controle", "acc_freq_peril", "acc_impact", "acc_prime_donut",
    "badge_espace_holder", "bt_interp", "bt_plot", "cal_interp", "cal_plot", "ce_interp",
    "ce_montant", "ce_zone", "cg_banner", "cg_diag", "cg_interp", "coef_interp", "coef_plot",
    "comp_gini", "comp_interp", "comp_lorenz", "comp_table", "corr_heatmap", "corr_scatter",
    "cr_ecart", "cr_interp", "cr_montant", "cr_nonreg", "cr_scatter", "db_freq",
    "db_gauge_gagnants", "db_gauge_gini", "db_gauge_reg", "db_gauge_sp", "db_kpi1",
    "db_kpi2", "db_kpi3", "db_kpi4", "db_lorenz", "dl_csv", "dl_html", "glmf_coef",
    "glmf_disp", "glmf_freq", "glmf_interp", "glmf_loi", "glmf_obs", "glms_aic",
    "glms_byvar", "glms_dist", "glms_interp", "glms_n", "glms_sev", "gp_donut", "gp_heatmap",
    "gp_interp", "ig_baisse", "ig_gagnants", "ig_hausse", "ig_hist", "ig_interp",
    "ig_perdants", "imp_compare", "imp_interp", "inter_gini", "inter_interp",
    "inter_surface", "isp_ca", "isp_ca_a", "isp_ca_n", "isp_interp", "isp_sp", "isp_sp_a",
    "isp_sp_n", "kpi_ca", "kpi_gagnants", "kpi_gini", "kpi_gonogo", "kpi_perdants",
    "kpi_polices", "kpi_prime", "kpi_sp", "ml_imp_gbm", "ml_imp_rf", "ml_interp",
    "pdp_interp", "pdp_plot", "peril_bubble", "peril_pp", "peril_severite_dist",
    "pf_anciennete", "pf_antecedents", "pf_corr_interp", "pf_formule", "pf_peril_interp",
    "pf_sp_interp", "pf_statut", "pf_surface", "pf_type", "pf_vue_interp", "pf_zone",
    "pr_charge", "pr_comm", "pr_decomp", "pr_dist", "pr_interp", "pr_med", "pr_pp",
    "prof_bars", "prof_interp", "qcrd_table", "rapport_interp", "rapport_preview",
    "shap_beeswarm", "shap_global", "shap_interp", "sp_charge_peril", "sp_contrib",
    "sp_kpi_charge", "sp_kpi_ratio", "sp_kpi_sinistres", "tw_aic", "tw_dist", "tw_interp",
    "tw_interpret", "tw_p", "tw_pgauge", "zon_heatmap", "zon_inter_statut", "zon_inter_type",
    "zon_prime", "zonier_interp"
  )
  for (nm in OUTPUT_IDS) {
    tryCatch(outputOptions(output, nm, suspendWhenHidden = FALSE), error = function(e) NULL)
  }
}

