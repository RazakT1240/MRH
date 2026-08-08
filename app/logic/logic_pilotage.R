# ==============================================================================
# app/logic/logic_pilotage.R  -  Paquet 5+6+7 : logique server
# ==============================================================================

server_pilotage <- function(input, output, session) {

  lbl_peril <- PERIL_LABELS
  col_peril <- PERIL_COULEURS

  # ==========================================================================
  # PRIME PURE
  # ==========================================================================
  output$pr_pp <- renderValueBox(
    VBOX(fmt_eur(mean(PRIME$prime_pure)), "Prime pure moy.", "euro-sign", "terra"))
  output$pr_comm <- renderValueBox(
    VBOX(fmt_eur(mean(PRIME$prime_commerciale)), "Prime commerciale", "tag", "primary"))
  output$pr_med <- renderValueBox(
    VBOX(fmt_eur(median(PRIME$prime_pure)), "Prime pure mediane", "percent", "violet"))
  output$pr_charge <- renderValueBox(
    VBOX(paste0(round(100*CHARGEMENT), " %"), "Chargement", "plus", "info"))

  output$pr_dist <- renderPlotly({
    pp <- PRIME$prime_pure; pp <- pp[pp < quantile(pp, .99)]
    p <- plot_ly(x = pp, type = "histogram", nbinsx = 50,
                 marker = list(color = "rgba(229,138,62,.55)",
                               line = list(color = "rgba(229,138,62,.9)", width = .5)),
                 hovertemplate = "Prime pure: %{x:.0f} EUR<extra></extra>")
    p <- layout(p, xaxis = list(title="Prime pure (EUR)"), yaxis = list(title="Polices"))
    PT(p)
  })

  output$pr_decomp <- renderPlotly({
    part <- sapply(PERILS, function(pp) mean(PRIME$detail[[pp]]))
    df <- data.frame(peril = lbl_peril[PERILS], val = as.numeric(part))
    p <- plot_ly(df, labels = ~peril, values = ~val, type = "pie", hole = .55,
                 marker = list(colors = col_peril, line = list(color="#131C2E", width=2)),
                 textinfo = "label+percent", textfont = list(color="#ECEEF3", size=10),
                 hovertemplate = "%{label}: %{value:.1f} EUR<extra></extra>")
    p <- layout(p, showlegend = FALSE)
    PT(p)
  })

  output$pr_interp <- renderUI({
    INTERP(paste0("La prime pure moyenne s'etablit a <strong>", fmt_eur(mean(PRIME$prime_pure)),
      "</strong>, la prime commerciale a <strong>", fmt_eur(mean(PRIME$prime_commerciale)),
      "</strong> apres un chargement de ", round(100*CHARGEMENT), "%. La prime pure agrege les ",
      "6 garanties : les <em>degats des eaux</em> en constituent la part majeure, conformement a la ",
      "structure de risque MRH."),
      type="terra", icon_fa="euro-sign", title="LECTURE PRIME")
  })

  # ==========================================================================
  # PROFILS TYPE
  # ==========================================================================
  output$prof_bars <- renderPlotly({
    prof <- list(
      "Studio locataire zone dense" = DT_PF[statut=="locataire" & type_log=="appartement" &
        surface < 40 & as.integer(as.character(zone)) >= 6],
      "Maison prop. zone climatique" = DT_PF[statut=="proprietaire" & type_log=="maison" &
        surface > 100 & as.integer(as.character(zone)) >= 6],
      "Appart. familial zone moyenne" = DT_PF[type_log=="appartement" & surface >= 60 & surface <= 90 &
        as.integer(as.character(zone)) %in% 3:5],
      "Residence secondaire" = DT_PF[residence=="secondaire"]
    )
    df <- data.frame(
      profil = names(prof),
      prime = sapply(prof, function(d) if (nrow(d) > 0) mean(d$prime_comm_glm) else NA))
    df <- df[!is.na(df$prime), ]
    p <- plot_ly(df, x = ~profil, y = ~prime, type = "bar",
                 marker = list(color = c("#FB7185","#FBBF24","#2DD4BF","#A78BFA")[seq_len(nrow(df))]),
                 hovertemplate = "%{x}: %{y:.0f} EUR<extra></extra>")
    p <- layout(p, xaxis = list(title=""), yaxis = list(title="Prime commerciale (EUR)"))
    PT(p)
  })

  output$prof_interp <- renderUI({
    INTERP(paste0("Ces profils types illustrent la segmentation : un <em>studio de locataire en zone ",
      "dense</em> (risque vol eleve) et une <em>maison de proprietaire en zone climatique</em> ne ",
      "paient pas la meme prime, car leurs profils de risque different par garantie. C'est la valeur ",
      "d'une tarification fine multi-peril face a un tarif forfaitaire."),
      type="teal", icon_fa="users", title="LECTURE PROFILS")
  })

  # ==========================================================================
  # IMPACT : ANCIEN VS NOUVEAU
  # ==========================================================================
  output$ig_gagnants <- renderValueBox(
    VBOX(paste0(IMPACT$pct_gagnants," %"), "Gagnants", "arrow-down", "vert"))
  output$ig_perdants <- renderValueBox(
    VBOX(paste0(IMPACT$pct_perdants," %"), "Perdants", "arrow-up", "corail"))
  output$ig_hausse <- renderValueBox(
    VBOX(paste0(IMPACT$pct_hausse_forte," %"), "Hausses >15%", "angles-up", "terra"))
  output$ig_baisse <- renderValueBox(
    VBOX(paste0(IMPACT$pct_baisse_forte," %"), "Baisses >15%", "angles-down", "info"))

  output$ig_hist <- renderPlotly({
    vr <- IMPACT$var_rel * 100; vr <- vr[is.finite(vr)]; vr <- pmax(pmin(vr, 80), -80)
    br <- seq(-80, 80, by = 4)
    h <- hist(vr, breaks = br, plot = FALSE)
    cols <- ifelse(h$mids < 0, "#22C55E", "#FB7185")
    p <- plot_ly(x = h$mids, y = h$counts, type = "bar",
                 marker = list(color = cols),
                 hovertemplate = "Variation ~%{x:.0f}%%<br>Polices: %{y}<extra></extra>")
    p <- layout(p, xaxis = list(title="Variation de prime (%)  |  vert = gagnants, corail = perdants"),
                yaxis = list(title="Polices"),
                shapes = list(list(type="line", x0=0, x1=0, y0=0, y1=1, yref="paper",
                  line=list(color="#ECEEF3", width=1.5, dash="dash"))))
    PT(p)
  })

  output$ig_interp <- renderUI({
    INTERP(paste0("Le nouveau tarif produit <strong>", IMPACT$pct_gagnants, "% de gagnants</strong> ",
      "(baisse de prime) et <strong>", IMPACT$pct_perdants, "% de perdants</strong>. Les mouvements ",
      "fortement a la hausse (>15%) concernent ", IMPACT$pct_hausse_forte, "% du portefeuille : ce ",
      "sont les risques que l'ancien tarif sous-tarifait. La coexistence gagnants/perdants signe une ",
      "<em>re-segmentation</em>, pas une hausse generale."),
      type="terra", icon_fa="scale-balanced", title="LECTURE IMPACT")
  })

  # ==========================================================================
  # IMPACT : GAGNANTS/PERDANTS
  # ==========================================================================
  output$gp_donut <- renderPlotly({
    df <- data.frame(cat = c("Gagnants","Perdants"),
                     val = c(IMPACT$pct_gagnants, IMPACT$pct_perdants))
    p <- plot_ly(df, labels = ~cat, values = ~val, type = "pie", hole = .6,
                 marker = list(colors = c("#22C55E","#FB7185"), line = list(color="#131C2E", width=2)),
                 textinfo = "label+percent", textfont = list(color="#ECEEF3", size=12))
    p <- layout(p, showlegend = FALSE)
    PT(p)
  })

  output$gp_heatmap <- renderPlotly({
    tr <- as.data.frame(IMPACT$transferts)
    p <- plot_ly(tr, x = ~zone_macro, y = ~formule, z = ~var_moy_pct, type = "heatmap",
                 colorscale = list(c(0,"#22C55E"), c(.5,"#1A2740"), c(1,"#FB7185")),
                 hovertemplate = "%{y} / %{x}: %{z:.1f}%%<extra></extra>")
    p <- layout(p, xaxis = list(title="Macro-zone"), yaxis = list(title="Formule"))
    PT(p)
  })

  output$gp_interp <- renderUI({
    INTERP(paste0("La matrice de transfert montre <em>qui</em> gagne et <em>qui</em> perd : les ",
      "cellules corail sont les segments dont la prime augmente (risques sous-tarifes par l'ancien ",
      "modele), les vertes celles qui baissent. Ce ciblage par segment est exactement ce qu'un comite ",
      "tarifaire examine avant d'arbitrer une refonte."),
      type="vert", icon_fa="scale-balanced", title="LECTURE TRANSFERTS")
  })

  # ==========================================================================
  # IMPACT : DERIVE & S/P
  # ==========================================================================
  output$isp_ca_a <- renderValueBox(
    VBOX(fmt_eur(IMPACT$ca_ancien), "CA ancien", "euro-sign", "info"))
  output$isp_ca_n <- renderValueBox(
    VBOX(fmt_eur(IMPACT$ca_nouveau), "CA nouveau", "euro-sign", "terra"))
  output$isp_sp_a <- renderValueBox(
    VBOX(paste0(round(100*IMPACT$sp_ancien)," %"), "S/P ancien", "percent", "corail"))
  output$isp_sp_n <- renderValueBox(
    VBOX(paste0(round(100*IMPACT$sp_nouveau)," %"), "S/P nouveau", "percent", "vert"))

  output$isp_ca <- renderPlotly({
    df <- data.frame(t = c("Ancien","Nouveau"), ca = c(IMPACT$ca_ancien, IMPACT$ca_nouveau))
    p <- plot_ly(df, x = ~t, y = ~ca, type = "bar",
                 marker = list(color = c("#38BDF8","#E58A3E")),
                 hovertemplate = "%{x}: %{y:,.0f} EUR<extra></extra>")
    p <- layout(p, xaxis = list(title=""), yaxis = list(title="Chiffre d'affaires (EUR)"))
    PT(p)
  })

  output$isp_sp <- renderPlotly({
    df <- data.frame(t = c("Ancien","Nouveau"), sp = c(100*IMPACT$sp_ancien, 100*IMPACT$sp_nouveau))
    p <- plot_ly(df, x = ~t, y = ~sp, type = "bar",
                 marker = list(color = c("#FB7185","#22C55E")),
                 hovertemplate = "%{x}: %{y:.0f}%%<extra></extra>")
    p <- layout(p, xaxis = list(title=""), yaxis = list(title="S/P (%)"),
                shapes = list(list(type="line", x0=-.5, x1=1.5, y0=100, y1=100,
                  line=list(color="#FBBF24", width=1.5, dash="dash"))))
    PT(p)
  })

  output$isp_interp <- renderUI({
    INTERP(paste0("Le passage au nouveau tarif fait evoluer le chiffre d'affaires de <strong>",
      sprintf("%+.1f%%", IMPACT$delta_ca_pct), "</strong> et ramene le S/P de <strong>",
      round(100*IMPACT$sp_ancien), "%</strong> a <strong>", round(100*IMPACT$sp_nouveau),
      "%</strong>. Un S/P sous la barre des 100% (ligne ambre) indique que les primes couvrent la ",
      "sinistralite : l'equilibre technique est retabli."),
      type="corail", icon_fa="chart-line", title="LECTURE EQUILIBRE")
  })

  # ==========================================================================
  # CONTROLE : RECONCILIATION
  # ==========================================================================
  output$cr_nonreg <- renderValueBox(
    VBOX(paste0(CONTROLE$taux_non_regression," %"), "Non-regression", "code-compare", "vert"))
  output$cr_ecart <- renderValueBox(
    VBOX(fmt_n(CONTROLE$n_polices_ecart), "Polices en ecart", "triangle-exclamation", "corail"))
  output$cr_montant <- renderValueBox(
    VBOX(fmt_eur(CONTROLE$montant_materiel), "Montant materiel", "coins", "terra"))

  output$cr_scatter <- renderPlotly({
    idx <- sample(nrow(DT_PF), min(5000, nrow(DT_PF)))
    d <- DT_PF[idx]
    ecart <- abs(d$prime_production - d$prime_recette) > 0.01
    p <- plot_ly(x = d$prime_recette, y = d$prime_production, type = "scatter", mode = "markers",
                 marker = list(color = ifelse(ecart, "#E11D48", "rgba(45,212,191,.3)"),
                               size = ifelse(ecart, 6, 4)),
                 text = ifelse(ecart, "En ecart", "Conforme"),
                 hovertemplate = "Recette: %{x:.0f}<br>Prod: %{y:.0f}<br>%{text}<extra></extra>")
    p <- layout(p, xaxis = list(title="Prime recette (EUR)"), yaxis = list(title="Prime production (EUR)"),
                shapes = list(list(type="line", x0=0, x1=max(d$prime_recette),
                  y0=0, y1=max(d$prime_recette), line=list(color="#ECEEF3", width=1, dash="dash"))))
    PT(p)
  })

  output$cr_interp <- renderUI({
    INTERP(paste0("Le taux de non-regression atteint <strong>", CONTROLE$taux_non_regression,
      "%</strong> : c'est la part des polices dont la prime est identique en recette et en production. ",
      "Les <strong>", fmt_n(CONTROLE$n_polices_ecart), " polices en ecart</strong> (points rouges hors ",
      "diagonale) representent un montant materiel de <strong>", fmt_eur(CONTROLE$montant_materiel),
      "</strong>. Tout point hors de la diagonale signale une divergence a investiguer."),
      type="teal", icon_fa="code-compare", title="LECTURE RECONCILIATION")
  })

  # ==========================================================================
  # CONTROLE : ECARTS & LOCALISATION
  # ==========================================================================
  output$ce_zone <- renderPlotly({
    lz <- as.data.frame(CONTROLE$localisation_zone)
    p <- plot_ly(lz, x = ~factor(zone), y = ~pct_en_ecart, type = "bar",
                 marker = list(color = ifelse(lz$pct_en_ecart > 0, "#E11D48", "#22C55E")),
                 hovertemplate = "Zone %{x}: %{y:.0f}%%<extra></extra>")
    p <- layout(p, xaxis = list(title="Zone"), yaxis = list(title="% polices en ecart"))
    PT(p)
  })

  output$ce_montant <- renderPlotly({
    lz <- as.data.frame(CONTROLE$localisation_zone)
    lz <- lz[lz$montant_total != 0, ]
    p <- plot_ly(lz, x = ~factor(zone), y = ~montant_total, type = "bar",
                 marker = list(color = "#FBBF24"),
                 hovertemplate = "Zone %{x}: %{y:,.0f} EUR<extra></extra>")
    p <- layout(p, xaxis = list(title="Zone"), yaxis = list(title="Montant de l'ecart (EUR)"))
    PT(p)
  })

  output$ce_interp <- renderUI({
    INTERP(paste0("L'ecart est <strong>parfaitement localise sur les zones 7 et 8</strong> (100% des ",
      "polices concernees), et nul ailleurs. Cette signature nette pointe une cause unique et ",
      "circonscrite, pas un probleme diffus : ", CONTROLE$diagnostic, " La localisation precise permet ",
      "de cibler la correction sans re-tester tout le portefeuille."),
      type="corail", icon_fa="magnifying-glass-location", title="LECTURE LOCALISATION")
  })

  # ==========================================================================
  # CONTROLE : GO / NO-GO
  # ==========================================================================
  output$cg_banner <- renderUI({
    go <- grepl("^GO", CONTROLE$go_nogo)
    coul <- if (go) "#22C55E" else "#E11D48"
    txt  <- if (go) "GO - MISE EN PRODUCTION AUTORISEE" else "NO-GO - CORRECTION REQUISE"
    ic   <- if (go) "circle-check" else "circle-xmark"
    div(style = paste0("background:linear-gradient(135deg,", coul, "22,", coul,
          "08);border:2px solid ", coul, ";border-radius:16px;padding:32px;text-align:center;margin-bottom:8px;"),
      tags$i(class = paste0("fas fa-", ic), style = paste0("font-size:3rem;color:", coul, ";margin-bottom:12px;")),
      div(style = paste0("font-family:'Bebas Neue';font-size:2.2rem;letter-spacing:3px;color:", coul, ";"), txt))
  })

  output$cg_diag <- renderUI({
    div(style="padding:16px;",
      div(style="display:grid;grid-template-columns:180px 1fr;gap:12px;font-size:.9rem;",
        div(style="color:#94A0B8;", "Taux non-regression"),
        div(style="color:#ECEEF3;font-weight:600;", paste0(CONTROLE$taux_non_regression, "%")),
        div(style="color:#94A0B8;", "Polices en ecart"),
        div(style="color:#ECEEF3;font-weight:600;", fmt_n(CONTROLE$n_polices_ecart)),
        div(style="color:#94A0B8;", "Montant materiel"),
        div(style="color:#ECEEF3;font-weight:600;", fmt_eur(CONTROLE$montant_materiel)),
        div(style="color:#94A0B8;", "Diagnostic"),
        div(style="color:#FBBF24;", CONTROLE$diagnostic)))
  })

  output$cg_interp <- renderUI({
    go <- grepl("^GO", CONTROLE$go_nogo)
    txt <- paste0("Le statut <strong>", if (go) "GO" else "NO-GO", "</strong> resulte d'une regle de ",
      "controle objective : le taux de non-regression (", CONTROLE$taux_non_regression, "%) est ",
      if (go) "conforme au seuil requis." else "sous le seuil de 99,9% requis pour un deploiement sur.",
      " La production ne doit pas etre lancee tant que l'ecart identifie n'est pas corrige et re-teste. ",
      "Ce garde-fou de non-regression est un standard en industrialisation tarifaire.")
    INTERP(txt,
      type = if (go) "vert" else "corail",
      icon_fa = if (go) "circle-check" else "triangle-exclamation",
      title = "DECISION")
  })

  # ==========================================================================
  # CALIBRATION
  # ==========================================================================
  output$cal_plot <- renderPlotly({
    y <- MODELES$y_test
    cols3 <- c(GLM="#2DD4BF", RandomForest="#E58A3E", GBM="#A78BFA")
    p <- plot_ly()
    for (nm in names(MODELES$pred)) {
      cal <- calibration_deciles(y, MODELES$pred[[nm]])
      p <- add_trace(p, x = cal$decile, y = cal$Ratio, type="scatter", mode="lines+markers",
                     name = nm, line = list(color = cols3[[nm]], width = 2))
    }
    p <- layout(p, xaxis = list(title="Decile de risque predit"),
                yaxis = list(title="Ratio observe / predit"),
                shapes = list(list(type="line", x0=1, x1=10, y0=1, y1=1,
                  line=list(color="#FBBF24", width=1.5, dash="dash"))))
    PT(p)
  })

  output$cal_interp <- renderUI({
    d <- MODELES$comparaison; best <- d$Modele[which.min(d$CalibErr)]
    INTERP(paste0("Un modele est bien calibre quand le ratio observe/predit reste proche de <strong>1</strong> ",
      "(ligne ambre) sur tous les deciles. Ici, <strong>", best, "</strong> affiche la meilleure ",
      "calibration (CalibErr minimal). En tarification, la calibration prime sur la seule ",
      "discrimination : un tarif doit predire le <em>bon niveau</em> de prime, pas seulement classer ",
      "les risques dans le bon ordre."),
      type="teal", icon_fa="bullseye", title="LECTURE CALIBRATION")
  })

  # ==========================================================================
  # BACKTESTING
  # ==========================================================================
  output$bt_plot <- renderPlotly({
    v <- input$bt_var %||% "zone"
    d <- DT_PF[, .(obs = sum(cout_total)/sum(exposure),
                   pred = mean(prime_pure_glm)), by = c(v)]
    setnames(d, v, "cat")
    d <- d[order(cat)]
    p <- plot_ly()
    p <- add_trace(p, x = factor(d$cat), y = d$obs, type="bar", name="Observe",
                   marker = list(color = "#2DD4BF"))
    p <- add_trace(p, x = factor(d$cat), y = d$pred, type="scatter", mode="lines+markers",
                   name="Predit (GLM)", line = list(color="#E58A3E", width=3))
    p <- layout(p, xaxis = list(title=v), yaxis = list(title="Prime pure (EUR)"))
    PT(p)
  })

  output$bt_interp <- renderUI({
    v <- input$bt_var %||% "zone"
    INTERP(paste0("Le backtesting confronte la sinistralite <em>observee</em> a la prime <em>predite</em> ",
      "par le GLM sur chaque modalite de <strong>", v, "</strong>. Un bon modele fait coller la courbe ",
      "orange (predit) aux barres teal (observe) : les ecarts systematiques revelent une variable mal ",
      "captee ou une modalite a re-tarifer."),
      type="secondary", icon_fa="clock-rotate-left", title="LECTURE BACKTESTING")
  })

  # ==========================================================================
  # QCRD
  # ==========================================================================
  output$qcrd_table <- renderUI({
    rows <- list(
      c("Le portefeuille MRH presente-t-il une surdispersion ?",
        "Dispersion ~1 sauf pour le CatNat (theta faible).",
        "CatNat modelise en Binomiale Negative, autres en Poisson.",
        "Loi adaptee peril par peril."),
      c("Le ML surpasse-t-il le GLM ?",
        "Sur le cout total agrege : coude-a-coude. Sur la frequence d'un peril : le ML capte les interactions.",
        "GLM et GBM proches en Gini ; le GBM detecte zone x statut.",
        "GLM retenu en production, GBM en benchmark."),
      c("Quel est l'impact du nouveau tarif ?",
        paste0(IMPACT$pct_gagnants, "% de gagnants, ", IMPACT$pct_perdants, "% de perdants."),
        paste0("S/P ramene a ", round(100*IMPACT$sp_nouveau), "%, CA ", sprintf("%+.1f%%", IMPACT$delta_ca_pct), "."),
        "Re-segmentation validee, equilibre technique retabli."),
      c("La mise en production est-elle sure ?",
        paste0("Ecart recette/prod localise sur zones 7-8 (", CONTROLE$taux_non_regression, "% non-regression)."),
        CONTROLE$diagnostic,
        paste0("Statut ", gsub(" .*", "", CONTROLE$go_nogo), " : correction requise avant deploiement."))
    )
    tagList(lapply(rows, function(r) {
      div(style="background:var(--carte);border:1px solid var(--border);border-left:4px solid #E58A3E;border-radius:12px;padding:16px 20px;margin-bottom:12px;",
        div(style="display:grid;grid-template-columns:90px 1fr;gap:10px;font-size:.86rem;",
          div(style="color:#E58A3E;font-weight:700;", "QUESTION"), div(style="color:#ECEEF3;", r[1]),
          div(style="color:#2DD4BF;font-weight:700;", "CONSTAT"), div(style="color:#94A0B8;", r[2]),
          div(style="color:#A78BFA;font-weight:700;", "RESULTAT"), div(style="color:#94A0B8;", r[3]),
          div(style="color:#22C55E;font-weight:700;", "DECISION"), div(style="color:#ECEEF3;font-weight:600;", r[4])))
    }))
  })

  # ==========================================================================
  # RAPPORT (exports)
  # ==========================================================================
  output$rapport_preview <- renderUI({
    div(style="padding:14px;font-size:.85rem;color:#94A0B8;line-height:1.8;",
      tags$ul(style="padding-left:18px;",
        tags$li(paste0("Portefeuille : ", fmt_n(nrow(DT_PF)), " polices, 6 garanties")),
        tags$li(paste0("Prime pure moyenne : ", fmt_eur(mean(PRIME$prime_pure)))),
        tags$li(paste0("Meilleur modele : ", MODELES$comparaison$Modele[which.max(MODELES$comparaison$Gini)],
          " (Gini ", sprintf("%.3f", max(MODELES$comparaison$Gini)), ")")),
        tags$li(paste0("Impact : ", IMPACT$pct_gagnants, "% gagnants / ", IMPACT$pct_perdants, "% perdants")),
        tags$li(paste0("Controle : statut ", gsub(" .*", "", CONTROLE$go_nogo)))))
  })

  output$dl_csv <- downloadHandler(
    filename = function() paste0("portefeuille_tarife_", Sys.Date(), ".csv"),
    content = function(file) {
      cols <- c("id_police","statut","type_log","surface","zone","formule",
                "prime_ancien","prime_pure_glm","prime_comm_glm","cout_total")
      fwrite(DT_PF[, ..cols], file)
    })

  output$dl_html <- downloadHandler(
    filename = function() paste0("rapport_mrh_", Sys.Date(), ".html"),
    content = function(file) {
      html <- paste0(
        "<html><head><meta charset='utf-8'><title>Rapport MRH</title>",
        "<style>body{font-family:Arial,sans-serif;background:#0E1522;color:#ECEEF3;padding:40px;max-width:900px;margin:auto;}",
        "h1{color:#E58A3E;border-bottom:2px solid #E58A3E;padding-bottom:8px;}h2{color:#2DD4BF;margin-top:28px;}",
        "table{width:100%;border-collapse:collapse;margin:12px 0;}td,th{border:1px solid #1A2740;padding:8px;text-align:left;}",
        "th{background:#1A2740;color:#E58A3E;}.kpi{color:#22C55E;font-weight:bold;}</style></head><body>",
        "<h1>Tarification MRH Occupant - Rapport de synthese</h1>",
        "<p>Genere le ", format(Sys.Date(), "%d/%m/%Y"), " - TIDJANI Razak</p>",
        "<h2>1. Portefeuille</h2><p>", fmt_n(nrow(DT_PF)),
        " polices simulees, 6 garanties (degats des eaux, incendie, vol, bris de glace, climatique, CatNat). ",
        "Prime pure moyenne : <span class='kpi'>", fmt_eur(mean(PRIME$prime_pure)), "</span>.</p>",
        "<h2>2. Modelisation</h2><table><tr><th>Modele</th><th>RMSE</th><th>MAE</th><th>Gini</th><th>CalibErr</th></tr>",
        paste(apply(MODELES$comparaison, 1, function(r)
          paste0("<tr><td>", r["Modele"], "</td><td>", r["RMSE"], "</td><td>", r["MAE"],
                 "</td><td>", r["Gini"], "</td><td>", r["CalibErr"], "</td></tr>")), collapse=""),
        "</table>",
        "<h2>3. Impact tarifaire</h2><p>Gagnants : <span class='kpi'>", IMPACT$pct_gagnants,
        "%</span> - Perdants : ", IMPACT$pct_perdants, "% - Variation CA : ", sprintf("%+.1f%%", IMPACT$delta_ca_pct),
        " - S/P : ", round(100*IMPACT$sp_ancien), "% -> ", round(100*IMPACT$sp_nouveau), "%.</p>",
        "<h2>4. Controle recette / production</h2><p>Taux de non-regression : ", CONTROLE$taux_non_regression,
        "%. Statut : <span class='kpi'>", gsub(" .*", "", CONTROLE$go_nogo), "</span>. ", CONTROLE$diagnostic, "</p>",
        "<h2>5. Conclusion</h2><p>GLM retenu en production pour son interpretabilite et sa calibration ; ",
        "GBM conserve comme benchmark et detecteur d'interactions. Deploiement conditionne a la correction ",
        "de l'ecart recette/production identifie.</p>",
        "</body></html>")
      writeLines(html, file)
    })

  output$rapport_interp <- renderUI({
    INTERP(paste0("Le rapport HTML autonome et le CSV du portefeuille tarife constituent les livrables ",
      "documentaires du projet, conformes a l'exigence de <em>documentation des travaux</em>. Ils ",
      "resument portefeuille, modeles retenus, impact tarifaire et decision de mise en production."),
      type="corail", icon_fa="file-pdf", title="LIVRABLES")
  })
}
