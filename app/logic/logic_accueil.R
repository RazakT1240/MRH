# ==============================================================================
# app/logic/logic_accueil.R  -  Paquet 1 : logique server (Accueils + Dashboard)
# ==============================================================================

server_accueil <- function(input, output, session) {

  freq_globale <- mean(DT_PF$sinistre)
  prime_moy    <- mean(PRIME$prime_commerciale)
  sp_nouveau   <- IMPACT$sp_nouveau
  comp         <- MODELES$comparaison
  gini_best    <- max(comp$Gini, na.rm = TRUE)
  mod_best     <- comp$Modele[which.max(comp$Gini)]

  freq_peril <- sapply(PERILS, function(p)
    sum(DT_PF[[paste0("nb_", p)]]) / sum(DT_PF$exposure))
  part_peril <- sapply(PERILS, function(p) mean(PRIME$detail[[p]]))
  part_peril <- part_peril / sum(part_peril)

  lbl_peril <- PERIL_LABELS
  col_peril <- PERIL_COULEURS

  # ==========================================================================
  # ACCUEIL ACTUAIRE
  # ==========================================================================
  output$kpi_polices <- renderValueBox(
    VBOX(fmt_n(nrow(DT_PF)), "Polices", "house", "teal"))
  output$kpi_prime <- renderValueBox(
    VBOX(paste0(round(prime_moy), " \u20AC"), "Prime moyenne", "euro-sign", "terra"))
  output$kpi_sp <- renderValueBox(
    VBOX(paste0(round(100*sp_nouveau), " %"), "S/P nouveau", "fire", "corail"))
  output$kpi_gini <- renderValueBox(
    VBOX(sprintf("%.3f", gini_best), paste0("Gini (", mod_best, ")"), "trophy", "vert"))

  output$acc_freq_peril <- renderPlotly({
    df <- data.frame(peril = lbl_peril[PERILS], freq = as.numeric(freq_peril),
                     col = col_peril[PERILS])
    df <- df[order(df$freq), ]
    p <- plot_ly(df, x = ~freq, y = ~factor(peril, levels = peril), type = "bar",
                 orientation = "h",
                 marker = list(color = ~col,
                               line = list(color = "rgba(255,255,255,.1)", width = 1)),
                 hovertemplate = "%{y}: %{x:.3f}<extra></extra>")
    p <- layout(p, xaxis = list(title = "Frequence annuelle"), yaxis = list(title = ""))
    PT(p)
  })

  output$acc_prime_donut <- renderPlotly({
    df <- data.frame(peril = lbl_peril[PERILS], part = as.numeric(part_peril))
    p <- plot_ly(df, labels = ~peril, values = ~part, type = "pie", hole = .58,
                 marker = list(colors = col_peril, line = list(color = "#131C2E", width = 2)),
                 textinfo = "label+percent",
                 textfont = list(color = "#ECEEF3", size = 10),
                 hovertemplate = "%{label}: %{percent}<extra></extra>")
    p <- layout(p, showlegend = FALSE)
    PT(p)
  })

  # ==========================================================================
  # ACCUEIL COMITE
  # ==========================================================================
  output$kpi_gagnants <- renderValueBox(
    VBOX(paste0(IMPACT$pct_gagnants, " %"), "Gagnants (baisse)", "arrow-down", "vert"))
  output$kpi_perdants <- renderValueBox(
    VBOX(paste0(IMPACT$pct_perdants, " %"), "Perdants (hausse)", "arrow-up", "corail"))
  output$kpi_ca <- renderValueBox(
    VBOX(sprintf("%+.1f %%", IMPACT$delta_ca_pct), "Variation CA", "chart-line", "terra"))
  output$kpi_gonogo <- renderValueBox({
    go <- grepl("^GO", CONTROLE$go_nogo)
    VBOX(if (go) "GO" else "NO-GO", "Mise en production",
         if (go) "check" else "triangle-exclamation", if (go) "vert" else "corail")
  })

  output$acc_impact <- renderPlotly({
    vr <- IMPACT$var_rel * 100
    vr <- vr[is.finite(vr)]
    vr <- pmax(pmin(vr, 60), -60)
    p <- plot_ly(x = vr, type = "histogram", nbinsx = 50,
                 marker = list(color = "rgba(229,138,62,.55)",
                               line = list(color = "rgba(229,138,62,.9)", width = .5)),
                 hovertemplate = "Variation: %{x:.0f}%%<br>Polices: %{y}<extra></extra>")
    p <- layout(p, xaxis = list(title = "Variation de prime ancien -> nouveau (%)"),
                yaxis = list(title = "Polices"),
                shapes = list(list(type = "line", x0 = 0, x1 = 0, y0 = 0, y1 = 1,
                  yref = "paper", line = list(color = "#ECEEF3", width = 1.5, dash = "dash"))))
    PT(p)
  })

  output$acc_controle <- renderPlotly({
    lz <- as.data.frame(CONTROLE$localisation_zone)
    p <- plot_ly(lz, x = ~factor(zone), y = ~pct_en_ecart, type = "bar",
                 marker = list(color = ifelse(lz$pct_en_ecart > 0, "#E11D48", "#22C55E")),
                 hovertemplate = "Zone %{x}: %{y:.0f}%% en ecart<extra></extra>")
    p <- layout(p, xaxis = list(title = "Zone"), yaxis = list(title = "% polices en ecart"))
    PT(p)
  })

  output$acc_comite_interp <- renderUI({
    go <- grepl("^GO", CONTROLE$go_nogo)
    INTERP(paste0(
      "Le passage au nouveau tarif genere <strong>", IMPACT$pct_gagnants,
      "% de gagnants</strong> et <strong>", IMPACT$pct_perdants, "% de perdants</strong>, ",
      "pour une variation de chiffre d'affaires de <em>", sprintf("%+.1f%%", IMPACT$delta_ca_pct),
      "</em> et un S/P ramene de ", round(100*IMPACT$sp_ancien), "% a ",
      round(100*IMPACT$sp_nouveau), "%. Cote deploiement, le controle recette/production conclut a un statut <strong>",
      if (go) "GO" else "NO-GO", "</strong> : ", CONTROLE$diagnostic),
      type = if (go) "vert" else "corail",
      icon_fa = if (go) "check" else "triangle-exclamation",
      title = "DECISION COMITE")
  })

  # ==========================================================================
  # TABLEAU DE BORD
  # ==========================================================================
  output$db_kpi1 <- renderValueBox(
    VBOX(fmt_n(nrow(DT_PF)), "Polices", "house", "teal"))
  output$db_kpi2 <- renderValueBox(
    VBOX(paste0(round(100*freq_globale), " %"), "Taux sinistres", "fire", "terra"))
  output$db_kpi3 <- renderValueBox(
    VBOX(paste0(round(prime_moy), " \u20AC"), "Prime moyenne", "euro-sign", "violet"))
  output$db_kpi4 <- renderValueBox(
    VBOX(fmt_eur(sum(DT_PF$cout_total)), "Charge sinistres", "coins", "corail"))

  output$db_gauge_sp <- renderPlotly(
    make_gauge(round(100*sp_nouveau,1), 40, 120, "S/P (%)", "%", thresholds = c(85, 75)))
  output$db_gauge_gini <- renderPlotly(
    make_gauge(round(gini_best,3), 0, 0.5, "Gini", "", thresholds = c(0.10, 0.20)))
  output$db_gauge_reg <- renderPlotly(
    make_gauge(round(CONTROLE$taux_non_regression,1), 0, 100, "Non-reg. (%)", "%", thresholds = c(90, 99)))
  output$db_gauge_gagnants <- renderPlotly(
    make_gauge(IMPACT$pct_gagnants, 0, 100, "Gagnants (%)", "%", thresholds = c(30, 50)))

  output$db_freq <- renderPlotly({
    df <- data.frame(peril = lbl_peril[PERILS], freq = as.numeric(freq_peril),
                     col = col_peril[PERILS])
    df <- df[order(-df$freq), ]
    p <- plot_ly(df, x = ~factor(peril, levels = peril), y = ~freq, type = "bar",
                 marker = list(color = ~col),
                 hovertemplate = "%{x}: %{y:.3f}<extra></extra>")
    p <- layout(p, xaxis = list(title = ""), yaxis = list(title = "Frequence"))
    PT(p)
  })

  output$db_lorenz <- renderPlotly({
    y <- MODELES$y_test
    p <- plot_ly()
    cols3 <- c(GLM = "#2DD4BF", RandomForest = "#E58A3E", GBM = "#A78BFA")
    for (nm in names(MODELES$pred)) {
      lz <- lorenz_points(y, MODELES$pred[[nm]])
      p <- add_trace(p, x = lz$x, y = lz$y, type = "scatter", mode = "lines",
                     name = nm, line = list(color = cols3[[nm]], width = 2))
    }
    p <- add_trace(p, x = c(0,1), y = c(0,1), type = "scatter", mode = "lines",
                   name = "Aleatoire", line = list(color = "rgba(255,255,255,.3)", dash = "dash"))
    p <- layout(p, xaxis = list(title = "Part cumulee des polices"),
                yaxis = list(title = "Part cumulee des sinistres"))
    PT(p)
  })
}
