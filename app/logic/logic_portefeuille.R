# ==============================================================================
# app/logic/logic_portefeuille.R  -  Paquet 2 : logique server
# ==============================================================================

server_portefeuille <- function(input, output, session) {

  lbl_peril <- PERIL_LABELS
  col_peril <- PERIL_COULEURS

  freq_peril <- sapply(PERILS, function(p) sum(DT_PF[[paste0("nb_",p)]]) / sum(DT_PF$exposure))
  sev_peril  <- sapply(PERILS, function(p) {
    k <- sum(DT_PF[[paste0("nb_",p)]]); if (k>0) sum(DT_PF[[paste0("cout_",p)]])/k else 0 })
  pp_peril   <- sapply(PERILS, function(p) mean(PRIME$detail[[p]]))
  charge_peril <- sapply(PERILS, function(p) sum(DT_PF[[paste0("cout_",p)]]))

  bar_cat <- function(tab, couleur) {
    df <- as.data.frame(tab); names(df) <- c("cat","n")
    p <- plot_ly(df, x = ~cat, y = ~n, type = "bar",
                 marker = list(color = couleur),
                 hovertemplate = "%{x}: %{y}<extra></extra>")
    p <- layout(p, xaxis = list(title=""), yaxis = list(title="Polices"))
    PT(p)
  }

  # ==========================================================================
  # VUE PORTEFEUILLE
  # ==========================================================================
  output$pf_statut      <- renderPlotly(bar_cat(table(DT_PF$statut), "#2DD4BF"))
  output$pf_type        <- renderPlotly(bar_cat(table(DT_PF$type_log), "#E58A3E"))
  output$pf_formule     <- renderPlotly(bar_cat(table(DT_PF$formule), "#A78BFA"))
  output$pf_antecedents <- renderPlotly(bar_cat(table(DT_PF$antecedents), "#FBBF24"))
  output$pf_zone        <- renderPlotly(bar_cat(table(DT_PF$zone), "#FB7185"))

  output$pf_surface <- renderPlotly({
    p <- plot_ly(x = DT_PF$surface, type = "histogram", nbinsx = 40,
                 marker = list(color = "rgba(45,212,191,.55)",
                               line = list(color = "rgba(45,212,191,.9)", width = .5)))
    p <- layout(p, xaxis = list(title="Surface (m2)"), yaxis = list(title="Polices"))
    PT(p)
  })

  output$pf_anciennete <- renderPlotly({
    p <- plot_ly(x = DT_PF$anciennete, type = "histogram", nbinsx = 40,
                 marker = list(color = "rgba(229,138,62,.55)",
                               line = list(color = "rgba(229,138,62,.9)", width = .5)))
    p <- layout(p, xaxis = list(title="Anciennete (annees)"), yaxis = list(title="Polices"))
    PT(p)
  })

  output$pf_vue_interp <- renderUI(
    INTERP(paste0("Le portefeuille est majoritairement compose de <strong>",
      round(100*mean(DT_PF$statut=="proprietaire")), "% de proprietaires occupants</strong> ",
      "et <strong>", round(100*mean(DT_PF$statut=="locataire")), "% de locataires</strong>. ",
      "La surface suit une distribution asymetrique typique de l'habitat, et les antecedents ",
      "sinistres restent concentres sur la modalite 0 (majorite de bons risques). Ces variables ",
      "constituent la base de segmentation du GLM."),
      type = "teal", icon_fa = "chart-bar", title = "LECTURE PORTEFEUILLE"))

  # ==========================================================================
  # ANALYSE PAR PERIL
  # ==========================================================================
  output$peril_bubble <- renderPlotly({
    df <- data.frame(peril = lbl_peril[PERILS], freq = as.numeric(freq_peril),
                     sev = as.numeric(sev_peril), pp = as.numeric(pp_peril),
                     col = col_peril[PERILS])
    p <- plot_ly(df, x = ~freq, y = ~sev, type = "scatter", mode = "markers+text",
                 text = ~peril, textposition = "top center",
                 textfont = list(color = "#ECEEF3", size = 10),
                 marker = list(size = ~sqrt(pp)*7, color = ~col, opacity = .8,
                               line = list(color = "#fff", width = 1)),
                 hovertemplate = "%{text}<br>Freq: %{x:.3f}<br>Sev: %{y:.0f} EUR<extra></extra>")
    p <- layout(p, xaxis = list(title="Frequence (log)", type="log"),
                yaxis = list(title="Severite moyenne (EUR, log)", type="log"))
    PT(p)
  })

  output$peril_pp <- renderPlotly({
    df <- data.frame(peril = lbl_peril[PERILS], pp = as.numeric(pp_peril), col = col_peril[PERILS])
    df <- df[order(df$pp), ]
    p <- plot_ly(df, x = ~pp, y = ~factor(peril, levels=peril), type = "bar", orientation = "h",
                 marker = list(color = ~col), hovertemplate = "%{y}: %{x:.1f} EUR<extra></extra>")
    p <- layout(p, xaxis = list(title="Prime pure (EUR)"), yaxis = list(title=""))
    PT(p)
  })

  output$peril_severite_dist <- renderPlotly({
    p_sel <- input$peril_sel %||% "degats_eaux"
    cout <- DT_PF[[paste0("cout_",p_sel)]]; cout <- cout[cout > 0]
    pp <- plot_ly(x = cout, type = "histogram", nbinsx = 50,
                  marker = list(color = paste0(col_peril[[p_sel]], "99"),
                                line = list(color = col_peril[[p_sel]], width = .5)),
                  hovertemplate = "Cout: %{x:.0f} EUR<br>Sinistres: %{y}<extra></extra>")
    pp <- layout(pp, xaxis = list(title = paste0("Cout par sinistre - ", lbl_peril[[p_sel]], " (EUR)")),
                 yaxis = list(title="Nombre de sinistres"))
    PT(pp)
  })

  output$pf_peril_interp <- renderUI({
    dom <- names(which.max(pp_peril))
    INTERP(paste0("La lecture <em>frequence x severite</em> revele la signature MRH : les ",
      "<strong>degats des eaux</strong> combinent forte frequence et cout modere (garantie n1), ",
      "l'<strong>incendie</strong> et le <strong>CatNat</strong> sont rares mais a queue lourde. ",
      "Le peril qui pese le plus dans la prime pure est ici <strong>",
      lbl_peril[[dom]], "</strong>. La taille des bulles reflete la contribution a la prime."),
      type = "terra", icon_fa = "layer-group", title = "LECTURE MULTI-PERIL")
  })

  # ==========================================================================
  # SINISTRALITE & S/P
  # ==========================================================================
  output$sp_kpi_charge <- renderValueBox(
    VBOX(fmt_eur(sum(DT_PF$cout_total)), "Charge sinistres", "coins", "corail"))
  output$sp_kpi_sinistres <- renderValueBox(
    VBOX(fmt_n(sum(DT_PF$nb_total)), "Nombre de sinistres", "fire", "terra"))
  output$sp_kpi_ratio <- renderValueBox(
    VBOX(paste0(round(100*IMPACT$sp_nouveau), " %"), "S/P nouveau tarif", "percent", "vert"))

  output$sp_charge_peril <- renderPlotly({
    df <- data.frame(peril = lbl_peril[PERILS], charge = as.numeric(charge_peril), col = col_peril[PERILS])
    df <- df[order(-df$charge), ]
    p <- plot_ly(df, x = ~factor(peril, levels=peril), y = ~charge, type = "bar",
                 marker = list(color = ~col), hovertemplate = "%{x}: %{y:,.0f} EUR<extra></extra>")
    p <- layout(p, xaxis = list(title=""), yaxis = list(title="Charge (EUR)"))
    PT(p)
  })

  output$sp_contrib <- renderPlotly({
    df <- data.frame(peril = lbl_peril[PERILS], charge = as.numeric(charge_peril), col = col_peril[PERILS])
    df$part <- df$charge / sum(df$charge)
    p <- plot_ly(df, labels = ~peril, values = ~part, type = "pie", hole = .5,
                 marker = list(colors = df$col, line = list(color="#131C2E", width=2)),
                 textinfo = "label+percent", textfont = list(color="#ECEEF3", size=10),
                 hovertemplate = "%{label}: %{percent}<extra></extra>")
    p <- layout(p, showlegend = FALSE)
    PT(p)
  })

  output$pf_sp_interp <- renderUI({
    dom <- names(which.max(charge_peril))
    INTERP(paste0("La charge sinistres totale s'eleve a <strong>", fmt_eur(sum(DT_PF$cout_total)),
      "</strong>. Le peril qui contribue le plus a cette charge est <strong>", lbl_peril[[dom]],
      "</strong> : c'est lui qui pilote le S/P et donc l'equilibre technique du produit. ",
      "Le S/P du nouveau tarif ressort a <strong>", round(100*IMPACT$sp_nouveau),
      "%</strong>, dans une zone de rentabilite maitrisee."),
      type = "corail", icon_fa = "fire", title = "EQUILIBRE TECHNIQUE")
  })

  # ==========================================================================
  # CORRELATIONS
  # ==========================================================================
  output$corr_heatmap <- renderPlotly({
    vars <- c("surface","nb_pieces","anciennete","etage","densite","capital_mob",
              "exposure","nb_total","cout_total")
    M <- cor(as.data.frame(DT_PF)[, vars], use = "pairwise.complete.obs")
    p <- plot_ly(x = vars, y = vars, z = round(M,2), type = "heatmap",
                 colorscale = list(c(0,"#E11D48"), c(.5,"#1A2740"), c(1,"#2DD4BF")),
                 zmin = -1, zmax = 1, hovertemplate = "%{y} / %{x}: %{z}<extra></extra>")
    p <- layout(p, xaxis = list(title=""), yaxis = list(title=""))
    PT(p)
  })

  output$corr_scatter <- renderPlotly({
    idx <- sample(nrow(DT_PF), min(4000, nrow(DT_PF)))
    d <- DT_PF[idx]
    p <- plot_ly(x = d$surface, y = d$prime_pure_glm, type = "scatter", mode = "markers",
                 marker = list(color = "rgba(45,212,191,.35)", size = 5),
                 hovertemplate = "Surface: %{x} m2<br>Prime pure: %{y:.0f} EUR<extra></extra>")
    p <- layout(p, xaxis = list(title="Surface (m2)"), yaxis = list(title="Prime pure GLM (EUR)"))
    PT(p)
  })

  output$pf_corr_interp <- renderUI(
    INTERP(paste0("La matrice met en evidence les dependances attendues : la surface, le nombre ",
      "de pieces et le capital mobilier sont correles entre eux (taille du logement), et le ",
      "<strong>cout total</strong> depend logiquement du nombre de sinistres et de l'exposition. ",
      "Aucune correlation extreme ne suggere de colinearite problematique pour le GLM."),
      type = "vert", icon_fa = "table-cells", title = "LECTURE DEPENDANCES"))

  # ==========================================================================
  # ZONIER
  # ==========================================================================
  output$zon_heatmap <- renderPlotly({
    z_levels <- sort(unique(as.integer(as.character(DT_PF$zone))))
    M <- sapply(PERILS, function(p) {
      sapply(z_levels, function(zz) {
        sub <- DT_PF[as.integer(as.character(zone)) == zz]
        sum(sub[[paste0("nb_",p)]]) / sum(sub$exposure)
      })
    })
    pp <- plot_ly(x = lbl_peril[PERILS], y = paste("Zone", z_levels), z = round(M,4),
                  type = "heatmap", colorscale = list(c(0,"#1A2740"), c(1,"#E58A3E")),
                  hovertemplate = "%{x} / %{y}: %{z:.4f}<extra></extra>")
    pp <- layout(pp, xaxis = list(title=""), yaxis = list(title=""))
    PT(pp)
  })

  output$zon_prime <- renderPlotly({
    d <- DT_PF[, .(pp = mean(prime_pure_glm)), by = .(zone)][order(as.integer(as.character(zone)))]
    p <- plot_ly(d, x = ~factor(zone), y = ~pp, type = "bar",
                 marker = list(color = "#38BDF8"),
                 hovertemplate = "Zone %{x}: %{y:.1f} EUR<extra></extra>")
    p <- layout(p, xaxis = list(title="Zone"), yaxis = list(title="Prime pure moyenne (EUR)"))
    PT(p)
  })

  output$zon_inter_statut <- renderPlotly({
    d <- DT_PF[, .(freq = sum(nb_vol)/sum(exposure)), by = .(zone, statut)]
    d[, zone := as.integer(as.character(zone))]
    p <- plot_ly()
    for (st in unique(d$statut)) {
      dd <- d[statut == st][order(zone)]
      p <- add_trace(p, x = dd$zone, y = dd$freq, type = "scatter", mode = "lines+markers",
        name = st, line = list(width = 2, color = if (st=="locataire") "#FB7185" else "#2DD4BF"))
    }
    p <- layout(p, xaxis = list(title="Zone"), yaxis = list(title="Frequence vol"))
    PT(p)
  })

  output$zon_inter_type <- renderPlotly({
    d <- DT_PF[, .(freq = sum(nb_climatique)/sum(exposure)), by = .(zone, type_log)]
    d[, zone := as.integer(as.character(zone))]
    p <- plot_ly()
    for (tp in unique(d$type_log)) {
      dd <- d[type_log == tp][order(zone)]
      p <- add_trace(p, x = dd$zone, y = dd$freq, type = "scatter", mode = "lines+markers",
        name = tp, line = list(width = 2, color = if (tp=="maison") "#FBBF24" else "#A78BFA"))
    }
    p <- layout(p, xaxis = list(title="Zone"), yaxis = list(title="Frequence climatique"))
    PT(p)
  })

  output$zonier_interp <- renderUI(
    INTERP(paste0("Le zonier structure fortement le risque : la frequence croit avec la zone ",
      "pour le <em>vol</em>, le <em>climatique</em> et le <em>CatNat</em>. Surtout, les deux ",
      "graphiques du bas revelent des <strong>interactions</strong> : l'ecart de frequence vol ",
      "entre locataires et proprietaires <em>s'amplifie</em> avec la zone (interaction zone x statut), ",
      "et le sur-risque climatique des maisons <em>s'accentue</em> en zone exposee (zone x type). ",
      "Ces interactions, invisibles pour un GLM a effets principaux, sont captees par le GBM."),
      type = "terra", icon_fa = "diagram-project", title = "INTERACTIONS DETECTEES"))
}
