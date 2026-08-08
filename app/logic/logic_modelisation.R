# ==============================================================================
# app/logic/logic_modelisation.R  -  Paquet 3+4 : logique server
#   Modelisation (GLM freq/sev, Tweedie, GBM/RF, comparaison) +
#   Interpretabilite (coef, importance, PDP, SHAP via iml, interactions).
# ==============================================================================

server_modelisation <- function(input, output, session) {

  lbl_peril <- PERIL_LABELS
  col_peril <- PERIL_COULEURS

  # Donnees d'explication (chargees si presentes)
  EXPL <- tryCatch(readRDS(file.path(DATA_DIR, "models_expl.rds")), error = function(e) NULL)
  GLMD <- tryCatch(readRDS(file.path(DATA_DIR, "glm_detail.rds")), error = function(e) NULL)

  # ==========================================================================
  # GLM FREQUENCE (reactif au peril)
  # ==========================================================================
  glmf_fit <- reactive({
    p <- input$glmf_peril %||% "degats_eaux"
    m <- glm(.form_freq(p), family = poisson(log), data = DT_PF)
    disp <- sum(residuals(m, "pearson")^2) / df.residual(m)
    list(peril = p, model = m, disp = disp,
         freq = sum(DT_PF[[paste0("nb_",p)]])/sum(DT_PF$exposure))
  })

  output$glmf_disp <- renderValueBox({
    f <- glmf_fit(); VBOX(sprintf("%.2f", f$disp), "Dispersion", "wave-square", "info") })
  output$glmf_loi <- renderValueBox({
    f <- glmf_fit()
    loi <- if (f$disp > 1.15) "BN" else "Poisson"
    VBOX(loi, "Loi retenue", "code-branch", if (loi=="BN") "terra" else "teal") })
  output$glmf_freq <- renderValueBox({
    f <- glmf_fit(); VBOX(sprintf("%.4f", f$freq), "Frequence", "layer-group", "violet") })

  output$glmf_coef <- renderPlotly({
    f <- glmf_fit()
    co <- exp(coef(f$model)); co <- co[names(co) != "(Intercept)"]
    co <- co[grep("log\\(exposure\\)", names(co), invert = TRUE)]
    df <- data.frame(var = names(co), mult = as.numeric(co))
    df <- df[order(df$mult), ]
    cols <- ifelse(df$mult >= 1, "#E58A3E", "#2DD4BF")
    p <- plot_ly(df, x = ~mult, y = ~factor(var, levels = var), type = "bar", orientation = "h",
                 marker = list(color = cols), hovertemplate = "%{y}: x%{x:.2f}<extra></extra>")
    p <- layout(p, xaxis = list(title = "exp(beta)"), yaxis = list(title = ""),
                shapes = list(list(type="line", x0=1, x1=1, y0=0, y1=1, yref="paper",
                  line=list(color="#ECEEF3", width=1.5, dash="dash"))))
    PT(p)
  })

  output$glmf_obs <- renderPlotly({
    f <- glmf_fit(); p <- f$peril
    d <- DT_PF[, .(freq = sum(get(paste0("nb_",p)))/sum(exposure)), by = antecedents][order(antecedents)]
    pl <- plot_ly(d, x = ~factor(antecedents), y = ~freq, type = "bar",
                  marker = list(color = col_peril[[p]]),
                  hovertemplate = "Antecedents %{x}: %{y:.4f}<extra></extra>")
    pl <- layout(pl, xaxis = list(title="Antecedents sinistres"), yaxis = list(title="Frequence"))
    PT(pl)
  })

  output$glmf_interp <- renderUI({
    f <- glmf_fit()
    INTERP(paste0("Pour <strong>", lbl_peril[[f$peril]], "</strong>, la dispersion vaut <strong>",
      sprintf("%.2f", f$disp), "</strong> : ", if (f$disp > 1.15)
        "au-dela de 1, une Binomiale Negative est justifiee pour absorber la surdispersion."
      else "proche de 1, la Poisson suffit (pas de surdispersion notable).",
      " Les effets multiplicatifs exp(beta) se lisent directement comme des coefficients de prime."),
      type = "teal", icon_fa = "code-branch", title = "LECTURE GLM FREQUENCE")
  })

  # ==========================================================================
  # GLM SEVERITE
  # ==========================================================================
  glms_fit <- reactive({
    p <- input$glms_peril %||% "degats_eaux"
    sub <- DT_PF[get(paste0("nb_",p)) > 0]
    if (nrow(sub) < 200) return(NULL)
    sub <- copy(sub); sub[, cm := get(paste0("cout_",p))/get(paste0("nb_",p))]
    sub <- sub[cm > 0]
    for (v in c("statut","type_log","zone","formule","antecedents"))
      sub[[v]] <- factor(sub[[v]], levels = levels(DT_PF[[v]]))
    m <- tryCatch(glm(cm ~ statut+type_log+surface+anciennete+zone+formule+antecedents,
                      family = Gamma(log), data = sub), error=function(e) NULL)
    list(peril=p, model=m, n=nrow(sub), sev=mean(sub$cm), cout=sub$cm)
  })

  output$glms_n <- renderValueBox({
    f <- glms_fit(); if (is.null(f)) return(VBOX("n/a","Sinistres","coins","corail"))
    VBOX(fmt_n(f$n), "Sinistres", "coins", "primary") })
  output$glms_sev <- renderValueBox({
    f <- glms_fit(); if (is.null(f)) return(VBOX("n/a","Severite","coins","corail"))
    VBOX(fmt_eur(f$sev), "Severite moy.", "euro-sign", "terra") })
  output$glms_aic <- renderValueBox({
    f <- glms_fit(); if (is.null(f)||is.null(f$model)) return(VBOX("n/a","AIC","coins","corail"))
    VBOX(fmt_n(AIC(f$model)), "AIC", "chart-line", "violet") })

  output$glms_dist <- renderPlotly({
    f <- glms_fit(); if (is.null(f)) return(plotly_empty())
    pl <- plot_ly(x = log(f$cout), type = "histogram", nbinsx = 45,
                  marker = list(color = paste0(col_peril[[f$peril]],"99"),
                                line = list(color = col_peril[[f$peril]], width=.5)),
                  hovertemplate = "log(cout): %{x:.1f}<extra></extra>")
    pl <- layout(pl, xaxis = list(title="log(cout par sinistre)"), yaxis = list(title="Sinistres"))
    PT(pl)
  })

  output$glms_byvar <- renderPlotly({
    f <- glms_fit(); if (is.null(f)) return(plotly_empty())
    p <- f$peril
    sub <- DT_PF[get(paste0("nb_",p))>0]
    sub <- copy(sub); sub[, cm := get(paste0("cout_",p))/get(paste0("nb_",p))]
    d <- sub[, .(sev = mean(cm)), by = type_log]
    pl <- plot_ly(d, x = ~type_log, y = ~sev, type = "bar",
                  marker = list(color = col_peril[[p]]),
                  hovertemplate = "%{x}: %{y:.0f} EUR<extra></extra>")
    pl <- layout(pl, xaxis = list(title="Type de logement"), yaxis = list(title="Severite moyenne (EUR)"))
    PT(pl)
  })

  output$glms_interp <- renderUI({
    f <- glms_fit()
    if (is.null(f)) return(INTERP(paste0("Ce peril est trop rare pour un GLM severite stable ",
      "(moins de 200 sinistres). En pratique on regroupe alors avec un peril proche ou on ",
      "utilise une severite moyenne de marche."), type="corail", icon_fa="triangle-exclamation",
      title="PERIL RARE"))
    INTERP(paste0("La severite de <strong>", lbl_peril[[f$peril]], "</strong> suit une loi Gamma ",
      "(lien log) : la distribution des couts en echelle log est approximativement symetrique, ce ",
      "qui valide le choix. Severite moyenne observee : <strong>", fmt_eur(f$sev), "</strong>."),
      type="terra", icon_fa="coins", title="LECTURE GLM SEVERITE")
  })

  # ==========================================================================
  # TWEEDIE
  # ==========================================================================
  output$tw_p <- renderValueBox({
    p <- if (!is.null(GLMD) && !is.null(GLMD$tweedie)) GLMD$tweedie$p_optimal else NA
    VBOX(ifelse(is.na(p),"n/a",sprintf("%.3f",p)), "Parametre p", "sliders", "secondary") })
  output$tw_aic <- renderValueBox({
    a <- if (!is.null(GLMD) && !is.null(GLMD$tweedie)) GLMD$tweedie$aic else NA
    VBOX(ifelse(is.na(a),"n/a",fmt_n(a)), "AIC Tweedie", "chart-line", "info") })
  output$tw_interpret <- renderValueBox(
    VBOX("Poisson-Gamma", "Loi composee", "layer-group", "violet"))

  output$tw_dist <- renderPlotly({
    ct <- DT_PF$cout_total
    pl <- plot_ly(x = ct[ct < quantile(ct, .98)], type = "histogram", nbinsx = 50,
                  marker = list(color = "rgba(167,139,250,.55)",
                                line = list(color = "rgba(167,139,250,.9)", width=.5)),
                  hovertemplate = "Cout total: %{x:.0f}<extra></extra>")
    pl <- layout(pl, xaxis = list(title="Cout total par police (EUR)"), yaxis = list(title="Polices"),
                 annotations = list(list(x=0, y=1, xref="paper", yref="paper",
                   text=paste0(round(100*mean(ct==0)),"% de polices sans sinistre (masse en zero)"),
                   showarrow=FALSE, font=list(color="#A78BFA", size=11), xanchor="left")))
    PT(pl)
  })

  output$tw_pgauge <- renderPlotly({
    p <- if (!is.null(GLMD) && !is.null(GLMD$tweedie)) GLMD$tweedie$p_optimal else 1.5
    make_gauge(round(p,3), 1, 2, "Parametre p", "", thresholds = c(1.3, 1.7))
  })

  output$tw_interp <- renderUI({
    p <- if (!is.null(GLMD) && !is.null(GLMD$tweedie)) GLMD$tweedie$p_optimal else 1.5
    INTERP(paste0("Le parametre de puissance estime <strong>p = ", sprintf("%.3f", p),
      "</strong> se situe entre 1 et 2 : cela confirme une loi <strong>Poisson-Gamma composee</strong>, ",
      "standard en tarification non-vie. Le Tweedie modelise directement la prime pure en un seul ",
      "modele, en gerant nativement la masse de polices sans sinistre (cout = 0) et la partie continue ",
      "des couts. C'est une alternative elegante a l'approche frequence x severite separee."),
      type="secondary", icon_fa="layer-group", title="LECTURE TWEEDIE")
  })

  # ==========================================================================
  # GBM & RANDOM FOREST (importances pre-calculees)
  # ==========================================================================
  output$ml_imp_rf <- renderPlotly({
    imp <- MODELES$imp_rf
    df <- data.frame(var = names(imp), val = as.numeric(imp))
    df <- df[order(df$val), ]; df <- tail(df, 10)
    pl <- plot_ly(df, x = ~val, y = ~factor(var, levels=var), type = "bar", orientation = "h",
                  marker = list(color = "#E58A3E"), hovertemplate = "%{y}<extra></extra>")
    pl <- layout(pl, xaxis = list(title="Importance (permutation)"), yaxis = list(title=""))
    PT(pl)
  })

  output$ml_imp_gbm <- renderPlotly({
    ig <- as.data.frame(MODELES$imp_gbm)
    names(ig) <- c("var","rel.inf"); ig <- head(ig[order(-ig$rel.inf), ], 10)
    ig <- ig[order(ig$rel.inf), ]
    pl <- plot_ly(ig, x = ~rel.inf, y = ~factor(var, levels=var), type = "bar", orientation = "h",
                  marker = list(color = "#FBBF24"), hovertemplate = "%{y}: %{x:.1f}<extra></extra>")
    pl <- layout(pl, xaxis = list(title="Influence relative (%)"), yaxis = list(title=""))
    PT(pl)
  })

  output$ml_interp <- renderUI(
    INTERP(paste0("Random Forest (importance de permutation, non biaisee) et GBM s'accordent ",
      "largement sur la hierarchie des drivers. Les variables de <em>zone</em>, d'<em>anciennete</em>, ",
      "de <em>surface</em> et d'<em>antecedents</em> ressortent, coherentes avec la structure de risque ",
      "sous-jacente. Ces modeles servent de challengers : ils capturent des non-linearites et des ",
      "interactions que le GLM lineaire ne modelise pas explicitement."),
      type="terra", icon_fa="bolt", title="LECTURE CHALLENGERS ML"))

  # ==========================================================================
  # COMPARAISON
  # ==========================================================================
  output$comp_table <- renderDT({
    datatable(MODELES$comparaison, rownames = FALSE,
      options = list(dom = "t", ordering = FALSE), class = "compact stripe") %>%
      formatStyle(names(MODELES$comparaison), backgroundColor = "#1A2740", color = "#ECEEF3")
  })

  output$comp_lorenz <- renderPlotly({
    y <- MODELES$y_test; pl <- plot_ly()
    cols3 <- c(GLM="#2DD4BF", RandomForest="#E58A3E", GBM="#A78BFA")
    for (nm in names(MODELES$pred)) {
      lz <- lorenz_points(y, MODELES$pred[[nm]])
      pl <- add_trace(pl, x = lz$x, y = lz$y, type="scatter", mode="lines",
                      name = nm, line = list(color = cols3[[nm]], width = 2))
    }
    pl <- add_trace(pl, x=c(0,1), y=c(0,1), type="scatter", mode="lines",
                    name="Aleatoire", line=list(color="rgba(255,255,255,.3)", dash="dash"))
    pl <- layout(pl, xaxis=list(title="Part cumulee polices"), yaxis=list(title="Part cumulee sinistres"))
    PT(pl)
  })

  output$comp_gini <- renderPlotly({
    d <- MODELES$comparaison
    pl <- plot_ly(d, x = ~Modele, y = ~Gini, type = "bar",
                  marker = list(color = c("#2DD4BF","#E58A3E","#A78BFA")),
                  hovertemplate = "%{x}: %{y:.4f}<extra></extra>")
    pl <- layout(pl, xaxis = list(title=""), yaxis = list(title="Gini normalise"))
    PT(pl)
  })

  output$comp_interp <- renderUI({
    d <- MODELES$comparaison
    best <- d$Modele[which.max(d$Gini)]
    bestcal <- d$Modele[which.min(d$CalibErr)]
    INTERP(paste0("Le meilleur pouvoir discriminant (Gini) revient a <strong>", best,
      "</strong>, tandis que la meilleure calibration revient a <strong>", bestcal, "</strong>. ",
      "En tarification operationnelle, un modele discriminant mais mal calibre est inutilisable : ",
      "la <em>calibration</em> est donc un critere de selection au meme titre que le Gini. C'est ",
      "pourquoi le GLM, mieux calibre et interpretable, reste souvent retenu en production, le GBM ",
      "servant de benchmark."),
      type="terra", icon_fa="trophy", title="LECTURE COMPARAISON")
  })

  # ==========================================================================
  # COEFFICIENTS GLM (depuis glm_detail.rds)
  # ==========================================================================
  output$coef_plot <- renderPlotly({
    p <- input$coef_peril %||% "degats_eaux"
    if (is.null(GLMD)) return(plotly_empty())
    eb <- GLMD$glm_freq[[p]]$expbeta
    eb <- eb[names(eb) != "(Intercept)"]
    eb <- eb[grep("exposure", names(eb), invert = TRUE)]
    df <- data.frame(var = names(eb), mult = as.numeric(eb))
    df <- df[order(df$mult), ]
    cols <- ifelse(df$mult >= 1, "#E58A3E", "#2DD4BF")
    pl <- plot_ly(df, x = ~mult, y = ~factor(var, levels=var), type="bar", orientation="h",
                  marker = list(color = cols), hovertemplate = "%{y}: x%{x:.3f}<extra></extra>")
    pl <- layout(pl, xaxis=list(title="exp(beta) - multiplicateur de frequence"), yaxis=list(title=""),
                 shapes=list(list(type="line", x0=1, x1=1, y0=0, y1=1, yref="paper",
                   line=list(color="#ECEEF3", width=1.5, dash="dash"))))
    PT(pl)
  })

  output$coef_interp <- renderUI({
    p <- input$coef_peril %||% "degats_eaux"
    INTERP(paste0("Chaque barre est un <strong>multiplicateur de frequence</strong> pour ",
      lbl_peril[[p]], " : au-dessus de 1 (en orange) la modalite aggrave le risque, en dessous ",
      "(en teal) elle le reduit, relativement au profil de reference. C'est la lecture directe ",
      "qu'un actuaire presente au regulateur, impossible avec une boite noire."),
      type="teal", icon_fa="list-check", title="LECTURE COEFFICIENTS")
  })

  # ==========================================================================
  # IMPORTANCE (RF vs GBM cote a cote, normalisees)
  # ==========================================================================
  output$imp_compare <- renderPlotly({
    rf <- MODELES$imp_rf; rf <- rf / max(rf)
    ig <- as.data.frame(MODELES$imp_gbm); names(ig) <- c("var","inf")
    gb <- setNames(ig$inf / max(ig$inf), ig$var)
    vars <- union(names(rf), names(gb))
    df <- data.frame(var = vars,
                     RF = as.numeric(rf[vars]), GBM = as.numeric(gb[vars]))
    df[is.na(df)] <- 0
    df <- df[order(df$RF + df$GBM), ]; df <- tail(df, 10)
    pl <- plot_ly(df, y = ~factor(var, levels=var))
    pl <- add_trace(pl, x = ~RF, type="bar", orientation="h", name="Random Forest",
                    marker = list(color = "#E58A3E"))
    pl <- add_trace(pl, x = ~GBM, type="bar", orientation="h", name="GBM",
                    marker = list(color = "#FBBF24"))
    pl <- layout(pl, barmode="group", xaxis=list(title="Importance (normalisee)"), yaxis=list(title=""))
    PT(pl)
  })

  output$imp_interp <- renderUI(
    INTERP(paste0("En normalisant les importances, on compare la hierarchie des drivers entre les ",
      "deux modeles. Un fort accord RF/GBM renforce la confiance dans les variables identifiees. ",
      "Un desaccord signalerait une variable dont l'effet est capte differemment (interaction vue ",
      "par l'un, effet marginal par l'autre)."),
      type="secondary", icon_fa="chart-bar", title="LECTURE IMPORTANCE"))

  # ==========================================================================
  # PDP (via iml sur le GBM d'explication)
  # ==========================================================================
  pdp_data <- reactive({
    req(input$menu == "pdp")
    if (is.null(EXPL)) return(NULL)
    v <- input$pdp_var %||% "surface"
    requireNamespace("iml", quietly = TRUE)
    predictor <- iml::Predictor$new(EXPL$gbm, data = EXPL$d_expl[, EXPL$vars],
      predict.function = function(model, newdata)
        predict(model, newdata, n.trees = EXPL$best_iter))
    eff <- iml::FeatureEffect$new(predictor, feature = v, method = "pdp", grid.size = 25)
    eff$results
  })

  output$pdp_plot <- renderPlotly({
    res <- pdp_data(); if (is.null(res)) return(plotly_empty())
    v <- input$pdp_var %||% "surface"
    xcol <- v; ycol <- if (".value" %in% names(res)) ".value" else "value"
    pl <- plot_ly(x = res[[xcol]], y = res[[ycol]], type = "scatter", mode = "lines",
                  line = list(color = "#38BDF8", width = 3),
                  fill = "tozeroy", fillcolor = "rgba(56,189,248,.1)",
                  hovertemplate = paste0(v, ": %{x}<br>Prediction: %{y:.1f} EUR<extra></extra>"))
    pl <- layout(pl, xaxis = list(title = v),
                 yaxis = list(title = "Prediction moyenne (cout total)"))
    PT(pl)
  })

  output$pdp_interp <- renderUI({
    v <- input$pdp_var %||% "surface"
    INTERP(paste0("La courbe PDP montre comment <strong>", v, "</strong> influe en moyenne sur la ",
      "prediction du GBM. Un profil <em>non lineaire</em> (courbure, seuil, forme en U) revele un ",
      "effet qu'un GLM a effets principaux ne capterait pas sans transformation explicite - argument ",
      "cle pour utiliser le ML comme detecteur de structure a reinjecter dans le GLM."),
      type="teal", icon_fa="chart-line", title="LECTURE PDP")
  })

  # ==========================================================================
  # SHAP (vrai calcul via iml::Shapley + importance globale)
  # ==========================================================================
  shap_glob <- reactive({
    req(input$menu == "shap")   # calcul couteux (60 x iml::Shapley) : uniquement sur cet onglet
    if (is.null(EXPL)) return(NULL)
    requireNamespace("iml", quietly = TRUE)
    set.seed(2026)
    predictor <- iml::Predictor$new(EXPL$gbm, data = EXPL$d_expl[, EXPL$vars],
      predict.function = function(model, newdata)
        predict(model, newdata, n.trees = EXPL$best_iter))
    # importance SHAP approchee par moyenne des |phi| sur un sous-echantillon
    n_s <- 60
    smp <- EXPL$d_expl[sample(nrow(EXPL$d_expl), n_s), EXPL$vars]
    contrib <- matrix(0, nrow = n_s, ncol = length(EXPL$vars),
                      dimnames = list(NULL, EXPL$vars))
    for (i in seq_len(n_s)) {
      sh <- tryCatch(iml::Shapley$new(predictor, x.interest = smp[i, , drop = FALSE]),
                     error = function(e) NULL)
      if (!is.null(sh)) {
        r <- sh$results
        contrib[i, r$feature] <- r$phi
      }
    }
    list(mean_abs = sort(colMeans(abs(contrib)), decreasing = TRUE),
         raw = contrib)
  })

  output$shap_global <- renderPlotly({
    s <- shap_glob(); if (is.null(s)) return(plotly_empty())
    ma <- s$mean_abs; ma <- ma[ma > 0]
    df <- data.frame(var = names(ma), val = as.numeric(ma))
    df <- df[order(df$val), ]; df <- tail(df, 10)
    pl <- plot_ly(df, x = ~val, y = ~factor(var, levels=var), type="bar", orientation="h",
                  marker = list(color = "#E58A3E"),
                  hovertemplate = "%{y}: %{x:.1f}<extra></extra>")
    pl <- layout(pl, xaxis=list(title="Importance SHAP moyenne |phi|"), yaxis=list(title=""))
    PT(pl)
  })

  output$shap_beeswarm <- renderPlotly({
    s <- shap_glob(); if (is.null(s)) return(plotly_empty())
    raw <- s$raw
    top <- names(head(s$mean_abs, 6))
    pl <- plot_ly()
    for (v in top) {
      pl <- add_trace(pl, x = raw[, v], y = rep(v, nrow(raw)), type = "scatter", mode = "markers",
                      marker = list(color = "rgba(45,212,191,.5)", size = 6),
                      name = v, showlegend = FALSE,
                      hovertemplate = paste0(v, ": phi=%{x:.1f}<extra></extra>"))
    }
    pl <- layout(pl, xaxis = list(title="Contribution SHAP (phi)"), yaxis = list(title=""),
                 shapes = list(list(type="line", x0=0, x1=0, y0=0, y1=1, yref="paper",
                   line=list(color="#ECEEF3", width=1, dash="dash"))))
    PT(pl)
  })

  output$shap_interp <- renderUI(
    INTERP(paste0("Les valeurs de <strong>Shapley (SHAP)</strong> decomposent chaque prediction en ",
      "contributions additives par variable. A gauche, l'importance globale (moyenne des |phi|) ; a ",
      "droite, le beeswarm montre la <em>dispersion</em> des contributions : une variable dont les ",
      "points s'etalent loin de zero a un effet fort et variable selon les polices. Contrairement a ",
      "l'importance brute, SHAP indique le <em>sens</em> et l'<em>ampleur</em> de l'effet police par police. ",
      "<em>(Calcul realise sur un echantillon pour la reactivite.)</em>"),
      type="terra", icon_fa="eye", title="LECTURE SHAP"))

  # ==========================================================================
  # INTERACTIONS
  # ==========================================================================
  output$inter_gini <- renderPlotly({
    req(input$menu == "interactions")   # re-ajustement GLM/RF/GBM : couteux, evalue a la demande
    p <- input$inter_peril %||% "vol"
    cmp <- tryCatch(comparaison_cv_peril(DT_PF, peril = p, n_sub = 40000, k = 3),
                    error = function(e) NULL)
    if (is.null(cmp)) return(plotly_empty())
    pl <- plot_ly(cmp, x = ~Modele, y = ~Gini_freq, type = "bar",
                  marker = list(color = c("#2DD4BF","#FBBF24","#E58A3E")[seq_len(nrow(cmp))]),
                  hovertemplate = "%{x}: %{y:.4f}<extra></extra>")
    pl <- layout(pl, xaxis = list(title=""), yaxis = list(title="Gini sur la frequence"))
    PT(pl)
  })

  output$inter_surface <- renderPlotly({
    # surface de frequence vol : zone x statut (montre l'interaction)
    d <- DT_PF[, .(freq = sum(nb_vol)/sum(exposure)),
               by = .(zone = as.integer(as.character(zone)), statut)]
    dw <- dcast(d, zone ~ statut, value.var = "freq")
    z <- dw$zone
    pl <- plot_ly()
    pl <- add_trace(pl, x = z, y = dw$locataire, type="scatter", mode="lines+markers",
                    name = "Locataire", line = list(color="#FB7185", width=3))
    pl <- add_trace(pl, x = z, y = dw$proprietaire, type="scatter", mode="lines+markers",
                    name = "Proprietaire", line = list(color="#2DD4BF", width=3))
    pl <- layout(pl, xaxis = list(title="Zone"), yaxis = list(title="Frequence vol"),
                 annotations = list(list(x = max(z), y = max(dw$locataire, na.rm=TRUE),
                   text = "L'ecart s'amplifie<br>avec la zone", showarrow = TRUE,
                   arrowcolor = "#FB7185", font = list(color="#FB7185", size=10), ax = -40, ay = -30)))
    PT(pl)
  })

  output$inter_interp <- renderUI({
    p <- input$inter_peril %||% "vol"
    INTERP(paste0("C'est l'argument differenciant du projet. Sur la frequence de <strong>",
      lbl_peril[[p]], "</strong>, le GBM et le Random Forest peuvent <strong>depasser le GLM</strong> ",
      "en Gini, precisement parce qu'ils captent des <em>interactions</em> que le GLM a effets principaux ",
      "ignore. Le graphique de droite le montre visuellement : l'ecart de frequence entre locataires et ",
      "proprietaires <strong>s'amplifie avec la zone</strong> (interaction zone x statut). Recommandation ",
      "actuarielle : reinjecter ce terme d'interaction dans le GLM operationnel pour combiner ",
      "performance et interpretabilite."),
      type="corail", icon_fa="diagram-project", title="INTERACTIONS : GBM vs GLM")
  })
}
