# ==============================================================================
# rapport/make_figures.R  -  Genere les figures du rapport LaTeX (PDF vectoriel)
#   Lit les .rds pre-calcules dans data/processed/, aucune re-simulation.
#   Lancer depuis la racine du projet : source("rapport/make_figures.R")
# ==============================================================================

suppressPackageStartupMessages({ library(data.table); library(ggplot2) })

dp  <- file.path("data", "processed")
out <- file.path("rapport", "figures")
dir.create(out, showWarnings = FALSE, recursive = TRUE)

dt <- readRDS(file.path(dp, "portefeuille.rds"))
pp <- readRDS(file.path(dp, "prime.rds"))
mo <- readRDS(file.path(dp, "modeles.rds"))
im <- readRDS(file.path(dp, "impact.rds"))
co <- readRDS(file.path(dp, "controle.rds"))

PERILS <- c("degats_eaux", "incendie", "vol", "bris_glace", "climatique", "catnat")
LBL <- c(degats_eaux = "Degats des eaux", incendie = "Incendie", vol = "Vol",
         bris_glace = "Bris de glace", climatique = "Climatique", catnat = "CatNat")

# --- Palette sobre pour un document imprime -----------------------------------
ENCRE <- "#1A2740"; TERRA <- "#C97A34"; GRIS <- "#8A93A6"; FOND <- "#EDEFF3"

th_rapport <- theme_minimal(base_size = 12, base_family = "") +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    axis.title = element_text(color = ENCRE, size = 11),
    axis.text  = element_text(color = ENCRE),
    plot.title = element_blank(),
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(color = ENCRE)
  )

save_pdf <- function(p, file, w = 6.3, h = 3.6) {
  ggsave(file.path(out, file), p, width = w, height = h, device = cairo_pdf)
}

# --- Fig 1 : frequence annuelle par peril -------------------------------------
freq_peril <- sapply(PERILS, function(p) sum(dt[[paste0("nb_", p)]]) / sum(dt$exposure))
d1 <- data.table(peril = LBL[PERILS], freq = as.numeric(freq_peril))
d1 <- d1[order(freq)]
p1 <- ggplot(d1, aes(x = freq, y = reorder(peril, freq))) +
  geom_col(fill = TERRA, width = 0.65) +
  geom_text(aes(label = sprintf("%.4f", freq)), hjust = -0.15, size = 3.4, color = ENCRE) +
  scale_x_continuous(labels = scales::number_format(accuracy = 0.01), expand = expansion(mult = c(0, .18))) +
  labs(x = "Frequence annuelle", y = NULL) + th_rapport
save_pdf(p1, "freq_peril.pdf")

# --- Fig 2 : decomposition de la prime pure par peril -------------------------
part_peril <- sapply(pp$detail, sum); part_peril <- 100 * part_peril / sum(part_peril)
d2 <- data.table(peril = LBL[PERILS], part = as.numeric(part_peril[PERILS]))
d2 <- d2[order(part)]
p2 <- ggplot(d2, aes(x = part, y = reorder(peril, part))) +
  geom_col(fill = ENCRE, width = 0.65) +
  geom_text(aes(label = sprintf("%.1f %%", part)), hjust = -0.15, size = 3.4, color = ENCRE) +
  scale_x_continuous(expand = expansion(mult = c(0, .18))) +
  labs(x = "Part de la prime pure (%)", y = NULL) + th_rapport
save_pdf(p2, "prime_decomp.pdf")

# --- Fig 3 : distribution des variations de prime (impact tarifaire) ---------
vr <- im$var_rel * 100; vr <- vr[is.finite(vr)]; vr <- pmax(pmin(vr, 80), -80)
d3 <- data.table(vr = vr)
p3 <- ggplot(d3, aes(x = vr)) +
  geom_histogram(binwidth = 4, fill = TERRA, color = "white", linewidth = 0.15, boundary = 0) +
  geom_vline(xintercept = 0, linetype = "dashed", color = ENCRE, linewidth = 0.5) +
  labs(x = "Variation de prime, ancien vers nouveau tarif (%)", y = "Nombre de polices") +
  th_rapport
save_pdf(p3, "impact_hist.pdf")

# --- Fig 4 : comparaison des modeles (Gini) -----------------------------------
d4 <- as.data.table(mo$comparaison)
d4[, Modele := factor(Modele, levels = Modele[order(-Gini)])]
p4 <- ggplot(d4, aes(x = Modele, y = Gini)) +
  geom_col(fill = c(ENCRE, GRIS, TERRA)[order(-d4$Gini)], width = 0.55) +
  geom_text(aes(label = sprintf("%.4f", Gini)), vjust = -0.6, size = 3.6, color = ENCRE) +
  scale_y_continuous(expand = expansion(mult = c(0, .18))) +
  labs(x = NULL, y = "Indice de Gini normalise") + th_rapport +
  theme(legend.position = "none")
save_pdf(p4, "comparaison_gini.pdf", w = 5, h = 3.6)

# --- Fig 5 : ecart recette/production par zone --------------------------------
d5 <- as.data.table(co$localisation_zone)
p5 <- ggplot(d5, aes(x = factor(zone), y = pct_en_ecart)) +
  geom_col(fill = ifelse(d5$pct_en_ecart > 0, TERRA, GRIS), width = 0.6) +
  labs(x = "Zone", y = "Polices en ecart (%)") + th_rapport
save_pdf(p5, "controle_zone.pdf", w = 6.3, h = 3.2)

cat("Figures ecrites dans", out, ":\n")
print(list.files(out))
