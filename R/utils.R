# ==============================================================================
# utils.R  -  Helpers transverses (aucune dependance metier)
# ==============================================================================

# Coalescing NULL
`%||%` <- function(a, b) if (!is.null(a)) a else b

# Formatage nombre lisible (espace comme separateur de milliers)
fmt_n <- function(x, digits = 0) {
  format(round(x, digits), big.mark = " ", nsmall = digits, trim = TRUE)
}

# Formatage EUR
fmt_eur <- function(x, digits = 0) paste0(fmt_n(x, digits), " EUR")

# Formatage pourcentage
fmt_pct <- function(x, digits = 1) paste0(format(round(100 * x, digits),
                                                 nsmall = digits, trim = TRUE), " %")

# Titre de section console
titre <- function(txt, char = "=", w = 78) {
  cat("\n", strrep(char, w), "\n  ", txt, "\n", strrep(char, w), "\n\n", sep = "")
}
