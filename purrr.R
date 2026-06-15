# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q13 - moyenne et écart-type du prix par produit avec purrr
# ============================================================

library(purrr)

# ── 1. Liste des produits ─────────────────────────────────────
produits_liste <- split(ventes$prix_unitaire, ventes$produit)

# ── 2. Avec lapply ────────────────────────────────────────────
stats_lapply <- lapply(produits_liste, function(x) {
  list(
    moyenne   = round(mean(x, na.rm = TRUE), 2),
    ecart_type = round(sd(x, na.rm = TRUE), 2),
    n         = sum(!is.na(x))
  )
})

cat("=== STATS PAR PRODUIT (lapply) ===\n")
for (prod in names(stats_lapply)) {
  cat(sprintf("%-12s → moyenne: %7.2f € | écart-type: %7.2f € | n: %d\n",
              prod,
              stats_lapply[[prod]]$moyenne,
              stats_lapply[[prod]]$ecart_type,
              stats_lapply[[prod]]$n))
}

# ── 3. Avec map de purrr ──────────────────────────────────────
stats_purrr <- map(produits_liste, function(x) {
  list(
    moyenne    = round(mean(x, na.rm = TRUE), 2),
    ecart_type = round(sd(x, na.rm = TRUE), 2)
  )
})

cat("\n=== STATS PAR PRODUIT (purrr::map) ===\n")
print(stats_purrr)

# ── 4. Version tableau lisible ────────────────────────────────
library(dplyr)
stats_tableau <- map_dfr(produits_liste, function(x) {
  data.frame(
    moyenne    = round(mean(x, na.rm = TRUE), 2),
    ecart_type = round(sd(x, na.rm = TRUE), 2)
  )
}, .id = "produit") %>%
  arrange(desc(moyenne))

cat("\n=== TABLEAU RÉCAPITULATIF ===\n")
print(stats_tableau)