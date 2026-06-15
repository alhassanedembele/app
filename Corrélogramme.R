# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q9 - Corrélogramme des variables quantitatives
# ============================================================

library(ggcorrplot)

# ── 1. Sélection variables quantitatives ─────────────────────
ventes_num <- ventes[, c("prix_unitaire", "quantite", "ca")]
ventes_num <- ventes_num[complete.cases(ventes_num), ]

# Variables supplémentaires
ventes_num$mois     <- as.integer(format(ventes$date[
  complete.cases(ventes[, c("prix_unitaire","quantite","ca")])
], "%m"))
ventes_num$jour_sem <- as.integer(format(ventes$date[
  complete.cases(ventes[, c("prix_unitaire","quantite","ca")])
], "%u"))

# ── 2. Matrice de corrélation ─────────────────────────────────
mat_cor <- cor(ventes_num, use = "complete.obs")

cat("=== MATRICE DE CORRÉLATION ===\n")
print(round(mat_cor, 3))

# ── 3. Corrélogramme ─────────────────────────────────────────
ggcorrplot(mat_cor,
           method   = "circle",
           type     = "lower",
           lab      = TRUE,
           lab_size = 4,
           colors   = c("#e74c3c", "white", "#2ecc71"),
           title    = "Corrélogramme des variables quantitatives",
           ggtheme  = theme_minimal())

