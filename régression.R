# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q3 - Régression linéaire multiple
# ============================================================

# ── 1. Données complètes uniquement ──────────────────────────
ventes_complet <- ventes[!is.na(ventes$ca), ]

# ── 2. Modèle de régression ───────────────────────────────────
modele <- lm(ca ~ categorie + region + promotion, data = ventes_complet)

cat("=== RÉSULTATS DE LA RÉGRESSION ===\n")
summary(modele)

# ── 3. Qualité du modèle ──────────────────────────────────────
r2       <- summary(modele)$r.squared
r2_adj   <- summary(modele)$adj.r.squared
cat("\n=== QUALITÉ DU MODÈLE ===\n")
cat("R²          :", round(r2, 4), "\n")
cat("R² ajusté   :", round(r2_adj, 4), "\n")

# ── 4. Analyse des résidus ────────────────────────────────────
par(mfrow = c(2, 2))
plot(modele, main = "Analyse des résidus")
par(mfrow = c(1, 1))

# ── 5. Intervalle de confiance des coefficients ───────────────
cat("\n=== INTERVALLES DE CONFIANCE (95%) ===\n")
print(confint(modele))