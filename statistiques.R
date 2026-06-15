# ============================================================
#  Q1 - Import et résumé statistique
# ============================================================

# ── 1. Chargement des packages ────────────────────────────────
library(dplyr)

# ── 2. Import ─────────────────────────────────────────────────
ventes <- read.csv("ventes.csv", 
                   stringsAsFactors = FALSE, 
                   fileEncoding = "UTF-8")

# Conversion des types
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)

# ── 3. Structure du jeu de données ───────────────────────────
cat("=== STRUCTURE ===\n")
str(ventes)

# ── 4. Résumé statistique ─────────────────────────────────────
cat("\n=== RÉSUMÉ STATISTIQUE ===\n")
summary(ventes)

# ── 5. Valeurs manquantes ─────────────────────────────────────
cat("\n=== VALEURS MANQUANTES ===\n")
na_count <- colSums(is.na(ventes))
na_pct   <- round(na_count / nrow(ventes) * 100, 2)
print(data.frame(manquants = na_count, pourcentage = na_pct))

# ── 6. Dimensions et aperçu ───────────────────────────────────
cat("\n=== DIMENSIONS ===\n")
cat("Lignes :", nrow(ventes), "| Colonnes :", ncol(ventes), "\n")

cat("\n=== APERÇU (6 premières lignes) ===\n")
print(head(ventes))

# ── 7. Création de la variable chiffre d'affaires ─────────────
ventes$ca <- ventes$prix_unitaire * ventes$quantite

cat("\n=== STATISTIQUES DU CA ===\n")
cat("CA total    :", round(sum(ventes$ca, na.rm = TRUE), 2), "€\n")
cat("CA moyen    :", round(mean(ventes$ca, na.rm = TRUE), 2), "€\n")
cat("CA médian   :", round(median(ventes$ca, na.rm = TRUE), 2), "€\n")
cat("CA min/max  :", round(min(ventes$ca, na.rm = TRUE), 2), 
    "/", round(max(ventes$ca, na.rm = TRUE), 2), "€\n")

# ── 8. Répartition par catégorie et région ────────────────────
cat("\n=== TRANSACTIONS PAR CATÉGORIE ===\n")
print(table(ventes$categorie))

cat("\n=== TRANSACTIONS PAR RÉGION ===\n")
print(table(ventes$region))

cat("\n=== PROMOTIONS ===\n")
print(table(ventes$promotion))

