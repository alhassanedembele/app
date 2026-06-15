# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q12 - Transformation format large et long avec tidyr
# ============================================================

library(dplyr)
library(tidyr)

# ── 1. Tableau de base (résumé Q11) ──────────────────────────
tableau_base <- ventes %>%
  group_by(region, categorie) %>%
  summarise(ca_total = round(sum(ca, na.rm = TRUE), 2),
            .groups = "drop")

cat("=== FORMAT LONG (original) ===\n")
print(tableau_base)

# ── 2. Passage en format LARGE ────────────────────────────────
tableau_large <- tableau_base %>%
  pivot_wider(names_from  = categorie,
              values_from = ca_total,
              names_prefix = "CA_cat_")

cat("\n=== FORMAT LARGE (une ligne par région) ===\n")
print(tableau_large)

# ── 3. Retour en format LONG ──────────────────────────────────
tableau_long <- tableau_large %>%
  pivot_longer(cols      = starts_with("CA_cat_"),
               names_to  = "categorie",
               values_to = "ca_total",
               names_prefix = "CA_cat_")

cat("\n=== RETOUR FORMAT LONG ===\n")
print(tableau_long)

# ── 4. Explication des formats ────────────────────────────────
cat("\n=== INTÉRÊT DES FORMATS ===\n")
cat("FORMAT LARGE : une ligne par région, une colonne par catégorie\n")
cat("  → Utile pour : comparaisons visuelles, matrices, exports Excel\n\n")
cat("FORMAT LONG  : une ligne par combinaison région/catégorie\n")
cat("  → Utile pour : ggplot2, analyses statistiques, group_by\n")