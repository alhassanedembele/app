# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q11 - Tableau résumé par région et catégorie avec dplyr
# ============================================================

library(dplyr)

# ── 1. Tableau résumé ─────────────────────────────────────────
tableau_resume <- ventes %>%
  group_by(region, categorie) %>%
  summarise(
    ca_total        = round(sum(ca, na.rm = TRUE), 2),
    prix_moyen      = round(mean(prix_unitaire, na.rm = TRUE), 2),
    nb_transactions = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(ca_total))

cat("=== TABLEAU RÉSUMÉ PAR RÉGION ET CATÉGORIE ===\n")
print(tableau_resume, n = Inf)

# ── 2. Top 3 régions par CA ───────────────────────────────────
cat("\n=== TOP RÉGIONS ===\n")
top_regions <- ventes %>%
  group_by(region) %>%
  summarise(ca_total = round(sum(ca, na.rm = TRUE), 2),
            .groups = "drop") %>%
  arrange(desc(ca_total))
print(top_regions)

# ── 3. Top 3 catégories par CA ────────────────────────────────
cat("\n=== TOP CATÉGORIES ===\n")
top_cat <- ventes %>%
  group_by(categorie) %>%
  summarise(ca_total = round(sum(ca, na.rm = TRUE), 2),
            .groups = "drop") %>%
  arrange(desc(ca_total))
print(top_cat)
