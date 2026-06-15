# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q15 - Variable performance avec case_when
# ============================================================

library(dplyr)

# ── 1. Création de la variable performance ───────────────────
ventes <- ventes %>%
  mutate(performance = case_when(
    ca < 100              ~ "Faible",
    ca >= 100 & ca <= 500 ~ "Moyen",
    ca > 500              ~ "Élevé",
    is.na(ca)             ~ NA_character_
  ))

cat("=== RÉPARTITION GLOBALE DE LA PERFORMANCE ===\n")
print(table(ventes$performance, useNA = "ifany"))

# ── 2. Répartition en % par région ───────────────────────────
repartition <- ventes %>%
  filter(!is.na(performance)) %>%
  group_by(region, performance) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(region) %>%
  mutate(pourcentage = round(n / sum(n) * 100, 1)) %>%
  arrange(region, desc(pourcentage))

cat("\n=== RÉPARTITION (%) PAR RÉGION ===\n")
print(repartition)

# ── 3. Tableau croisé lisible ─────────────────────────────────
tableau_croise <- repartition %>%
  select(region, performance, pourcentage) %>%
  tidyr::pivot_wider(names_from  = performance,
                     values_from = pourcentage,
                     values_fill = 0)

cat("\n=== TABLEAU CROISÉ (%) ===\n")
print(tableau_croise)