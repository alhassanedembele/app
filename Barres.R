# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q6 - Diagramme en barres empilées CA par mois et catégorie
# ============================================================

library(dplyr)
library(ggplot2)

# ── 1. Agrégation CA par mois et catégorie ───────────────────
ca_mois_cat <- ventes %>%
  mutate(mois = format(date, "%Y-%m")) %>%
  group_by(mois, categorie) %>%
  summarise(ca = sum(ca, na.rm = TRUE), .groups = "drop")

# ── 2. Graphique barres empilées ─────────────────────────────
ggplot(ca_mois_cat, aes(x = mois, y = ca, fill = categorie)) +
  geom_bar(stat = "identity") +
  scale_fill_viridis_d(option = "D", name = "Catégorie") +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal() +
  theme(
    axis.text.x  = element_text(angle = 45, hjust = 1, size = 8),
    plot.title   = element_text(face = "bold", size = 14),
    legend.position = "right"
  ) +
  labs(
    title    = "Chiffre d'affaires mensuel par catégorie",
    subtitle = "Période 2023-2024",
    x        = "Mois",
    y        = "CA (€)"
  )

