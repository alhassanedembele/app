# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q8 - Nuage de points CA vs quantité par région + loess
# ============================================================

library(ggplot2)
library(plotly)

# ── 1. Données nettoyées ──────────────────────────────────────
ventes_clean <- ventes[!is.na(ventes$ca) & !is.na(ventes$quantite), ]

# ── 2. Graphique ggplot2 ──────────────────────────────────────
p <- ggplot(ventes_clean, 
            aes(x = quantite, y = ca, 
                color = categorie,
                text = paste("Produit:", produit,
                             "<br>Région:", region,
                             "<br>Quantité:", quantite,
                             "<br>CA:", round(ca, 2), "€"))) +
  geom_point(alpha = 0.5, size = 1.5) +
  geom_smooth(method = "loess", se = TRUE, 
              color = "black", linewidth = 0.8) +
  facet_wrap(~ region, nrow = 2) +
  scale_color_viridis_d(option = "D", name = "Catégorie") +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal() +
  theme(
    plot.title   = element_text(face = "bold", size = 13),
    strip.text   = element_text(face = "bold", size = 11)
  ) +
  labs(
    title    = "CA en fonction de la quantité par région",
    subtitle = "Courbe de tendance loess",
    x        = "Quantité vendue",
    y        = "CA (€)"
  )

# ── 3. Version interactive ────────────────────────────────────
ggplotly(p, tooltip = "text")