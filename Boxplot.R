# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q7 - Boxplot interactif prix unitaire par catégorie/région
# ============================================================

library(ggplot2)
library(plotly)

# ── 1. Graphique ggplot2 ──────────────────────────────────────
p <- ggplot(ventes[!is.na(ventes$prix_unitaire), ],
            aes(x = categorie, 
                y = prix_unitaire,
                fill = promotion,
                text = paste("Région:", region,
                             "<br>Prix:", prix_unitaire, "€",
                             "<br>Produit:", produit))) +
  geom_boxplot(outlier.colour = "red", outlier.size = 1.5) +
  facet_wrap(~ region, nrow = 1) +
  scale_fill_manual(values = c("Non" = "#3498db", "Oui" = "#e74c3c"),
                    name = "Promotion") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    axis.text.x = element_text(size = 9)
  ) +
  labs(
    title = "Prix unitaire par catégorie, région et promotion",
    x     = "Catégorie",
    y     = "Prix unitaire (€)"
  )

# ── 2. Conversion interactive plotly ─────────────────────────
p_interactif <- ggplotly(p, tooltip = "text")

# ── 3. Affichage ──────────────────────────────────────────────
p_interactif