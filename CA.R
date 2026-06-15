# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q10 - Carte de chaleur CA moyen par jour semaine et mois
# ============================================================

library(dplyr)
library(ggplot2)

# ── 1. Extraction jour semaine et mois ───────────────────────
ventes$jour_sem <- weekdays(ventes$date)
ventes$mois_num <- as.integer(format(ventes$date, "%m"))
ventes$mois_nom <- format(ventes$date, "%b")

# Ordre des jours
ordre_jours <- c("lundi", "mardi", "mercredi", 
                 "jeudi", "vendredi", "samedi", "dimanche")
ventes$jour_sem <- factor(ventes$jour_sem, levels = ordre_jours)

# Ordre des mois
ordre_mois <- c("janv.","févr.","mars","avr.","mai","juin",
                "juil.","août","sept.","oct.","nov.","déc.")
ventes$mois_nom <- factor(ventes$mois_nom, levels = ordre_mois)

# ── 2. Agrégation CA moyen ───────────────────────────────────
heatmap_data <- ventes %>%
  filter(!is.na(ca)) %>%
  group_by(jour_sem, mois_nom) %>%
  summarise(ca_moyen = mean(ca, na.rm = TRUE), .groups = "drop")

# ── 3. Carte de chaleur ───────────────────────────────────────
ggplot(heatmap_data, aes(x = mois_nom, y = jour_sem, fill = ca_moyen)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_text(aes(label = round(ca_moyen, 0)), size = 3, color = "white") +
  scale_fill_viridis_c(option = "C", name = "CA moyen (€)") +
  theme_minimal() +
  theme(
    plot.title  = element_text(face = "bold", size = 13),
    axis.text.x = element_text(angle = 45, hjust = 1)
  ) +
  labs(
    title    = "CA moyen par jour de la semaine et par mois",
    subtitle = "Créneaux les plus performants (2023-2024)",
    x        = "Mois",
    y        = "Jour de la semaine"
  )