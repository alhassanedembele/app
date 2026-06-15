# ============================================================
#  Q2 - Chiffre d'affaires mensuel par région + saisonnalité
# ============================================================
# Chargement des données (obligatoire si nouveau script)
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

library(dplyr)
library(ggplot2)

# ── 1. Calcul du CA mensuel par région ───────────────────────
ventes$mois <- format(ventes$date, "%Y-%m")
ventes$mois_num <- as.integer(format(ventes$date, "%m"))

ca_mensuel <- ventes %>%
  group_by(mois, mois_num, region) %>%
  summarise(ca = sum(ca, na.rm = TRUE), .groups = "drop")

cat("=== CA MENSUEL PAR RÉGION (extrait) ===\n")
print(head(ca_mensuel, 12))

# ── 2. Visualisation ──────────────────────────────────────────
ggplot(ca_mensuel, aes(x = mois, y = ca, color = region, group = region)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Évolution du CA mensuel par région",
       x = "Mois", y = "CA (€)", color = "Région")

# ── 3. Test de saisonnalité ───────────────────────────────────
# Vérification conditions ANOVA : normalité par groupe
cat("\n=== TEST DE NORMALITÉ PAR MOIS (Shapiro-Wilk) ===\n")
normalite <- ventes %>%
  group_by(mois_num) %>%
  summarise(p_value = shapiro.test(ca)$p.value, .groups = "drop")
print(normalite)

# Si p < 0.05 pour certains mois → non normal → Kruskal-Wallis
cat("\n=== TEST DE KRUSKAL-WALLIS (saisonnalité) ===\n")
kruskal_result <- kruskal.test(ca ~ mois_num, data = ventes)
print(kruskal_result)

if (kruskal_result$p.value < 0.05) {
  cat("\n✅ p <", round(kruskal_result$p.value, 4),
      "→ Différence significative entre les mois : SAISONNALITÉ CONFIRMÉE\n")
} else {
  cat("\n❌ p =", round(kruskal_result$p.value, 4),
      "→ Pas de saisonnalité significative détectée\n")
}

# ── 4. CA moyen par mois (tous régions confondues) ───────────
ca_par_mois <- ventes %>%
  group_by(mois_num) %>%
  summarise(ca_moyen = mean(ca, na.rm = TRUE), .groups = "drop")

cat("\n=== CA MOYEN PAR MOIS ===\n")
print(ca_par_mois)

