# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q5 - Analyse en Composantes Principales (ACP)
# ============================================================

library(dplyr)
library(FactoMineR)
library(factoextra)

# ── 1. Agrégation par région ──────────────────────────────────
region_agg <- ventes %>%
  group_by(region) %>%
  summarise(
    ca_total       = sum(ca, na.rm = TRUE),
    prix_moyen     = mean(prix_unitaire, na.rm = TRUE),
    quantite_moy   = mean(quantite, na.rm = TRUE),
    nb_transactions = n(),
    nb_clients     = n_distinct(client_id),
    taux_promo     = mean(promotion == "Oui", na.rm = TRUE),
    .groups = "drop"
  )

cat("=== DONNÉES PAR RÉGION ===\n")
print(region_agg)

# ── 2. ACP ───────────────────────────────────────────────────
acp_data <- as.data.frame(region_agg[, -1])
rownames(acp_data) <- region_agg$region

acp <- PCA(acp_data, scale.unit = TRUE, graph = FALSE)

# ── 3. Variance expliquée ─────────────────────────────────────
cat("\n=== VARIANCE EXPLIQUÉE ===\n")
print(acp$eig)

# ── 4. Contributions des variables ───────────────────────────
cat("\n=== CONTRIBUTIONS AUX AXES ===\n")
print(acp$var$contrib)

# ── 5. Graphiques ─────────────────────────────────────────────
# Cercle des corrélations
fviz_pca_var(acp,
             col.var = "contrib",
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             title = "ACP - Cercle des corrélations")

# Carte des individus (régions)
fviz_pca_ind(acp,
             repel = TRUE,
             col.ind = "cos2",
             gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
             title = "ACP - Position des régions")

