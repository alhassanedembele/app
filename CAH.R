# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q4 - Classification Ascendante Hiérarchique (CAH)
# ============================================================

library(dplyr)

# ── 1. Agrégation par client ──────────────────────────────────
clients <- ventes %>%
  group_by(client_id) %>%
  summarise(
    montant_total  = sum(ca, na.rm = TRUE),
    nb_transactions = n(),
    diversite_cat  = n_distinct(categorie),
    .groups = "drop"
  )

cat("=== PROFIL CLIENTS (extrait) ===\n")
print(head(clients))

# ── 2. Normalisation des variables ───────────────────────────
clients_scale <- scale(clients[, -1])  # exclure client_id
rownames(clients_scale) <- clients$client_id

# ── 3. Matrice de distances + CAH ────────────────────────────
dist_matrix <- dist(clients_scale, method = "euclidean")
cah         <- hclust(dist_matrix, method = "ward.D2")

# ── 4. Dendrogramme ───────────────────────────────────────────
plot(cah, 
     main = "Dendrogramme - CAH clients",
     xlab = "Clients", ylab = "Hauteur",
     labels = FALSE, hang = -1)
rect.hclust(cah, k = 4, border = c("red","blue","green","orange"))

# ── 5. Découpe en 4 groupes ───────────────────────────────────
clients$cluster <- as.factor(cutree(cah, k = 4))

# ── 6. Description des clusters ───────────────────────────────
cat("\n=== PROFIL MOYEN PAR CLUSTER ===\n")
profil <- clients %>%
  group_by(cluster) %>%
  summarise(
    nb_clients      = n(),
    montant_moyen   = round(mean(montant_total), 2),
    transactions_moy = round(mean(nb_transactions), 1),
    diversite_moy   = round(mean(diversite_cat), 2),
    .groups = "drop"
  )
print(profil)