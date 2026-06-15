# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q14 - Clients ayant acheté dans toutes les régions
# ============================================================

library(dplyr)

# Nombre total de régions
nb_regions <- n_distinct(ventes$region)
cat("Nombre de régions :", nb_regions, "\n")

# ── Clients présents dans toutes les régions ─────────────────
clients_all_regions <- ventes %>%
  group_by(client_id) %>%
  summarise(nb_regions_visitees = n_distinct(region),
            .groups = "drop") %>%
  filter(nb_regions_visitees == nb_regions)

cat("\n=== CLIENTS AYANT ACHETÉ DANS LES", nb_regions, "RÉGIONS ===\n")
cat("Nombre de clients :", nrow(clients_all_regions), "\n")
print(clients_all_regions)

# ── Détail de leurs achats ────────────────────────────────────
detail <- ventes %>%
  filter(client_id %in% clients_all_regions$client_id) %>%
  group_by(client_id, region) %>%
  summarise(ca_total = round(sum(ca, na.rm = TRUE), 2),
            nb_achats = n(),
            .groups = "drop") %>%
  arrange(client_id, region)

cat("\n=== DÉTAIL PAR CLIENT ET RÉGION ===\n")
print(detail, n = 20)