# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q16 - Fonction resume_region()
# ============================================================

library(dplyr)

# ── 1. Définition de la fonction ─────────────────────────────
resume_region <- function(data, reg) {
  
  # Filtrer la région
  data_reg <- data %>% filter(region == reg)
  
  if (nrow(data_reg) == 0) {
    stop(paste("Région introuvable :", reg))
  }
  
  # CA total
  ca_total <- sum(data_reg$ca, na.rm = TRUE)
  
  # Produit le plus vendu
  produit_top <- data_reg %>%
    group_by(produit) %>%
    summarise(total_qte = sum(quantite, na.rm = TRUE),
              .groups = "drop") %>%
    arrange(desc(total_qte)) %>%
    slice(1) %>%
    pull(produit)
  
  # Nombre de clients uniques
  nb_clients <- n_distinct(data_reg$client_id)
  
  return(list(
    region     = reg,
    ca_total   = round(ca_total, 2),
    produit_top = produit_top,
    nb_clients = nb_clients
  ))
}

# ── 2. Test sur chaque région avec boucle for ────────────────
regions <- levels(ventes$region)
resultats_regions <- list()

for (reg in regions) {
  resultats_regions[[reg]] <- resume_region(ventes, reg)
}

# ── 3. Affichage des résultats ────────────────────────────────
cat("=== RÉSUMÉ PAR RÉGION ===\n\n")
for (reg in regions) {
  r <- resultats_regions[[reg]]
  cat(sprintf("📍 %s\n", r$region))
  cat(sprintf("   CA total       : %s €\n", format(r$ca_total, big.mark = " ")))
  cat(sprintf("   Produit top    : %s\n", r$produit_top))
  cat(sprintf("   Clients uniques: %d\n\n", r$nb_clients))
}