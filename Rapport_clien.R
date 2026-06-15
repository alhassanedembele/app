# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q20 - Fonction rapport_client()
# ============================================================

library(dplyr)

rapport_client <- function(id) {
  
  # ── Gestion des erreurs ──────────────────────────────────────
  if (!id %in% ventes$client_id) {
    stop(paste("❌ Client introuvable :", id))
  }
  
  # ── Filtrage du client ───────────────────────────────────────
  data_client <- ventes %>% filter(client_id == id)
  
  # ── Calculs ──────────────────────────────────────────────────
  total_depense  <- sum(data_client$ca, na.rm = TRUE)
  
  produit_favori <- data_client %>%
    group_by(produit) %>%
    summarise(n = n(), .groups = "drop") %>%
    arrange(desc(n)) %>%
    slice(1) %>% pull(produit)
  
  region_principale <- data_client %>%
    group_by(region) %>%
    summarise(n = n(), .groups = "drop") %>%
    arrange(desc(n)) %>%
    slice(1) %>% pull(region)
  
  nb_transactions <- nrow(data_client)
  
  # ── Résumé console ───────────────────────────────────────────
  cat("╔══════════════════════════════════════╗\n")
  cat(sprintf("║  RAPPORT CLIENT : %-19s║\n", id))
  cat("╠══════════════════════════════════════╣\n")
  cat(sprintf("║  Total dépensé   : %10.2f €      ║\n", total_depense))
  cat(sprintf("║  Nb transactions : %10d        ║\n", nb_transactions))
  cat(sprintf("║  Produit favori  : %-19s║\n", produit_favori))
  cat(sprintf("║  Région principale: %-18s║\n", region_principale))
  cat("╚══════════════════════════════════════╝\n\n")
  
  # ── Graphique évolution des achats ───────────────────────────
  evolution <- data_client %>%
    group_by(date) %>%
    summarise(ca_jour = sum(ca, na.rm = TRUE), .groups = "drop") %>%
    arrange(date)
  
  plot(evolution$date, evolution$ca_jour,
       type = "b", pch = 19, col = "#3498db",
       main = paste("Évolution des achats —", id),
       xlab = "Date", ylab = "CA (€)",
       lwd  = 1.5)
  abline(h = mean(evolution$ca_jour), 
         col = "#e74c3c", lty = 2, lwd = 1.5)
  legend("topright", 
         legend = c("CA journalier", "Moyenne"),
         col    = c("#3498db", "#e74c3c"),
         lwd = 2, lty = c(1, 2), pch = c(19, NA))
}

# ── Tests ─────────────────────────────────────────────────────
rapport_client("CLI002")
rapport_client("CLI050")

# Test gestion d'erreur
tryCatch(
  rapport_client("CLI999"),
  error = function(e) cat(conditionMessage(e), "\n")
)

