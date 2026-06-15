# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q17 - Fonction test_normalite()
# ============================================================

# ── 1. Définition de la fonction ─────────────────────────────
test_normalite <- function(x, nom_var = "variable") {
  
  # Nettoyage
  x_clean <- x[!is.na(x)]
  
  # Shapiro-Wilk (max 5000 obs)
  if (length(x_clean) > 5000) {
    x_clean <- sample(x_clean, 5000)
    cat("⚠️  Échantillon réduit à 5000 obs pour Shapiro-Wilk\n")
  }
  
  test <- shapiro.test(x_clean)
  
  cat(sprintf("=== TEST DE NORMALITÉ : %s ===\n", nom_var))
  cat(sprintf("   W        : %.4f\n", test$statistic))
  cat(sprintf("   p-value  : %.6f\n", test$p.value))
  
  if (test$p.value < 0.05) {
    cat("   ⚠️  AVERTISSEMENT : distribution NON normale (p < 0.05)\n")
    cat("   → Utiliser des tests non paramétriques\n\n")
    
    # Histogramme avec courbe de densité
    hist(x_clean,
         breaks = 40,
         freq   = FALSE,
         col    = "#3498db80",
         border = "white",
         main   = paste("Distribution de", nom_var),
         xlab   = nom_var,
         ylab   = "Densité")
    
    lines(density(x_clean, na.rm = TRUE),
          col = "#e74c3c", lwd = 2)
    
    legend("topright",
           legend = c("Histogramme", "Densité"),
           fill   = c("#3498db80", NA),
           lty    = c(NA, 1),
           col    = c(NA, "#e74c3c"),
           lwd    = c(NA, 2),
           border = NA)
  } else {
    cat("   ✅ Distribution normale (p >= 0.05)\n\n")
  }
  
  return(invisible(test))
}

# ── 2. Application sur prix_unitaire ─────────────────────────
test_normalite(ventes$prix_unitaire, "prix_unitaire")

# ── 3. Application sur ca et quantite ────────────────────────
test_normalite(ventes$ca, "ca")
test_normalite(ventes$quantite, "quantite")