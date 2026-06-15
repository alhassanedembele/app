# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q19 - Simulation Monte-Carlo
# ============================================================

set.seed(123)

# ── 1. Paramètres ─────────────────────────────────────────────
prix_moyen <- mean(ventes$prix_unitaire, na.rm = TRUE)
prix_sd    <- sd(ventes$prix_unitaire,   na.rm = TRUE)

cat("Prix moyen :", round(prix_moyen, 2), "€\n")
cat("Écart-type :", round(prix_sd, 2), "€\n")

# ── 2. Simulation ─────────────────────────────────────────────
n_simulations  <- 1000
n_transactions <- 100
moyennes_ca    <- numeric(n_simulations)

for (i in 1:n_simulations) {
  prix_sim    <- pmax(rnorm(n_transactions, prix_moyen, prix_sd), 10)
  qte_sim     <- round(runif(n_transactions, 1, 10))
  moyennes_ca[i] <- mean(prix_sim * qte_sim)
}

# ── 3. Intervalle de confiance ────────────────────────────────
ic_inf  <- quantile(moyennes_ca, 0.025)
ic_sup  <- quantile(moyennes_ca, 0.975)
moy_sim <- mean(moyennes_ca)

cat("\nCA moyen simulé  :", round(moy_sim, 2), "€\n")
cat("IC 95% [", round(ic_inf, 2), "€ ;", round(ic_sup, 2), "€ ]\n")

# ── 4. Visualisation ──────────────────────────────────────────
hist(moyennes_ca, breaks = 50, freq = FALSE,
     col    = "#3498db50", border = "white",
     main   = "Distribution des CA moyens simulés (Monte-Carlo)",
     xlab   = "CA moyen (€)", ylab = "Densité")

lines(density(moyennes_ca), col = "#e74c3c", lwd = 2)
abline(v = ic_inf,  col = "#e67e22", lwd = 2, lty = 2)
abline(v = ic_sup,  col = "#e67e22", lwd = 2, lty = 2)
abline(v = moy_sim, col = "#27ae60", lwd = 2)

legend("topright",
       legend = c("Densité", "Moyenne", "IC 95%"),
       col    = c("#e74c3c", "#27ae60", "#e67e22"),
       lwd = 2, lty = c(1, 1, 2))