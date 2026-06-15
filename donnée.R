# ============================================================
#  simuler_donnees.R
#  Génère le fichier ventes.csv pour le projet L2 Big Data
# ============================================================

set.seed(42)   # reproductibilité

# ── Paramètres ───────────────────────────────────────────────
n           <- 2000
date_debut  <- as.Date("2023-01-01")
date_fin    <- as.Date("2024-12-31")

produits <- c(
  "Ordinateur", "Tablette", "Smartphone",
  "Imprimante", "Clavier", "Souris",
  "Écran", "Casque", "Webcam"
)

produit_cat <- c(
  Ordinateur = "A", Tablette    = "A", Smartphone = "A",
  Imprimante = "B", Clavier     = "B", Souris     = "B",
  Écran      = "C", Casque      = "C", Webcam     = "C"
)

regions   <- c("Nord", "Sud", "Est", "Ouest")
n_clients <- 300

# ── Génération des variables ──────────────────────────────────

# ✅ CORRECTION : poids calculés depuis les vraies dates (gère bissextile)
dates_possibles <- seq(date_debut, date_fin, by = "day")
mois_poids <- c(0.06, 0.05, 0.07, 0.07, 0.08, 0.08,
                0.07, 0.07, 0.08, 0.09, 0.10, 0.18)
mois_dates  <- as.integer(format(dates_possibles, "%m"))
poids_jours <- mois_poids[mois_dates]
poids_jours <- poids_jours / sum(poids_jours)
dates <- sample(dates_possibles, n, replace = TRUE, prob = poids_jours)

# Produits et catégories
produit   <- sample(produits, n, replace = TRUE)
categorie <- produit_cat[produit]
names(categorie) <- NULL

# Prix unitaire
prix_base     <- ifelse(categorie == "A", 600,
                        ifelse(categorie == "B", 120, 250))
prix_unitaire <- round(pmax(10, rnorm(n, mean = prix_base, sd = prix_base * 0.25)), 2)

# Quantité
quantite <- ifelse(
  categorie == "B",
  sample(1:10, n, replace = TRUE, prob = c(0.05,0.1,0.15,0.15,0.15,0.12,0.1,0.08,0.06,0.04)),
  sample(1:5,  n, replace = TRUE)
)

# Région
region <- sample(regions, n, replace = TRUE, prob = c(0.3, 0.2, 0.2, 0.3))

# Clients
client_id <- paste0("CLI", sprintf("%03d", sample(1:n_clients, n, replace = TRUE)))

# Promotion
proba_promo <- ifelse(categorie == "A", 0.20,
                      ifelse(categorie == "B", 0.35, 0.30))
promotion <- ifelse(runif(n) < proba_promo, "Oui", "Non")

# ── Assemblage ────────────────────────────────────────────────
ventes <- data.frame(
  date          = format(dates, "%Y-%m-%d"),
  produit       = produit,
  categorie     = categorie,
  prix_unitaire = prix_unitaire,
  quantite      = quantite,
  region        = region,
  client_id     = client_id,
  promotion     = promotion,
  stringsAsFactors = FALSE
)

ventes <- ventes[order(ventes$date), ]
rownames(ventes) <- NULL

# Valeurs manquantes (~1 %)
idx_na_prix <- sample(1:n, size = round(n * 0.01))
idx_na_qty  <- sample(1:n, size = round(n * 0.005))
ventes$prix_unitaire[idx_na_prix] <- NA
ventes$quantite[idx_na_qty]       <- NA

# ── Export ────────────────────────────────────────────────────
write.csv(ventes, "ventes.csv", row.names = FALSE, fileEncoding = "UTF-8")

cat("✅ Fichier ventes.csv généré avec succès !\n")
cat("   Lignes    :", nrow(ventes), "\n")
cat("   Colonnes  :", paste(names(ventes), collapse = ", "), "\n")
cat("   Période   :", min(ventes$date), "→", max(ventes$date), "\n")
cat("   Clients   :", length(unique(ventes$client_id)), "\n")

