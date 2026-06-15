# Chargement des données
ventes <- read.csv("ventes.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
ventes$date      <- as.Date(ventes$date)
ventes$categorie <- as.factor(ventes$categorie)
ventes$region    <- as.factor(ventes$region)
ventes$promotion <- as.factor(ventes$promotion)
ventes$ca        <- ventes$prix_unitaire * ventes$quantite

# ============================================================
#  Q18 - Fonction boxplot_categorie() - version simplifiée
# ============================================================

boxplot_categorie <- function(var, nom_fichier = NULL) {
  
  if (!var %in% names(ventes)) stop(paste("Variable introuvable :", var))
  if (is.null(nom_fichier)) nom_fichier <- paste0("boxplot_", var, ".png")
  
  regions  <- levels(ventes$region)
  couleurs <- c("#3498db", "#e74c3c", "#2ecc71", "#f39c12")
  
  # Sauvegarde PNG uniquement
  png(nom_fichier, width = 1400, height = 600, res = 120)
  par(mfrow = c(1, 4), mar = c(4, 4, 3, 1))
  
  for (i in seq_along(regions)) {
    reg      <- regions[i]
    data_reg <- ventes[ventes$region == reg, ]
    boxplot(data_reg[[var]] ~ data_reg$categorie,
            main   = paste("Région :", reg),
            xlab   = "Catégorie",
            ylab   = var,
            col    = couleurs[i],
            border = "gray30")
  }
  
  par(mfrow = c(1, 1))
  dev.off()
  
  cat(sprintf("✅ Sauvegardé : %s\n", nom_fichier))
}

# ── Tests ─────────────────────────────────────────────────────
boxplot_categorie("prix_unitaire")
boxplot_categorie("ca")