


#Chargemment des bibliotheques necessaires
library(ggplot2)
library(dplyr)
library(janitor)
library(tidyverse) # Charge dplyr, ggplot2, tidyr, etc.
library(jsonlite)
library(lubridate)
library(tidyr)

message("✓ Librairies essentielles chargées.")


# ------------------------------------------------------------------------------
# FONCTION 1 : Calculer le taux de croissance
#------------------------------------------------------------------------------

calculer_taux_croissance <- function(valeur_actuelle, valeur_precedente) {
  # Calcule le taux de croissance en pourcentage
  # Args:
  #   valeur_actuelle: valeur de la période actuelle
  #   valeur_precedente: valeur de la période précédente
  # Returns:
  #   Taux de croissance en pourcentage
  
  if (is.na(valeur_precedente) || valeur_precedente == 0) {
    return(NA)
  }
  
  taux <- ((valeur_actuelle - valeur_precedente) / valeur_precedente) * 100
  return(round(taux, 2))
}

# ------------------------------------------------------------------------------
# FONCTION 2 : Créer des tranches d'âge
# ------------------------------------------------------------------------------
creer_tranches_age <- function(age) {
  # Crée des catégories d'âge
  # Args:
  #   age: vecteur d'âges
  # Returns:
  #   Facteur avec les tranches d'âge
  
  tranches <- cut(age, 
                  breaks = c(0, 25, 35, 45, 55, 100),
                  labels = c("18-25", "26-35", "36-45", "46-55", "56+"),
                  include.lowest = TRUE)
  return(tranches)
}

# ------------------------------------------------------------------------------
# FONCTION 3 : Calculer des statistiques descriptives
# ------------------------------------------------------------------------------
stats_descriptives <- function(data, variable) {
  # Calcule les statistiques descriptives pour une variable
  # Args:
  #   data: dataframe
  #   variable: nom de la variable (string)
  # Returns:
  #   Liste avec les statistiques
  
  valeurs <- data[[variable]]
  
  stats <- list(
    moyenne = mean(valeurs, na.rm = TRUE),
    mediane = median(valeurs, na.rm = TRUE),
    min = min(valeurs, na.rm = TRUE),
    max = max(valeurs, na.rm = TRUE),
    ecart_type = sd(valeurs, na.rm = TRUE),
    Q1 = quantile(valeurs, 0.25, na.rm = TRUE),
    Q3 = quantile(valeurs, 0.75, na.rm = TRUE)
  )
  
  return(stats)
}

# ------------------------------------------------------------------------------
# FONCTION 4 : Exporter un tableau avec formatage
# ------------------------------------------------------------------------------
exporter_tableau <- function(data, nom_fichier, dossier = "OUTPUTS_1/TABLES_1") {
  # Exporte un dataframe en CSV
  # Args:
  #   data: dataframe à exporter
  #   nom_fichier: nom du fichier (sans extension)
  #   dossier: chemin du dossier de destination
  # Returns:
  #   Message de confirmation
  
  # Créer le dossier s'il n'existe pas
  if (!dir.exists(dossier)) {
    dir.create(dossier, recursive = TRUE)
  }
  
  # Chemin complet
  chemin <- file.path(dossier, paste0(nom_fichier, ".csv"))
  
  # Export
  write.csv(data, chemin, row.names = FALSE, fileEncoding = "UTF-8")
  
  message(paste("✓ Tableau exporté :", chemin))
  return(invisible(chemin))
}

# ------------------------------------------------------------------------------
# FONCTION 5 : Sauvegarder un graphique
# ------------------------------------------------------------------------------
sauvegarder_graphique <- function(plot, nom_fichier, 
                                  largeur = 10, hauteur = 6, 
                                  dossier = "OUTPUTS_1/FIGURES_1") {
  # Sauvegarde un graphique en haute résolution
  # Args:
  #   plot: objet ggplot
  #   nom_fichier: nom du fichier (sans extension)
  #   largeur: largeur en pouces
  #   hauteur: hauteur en pouces
  #   dossier: chemin du dossier de destination
  
  # Créer le dossier s'il n'existe pas
  if (!dir.exists(dossier)) {
    dir.create(dossier, recursive = TRUE)
  }
  
  # Chemin complet
  chemin <- file.path(dossier, paste0(nom_fichier, ".png"))
  
  # Sauvegarde
  ggsave(chemin, plot, width = largeur, height = hauteur, dpi = 300)
  
  message(paste("✓ Graphique sauvegardé :", chemin))
  return(invisible(chemin))
}

# ------------------------------------------------------------------------------
# FONCTION 6 : Formater les grands nombres
# ------------------------------------------------------------------------------
formater_nombre <- function(x, decimales = 0) {
  # Formate les nombres avec des espaces comme séparateurs de milliers
  # Args:
  #   x: nombre ou vecteur de nombres
  #   decimales: nombre de décimales
  # Returns:
  #   Chaîne formatée
  
  format(round(x, decimales), 
         big.mark = " ", 
         decimal.mark = ",", 
         scientific = FALSE)
}

# ------------------------------------------------------------------------------
# FONCTION 7 : Créer un thème personnalisé pour ggplot2
# ------------------------------------------------------------------------------
theme_ecommerce <- function() {
  # Thème personnalisé pour les graphiques
  # Returns:
  #   Objet theme ggplot2
  
  theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5),
      axis.title = element_text(size = 10, face = "bold"),
      axis.text = element_text(size = 9),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      plot.background = element_rect(fill = "white", color = NA)
    )
}

# ------------------------------------------------------------------------------
# FONCTION 8 : Calculer le panier moyen
# ------------------------------------------------------------------------------
calculer_panier_moyen <- function(donnees_completes, groupe = NULL) {
  # Calcule le panier moyen (montant moyen par transaction)
  # Args:
  #   data: dataframe avec colonne montant_total
  #   groupe: variable de regroupement (optionnelle)
  # Returns:
  #   Valeur ou dataframe avec panier moyen par groupe
  
  if (is.null(groupe)) {
    return(mean(donnees_completes$montant_total, na.rm = TRUE))
  } else {
    library(dplyr)
    data %>%
      group_by(!!sym(groupe)) %>%
      summarise(panier_moyen = mean(montant_total, na.rm = TRUE)) %>%
      arrange(desc(panier_moyen))
  }
}

# ------------------------------------------------------------------------------
# FONCTION 9 : Identifier les Top N éléments par CA
# ------------------------------------------------------------------------------
top_n_par_ca <- function(donnees_completes, group_col, n = 10) {
  # Calcule le CA total par groupe et retourne les Top N
  # Args:
  #   data: dataframe fusionné
  #   group_col: nom de la colonne par laquelle regrouper (ex: "nom_produit", "categorie")
  #   n: nombre d'éléments à retourner
  # Returns:
  #   Dataframe des Top N avec leur CA
  
  library(dplyr)
  top_n <- donnees_completes %>%
    group_by(across(all_of(group_col))) %>%
    summarise(CA = sum(montant_total, na.rm = TRUE)) %>%
    arrange(desc(CA)) %>%
    head(n)
  
  # Renommer la colonne de regroupement pour une sortie claire
  names(top_n)[1] <- "Element_Classe"
  
  return(top_n)
}

# ------------------------------------------------------------------------------
# FONCTION 10 : Calculer la Marge Brute
# ------------------------------------------------------------------------------
calculer_marge_brute <- function(donnees_completes) {
  # Calcule la Marge Brute Totale (CA - Coût d'Achat Total)
  # Nécessite les colonnes 'montant_total' (CA) et 'prix_achat', 'quantite' (pour le coût)
  
  # Calcul du coût d'achat total pour toutes les transactions
  cout_achat_total <- sum(donnees_completes$prix_achat * donnees_completes$quantite, na.rm = TRUE)
  
  # Récupération du Chiffre d'Affaires Total
  ca_total <- sum(donnees_completes$montant_total, na.rm = TRUE) 
  
  marge_totale <- ca_total - cout_achat_total
  
  return(marge_totale)
}

# ==============================================================================
# MESSAGE DE FIN
# ==============================================================================
message("✓ Fonctions utilitaires chargées avec succès!")
message("  - 8 fonctions disponibles")
message("  - Prêt pour l'analyse")

# ==============================================================================
#                                  Fin du fichier
# ==============================================================================
