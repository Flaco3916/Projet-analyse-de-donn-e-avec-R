# Definition du repertoire du projet
setwd("C:/Mon_Projet_2_1")
getwd()


# Ce script est le point d'entrée unique du projet. 
# Il orchestre l'exécution séquentielle des étapes d'analyse.
# =============================================================================

# Créer les dossiers de sortie si non existants
if (!dir.exists("DATA_1/processed_1")) { dir.create("DATA_1/processed_1", recursive = TRUE) }
if (!dir.exists("OUTPUTS_1/FIGURES_1")) { dir.create("OUTPUTS_1/FIGURES_1", recursive = TRUE) }
if (!dir.exists("OUTPUTS_1/TABLES_1")) { dir.create("OUTPUTS_1/TABLES_1", recursive = TRUE) }
message("✓ Structure des dossiers de sortie assurée.")

# chargement de l'ensemble des fonctions
source("C:/Mon_Projet_2_1/SCIPTS_1/000_fontions.R")


# chargement de l'emsemble des donnees nettoyees
source("C:/Mon_Projet_2_1/SCIPTS_1/001_import_nettoyage.R")

#chargement des analyses de ventes
source("C:/Mon_Projet_2_1/SCIPTS_1/002_analyse_ventes.R")

# chargement de l'analyse des produits 
source("C:/Mon_Projet_2_1/SCIPTS_1/003_analyse_produits.R")

#chargement de l'analyse des clients
source("C:/Mon_Projet_2_1/SCIPTS_1/004_analyse_clients.R")

source("C:/Mon_Projet_2_1/SCIPTS_1/006_performance_vendeurs.R")

source("C:/Mon_Projet_2_1/SCIPTS_1/007_analyse_logistique.R")

source("C:/Mon_Projet_2_1/SCIPTS_1/008_previsions.R")

#chargement de l'ensemble des visualisations
source("C:/Mon_Projet_2_1/SCIPTS_1/005_visualisations.R")