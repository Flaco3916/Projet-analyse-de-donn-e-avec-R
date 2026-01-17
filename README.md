1\. Introduction et Objectifs du Projet

Ce projet vise à analyser les données transactionnelles d'une entreprise E-commerce sur la période 2023-2024. L'analyse, réalisée sous R, suit une démarche structurée de bout-en-bout : de l'importation des données brutes à la génération des livrables (tableaux et graphiques).



 Objectifs Stratégiques

Évaluer la performance des ventes, des produits et des régions.



Identifier les leviers de rentabilité (marge) et les risques de concentration (produits/régions).



Segmenter la clientèle et proposer des stratégies d'optimisation commerciale.



Fournir une prévision du Chiffre d'Affaires (CA) pour le trimestre à venir.



2\. Structure du Projet

Le projet respecte une architecture standard et modulaire pour garantir la reproductibilité et la clarté du flux de travail.



mon\_projet\_2/

├── data/

│   ├── raw/

│   │   ├── transactions.csv      # Données de base sur les transactions

│   │   ├── clients.csv           # Informations sur les segments clients

│   │   ├── vendeurs.csv          # Détails des performances de la force de vente

│   │   └── produits.json         # Catalogue et marges des produits (format JSON)

│   └── processed/

│       └── donnees\_fusionnees.csv # Dataset complet après nettoyage et fusion (output de 01\_import\_nettoyage.R)

├── scripts/

│   ├── 00\_fonctions.R             # Définitions des fonctions utilitaires (lire\_csv, lire\_json, sauvegarder\_graphique, etc.)

│   ├── 01\_import\_nettoyage.R      # Script pour l'importation, le nettoyage, le feature engineering et la fusion des données

│   ├── 02\_analyse\_ventes.R        # Calculs des tendances temporelles et des métriques de vente globales

│   ├── 03\_analyse\_produits.R      # Analyse de la rentabilité (marge) et du CA par catégorie/produit

│   ├── 04\_analyse\_clients.R       # Étude de la segmentation client, des régions et de la performance des vendeurs

│   └── 05\_visualisations.R        # Script pour générer les 6 graphiques finaux (output PNG)

├── output/

│   ├── figures/                   # Livrables : Graphiques d'analyse (.png)

│   │   ├── 01\_evolution\_ca.png

│   │   └── 02\_ca\_categories.png (etc., jusqu'à 6 figures)

│   └── tables/                    # Livrables : Tableaux de résultats statistiques (.csv)

│       ├── top\_produits.csv

│       └── ca\_par\_region.csv (etc., tous les résultats des 6 analyses)

├── rapport.pdf                    # Document final : Analyse, Discussion et Recommandations (10 pages)

└── README.md      # Ce fichier



3\. Guide d'Exécution et Reproducibilité

🛠️ Prérequis Logiciels

R (version 4.0.0 ou supérieure recommandée).



RStudio (IDE recommandé pour l'exécution des scripts).



 Librairies R Requises

Le projet utilise les packages suivants. Ils doivent être installés et chargés dans la session pour assurer le bon fonctionnement du code.



tidyverse (pour dplyr, ggplot2, etc.)



jsonlite (pour l'importation de produits.json)



lubridate (pour le travail sur les dates et la saisonnalité)



janitor (optionnel, si utilisé pour le nettoyage des noms de colonnes)



R



install.packages(c("tidyverse", "jsonlite", "lubridate"))



Lancement du Projet

L'exécution du projet se fait de manière centralisée via le script main.R.



Définir le Répertoire de Travail (WD) : Ouvrez RStudio et ouvrez le fichier main.R. Le répertoire de travail doit être défini sur le dossier racine du projet (mon\_projet\_2).



Utilisez l'option RStudio : Session -> Set Working Directory -> To Source File Location.



Exécuter : Lancez le script main.R en utilisant le bouton Source (ou la commande source("main.R")).



Le script d'orchestration (main.R) garantit l'ordre d'exécution suivant :



Phase 0 : Chargement des fonctions (00\_fonctions.R) et des librairies.



Phase 1 : Nettoyage et Fusion (01\_import\_nettoyage.R).



Phase 2 : Exécution des Analyses 1 à 6 (02\_analyse\_ventes.R, 03\_analyse\_produits.R, 04\_analyse\_clients.R).



Phase 3 : Génération des Visualisations et Export des Livrables (05\_visualisations.R).



4\. Livrables Générés (Output)

Après une exécution réussie de main.R, les résultats sont accessibles dans le dossier output/ :



Dossier output/tables/ : Contient des tableaux détaillés (CSV) pour chaque analyse (ex: top\_produits.csv, ca\_par\_region.csv, prediction\_ca.csv).



Dossier output/figures/ : Contient les six visualisations requises (PNG haute résolution).



rapport.pdf : Document final contenant le résumé exécutif, la méthodologie, l'interprétation des résultats (basée sur les tables et figures), et les recommandations stratégiques.



5\. Contact

Auteur : JEUDINOR Lovenson       Date : mardi 9 decembre 2025

