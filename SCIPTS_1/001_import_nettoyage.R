# =============================================================================
#                IMPORTATION ET NETTOYAGE DES DONNEES
#  
# =============================================================================


# Importation des fichiers
transactions <- read.csv("C:/Mon_Projet_2_1/DATA_1/raw_1/transactions.csv")
clients      <- read.csv("C:/Mon_Projet_2_1/DATA_1/raw_1/clients.csv")
vendeurs     <- read.csv("C:/Mon_Projet_2_1/DATA_1/raw_1/vendeurs.csv")
produits     <- fromJSON("C:/Mon_Projet_2_1/DATA_1/raw_1/produits.json")


#==============================================================================
#            --- 3. Nettoyage et Préparation des Données ---
#============================================================================

# A) Gestion des Dates et Variables Temporelles

# Convertir la colonne de date en format Date R (pour les transactions)
transactions$date <- as.Date(transactions$date) 
# Extraction de l'année, du mois et du trimestre pour les analyses temporelles
transactions$annee <- format(transactions$date, "%Y")
transactions$mois <- format(transactions$date, "%m")
transactions$trimestre <- quarters(transactions$date) # Résultat: T1, T2, T3, T4

# Conversion de la date d'inscription des clients
clients$date_inscription <- as.Date(clients$date_inscription)

#B) Uniformisation des Noms de Colonnes

# Renommer la colonne des transactions pour plus de clarté
transactions <- transactions %>%
  rename(delai_livraison = delai_livraison_jours)

#=============================================================================
#       --- 4. Fusion des Données (Création de 'donnees_completes') ---
#=============================================================================

# Utilisation de left_join() pour s'assurer qu'aucune transaction n'est perdue
# Les jointures se font sur les clés: client_id, vendeur_id, produit_id
donnees_completes <- transactions %>%
  left_join(clients, by = "client_id") %>%
  left_join(vendeurs, by = "vendeur_id") %>%
  left_join(produits, by = "produit_id")

# Conversion de la date et création de colonnes temporelles
donnees_completes$date <- as.Date(donnees_completes$date) 
donnees_completes$annee <- format(donnees_completes$date, "%Y")
donnees_completes$mois <- format(donnees_completes$date, "%m")
donnees_completes$trimestre <- quarters(donnees_completes$date)

# Création de la tranche d'âge 
donnees_completes$tranche_age <- cut(donnees_completes$age,
                                     breaks = c(0, 25, 35, 50, 65, Inf),
                                     labels = c("18-25 ans", "26-35 ans", "36-50 ans", "51-65 ans", "+ 65 ans"),
                                     right = FALSE)

# Nettoyage simple des colonnes de prix (pour éviter les NA lors des calculs de moyenne)
donnees_completes <- donnees_completes %>%
  mutate(
    montant_total = replace_na(montant_total, 0),
    prix_unitaire = replace_na(prix_unitaire, 0),
    prix_achat = replace_na(prix_achat, 0)
  )

# ============================================================================
#                 --- 5. Finalisation et Exportation ---
# ============================================================================


# Exporter le dataframe fusionné comme livrable intermédiaire dans le dossier 'data/processed'
write.csv(donnees_completes, 
          "C:/Mon_Projet_2_1/DATA_1/processed_1/donnees_fusionnees_clean.csv", 
          row.names = FALSE)

# Rendre le dataframe disponible pour les autres scripts d'analyse (02, 03, etc.)
# C'est une méthode courante pour partager le jeu de données final entre les scripts R sourcés par main.R
assign("donnees_completes", donnees_completes, envir = .GlobalEnv)