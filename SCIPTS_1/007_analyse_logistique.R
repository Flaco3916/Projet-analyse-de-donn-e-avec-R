

# creation de la colonne de lailivraison 
donnees_completes <- donnees_completes %>%
  mutate(delai_livraison_jours = as.numeric(delai_livraison))

# calcul du delai moyen de livraison
delai_moyen_global <- donnees_completes %>%
  summarise(
    Delai_Moyen_Global = mean(delai_livraison_jours, na.rm = TRUE),
    Delai_Median_Global = median(delai_livraison_jours, na.rm = TRUE),
    .groups = 'drop'
  )

# Exportation
exporter_tableau(delai_moyen_global, "5a_delai_moyen_global")
 
#distribution des delais de livraison
distribution_delais <- donnees_completes %>%
  group_by(delai_livraison_jours) %>%
  summarise(
    Nb_Transactions = n(),
    .groups = 'drop'
  ) %>%
  arrange(delai_livraison_jours)

# Exportation
exporter_tableau(distribution_delais, "5b_distribution_delais")

# delai selon la region
delais_par_region <- donnees_completes %>%
  group_by(region) %>%
  summarise(
    Delai_Moyen = mean(delai_livraison_jours, na.rm = TRUE),
    Nb_Transactions = n(),
    .groups = 'drop'
  ) %>%
  arrange(desc(Delai_Moyen))

# Exportation
exporter_tableau(delais_par_region, "5c_delais_par_region")

# delai selon la categorie de produit 
delais_par_categorie <- donnees_completes %>%
  group_by(categorie) %>%
  summarise(
    Delai_Moyen = mean(delai_livraison_jours, na.rm = TRUE),
    Nb_Transactions = n(),
    .groups = 'drop'
  ) %>%
  arrange(desc(Delai_Moyen))

# Exportation
exporter_tableau(delais_par_categorie, "5d_delais_par_categorie")

#identification des problemes de logistique
# Calcul des seuils statistiques pour l'identification
delai_moyen <- mean(donnees_completes$delai_livraison_jours, na.rm = TRUE)
delai_ecart_type <- sd(donnees_completes$delai_livraison_jours, na.rm = TRUE)
seuil_anomalie <- delai_moyen + (2 * delai_ecart_type)

message(paste("Seuil d'anomalie (Moyenne + 2 E.T.):", round(seuil_anomalie, 2), "jours"))

problemes_logistiques <- donnees_completes %>%
  filter(delai_livraison_jours > seuil_anomalie) %>%
  # Sélection des colonnes pertinentes pour l'enquête
  select(
    transaction_id, date, region, categorie, delai_livraison_jours,
    statut_livraison, nom_produit, nom_vendeur
  ) %>%
  arrange(desc(delai_livraison_jours))

# Exportation
exporter_tableau(problemes_logistiques, "5e_problemes_logistiques_longs")

#repartition selon le statue de livraison
taux_livraison_reussie <- donnees_completes %>%
  mutate(
    Succes_Livraison = ifelse(statut_livraison == "Livré", 1, 0),
    Echec_Livraison = ifelse(statut_livraison %in% c("Annulé", "Retourné"), 1, 0)
  ) %>%
  summarise(
    Total_Transactions = n(),
    Nb_Livre = sum(Succes_Livraison),
    Nb_Echec_Annule = sum(Echec_Livraison),
    Taux_Reussite_Pct = (Nb_Livre / (Nb_Livre + Nb_Echec_Annule)) * 100,
    .groups = 'drop'
  )

# Exportation
exporter_tableau(taux_livraison_reussie, "5f_taux_livraison_reussie")


# taux d'annulation moyen pour les differentes tranches de delai de livraison
# Création de tranches de délai (ex: 0-3 jours, 4-7 jours, 8+ jours)
correlation_delai_annulation <- donnees_completes %>%
  mutate(
    Tranche_Delai = case_when(
      delai_livraison_jours <= 3 ~ "1. Rapide (<= 3 jours)",
      delai_livraison_jours <= 7 ~ "2. Standard (4-7 jours)",
      TRUE ~ "3. Lent (> 7 jours)"
    ),
    Est_Annule = ifelse(statut_livraison == "Annulé", 1, 0)
  ) %>%
  group_by(Tranche_Delai) %>%
  summarise(
    Nb_Transactions = n(),
    Nb_Annule = sum(Est_Annule),
    Taux_Annulation_Pct = (Nb_Annule / Nb_Transactions) * 100,
    .groups = 'drop'
  ) %>%
  arrange(Tranche_Delai)

# Exportation
exporter_tableau(correlation_delai_annulation, "5g_correlation_delai_annulation")