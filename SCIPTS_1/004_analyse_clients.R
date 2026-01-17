

# Vérification des seuils pour une segmentation basée sur le montant total dépensé
q85 <- quantile(donnees_completes$montant_depense_total, 0.85, na.rm = TRUE)
q40 <- quantile(donnees_completes$montant_depense_total, 0.40, na.rm = TRUE)

# Mise à jour du dataframe principal avec la nouvelle colonne segment_client
donnees_completes <- donnees_completes %>%
  mutate(
    segment_client = case_when(
      montant_depense_total >= q85 ~ "Premium",       # Top 15% des dépenses
      montant_depense_total >= q40 ~ "Standard",      # 40% - 85% des dépenses
      TRUE ~ "Occasionnel"                          # Les 40% les moins dépensiers
    )
  )

# Afficher la distribution pour vérification (optionnel)
message("Distribution des segments clients :")
print(table(donnees_completes$segment_client))


# Création du tableau de base de segmentation client pour les calculs (a à d)
stats_segmentation <- donnees_completes %>%
  group_by(segment_client) %>%
  summarise(
    CA_Segment_Total = sum(montant_total, na.rm = TRUE),
    Volume_Transactions = n_distinct(transaction_id), 
    Nb_Clients_Uniques = n_distinct(client_id),
    .groups = 'drop'
  ) %>%
  mutate(
    # c) CA moyen par client et par segment
    CA_Moyen_Par_Client = CA_Segment_Total / Nb_Clients_Uniques,
    # d) Fréquence d’achat par segment
    Frequence_Achat_Moyenne = Volume_Transactions / Nb_Clients_Uniques
  )

message("Tableau de base de segmentation client créé.")

#chiffre d'affaire par segment
ca_par_segment <- stats_segmentation %>%
  select(segment_client, CA_Segment_Total) %>%
  arrange(desc(CA_Segment_Total))

exporter_tableau(ca_par_segment, "3a_ca_par_segment")

#nombre de clients par segments
nb_clients_par_segment <- stats_segmentation %>%
  select(segment_client, Nb_Clients_Uniques) %>%
  arrange(desc(Nb_Clients_Uniques))

exporter_tableau(nb_clients_par_segment, "3b_nb_clients_par_segment")

#chiffre d'affaire moyen par segment
ca_moyen_par_client_segment <- stats_segmentation %>%
  select(segment_client, CA_Moyen_Par_Client) %>%
  arrange(desc(CA_Moyen_Par_Client))

exporter_tableau(ca_moyen_par_client_segment, "3c_ca_moyen_client_par_segment")

# frequece d'achats par segment
frequence_achat_par_segment <- stats_segmentation %>%
  select(segment_client, Frequence_Achat_Moyenne, Nb_Clients_Uniques) %>%
  arrange(desc(Frequence_Achat_Moyenne))

exporter_tableau(frequence_achat_par_segment, "3d_frequence_achat_par_segment")

# chiffre d'affaire par region
ca_par_region <- donnees_completes %>%
  group_by(region) %>%
  summarise(
    CA_Total = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(desc(CA_Total))

# Exportation
exporter_tableau(ca_par_region, "3e_ca_par_region")

#chiffre d'affaire par tranche d'age
ca_par_tranche_age <- donnees_completes %>%
  group_by(tranche_age) %>%
  summarise(
    CA_Total = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # Trier par l'ordre naturel de la tranche d'âge si possible, sinon par CA
  arrange(desc(CA_Total))

# Exportation
exporter_tableau(ca_par_tranche_age, "3f_ca_par_tranche_age")

#top10 villes par chiffre d'affaire
top10_villes_ca <- donnees_completes %>%
  group_by(ville) %>%
  summarise(
    CA_Total = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(desc(CA_Total)) %>%
  head(10)

# Exportation
exporter_tableau(top10_villes_ca, "3g_top10_villes_ca")


# Calcul du profil moyen de chaque segment
profil_client_type <- donnees_completes %>%
  # Grouper par segment pour obtenir un profil général
  group_by(segment_client) %>%
  summarise(
    CA_Moyen_Par_Transaction = mean(montant_total, na.rm = TRUE),
    Age_Moyen = mean(age, na.rm = TRUE),
    Anciennete_Moyenne_Mois = mean(anciennete_mois, na.rm = TRUE),
    Nb_Commandes_Moyen = mean(nb_commandes_total, na.rm = TRUE),
    Part_Genre_Femme = sum(genre == "Femme") / n(),
    .groups = 'drop'
  ) %>%
  # Afficher le profil des clients 'Standard' comme référence du "type"
  filter(segment_client == "Standard")

# Exportation
exporter_tableau(profil_client_type, "3h_profil_client_type")

# les clients les plus actifs
top20_clients_actifs <- donnees_completes %>%
  # Conserver une seule ligne par client (pour les stats agrégées du client)
  distinct(client_id, nom, prenom, region, .keep_all = TRUE) %>%
  select(client_id, nom, prenom, region, montant_depense_total, nb_commandes_total) %>%
  # Trier par le montant total dépensé
  arrange(desc(montant_depense_total)) %>%
  head(20)

# Exportation
exporter_tableau(top20_clients_actifs, "3i_top20_clients_actifs")