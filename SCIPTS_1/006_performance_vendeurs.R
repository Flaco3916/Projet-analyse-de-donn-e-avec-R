
#tableau de performance des vendeurs
stats_vendeurs_base <- donnees_completes %>%
  # S'assurer de grouper par le nom du vendeur ou son ID pour l'agrégation
  group_by(vendeur_id, nom_vendeur) %>% 
  summarise(
    CA_Total = sum(montant_total, na.rm = TRUE),
    Nb_Transactions = n_distinct(transaction_id), # Nombre de transactions distinctes gérées
    Volume_Vendu = sum(quantite, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(
    # d) Calcul du Panier Moyen par Vendeur
    Panier_Moyen = CA_Total / Nb_Transactions
  )

#chiffre d'affaire par vendeur
ca_par_vendeur <- stats_vendeurs_base %>%
  select(nom_vendeur, CA_Total) %>%
  arrange(desc(CA_Total))

# Exportation
exporter_tableau(ca_par_vendeur, "4a_ca_par_vendeur")

# Top 5
top5_vendeurs <- ca_par_vendeur %>%
  head(5)

# Bottom 5 (Les 5 derniers)
bottom5_vendeurs <- ca_par_vendeur %>%
  tail(5)

# Exportation des deux listes
exporter_tableau(top5_vendeurs, "4b_top5_vendeurs_ca")
exporter_tableau(bottom5_vendeurs, "4b_bottom5_vendeurs_ca")

# nombre de transactions par vendeur
nb_transactions_par_vendeur <- stats_vendeurs_base %>%
  select(nom_vendeur, Nb_Transactions) %>%
  arrange(desc(Nb_Transactions))

# Exportation
exporter_tableau(nb_transactions_par_vendeur, "4c_nb_transactions_vendeur")

# classement des vendeurs
panier_moyen_par_vendeur <- stats_vendeurs_base %>%
  select(nom_vendeur, Panier_Moyen, Nb_Transactions) %>%
  arrange(desc(Panier_Moyen))

# Exportation
exporter_tableau(panier_moyen_par_vendeur, "4d_panier_moyen_vendeur")

# chiffre d'affaire des vendeurs selon la region
ca_vendeurs_par_region <- donnees_completes %>%
  group_by(region) %>%
  summarise(
    CA_Total = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(desc(CA_Total))

# Exportation
exporter_tableau(ca_vendeurs_par_region, "4e_ca_par_region_vendeurs")

#comparaison entre les region 
comparaison_inter_regions <- donnees_completes %>%
  # 1. Calculer le CA total et le nombre de vendeurs uniques par région
  group_by(region) %>%
  summarise(
    CA_Total = sum(montant_total, na.rm = TRUE),
    Nb_Vendeurs_Uniques = n_distinct(vendeur_id),
    .groups = 'drop'
  ) %>%
  # 2. Calculer la métrique de comparaison
  mutate(
    CA_Moyen_Par_Vendeur = CA_Total / Nb_Vendeurs_Uniques
  ) %>%
  arrange(desc(CA_Moyen_Par_Vendeur))

# Exportation
exporter_tableau(comparaison_inter_regions, "4f_comparaison_inter_regions")

# impact de l'anciennete sur la performance
impact_anciennete <- donnees_completes %>%
  # Grouper d'abord par vendeur pour obtenir ses stats de performance
  group_by(vendeur_id, anciennete_mois) %>%
  summarise(
    CA_Vendeur_Total = sum(montant_total, na.rm = TRUE),
    .groups = 'drop_last'
  ) %>%
  
  # Créer des tranches d'ancienneté pour l'analyse
  mutate(
    Tranche_Anciennete = case_when(
      anciennete_mois < 12 ~ "0-1 an (Junior)",
      anciennete_mois >= 12 & anciennete_mois < 36 ~ "1-3 ans (Intermédiaire)",
      TRUE ~ "3 ans et + (Senior)"
    )
  ) %>%
  
  # Calculer le CA moyen par tranche pour la comparaison
  group_by(Tranche_Anciennete) %>%
  summarise(
    CA_Moyen_Par_Tranche = mean(CA_Vendeur_Total, na.rm = TRUE),
    Nb_Vendeurs = n(),
    .groups = 'drop'
  ) %>%
  arrange(desc(CA_Moyen_Par_Tranche))

# Exportation
exporter_tableau(impact_anciennete, "4g_impact_anciennete_vendeurs") 

