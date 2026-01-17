

message("   -> 1. Calcul des statistiques de base par produit...")

stats_produits_base <- donnees_completes %>%
  # Calcul de la marge brute par ligne de transaction (Prix Vente - Prix Achat)
  mutate(
    marge_brute_unitaire = prix_unitaire - prix_achat,
    marge_brute_totale = marge_brute_unitaire * quantite
  ) %>%
  # Agrégation par produit
  group_by(produit_id, nom_produit, categorie) %>%
  summarise(
    CA_Total = sum(montant_total, na.rm = TRUE),
    Volume_Total = sum(quantite, na.rm = TRUE),
    Marge_Totale = sum(marge_brute_totale, na.rm = TRUE),
    Nb_Transactions = n_distinct(transaction_id),
    Prix_Moyen_Vendu = mean(prix_unitaire, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # Calcul du ratio Marge/CA (Rentabilité)
  mutate(
    Rentabilite_Pct = (Marge_Totale / CA_Total) * 100
  )

message("   -> 2. Calcul du Top 10 produits par CA...")

top10_ca_produits <- stats_produits_base %>%
  select(nom_produit, categorie, CA_Total, Rentabilite_Pct) %>%
  arrange(desc(CA_Total)) %>%
  head(10)

exporter_tableau(top10_ca_produits, "2a_top10_produits_ca")


message("   -> 3. Calcul du Top 10 produits par volume...")

top10_volume_produits <- stats_produits_base %>%
  select(nom_produit, categorie, Volume_Total) %>%
  arrange(desc(Volume_Total)) %>%
  head(10)

exporter_tableau(top10_volume_produits, "2b_top10_produits_volume")


message("   -> 4. Calcul des 10 produits les moins performants (par CA)...")

bottom10_produits <- stats_produits_base %>%
  filter(CA_Total > 0) %>%
  select(nom_produit, categorie, CA_Total, Marge_Totale) %>%
  arrange(CA_Total) %>%
  head(10)

exporter_tableau(bottom10_produits, "2c_bottom10_produits")


message("   -> 5. Calcul du prix moyen par produit...")

prix_moyen_par_produit <- stats_produits_base %>%
  select(nom_produit, categorie, Prix_Moyen_Vendu, Nb_Transactions) %>%
  arrange(desc(Prix_Moyen_Vendu))

exporter_tableau(prix_moyen_par_produit, "2d_prix_moyen_par_produit")



message("   -> 6. Calcul de l'impact des remises (Rentabilité vs Volume)...")

impact_rentabilite_volume <- stats_produits_base %>%
  select(nom_produit, categorie, Rentabilite_Pct, Volume_Total, Marge_Totale) %>%
  arrange(desc(Rentabilite_Pct))

# Calcul de corrélation pour le rapport
correlation_renta_volume <- cor(impact_rentabilite_volume$Rentabilite_Pct, 
                                impact_rentabilite_volume$Volume_Total)

message(paste("   -> Corrélation Rentabilité (%) vs Volume de Ventes:", round(correlation_renta_volume, 3)))

exporter_tableau(impact_rentabilite_volume, "2e_impact_rentabilite_volume")



# calcul de la marge brute par ligne de transaction
donnees_completes <- donnees_completes %>%
  mutate(
    marge_brute_totale = (prix_unitaire - prix_achat) * quantite
  )

message("   -> 1. Calcul du CA par catégorie principale...")

ca_par_categorie <- donnees_completes %>%
  group_by(categorie) %>%
  summarise(
    CA_Total = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(desc(CA_Total))

exporter_tableau(ca_par_categorie, "2f_ca_par_categorie_principale")


message("   -> 3. Calcul de la catégorie la plus rentable...")

rentabilite_par_categorie <- donnees_completes %>%
  group_by(categorie) %>%
  summarise(
    Marge_Totale = sum(marge_brute_totale, na.rm = TRUE),
    CA_Total = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(
    Rentabilite_Pct = (Marge_Totale / CA_Total) * 100
  ) %>%
  arrange(desc(Rentabilite_Pct))

exporter_tableau(rentabilite_par_categorie, "2h_rentabilite_par_categorie")


message("   -> 4. Calcul de l'évolution du CA par catégorie (Année vs Année)...")

evolution_ca_par_cat <- donnees_completes %>%
  group_by(categorie, annee) %>%
  summarise(
    CA_Annuel = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # Pivoter pour mettre 2023 et 2024 côte à côte
  pivot_wider(names_from = annee, values_from = CA_Annuel, values_fill = 0) %>%
  # Renommer les colonnes d'année (assurez-vous que les noms correspondent à vos données)
  rename(CA_2023 = `2023`, CA_2024 = `2024`) %>%
  
  # Calculer l'évolution
  mutate(
    Evolution_Pct = ((CA_2024 - CA_2023) / CA_2023) * 100
  ) %>%
  arrange(desc(Evolution_Pct))

exporter_tableau(evolution_ca_par_cat, "2i_evolution_ca_par_categorie")

