

# 1. Calculer le CA total par trimestre
ca_par_trimestre <- donnees_completes %>%
  group_by(annee, trimestre) %>%
  summarise(
    CA_Trimestriel = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # Créer une variable temporelle pour faciliter le tri
  mutate(Periode = paste(annee, trimestre, sep = "-")) %>%
  arrange(Periode)

# 2. Identifier le CA des deux derniers trimestres
# (Nous supposons que les données vont jusqu'à Q4 2024)
derniers_trimestres_ca <- ca_par_trimestre %>%
  tail(2)

# 3. Calculer la prédiction pour Q1 2025 (moyenne des 2 derniers)
prediction_q1_2025 <- derniers_trimestres_ca %>%
  summarise(
    CA_Pred_Q1_2025 = mean(CA_Trimestriel, na.rm = TRUE)
  )

# 4. Afficher et exporter le résultat de la prédiction
message(paste("Prédiction CA pour Q1 2025:", prediction_q1_2025$CA_Pred_Q1_2025))
exporter_tableau(prediction_q1_2025, "6a_prediction_ca_q1_2025")


# Tendance par mois (pour voir la saisonnalité fine)
tendance_saisonniere_mensuelle <- donnees_completes %>%
  # Grouper par mois (mois = '01', '02', '03'...)
  group_by(mois) %>%
  summarise(
    CA_Moyen_Mensuel = mean(montant_total, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(mois)

# Tendance par trimestre (pour voir la saisonnalité large)
tendance_saisonniere_trimestrielle <- donnees_completes %>%
  group_by(trimestre) %>%
  summarise(
    CA_Moyen_Trimestriel = mean(montant_total, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  # Le classement se fait naturellement par Q1, Q2, Q3, Q4
  arrange(trimestre)

# Exportation des deux résultats
exporter_tableau(tendance_saisonniere_mensuelle, "6b_tendance_saisonniere_mensuelle")
exporter_tableau(tendance_saisonniere_trimestrielle, "6b_tendance_saisonniere_trimestrielle")


# 1. Calculer le CA par trimestre et par catégorie
ca_cat_trimestre <- donnees_completes %>%
  group_by(categorie, annee, trimestre) %>%
  summarise(
    CA_Trimestriel = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(Periode = paste(annee, trimestre, sep = "-")) %>%
  arrange(Periode)

# 2. Prédiction pour Q1 2025 par catégorie
prediction_par_categorie <- ca_cat_trimestre %>%
  # Grouper seulement par catégorie pour le calcul de la moyenne
  group_by(categorie) %>%
  # Filtrer pour s'assurer que nous n'incluons que les deux dernières périodes (Q3 et Q4 2024)
  # (Ceci est une simplification, le code réel devrait vérifier la date maximale)
  filter(trimestre %in% c("Q3", "Q4") & annee == max(annee)) %>% 
  summarise(
    CA_Pred_Q1_2025 = mean(CA_Trimestriel, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  arrange(desc(CA_Pred_Q1_2025))

# Exportation
exporter_tableau(prediction_par_categorie, "6c_prediction_ca_par_categorie")