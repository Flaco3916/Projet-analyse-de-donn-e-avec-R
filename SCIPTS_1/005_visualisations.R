

# ---------------------------------------------
# ÉTAPE 1 : AGRÉGATION DES DONNÉES PAR MOIS/ANNÉE
# ---------------------------------------------
# Le code R correct pour l'agrégation :
data_g1 <- donnees_completes %>%
  mutate(AnneeMois = format(date, "%Y-%m")) %>%
  group_by(AnneeMois) %>%
  summarise(
    CA_Mensuel = sum(montant_total),
    .groups = 'drop'
  )

# ---------------------------------------------
# ÉTAPE 2 : CRÉATION DU GRAPHIQUE G1
# ---------------------------------------------
g1_evolution_ca <- ggplot(data_g1, aes(x = AnneeMois, y = CA_Mensuel, group = 1)) +
  
  # Ligne principale montrant l'évolution du CA
  geom_line(color = "green", linewidth = 1) +
  geom_point(color = "blue", size = 2) +
  
  # Ajout d'une ligne de tendance générale (utile pour voir la croissance sous la saisonnalité)
  geom_smooth(method = "loess", se = FALSE, color = "red", linetype = "dashed") +
  
  # Mise en forme de l'axe Y pour la lisibilité
  scale_y_continuous(labels = scales::label_number(big.mark = " ")) +
  
  labs(
    title = "G1. Évolution du Chiffre d'Affaires Mensuel sur 2 ans",
    subtitle = "Affichage de la tendance (courbe Loess) et de la saisonnalité",
    x = "Mois de l'Année (2023 - 2024)",
    y = "Chiffre d'Affaires (€)"
  ) +
  theme_minimal() +
  
  # Rotation des étiquettes X pour éviter le chevauchement (pour les mois)
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# ---------------------------------------------
# ÉTAPE 3 : SAUVEGARDE
# ---------------------------------------------
sauvegarder_graphique(g1_evolution_ca, "G1_Evolution_CA_Mensuel")

message("✓ Graphique G1 (Évolution CA Mensuel) créé et sauvegardé.")

#___________________________________________________________________________


# --- 2. Barplot : CA par catégorie de produits (3 pts) ---
# Récupération des données agrégées (assurez-vous que cette étape est correcte)
# NOTE : Si resultats_analyse n'est pas utilisé, utiliser l'agrégation directe sur donnees_completes

# Aggregation (au cas où la variable n'est pas disponible via resultats_analyse)
data_g2 <- donnees_completes %>%
  group_by(categorie) %>%
  summarise(
    CA_Total = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  )

g2_ca_par_categorie <- ggplot(data_g2, aes(x = reorder(categorie, CA_Total), y = CA_Total, fill = categorie)) +
  
  # 1. Dessiner les barres
  geom_bar(stat = "identity") +
  
  # 2. Ajouter les labels de CA à côté des barres
  geom_text(
    aes(label = scales::comma(CA_Total, accuracy = 1, big.mark = " ", suffix = " €")), 
    hjust = -0.1, 
    size = 3
  ) + 
  
  # 3. Mise en forme des axes
  scale_y_continuous(
    labels = scales::label_number(big.mark = " "), 
    limits = c(0, max(data_g2$CA_Total) * 1.1)
  ) +
  
  labs(
    title = "Graphique # 2:  Répartition du Chiffre d'Affaires par Catégorie de Produits",
    x = "Catégorie",
    y = "Chiffre d'Affaires (€)"
  ) +
  
  # 4. Inverser les coordonnées pour une meilleure lisibilité des noms de catégories
  coord_flip() + 
  
  theme_minimal() + 
  theme(legend.position = "none")

# Sauvegarde du graphique
sauvegarder_graphique(g2_ca_par_categorie, "G2_CA_par_Categorie")

message("✓ Graphique G2 (CA par Catégorie) créé et sauvegardé.")


# ===============================================================================

# --- 3. Barplot : CA par région  ---
# Récupération ou Agrégation des données
# On utilise la variable data_g3 qui devrait contenir 'region' et 'CA_Total'

# Agrégation (au cas où resultats_analyse ne serait pas passé ou incorrect)
data_g3 <- donnees_completes %>%
  group_by(region) %>%
  summarise(
    CA_Total = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  )

g3_ca_par_region <- ggplot(data_g3, aes(x = reorder(region, CA_Total), y = CA_Total, fill = region)) +
  
  # 1. Dessiner les barres
  geom_bar(stat = "identity", color = "black") +
  
  # 2. Ajouter les labels de CA au-dessus des barres
  geom_text(
    aes(label = scales::comma(CA_Total, accuracy = 1, big.mark = " ", suffix = " €")), 
    vjust = -0.5, 
    size = 3.5
  ) +
  
  # 3. Mise en forme des axes
  scale_y_continuous(
    labels = scales::label_number(big.mark = " "), 
    limits = c(0, max(data_g3$CA_Total) * 1.1)
  ) +
  
  labs(
    title = "Graphique # 3 : Répartition du Chiffre d'Affaires Total par Région",
    x = "Région",
    y = "Chiffre d'Affaires (€)"
  ) +
  
  theme_minimal() + 
  theme(legend.position = "none")

# Sauvegarde du graphique
sauvegarder_graphique(g3_ca_par_region, "G3_CA_par_Region")

message("✓ Graphique G3 (CA par Région) créé et sauvegardé.")

# =============================================================================
# 
# --- 4. Scatter plot : Délai vs CA (3 pts) ---
# 
donnees_completes <- donnees_completes %>%
  mutate(delai_livraison_jours = as.numeric(delai_livraison))

g4_scatter_delai_ca <- ggplot(donnees_completes, 
                              aes(x = delai_livraison_jours, y = montant_total)) +
  
  # 1. Dessiner les points (transactions)
  geom_point(alpha = 0.5, color = "black") + # 'alpha' rend les points transparents pour visualiser la densité
  
  # 2. Ajouter une ligne de régression linéaire pour visualiser la tendance
  geom_smooth(method = "lm", color = "blue", se = TRUE) + 
  
  # 3. Mise en forme des axes
  scale_y_continuous(labels = scales::label_number(big.mark = " ")) +
  
  labs(
    title = "Graphique#4 : Relation entre le Délai de Livraison et le Montant de la Transaction",
    x = "Délai de Livraison (Jours)",
    y = "Montant Total de la Transaction (€)"
  ) +
  theme_minimal()

# Sauvegarde du graphique
sauvegarder_graphique(g4_scatter_delai_ca, "G4_Scatter_Delai_vs_CA")

message("✓ Graphique G4 (Scatter Plot Délai vs CA) créé et sauvegardé.")

# ==========================================================================
#
#
#
# --- 5. Heatmap : Ventes par mois et catégorie (4 pts) ---

# 1. AGRÉGATION DES DONNÉES (Création de data_g5)
data_g5 <- donnees_completes %>%
  group_by(mois, categorie) %>%
  summarise(
    Volume_Total = sum(quantite, na.rm = TRUE), 
    .groups = 'drop'
  )

g5_heatmap_ventes <- ggplot(data_g5, aes(x = mois, y = categorie, fill = Volume_Total)) +
  
  # 2. Dessiner la carte de chaleur
  geom_tile(color = "white") +
  
  # 3. Définir l'échelle de couleur (du blanc au bleu clair pour le volume élevé)
  scale_fill_gradient(
    low = "white", 
    high = "blue", 
    name = "Volume Vendu", 
    labels = scales::label_number(big.mark = " ")
  ) +
  
  labs(
    title = "Graphique#5 : Heatmap : Volume des Ventes par Mois et par Catégorie",
    x = "Mois (01 = Janvier, 12 = Décembre)",
    y = "Catégorie de Produit"
  ) +
  theme_minimal() +
  
  # Assurer que les mois sont lisibles
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5))

# Sauvegarde du graphique
sauvegarder_graphique(g5_heatmap_ventes, "G5_Heatmap_Ventes_Mensuelles")

message("✓ Graphique G5 (Heatmap Ventes Mensuelles) créé et sauvegardé.")

# ============================================================================
#
#  --- 6. Graphique créatif : Donut Chart Part de CA par Segment Client ---
# ============================================================================

# 1. Agrégation et préparation des données pour le Donut Chart

data_g6 <- donnees_completes %>%
  group_by(segment_client) %>%
  summarise(
    CA_Segment_Total = sum(montant_total, na.rm = TRUE),
    .groups = 'drop'
  )

data_g6_donut <- data_g6 %>%
  # Calculer le pourcentage de chaque segment
  mutate(Part_CA = CA_Segment_Total / sum(CA_Segment_Total)) %>%
  arrange(desc(segment_client)) %>%
  # Calculer les positions des labels (nécessaire pour le Donut)
  mutate(y_position = cumsum(Part_CA) - 0.5 * Part_CA)

g6_donut_segment <- ggplot(data_g6_donut, aes(x = 2, y = Part_CA, fill = segment_client)) +
  
  # 2. Dessiner les barres empilées pour former l'anneau
  geom_bar(stat = "identity", color = "white") +
  
  # 3. Ajouter les labels de pourcentage au centre de chaque tranche
  geom_text(
    aes(y = y_position, label = scales::percent(Part_CA, accuracy = 0.1)), 
    color = "black", 
    size = 4, 
    fontface = "bold"
  ) +
  
  # 4. Transformer en coordonnées polaires pour créer le cercle/anneau
  coord_polar(theta = "y", start = 0) +
  
  # 5. Définir l'épaisseur du "beignet" (laisser un trou central)
  xlim(c(0.5, 2.5)) + 
  
  labs(
    title = "Graphique#6 : Part du Chiffre d'Affaires Généré par Segment Client",
    fill = "Segment Client"
  ) +
  
  theme_void() + # Retirer les axes et fonds
  theme(
    legend.title = element_text(face = "bold"),
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5)
  )

# Sauvegarde du graphique
sauvegarder_graphique(g6_donut_segment, "G6_Part_CA_par_Segment_Client")

message("✓ Graphique G6 (Donut Part CA par Segment) créé et sauvegardé.")