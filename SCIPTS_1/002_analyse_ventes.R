# ==============================================================================
#           ---------- ANALYSE DE VENTES E-COMMERCE -------------------
#                      - Vue d'ensemble des ventes -
# ==============================================================================



# ==============================================================================
#                PARTIE 1 : CHIFFRE D'AFFAIRES GLOBAL 
# ==============================================================================

analyse_ventes <- function(donnees) {
  message("--- Démarrage de l'Analyse 1: Performances Globales ---")
  # ====================================================================
  #       3.1.1 Analyse Temporelle (Initialement couvert)
  # ====================================================================
  
  
  # -------------------------------------------------------------
  #    CALCUL DU CA ANNUEL (Pour le Taux de Croissance)
  # -------------------------------------------------------------
  ca_par_annee <- donnees_completes %>%
    group_by(annee) %>%
    summarise(CA = sum(montant_total, na.rm = TRUE)) %>%
    ungroup() %>%
    
    # Calculer le taux de croissance entre 2023 et 2024
    mutate(
      CA_Precedent = lag(CA, default = first(CA)),
      Croissance_Annuelle = calculer_taux_croissance(CA, CA_Precedent)
    )
  
  message("   -> Chiffre d'Affaires et Croissance Annuelle:")
  print(ca_par_annee %>% 
          mutate(CA_Format = formater_nombre(CA, 0),
                 Croissance_Format = paste0(formater_nombre(Croissance_Annuelle, 2), "%")))
  exporter_tableau(ca_par_annee, "1_ca_annuel")
  
  # --------------------------------------------------
  #           CALCUL DU CA MENSUEL ET TRIMESTRIEL
  # --------------------------------------------------
  ca_mensuel <- donnees_completes %>%
    group_by(annee, mois) %>%
    summarise(CA = sum(montant_total, na.rm = TRUE)) %>%
    arrange(annee, mois)
  
  ca_trimestriel <- donnees_completes %>%
    group_by(annee, trimestre) %>%
    summarise(CA = sum(montant_total, na.rm = TRUE)) %>%
    arrange(annee, trimestre)
  
  exporter_tableau(ca_mensuel, "1_ca_mensuel")
  exporter_tableau(ca_trimestriel, "1_ca_trimestriel")
  
  # ====================================================================
  #             3.1.2 Volume des Transactions 
  # ====================================================================
  
  message("\n[Analyse 3.1.2] Volume des Transactions...")
  
  # a) Nombre total de transactions (et b, c)
  stats_globales <- donnees_completes %>%
    summarise(
      Nb_Total_Transactions = n(), # a)
      Nb_Total_Transactions_Mois = Nb_Total_Transactions / n_distinct(paste(annee, mois)), # b) Nombre de transactions par mois (Moyenne)
      Panier_Moyen_Global = mean(montant_total, na.rm = TRUE) # c) Panier moyen
    )
  
  cat(sprintf("   -> Nombre total de transactions : %s\n", formater_nombre(stats_globales$Nb_Total_Transactions, 0)))
  cat(sprintf("   -> Panier Moyen Global : %s EUR\n", formater_nombre(stats_globales$Panier_Moyen_Global, 2)))
  
  # d) Distribution des montants de transaction
  stats_distrib_montant <- stats_descriptives(donnees, "montant_total")
  message("   -> Distribution des montants de transaction:")
  stats_distrib_montant_df <- data.frame(Statistique = names(stats_distrib_montant), Valeur = unlist(stats_distrib_montant))
  print(stats_distrib_montant_df %>% mutate(Valeur_Format = formater_nombre(Valeur, 2)))
  exporter_tableau(stats_distrib_montant_df, "1_distribution_montant_transactions")
  
  # ====================================================================
  # 3.1.3 Statuts et Moyens de Paiement (NOUVELLE SECTION)
  # ====================================================================
  
  message("\n[Analyse 3.1.3] Statuts et Moyens de Paiement...")
  
  # a) Répartition par statut & b) Taux d’annulation
  repartition_statut <- donnees_completes %>%
    group_by(statut_livraison) %>%
    summarise(
      Nb_Transactions = n(),
      Part_Pct = (Nb_Transactions / nrow(donnees_completes)) * 100
    ) %>%
    arrange(desc(Nb_Transactions))
  
  taux_annulation <- repartition_statut %>% 
    filter(statut_livraison == "Annulé") %>% 
    pull(Part_Pct)
  
  message("   -> Répartition par statut de livraison (et Taux d'Annulation):")
  print(repartition_statut %>% 
          mutate(Part_Format = paste0(formater_nombre(Part_Pct, 2), "%")))
  cat(sprintf("   -> Taux d'Annulation (3.1.3 b) : %s%%\n", formater_nombre(taux_annulation, 2)))
  exporter_tableau(repartition_statut, "1_repartition_statut_livraison")
  
  # c) Répartition par moyen de paiement & d) CA par moyen de paiement
  repartition_paiement <- donnees_completes %>%
    group_by(methode_paiement) %>%
    summarise(
      Nb_Transactions = n(),
      CA_Total = sum(montant_total, na.rm = TRUE), # d) CA par moyen de paiement
      Part_CA_Pct = (CA_Total / sum(donnees_completes$montant_total, na.rm = TRUE)) * 100
    ) %>%
    arrange(desc(CA_Total))
  
  message("\n   -> CA et Répartition par Méthode de Paiement:")
  print(repartition_paiement %>% 
          mutate(CA_Format = formater_nombre(CA_Total, 0),
                 Part_CA_Format = paste0(formater_nombre(Part_CA_Pct, 2), "%")))
  exporter_tableau(repartition_paiement, "1_repartition_paiement")
  
  message("--- Analyse 1 terminée. Résultats stockés et exportés. ---")
  
  return(list(
    ca_par_annee = ca_par_annee,
    ca_mensuel = ca_mensuel,
    ca_trimestriel = ca_trimestriel,
    repartition_paiement = repartition_paiement
  ))
}