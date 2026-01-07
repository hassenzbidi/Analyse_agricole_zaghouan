# ==============================================================================
# PROJET D'ANALYSE DES PERFORMANCES AGRICOLES - GOUVERNORAT DE ZAGHOUAN
# ==============================================================================

# 1. CONFIGURATION ET CHARGEMENT -----------------------------------------------

# Chargement des bibliothèques nécessaires
# tidyverse : pour la manipulation (dplyr, tidyr) et la visualisation (ggplot2)
# scales : pour formater les nombres et les pourcentages sur les graphiques

library(scales)
library(readr)
library(dplyr)
library(tidyr)   # Nécessaire pour pivot_longer
library(ggplot2)
library(stringr)
library(grid)     # Pour ajouter du texte dans le PDF (inclus dans R de base)

# Lecture du fichier CSV
# On utilise read_csv qui est plus rapide et gère mieux les types de données
df_agri <- read_csv("production_vegetale_cleaned.csv")

# Nettoyage rapide : on s'assure que les noms de délégations sont propres
df_agri <- df_agri %>%
  mutate(Délégation = str_trim(Délégation))

# 2. ANALYSE 1 : ÉVOLUTION DE LA CÉRÉALICULTURE --------------------------------

# On veut voir comment la production de céréales évolue dans le temps par ville
graph_evolution <- ggplot(df_agri, aes(x = `Campagne agricole`, 
                                       y = Céréaliculture_Tonne, 
                                       group = Délégation, 
                                       color = Délégation)) +
  # On ajoute les lignes et les points pour chaque mesure
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  # Titres et étiquettes
  labs(
    title = "Évolution de la production céréalière par délégation",
    subtitle = "Analyse temporelle des campagnes 2019 à 2023",
    x = "Campagne Agricole",
    y = "Production (Tonnes)",
    color = "Délégation"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(graph_evolution)

# 3. ANALYSE 2 : PARTS DE PRODUCTION D'OLIVES (CAMPAGNE RÉCENTE) ---------------

# On identifie d'abord la campagne la plus récente
campagne_recente <- max(df_agri$`Campagne agricole`)

df_olives_share <- df_agri %>%
  # On filtre sur la dernière année
  filter(`Campagne agricole` == campagne_recente) %>%
  # On calcule le total global pour faire le pourcentage
  mutate(Total_Global = sum(Olives_Tonne, na.rm = TRUE)) %>%
  # On calcule la part de chaque délégation
  mutate(Part_Pct = Olives_Tonne / Total_Global) %>%
  # On trie pour le graphique
  filter(Part_Pct > 0)

graph_parts <- ggplot(df_olives_share, aes(x = reorder(Délégation, Part_Pct), 
                                           y = Part_Pct, 
                                           fill = Délégation)) +
  # Barres horizontales
  geom_col(show.legend = FALSE) +
  coord_flip() +
  # Ajout des étiquettes de pourcentage SUR les barres
  geom_text(aes(label = percent(Part_Pct, accuracy = 0.1)), 
            hjust = -0.1, size = 3.5, fontface = "bold") +
  # Mise en forme
  scale_y_continuous(labels = percent, limits = c(0, max(df_olives_share$Part_Pct) + 0.1)) +
  labs(
    title = paste("Part de production d'Olives par délégation -", campagne_recente),
    subtitle = "Répartition en pourcentage de la production totale",
    x = NULL,
    y = "Pourcentage de la production totale"
  ) +
  theme_minimal()

print(graph_parts)

# 4. ANALYSE 3 : DIVERSITÉ DES CULTURES (CAS DE ZAGHOUAN) -----------------------

# On veut comparer 3 cultures spécifiques pour la délégation 'Zaghouan'
df_diversite <- df_agri %>%
  filter(Délégation == "Zaghouan") %>%
  # On sélectionne les colonnes d'intérêt
  select(`Campagne agricole`, Maraîchage_Tonne, Olives_Tonne, Céréaliculture_Tonne) %>%
  # Passage au format long pour le facettage
  pivot_longer(cols = -`Campagne agricole`, 
               names_to = "Culture", 
               values_to = "Production") %>%
  # Nettoyage des noms pour le graphique
  mutate(Culture = str_replace(Culture, "_Tonne", ""))

graph_facette <- ggplot(df_diversite, aes(x = `Campagne agricole`, y = Production, fill = Culture)) +
  geom_col(show.legend = FALSE) +
  # Création d'un graphique séparé par type de culture
  facet_wrap(~Culture, scales = "free_y") +
  scale_fill_manual(values = c("Olives" = "#377eb8", "Maraîchage" = "#4daf4a", "Céréaliculture" = "#e41a1c")) +
  labs(
    title = "Diversité et volume de production à Zaghouan",
    subtitle = "Comparaison par type de culture (échelles ajustées)",
    x = "Campagne",
    y = "Production (Tonnes)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(graph_facette)

# 5. ANALYSE 4 : CORRÉLATION CÉRÉALICULTURE / FOURRAGES ------------------------

# On veut vérifier si les zones avec beaucoup de céréales produisent aussi beaucoup de fourrage
# Cela peut indiquer une complémentarité entre ces deux types de production

# Calcul du coefficient de corrélation
correlation <- cor(df_agri$Céréaliculture_Tonne, 
                   df_agri$Fourrages_Tonne, 
                   use = "complete.obs")

# Création du graphique de corrélation
graph_correlation <- ggplot(df_agri, aes(x = Céréaliculture_Tonne, 
                                          y = Fourrages_Tonne)) +
  # Nuage de points pour voir la distribution
  geom_point(alpha = 0.6, size = 2, color = "#377eb8") +
  # Ligne de tendance en rouge pour visualiser la relation
  geom_smooth(method = "lm", color = "red", se = TRUE, linewidth = 1) +
  # Ajout du coefficient de corrélation sur le graphique
  annotate("text", 
           x = max(df_agri$Céréaliculture_Tonne, na.rm = TRUE) * 0.7,
           y = max(df_agri$Fourrages_Tonne, na.rm = TRUE) * 0.9,
           label = paste("Corrélation =", round(correlation, 3)),
           size = 4, fontface = "bold", color = "red") +
  # Titres et étiquettes
  labs(
    title = "Relation entre Céréaliculture et Production de Fourrages",
    subtitle = "Analyse de corrélation : zones de grandes cultures vs fourrage",
    x = "Production Céréalière (Tonnes)",
    y = "Production de Fourrages (Tonnes)"
  ) +
  theme_minimal()

print(graph_correlation)

# 6. ANALYSE 5 : VARIABILITÉ DE LA PRODUCTION D'OLIVES -------------------------

# On veut visualiser la dispersion de la production d'olives entre les délégations
# Le boxplot permet de voir la médiane, les quartiles et les valeurs exceptionnelles

graph_boxplot <- ggplot(df_agri, aes(x = Délégation, y = Olives_Tonne, fill = Délégation)) +
  # Création du boxplot pour chaque délégation
  geom_boxplot(show.legend = FALSE, alpha = 0.7) +
  # Rotation des étiquettes pour une meilleure lisibilité
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  # Titres et étiquettes
  labs(
    title = "Variabilité de la production d'Olives par délégation",
    subtitle = "Boxplot montrant la dispersion et les valeurs exceptionnelles",
    x = "Délégation",
    y = "Production d'Olives (Tonnes)"
  )

print(graph_boxplot)

# 7. ANALYSE 6 : TOP 5 DES DÉLÉGATIONS LES PLUS PRODUCTIVES --------------------

# On calcule la somme totale de toutes les productions par délégation
# pour la dernière campagne agricole

# Identification de la dernière campagne
campagne_finale <- max(df_agri$`Campagne agricole`)

# Calcul de la production totale par délégation (toutes cultures confondues)
df_top5 <- df_agri %>%
  # Filtrer sur la dernière campagne
  filter(`Campagne agricole` == campagne_finale) %>%
  # Sélectionner toutes les colonnes de production (qui se terminent par _Tonne)
  select(Délégation, ends_with("_Tonne")) %>%
  # Calculer la somme de toutes les productions pour chaque délégation
  rowwise() %>%
  mutate(Production_Totale = sum(c_across(ends_with("_Tonne")), na.rm = TRUE)) %>%
  ungroup() %>%
  # Sélectionner seulement les colonnes nécessaires
  select(Délégation, Production_Totale) %>%
  # Trier par ordre décroissant de production
  arrange(desc(Production_Totale)) %>%
  # Garder seulement le Top 5
  head(5)

# Création du graphique du Top 5
graph_top5 <- ggplot(df_top5, aes(x = reorder(Délégation, Production_Totale), 
                                   y = Production_Totale, 
                                   fill = Délégation)) +
  # Graphique en barres verticales
  geom_col(show.legend = FALSE) +
  # Ajout des valeurs sur les barres pour plus de clarté
  geom_text(aes(label = round(Production_Totale, 0)), 
            hjust = -0.1, size = 3.5, fontface = "bold") +
  # Inversion des axes pour avoir les meilleures en haut
  coord_flip() +
  # Titres et étiquettes
  labs(
    title = paste("Top 5 des délégations les plus productives -", campagne_finale),
    subtitle = "Somme totale de toutes les productions (toutes cultures confondues)",
    x = "Délégation",
    y = "Production Totale (Tonnes)"
  ) +
  theme_minimal()

print(graph_top5)

# 8. GÉNÉRATION DU RAPPORT PDF ------------------------------------------------

# Création d'un fichier PDF contenant tous les graphiques avec leurs descriptions
cat("\n=== Génération du rapport PDF ===\n")

# Ouvrir un fichier PDF pour écrire tous les graphiques
pdf("rapport_analyse_agricole.pdf", width = 12, height = 8, paper = "a4")

# Fonction pour ajouter une page de description avant chaque graphique
ajouter_description <- function(titre, description) {
  # Créer une page vide avec du texte
  grid.newpage()
  grid.text(titre, 
            x = 0.5, y = 0.8, 
            gp = gpar(fontsize = 18, fontface = "bold"))
  grid.text(description, 
            x = 0.5, y = 0.5, 
            gp = gpar(fontsize = 12),
            just = "center")
}

# Graphique 1 : Évolution de la céréaliculture
ajouter_description(
  "ANALYSE 1 : ÉVOLUTION DE LA PRODUCTION CÉRÉALIÈRE",
  "Ce graphique montre l'évolution temporelle de la production céréalière par délégation 
sur les campagnes agricoles de 2019 à 2023. Chaque ligne colorée représente une délégation 
différente, permettant d'identifier les tendances et les variations de production dans le temps."
)
print(graph_evolution)

# Graphique 2 : Parts de production d'olives
ajouter_description(
  "ANALYSE 2 : RÉPARTITION DE LA PRODUCTION D'OLIVES",
  "Ce graphique présente la part de production d'olives de chaque délégation pour la campagne 
la plus récente, exprimée en pourcentage. Il permet d'identifier quelles délégations sont les 
principales productrices d'olives et leur contribution relative à la production totale."
)
print(graph_parts)

# Graphique 3 : Diversité des cultures à Zaghouan
ajouter_description(
  "ANALYSE 3 : DIVERSITÉ DES CULTURES À ZAGHOUAN",
  "Ce graphique en facettes compare trois types de cultures (Maraîchage, Olives, Céréaliculture) 
pour la délégation de Zaghouan sur plusieurs campagnes. Chaque facette a sa propre échelle, 
permettant de visualiser l'évolution de chaque type de culture indépendamment."
)
print(graph_facette)

# Graphique 4 : Corrélation céréaliculture / fourrages
ajouter_description(
  "ANALYSE 4 : CORRÉLATION ENTRE CÉRÉALICULTURE ET FOURRAGES",
  "Ce nuage de points avec ligne de tendance analyse la relation entre la production céréalière 
et la production de fourrages. Le coefficient de corrélation indique si les zones avec de grandes 
cultures céréalières produisent également beaucoup de fourrage, suggérant une complémentarité 
entre ces deux types de production agricole."
)
print(graph_correlation)

# Graphique 5 : Variabilité de la production d'olives
ajouter_description(
  "ANALYSE 5 : VARIABILITÉ DE LA PRODUCTION D'OLIVES",
  "Ce boxplot (diagramme en boîte) visualise la dispersion de la production d'olives entre les 
différentes délégations. Il montre la médiane, les quartiles, et identifie les valeurs 
exceptionnelles (outliers), permettant de comparer la stabilité et la variabilité de la 
production oléicole entre les délégations."
)
print(graph_boxplot)

# Graphique 6 : Top 5 des délégations les plus productives
ajouter_description(
  "ANALYSE 6 : TOP 5 DES DÉLÉGATIONS LES PLUS PRODUCTIVES",
  "Ce graphique présente les 5 délégations les plus productives en calculant la somme totale 
de toutes les productions (toutes cultures confondues) pour la dernière campagne agricole. 
Il permet d'identifier les zones les plus performantes globalement en termes de production agricole."
)
print(graph_top5)

# Page de résumé final
grid.newpage()
grid.text("RÉSUMÉ DES ANALYSES", 
          x = 0.5, y = 0.9, 
          gp = gpar(fontsize = 20, fontface = "bold"))
grid.text("Ce rapport présente 6 analyses des performances agricoles du gouvernorat de Zaghouan :", 
          x = 0.5, y = 0.75, 
          gp = gpar(fontsize = 14))
grid.text("1. Évolution temporelle de la production céréalière par délégation", 
          x = 0.1, y = 0.65, 
          gp = gpar(fontsize = 12), just = "left")
grid.text("2. Répartition de la production d'olives en pourcentage", 
          x = 0.1, y = 0.55, 
          gp = gpar(fontsize = 12), just = "left")
grid.text("3. Diversité des cultures à Zaghouan (maraîchage, olives, céréales)", 
          x = 0.1, y = 0.45, 
          gp = gpar(fontsize = 12), just = "left")
grid.text("4. Corrélation entre production céréalière et fourrages", 
          x = 0.1, y = 0.35, 
          gp = gpar(fontsize = 12), just = "left")
grid.text("5. Variabilité de la production d'olives entre délégations", 
          x = 0.1, y = 0.25, 
          gp = gpar(fontsize = 12), just = "left")
grid.text("6. Top 5 des délégations les plus productives (toutes cultures)", 
          x = 0.1, y = 0.15, 
          gp = gpar(fontsize = 12), just = "left")

# Fermer le fichier PDF
dev.off()

cat("✓ Rapport PDF créé : rapport_analyse_agricole.pdf\n")

# 9. RÉSUMÉ DES RÉSULTATS ------------------------------------------------------
cat("\nProjet terminé avec succès.\n",
    "- Analyse 1 : Visualisation des tendances temporelles.\n",
    "- Analyse 2 : Benchmark de la performance oléicole.\n",
    "- Analyse 3 : Profil de diversité agricole spécifique.\n",
    "- Analyse 4 : Corrélation céréaliculture / fourrages.\n",
    "- Analyse 5 : Variabilité de la production d'olives.\n",
    "- Analyse 6 : Top 5 des délégations les plus productives.\n",
    "- Rapport PDF généré avec tous les graphiques et descriptions.")