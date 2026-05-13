library(FactoMineR)
library(factoextra)
library(dplyr)
library(ggplot2)
library(tidyr)
library(scales)

rm(list=ls())
# ── 1. SÉLECTION DES VARIABLES ───────────────────────────────────────────────
# Variables actives : indices quantitatifs continus → ACP justifiée
# Variables illustratives : ne participent pas à la construction des axes
#   mais permettent de caractériser les clusters a posteriori

df_acp <- pisa %>%
  select(
    # ── VARIABLES ACTIVES ──────────────────────────────────────────────
    Anxiete_Maths           = ANXMAT,       # Anxiété mathématique
    Appartenance  = BELONG,       # Sentiment d'appartenance à l'école
    Harcelement  = BULLIED,      # Exposition au harcèlement  (noter : BULLIED et non BEINGBULLIED)
    
    starts_with("PV") & ends_with("MATH"),
    starts_with("PV") & ends_with("READ"),
    starts_with("PV") & ends_with("SCIE"),
    
    Gestion_Stress       = STRESAGR,     
    Securite     = FEELSAFE,     
    Satisfaction_Vie    = LIFESAT, 
    
    Score_Crea = CREATSCH,     # Score créativité
    
    # ── VARIABLES ILLUSTRATIVES ────────────────────────────────────────
    Statut_Social = ESCS,                # Statut socio-économique (col. 11)
    Connexions_sociales = SOCCON,        # Qualité des connexions sociales pour le soutien — AJOUT (col. 12)
    Connexions_parentales = SOCONPA,      # Connexion parentale — AJOUT (col. 13)
    Genre = ST004D01T
  ) %>%
  mutate(
    # Moyenne des 10 valeurs plausibles — ligne par ligne avec rowMeans()
    Score_Maths    = rowMeans(across(PV1MATH:PV10MATH),   na.rm = TRUE),
    Score_Lecture  = rowMeans(across(PV1READ:PV10READ),   na.rm = TRUE),
    Score_Sciences = rowMeans(across(PV1SCIE:PV10SCIE),   na.rm = TRUE),
  ) %>% 
  select(-c(PV1MATH:PV10MATH, PV1READ:PV10READ, PV1SCIE:PV10SCIE)
  ) %>% 
  na.omit()



# ── 1. ÉCHANTILLONNAGE ───────────────────────────────────────────────────────
set.seed(123) 
df_acp_echantillon <- df_acp %>% sample_n(10000)

# ── 2. ACP ───────────────────────────────────────────────────────────────────

df_acp_reduit <- df_acp_echantillon %>% select(-Connexions_sociales, -Connexions_parentales)
colonnes_illus <- which(names(df_acp_reduit) %in% c("Statut_Social", "Genre"))

res_acp <- PCA(df_acp_reduit,
               quanti.sup = colonnes_illus, 
               scale.unit = TRUE,
               graph      = FALSE)

# Choix du nombre d'axes à retenir (critère de Kaiser : valeurs propres > 1)
fviz_screeplot(res_acp, addlabels = TRUE, ylim = c(0, 50))

# 1. Extraction directe et robuste depuis l'objet FactoMineR
# La colonne 2 de res_acp$eig contient les pourcentages de variance
pourcentages <- res_acp$eig[, 2]

# On limite aux 10 premières dimensions (comme sur ton graphique d'origine)
nb_dim <- min(10, length(pourcentages))

eig.data <- data.frame(
  Dimension = factor(1:nb_dim),
  VariancePercent = pourcentages[1:nb_dim]
)

# 2. Couleurs
nouvelles_couleurs <- c(
  "Barre" = "#4C72B0",     # Bleu académique
  "Ligne_Seuil" = "gray70" # Gris clair
)

# 3. Création du graphique
ggplot(eig.data, aes(x = Dimension, y = VariancePercent, group = 1)) +
  geom_bar(stat = "identity", fill = nouvelles_couleurs["Barre"], alpha = 0.8) +
  geom_line(color = "black", linewidth = 1) +
  geom_point(color = "black", size = 3) +
  # Étiquettes de pourcentage (arrondies à 1 décimale)
  geom_text(aes(label = paste0(round(VariancePercent, 1), "%")), 
            vjust = -1.5, size = 3.5, color = "black") + 
  # Ligne de seuil horizontale optionnelle (ex: à 10%)
  geom_hline(yintercept = 10, linetype = "dashed", color = nouvelles_couleurs["Ligne_Seuil"]) +
  scale_y_continuous(limits = c(0, 50)) +
  labs(
    title = NULL, # Titre géré dans le LaTeX
    subtitle = "Note de lecture : La ligne relie les pourcentages de variance expliqués par chaque axe factoriel.\nUn point d'inflexion (le 'coude') est visible après la deuxième dimension.",
    x = "Dimensions",
    y = "Pourcentage de variance expliquée",
    caption = "Champ : Élèves de 15 ans, Pays de l'OCDE\nSource : Enquête PISA 2022"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.subtitle = element_text(size = 10, face = "italic", color = "gray30", margin = margin(b = 10)),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 1)
  )

# ── 3. GRAPHIQUE FINAL ───────────────────────────────────
# Couche 1 : Les variables actives avec tes nouveaux noms, le dégradé et le texte
graph_base <- fviz_pca_var(res_acp,
                           col.var       = "contrib", 
                           gradient.cols = c("#B0BEC5", "#F9A825", "#E53935"),
                           invisible     = "quanti.sup", 
                           repel         = TRUE,
                           alpha.var     = 0.8,
                           title         = "Cercle des corrélations – ACP")

# Couche 2 : Uniquement les FLÈCHES bleues pour les variables illustratives
graph_final <- fviz_add(graph_base, 
                        res_acp$quanti.sup$coord, 
                        geom     = "arrow",       # Pas de texte
                        color    = "blue", 
                        linetype = "dashed")

print(graph_final)


# 1. Graphique de base
graph_base <- fviz_pca_var(
  res_acp,
  col.var       = "contrib",
  gradient.cols = c("#4DBBD5", "#FFC107", "#E64A19"),
  invisible     = "quanti.sup", 
  repel         = TRUE,         
  alpha.var     = 0.9,
  labelsize     = 3.5,          
  title         = ""            
)

# 2. Variables illustratives
graph_final <- fviz_add(
  graph_base, 
  res_acp$quanti.sup$coord, 
  geom      = c("arrow", "text"), 
  color     = "#2C3E50",          
  linetype  = "dashed",
  repel     = TRUE,
  labelsize = 3.5                 
)

# 3. Habillage et marges
graph_final <- graph_final +
  # On élargit encore plus le repère (de -1.3 à 1.3) pour que le texte ait de la place
  coord_fixed(xlim = c(-1.3, 1.3), ylim = c(-1.3, 1.3), clip = "off") +
  labs(
    title = NULL,
    # On réduit width à 60 pour forcer le retour à la ligne plus tôt
    subtitle = str_wrap("Note de lecture : La couleur indique la contribution des variables actives aux axes factoriels. Les flèches en pointillés représentent les variables illustratives (projetées a posteriori).", width = 60),
    caption = "Champ : Élèves de 15 ans, Pays de l'OCDE\nSource : Enquête PISA 2022",
    color = "Contrib."
  ) +
  theme_minimal(base_size = 11) + 
  theme(
    plot.subtitle = element_text(size = 9, face = "italic", color = "gray30", margin = margin(b = 10)),
    plot.caption  = element_text(size = 8, color = "gray50", hjust = 1)
  )

# --- LA SOLUTION MIRACLE ---
# Ne fais plus "Export" à la main ! 
# Laisse R sauvegarder directement le fichier dans ton dossier de travail avec ces dimensions optimales :
ggsave(
  filename = "Cercle_ACP_Parfait.png", 
  plot = graph_final, 
  width = 8,        # Largeur de l'image (en pouces)
  height = 7,       # Hauteur de l'image
  dpi = 300,        # Haute résolution pour ton rapport LaTeX
  bg = "white"      # Fond blanc garanti
)

# Affiche quand même dans RStudio pour voir, mais base-toi sur le fichier créé
print(graph_final)

# ── 3. HCPC ──────────────────────────────────────────────────────────────────
# nb.clust = -1 : l'algorithme choisit le nombre optimal par le critère
#   d'inertie (saut maximal sur le dendrogramme). Si le résultat est 3,
#   cela valide votre choix initial ; sinon, vous pouvez le défendre.
# On travaille sur les coordonnées ACP, pas sur les données brutes.

res_hcpc <- HCPC(res_acp, nb.clust = 4, graph = FALSE)

# ── 4. VISUALISATIONS ────────────────────────────────────────────────────────

# Dendrogramme (justifie le nombre de clusters retenu)
plot(res_hcpc, choice = "tree",
     title = "Dendrogramme – Classification hiérarchique")

# Projection 2D des élèves colorés par cluster
fviz_cluster(res_hcpc,
             geom       = "point",
             pointsize  = 0.5,
             alpha      = 0.4,
             palette    = "jco",
             ggtheme    = theme_minimal(),
             main       = "Projection des profils d'élèves (ACP + HCPC)")

# 1. Tes labels et couleurs (inchangés)
noms_profils <- c("La double vulnérabilité", "Les performeuses anxieuses", 
                  "Les épanouis créatifs", "Les performeurs sereins")
couleurs_profils <- c("#4C72B0", "#DD8452", "#C44E52", "#55A868")

# 2. Génération du graphique
graph_proj <- fviz_cluster(
  res_hcpc, 
  geom = "point",              
  pointsize = 0.5,             
  alpha = 0.6,                 
  palette = couleurs_profils,  
  ggtheme = theme_minimal(base_size = 11),
  main = ""                    
) +
  labs(
    title = NULL,
    subtitle = "Note de lecture : Chaque point représente un élève, projeté sur les deux premières dimensions de l'ACP.\nLes zones colorées délimitent l'espace occupé par chaque profil.",
    caption = "Champ : Élèves de 15 ans, Pays de l'OCDE\nSource : Enquête PISA 2022",
    fill = "Profil",   
    color = "Profil",
    shape = "Profil"
  ) +
  theme(
    plot.subtitle = element_text(size = 9, face = "italic", color = "gray30", margin = margin(b = 10)),
    plot.caption  = element_text(size = 8, color = "gray50", hjust = 1),
    legend.position = "bottom" 
  ) +
  scale_fill_manual(values = couleurs_profils, labels = noms_profils) +
  scale_color_manual(values = couleurs_profils, labels = noms_profils) +
  scale_shape_discrete(labels = noms_profils) +
  # --- LA SOLUTION EST ICI ---
  # On force la légende à s'étaler sur 2 lignes pour que rien ne soit coupé
  guides(
    fill  = guide_legend(nrow = 2, byrow = TRUE),
    color = guide_legend(nrow = 2, byrow = TRUE),
    shape = guide_legend(nrow = 2, byrow = TRUE)
  )

# 3. Exportation avec ggsave
ggsave("projection_clusters_acp.png", plot = graph_proj, width = 8, height = 6.5, dpi = 300, bg = "white")

print(graph_proj)

# 1. On extrait l'arbre hiérarchique brut de ton objet HCPC
arbre <- res_hcpc$call$t$tree

# 2. On trace l'arbre instantanément avec la fonction de base (labels = FALSE enlève le bloc noir)
plot(
  arbre, 
  labels = FALSE,      # Supprime les numéros d'élèves (sauve la lisibilité et le temps de calcul)
  hang = -1,           # Aligne proprement les branches vers le bas
  main = "",           # Supprime le titre (géré dans LaTeX)
  sub = "",            # Supprime le sous-titre
  xlab = "",           # Supprime l'étiquette de l'axe X
  ylab = "Inertie (Hauteur de fusion)" # Garde juste l'axe Y
)

# 3. On ajoute instantanément les rectangles de couleurs par-dessus
couleurs_dendro <- c("#4C72B0", "#DD8452", "#C44E52", "#55A868")
rect.hclust(arbre, k = 4, border = couleurs_dendro)

library(dplyr)
library(ggplot2)
library(tidyr)
library(scales)

# ══════════════════════════════════════════════════════════════════════════════
# PRÉPARATION
# ══════════════════════════════════════════════════════════════════════════════

df_clust <- res_hcpc$data.clust

# Nombre de clusters retenus par l'algorithme (peut être 3, 4 ou autre)
n_clusters <- nlevels(df_clust$clust)



labels_clusters <- c("La double vulnérabilité",
                      "Les performeuses anxieuses",
                      "Les épanouis créatifs",
                      "Les performeurs sereins")

df_clust$clust <- factor(df_clust$clust,
                         levels = seq_len(n_clusters),
                         labels = labels_clusters)

# Palette de couleurs (s'adapte automatiquement au nombre de clusters)
couleurs_profils <- c("#4E79A7", "#F28E2B", "#E15759", "#76B7B2")[seq_len(n_clusters)]

# Variables actives de l'ACP (noms tels que définis dans df_acp_reduit)
vars_bienetre     <- c("Anxiete_Maths", "Gestion_Stress", "Appartenance",
                       "Securite", "Harcelement", "Satis_Vie")
vars_performance  <- c("Score_Maths", "Score_Lecture", "Score_Sciences", "Score_Crea")
vars_actives      <- c(vars_bienetre, vars_performance)

# Conversion du genre en facteur lisible (1 = Fille, 2 = Garçon dans PISA)
df_clust <- df_clust %>%
  mutate(Genre_label = factor(Genre,
                              levels = c(1, 2),
                              labels = c("Fille", "Garçon")))


# ══════════════════════════════════════════════════════════════════════════════
# BLOC 1 — STATISTIQUES DESCRIPTIVES PAR CLUSTER
# ══════════════════════════════════════════════════════════════════════════════

sink("resultats_acp.txt")

# Taille et proportion de chaque cluster
print("=== Répartition des élèves par cluster ===")
df_clust %>%
  count(clust) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  print()

# Tableau des moyennes par cluster pour toutes les variables actives
print("=== Moyennes par cluster ===")
df_clust %>%
  group_by(clust) %>%
  summarise(
    N = n(),
    across(all_of(vars_actives),
           ~round(mean(., na.rm = TRUE), 2))
  ) %>%
  print(width = Inf)

# Tableau des écarts-types (pour juger de l'homogénéité intra-cluster)
print("=== Écarts-types par cluster ===")
df_clust %>%
  group_by(clust) %>%
  summarise(
    across(all_of(vars_actives),
           ~round(sd(., na.rm = TRUE), 2))
  ) %>%
  print(width = Inf)

# V-test fourni directement par la HCPC — c'est la statistique clé à citer
# v.test > 2 : la variable est sur-représentée dans le cluster
print("=== V-tests : variables quantitatives caractéristiques ===")
print(res_hcpc$desc.var$quanti)

# Lien entre les clusters et les axes de l'ACP
res_hcpc$desc.axes

# Scores moyens en maths par cluster (interprétation académique)
by(res_hcpc$data.clust$Score_Maths, res_hcpc$data.clust$clust, mean)

# ══════════════════════════════════════════════════════════════════════════════
# BLOC 2 — TESTS STATISTIQUES
# ══════════════════════════════════════════════════════════════════════════════

# ── 2a. ANOVA + Tukey sur toutes les variables actives ───────────────────────
for (var in vars_actives) {
  cat("\n══════════════════════════════════════\n")
  cat("Variable :", var, "\n")
  
  formule  <- as.formula(paste(var, "~ clust"))
  aov_res  <- aov(formule, data = df_clust)
  
  cat("── ANOVA ──\n")
  print(summary(aov_res))
  
  cat("── Tukey (comparaisons deux à deux) ──\n")
  print(TukeyHSD(aov_res))
}

# ── 2b. Genre × Cluster : test du chi-² ──────────────────────────────────────
cat("\n══════════════════════════════════════\n")
cat("Genre × Cluster\n")

tab_genre <- table(df_clust$Genre_label, df_clust$clust)

cat("── Proportions par cluster (% en colonne) ──\n")
print(round(prop.table(tab_genre, margin = 2) * 100, 1))

cat("── Test du chi-² ──\n")
chi2 <- chisq.test(tab_genre)
print(chi2)
# V de Cramér : mesure la force de l'association (0 = aucune, 1 = parfaite)
cramer_v <- sqrt(chi2$statistic / (sum(tab_genre) * (min(dim(tab_genre)) - 1)))
cat("V de Cramér :", round(cramer_v, 3), "\n")

# ── 2c. Statut social × Cluster : ANOVA ──────────────────────────────────────
cat("\n══════════════════════════════════════\n")
cat("Statut social (ESCS) × Cluster\n")
aov_escs <- aov(Statut_Social ~ clust, data = df_clust)
print(summary(aov_escs))
print(TukeyHSD(aov_escs))


sink()



# ══════════════════════════════════════════════════════════════════════════════
# BLOC 3 — VISUALISATIONS
# ══════════════════════════════════════════════════════════════════════════════

# ── 3a. Boxplots : score en mathématiques par cluster ────────────────────────
ggplot(df_clust, aes(x = clust, y = Score_Maths, fill = clust)) +
  geom_boxplot(alpha = 0.7, outlier.size = 0.3, outlier.alpha = 0.3) +
  stat_summary(fun = mean, geom = "point",
               shape = 18, size = 3, color = "white") +
  scale_fill_manual(values = couleurs_profils, guide = "none") +
  labs(title    = "Performance en mathématiques selon les profils d'élèves",
       subtitle = "Le losange blanc représente la moyenne du groupe",
       x = NULL, y = "Score PISA moyen en mathématiques (10 valeurs plausibles)",
       caption = "Source : Enquête PISA 2022 – Élèves de 15 ans, Pays de l'OCDE") +
  theme_minimal(base_size = 12) +
  theme(plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(color = "grey40"))

# ── 3b. Grille de boxplots sur toutes les dimensions ─────────────────────────
labels_variables <- c(
  Anxiete_Maths  = "Anxiété\nmathématique",
  Gestion_Stress = "Résistance\nau stress",
  Appartenance   = "Sentiment\nd'appartenance",
  Securite       = "Sécurité\nperçue",
  Harcelement    = "Exposition au\nharcèlement",
  Satis_Vie      = "Satisfaction\nde vie",
  Score_Maths    = "Score\nmathématiques",
  Score_Lecture  = "Score\nlecture",
  Score_Sciences = "Score\nsciences",
  Score_Crea     = "Score\ncréativité"
)

df_long <- df_clust %>%
  select(clust, all_of(vars_actives)) %>%
  pivot_longer(-clust, names_to = "variable", values_to = "valeur") %>%
  mutate(variable = factor(variable,
                           levels = names(labels_variables),
                           labels = labels_variables))

ggplot(df_long, aes(x = clust, y = valeur, fill = clust)) +
  geom_boxplot(alpha = 0.7, outlier.size = 0.2, outlier.alpha = 0.2) +
  scale_fill_manual(values = couleurs_profils, guide = "none") +
  facet_wrap(~variable, scales = "free_y", ncol = 3) +
  labs(title   = "Distribution des dimensions de bien-être et performance par profil",
       x = NULL, y = NULL,
       caption = "Source : Enquête PISA 2022 – Élèves de 15 ans, Pays de l'OCDE") +
  theme_minimal(base_size = 10) +
  theme(plot.title  = element_text(face = "bold"),
        axis.text.x = element_text(size = 7),
        strip.text  = element_text(face = "bold"))

ggplot(df_clust, aes(x = clust, y = Score_Maths, fill = clust)) +
  geom_boxplot(alpha = 0.7, outlier.size = 0.3, outlier.alpha = 0.3) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "white") +
  scale_fill_manual(values = couleurs_profils, guide = "none") +
  # Cette ligne permet de renvoyer à la ligne les noms de profils trop longs
  scale_x_discrete(labels = function(x) str_wrap(x, width = 18)) + 
  labs(
    title = NULL, # Le titre sera à insérer via LaTeX/Quarto
    subtitle = "Note de lecture : La ligne centrale de la boîte indique la médiane, le losange blanc\nreprésente la moyenne du groupe.",
    x = NULL, 
    y = "Score PISA moyen en mathématiques",
    caption = "Champ : Élèves de 15 ans, Pays de l'OCDE\nSource : Enquête PISA 2022"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    # Mise en forme pour la note de lecture et la source
    plot.subtitle = element_text(size = 10, face = "italic", color = "gray30", margin = margin(b = 10)),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 1)
  )

# ── 3c. Profils parallèles normalisés (figure de synthèse pour la soutenance) 
normaliser <- function(x) (x - min(x, na.rm = TRUE)) / 
  (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))

moyennes_norm <- df_clust %>%
  group_by(clust) %>%
  summarise(across(all_of(vars_bienetre), ~mean(., na.rm = TRUE))) %>%
  mutate(across(all_of(vars_bienetre), normaliser)) %>%
  pivot_longer(-clust, names_to = "dimension", values_to = "score_norm") %>%
  mutate(dimension = factor(dimension,
                            levels = vars_bienetre,
                            labels = c("Anxiété\nmaths", "Résistance\nstress",
                                       "Appartenance", "Sécurité\nperçue",
                                       "Harcèlement", "Satisfaction\nvie")))

ggplot(moyennes_norm, aes(x = dimension, y = score_norm,
                          color = clust, group = clust)) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3.5) +
  scale_color_manual(values = couleurs_profils, name = "Profil") +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
  labs(title    = "Profil normalisé des clusters sur les dimensions de bien-être",
       subtitle = "Valeurs normalisées : 0 % = minimum observé, 100 % = maximum observé",
       x = NULL, y = "Score normalisé",
       caption = "Source : Enquête PISA 2022 – Élèves de 15 ans, Pays de l'OCDE") +
  theme_minimal(base_size = 12) +
  theme(plot.title      = element_text(face = "bold"),
        plot.subtitle   = element_text(color = "grey40"),
        legend.position = "bottom")

# 1. Définition d'une nouvelle palette de couleurs plus professionnelle
# (Assure-toi que les noms à gauche correspondent exactement aux niveaux de ta variable 'clust'. 
# Si ton tableau utilise "Profil 1", "Profil 2", etc., remplace les noms ici).
nouvelles_couleurs <- c(
  "La double vulnérabilité" = "#4C72B0",     # Bleu sourd
  "Les performeuses anxieuses" = "#DD8452",  # Orange doux
  "Les épanouis créatifs" = "#C44E52",       # Rouge brique
  "Les performeurs sereins" = "#55A868"      # Vert sauge
)

# 2. Création du graphique
ggplot(moyennes_norm, aes(x = dimension, y = score_norm, color = clust, group = clust)) +
  geom_line(linewidth = 1.2, alpha = 0.85) +
  geom_point(size = 3.5) +
  scale_color_manual(values = nouvelles_couleurs, name = NULL) + # name = NULL enlève le titre "Profil" de la légende
  # Coupe les noms des dimensions sur l'axe X pour qu'ils prennent moins de place en largeur
  scale_x_discrete(labels = function(x) str_wrap(x, width = 12)) +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
  labs(
    title = NULL, # Le titre principal ira dans ton LaTeX/Quarto
    subtitle = "Note de lecture : 0 % correspond au minimum observé dans l'échantillon, 100 % au maximum.\nCe graphique compare l'intensité des dimensions de bien-être entre les profils.",
    x = NULL, 
    y = "Score normalisé",
    caption = "Champ : Élèves de 15 ans, Pays de l'OCDE\nSource : Enquête PISA 2022"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.subtitle = element_text(size = 10, face = "italic", color = "gray30", margin = margin(b = 12)),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 1),
    legend.position = "bottom",
    legend.text = element_text(size = 10)
  ) +
  # Force la légende à s'étaler sur 2 lignes pour éviter que les longs noms ne sortent du cadre
  guides(color = guide_legend(nrow = 2, byrow = TRUE))

# ── 3d. Répartition du genre par cluster (barres empilées) ───────────────────
df_genre_prop <- df_clust %>%
  filter(!is.na(Genre_label)) %>%
  count(clust, Genre_label) %>%
  group_by(clust) %>%
  mutate(pct = n / sum(n))

ggplot(df_genre_prop, aes(x = clust, y = pct, fill = Genre_label)) +
  geom_col(alpha = 0.85) +
  scale_fill_manual(values = c("Fille" = "#E8A0BF", "Garçon" = "#7EC8E3"),
                    name = "Genre") +
  scale_y_continuous(labels = percent_format()) +
  labs(title   = "Répartition du genre au sein de chaque profil d'élèves",
       x = NULL, y = "Proportion",
       caption = "Source : Enquête PISA 2022 – Élèves de 15 ans, Pays de l'OCDE") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

ggplot(df_genre_prop, aes(x = clust, y = pct, fill = Genre_label)) +
  geom_col(alpha = 0.85) +
  scale_fill_manual(
    values = c("Fille" = "#E8A0BF", "Garçon" = "#7EC8E3"),
    name = "Genre"
    ggplot(df_genre_prop, aes(x = clust, y = pct, fill = Genre_label)) +
      geom_col(alpha = 0.85) +
      scale_fill_manual(
        values = c("Fille" = "#E8A0BF", "Garçon" = "#7EC8E3"),
        name = "Genre"
      ) +
      scale_x_discrete(labels = function(x) str_wrap(x, width = 18)) +
      scale_y_continuous(labels = percent_format()) +
      labs(
        title = NULL, 
        # On ajoute un \n pour forcer le retour à la ligne proprement
        subtitle = "Note de lecture : Le graphique représente la proportion de filles\net de garçons à l'intérieur de chaque profil.",
        x = NULL, 
        y = "Proportion",
        caption = "Champ : Élèves de 15 ans, Pays de l'OCDE\nSource : Enquête PISA 2022"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.subtitle = element_text(size = 10, face = "italic", color = "gray30", margin = margin(b = 10)),
        plot.caption = element_text(size = 9, color = "gray50", hjust = 1)
      )
    
    
# ── 3e. Statut social par cluster ────────────────────────────────────────────
ggplot(df_clust, aes(x = clust, y = Statut_Social, fill = clust)) +
  geom_boxplot(alpha = 0.7, outlier.size = 0.3, outlier.alpha = 0.3) +
  stat_summary(fun = mean, geom = "point",
               shape = 18, size = 3, color = "white") +
  scale_fill_manual(values = couleurs_profils, guide = "none") +
  labs(title   = "Statut socio-économique selon les profils d'élèves",
       x = NULL, y = "Indice ESCS",
       caption = "Source : Enquête PISA 2022 – Élèves de 15 ans, Pays de l'OCDE") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))


library(stringr) 

ggplot(df_clust, aes(x = clust, y = Statut_Social, fill = clust)) +
  geom_boxplot(alpha = 0.7, outlier.size = 0.3, outlier.alpha = 0.3) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "white") +
  scale_fill_manual(values = couleurs_profils, guide = "none") +
  # Cette ligne permet de renvoyer à la ligne les noms de profils trop longs pour la lisibilité
  scale_x_discrete(labels = function(x) str_wrap(x, width = 18)) + 
  labs(
    title = NULL, # On enlève le titre, tu le mettras dans ton rapport LaTeX/Quarto
    subtitle = "Note de lecture : La ligne centrale indique la médiane, le losange blanc représente la moyenne.\nUne valeur de 0 correspond au niveau socio-économique moyen de l'OCDE.",
    x = NULL, 
    y = "Indice ESCS",
    caption = "Champ : Élèves de 15 ans, Pays de l'OCDE\nSource : Enquête PISA 2022"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    # Mise en forme pour bien distinguer la note de lecture et la source
    plot.subtitle = element_text(size = 10, face = "italic", color = "gray30", margin = margin(b = 10)),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 1)
  )
