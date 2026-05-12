library(FactoMineR)
library(factoextra)
library(dplyr)
library(ggplot2)
library(tidyr)
library(scales)

# ── 1. SÉLECTION DES VARIABLES ───────────────────────────────────────────────
# Variables actives : indices quantitatifs continus → ACP justifiée
# Variables illustratives : ne participent pas à la construction des axes
#   mais permettent de caractériser les clusters a posteriori

df_acp <- pisa %>%
  select(
    # ── VARIABLES ACTIVES ──────────────────────────────────────────────
    Anxiete_Maths           = ANXMAT,       # Anxiété mathématique
    Sentiment_Appartenance  = BELONG,       # Sentiment d'appartenance à l'école
    Exposition_Harcelement  = BULLIED,      # Exposition au harcèlement  (noter : BULLIED et non BEINGBULLIED)
    
    STRESAGR,     # Résistance au stress (capacité de régulation) — AJOUT
    FEELSAFE,     # Sécurité perçue dans l'environnement scolaire — AJOUT
    LIFESAT,      # Satisfaction de vie composite — AJOUT (remplace ST016Q01NA)
    
    starts_with("PV") & ends_with("MATH"),
    starts_with("PV") & ends_with("READ"),
    starts_with("PV") & ends_with("SCIE"),
    
    Score_Crea = CREATSCH,     # Score créativité
    
    # ── VARIABLES ILLUSTRATIVES ────────────────────────────────────────
    Statut_Social = ESCS,                # Statut socio-économique (col. 11)
    Connexions_sociales = SOCCON,        # Qualité des connexions sociales pour le soutien — AJOUT (col. 12)
    Connexions_parentales = SOCONPA      # Connexion parentale — AJOUT (col. 13)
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
saveRDS(df_acp, file="acp.rds")


# ── 2. ACP ───────────────────────────────────────────────────────────────────
# scale.unit = TRUE : indispensable car les variables sont sur des échelles
#   différentes (scores PISA ~500, indices OCDE centrés sur 0)
# quanti.sup = 8 : ESCS est illustratif (col. 8), n'influe pas sur les axes

res_acp <- PCA(df_acp,
               quanti.sup = c(8, 9, 10),  # ESCS, SOCCON, SOCONPA illustratives
               scale.unit = TRUE,
               graph      = FALSE)

# Choix du nombre d'axes à retenir (critère de Kaiser : valeurs propres > 1)
fviz_screeplot(res_acp, addlabels = TRUE, ylim = c(0, 50))

# Cercle des corrélations — couleur selon la contribution aux axes
fviz_pca_var(res_acp,
             col.var      = "contrib",
             gradient.cols = c("#B0BEC5", "#F9A825", "#E53935"),
             repel        = TRUE,
             title        = "Cercle des corrélations – ACP Bien-être et Performances")

# ── 3. HCPC ──────────────────────────────────────────────────────────────────
# nb.clust = -1 : l'algorithme choisit le nombre optimal par le critère
#   d'inertie (saut maximal sur le dendrogramme). Si le résultat est 3,
#   cela valide votre choix initial ; sinon, vous pouvez le défendre.
# On travaille sur les coordonnées ACP, pas sur les données brutes.

res_hcpc <- HCPC(res_acp, nb.clust = -1, graph = FALSE)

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

# ── 5. DESCRIPTION DES CLUSTERS ──────────────────────────────────────────────

# Variables quantitatives qui caractérisent chaque cluster (v.test)
# v.test > 2 : la variable caractérise significativement le cluster
res_hcpc$desc.var$quanti

# Lien entre les clusters et les axes de l'ACP
res_hcpc$desc.axes

# Scores moyens en maths par cluster (interprétation académique)
by(df_acp$PV1MATH, res_hcpc$data.clust$clust, mean)

# ── 6. VALIDATION STATISTIQUE ────────────────────────────────────────────────

# ANOVA : les 3 clusters ont-ils des performances significativement différentes ?
anova_clusters <- aov(PV1MATH ~ clust, data = res_hcpc$data.clust)
summary(anova_clusters)

# Test de Tukey : comparaisons deux à deux entre clusters
TukeyHSD(anova_clusters)









# ══════════════════════════════════════════════════════════════════════════════
# PRÉPARATION : récupérer les données avec le label de cluster
# ══════════════════════════════════════════════════════════════════════════════

# res_hcpc$data.clust contient les données originales + la colonne "clust"
df_clust <- res_hcpc$data.clust

# Renommer les clusters avec des labels métier pour tous les graphiques
df_clust$clust <- factor(df_clust$clust,
                         levels = c(1, 2, 3),
                         labels = c("Profil 1\nIntégration sereine",
                                    "Profil 2\nAnxiété de performance",
                                    "Profil 3\nVulnérabilité cumulée"))

couleurs_profils <- c("#4E79A7", "#F28E2B", "#E15759")  # bleu, orange, rouge


# ══════════════════════════════════════════════════════════════════════════════
# BLOC 1 — STATISTIQUES DESCRIPTIVES PAR CLUSTER
# ══════════════════════════════════════════════════════════════════════════════

# Tableau des moyennes et écarts-types pour les variables clés
variables_cles <- c("ANXMAT", "STRESAGR", "BELONG", "FEELSAFE",
                    "BULLIED", "LIFESAT", "PV1MATH", "PV1READ", "PV1SCIE")

table_descriptive <- df_clust %>%
  group_by(clust) %>%
  summarise(
    N              = n(),
    across(all_of(variables_cles),
           list(moy = ~round(mean(., na.rm = TRUE), 2),
                sd  = ~round(sd(.,   na.rm = TRUE), 2)),
           .names = "{.col}_{.fn}")
  )

print("=== Statistiques descriptives par cluster ===")
print(table_descriptive)

# Taille relative des clusters (en %)
print("=== Répartition des élèves par cluster ===")
df_clust %>%
  count(clust) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  print()


# ══════════════════════════════════════════════════════════════════════════════
# BLOC 2 — TESTS STATISTIQUES (ANOVA + TUKEY)
# Valide que les clusters sont bien distincts sur chaque variable clé
# ══════════════════════════════════════════════════════════════════════════════

resultats_anova <- lapply(variables_cles, function(var) {
  formule <- as.formula(paste(var, "~ clust"))
  aov_res <- aov(formule, data = df_clust)
  tukey   <- TukeyHSD(aov_res)
  
  cat("\n══════════════════════════════════════\n")
  cat("Variable :", var, "\n")
  cat("── ANOVA ──\n")
  print(summary(aov_res))
  cat("── Test de Tukey (comparaisons deux à deux) ──\n")
  print(tukey)
})


# ══════════════════════════════════════════════════════════════════════════════
# BLOC 3 — VISUALISATIONS
# ══════════════════════════════════════════════════════════════════════════════

# ── 3a. Boxplots des scores en mathématiques par cluster ─────────────────────
ggplot(df_clust, aes(x = clust, y = PV1MATH, fill = clust)) +
  geom_boxplot(alpha = 0.7, outlier.size = 0.3, outlier.alpha = 0.3) +
  scale_fill_manual(values = couleurs_profils, guide = "none") +
  stat_summary(fun = mean, geom = "point", shape = 18,
               size = 3, color = "white") +
  labs(title    = "Performance en mathématiques selon les profils d'élèves",
       subtitle = "Le losange blanc représente la moyenne du groupe",
       x        = NULL,
       y        = "Score PISA en mathématiques",
       caption  = "Source : Enquête PISA 2022 – Élèves de 15 ans, Pays de l'OCDE") +
  theme_minimal(base_size = 12) +
  theme(plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(color = "grey40"))

# ── 3b. Boxplots de toutes les variables de bien-être (en grille) ────────────
df_long <- df_clust %>%
  select(clust, all_of(variables_cles)) %>%
  pivot_longer(cols = -clust, names_to = "variable", values_to = "valeur")

# Labels lisibles pour les variables
labels_variables <- c(
  ANXMAT   = "Anxiété\nmathématique",
  STRESAGR = "Résistance\nau stress",
  BELONG   = "Sentiment\nd'appartenance",
  FEELSAFE = "Sécurité\nperçue",
  BULLIED  = "Exposition au\nharcèlement",
  LIFESAT  = "Satisfaction\nde vie",
  PV1MATH  = "Score\nmathématiques",
  PV1READ  = "Score\lecture",
  PV1SCIE  = "Score\nsciences"
)

df_long$variable <- factor(df_long$variable,
                           levels = names(labels_variables),
                           labels = labels_variables)

ggplot(df_long, aes(x = clust, y = valeur, fill = clust)) +
  geom_boxplot(alpha = 0.7, outlier.size = 0.2, outlier.alpha = 0.2) +
  scale_fill_manual(values = couleurs_profils, guide = "none") +
  facet_wrap(~variable, scales = "free_y", ncol = 3) +
  labs(title   = "Distribution des variables de bien-être et de performance par profil",
       x       = NULL,
       y       = NULL,
       caption = "Source : Enquête PISA 2022 – Élèves de 15 ans, Pays de l'OCDE") +
  theme_minimal(base_size = 10) +
  theme(plot.title  = element_text(face = "bold"),
        axis.text.x = element_text(size = 7),
        strip.text  = element_text(face = "bold"))

# ── 3c. Graphique radar des profils moyens ───────────────────────────────────
# Ce graphique synthétise visuellement les 3 profils sur toutes les dimensions
# Il faut normaliser les variables entre 0 et 1 pour les comparer sur un même axe

# Variables à inclure dans le radar (uniquement les indices de bien-être,
# pas les scores de performance qui ont une échelle très différente)
vars_radar <- c("ANXMAT", "STRESAGR", "BELONG", "FEELSAFE", "BULLIED", "LIFESAT")

moyennes_radar <- df_clust %>%
  group_by(clust) %>%
  summarise(across(all_of(vars_radar), ~mean(., na.rm = TRUE)))

# Normalisation min-max entre 0 et 1
normaliser <- function(x) (x - min(x)) / (max(x) - min(x))

moyennes_norm <- moyennes_radar %>%
  mutate(across(all_of(vars_radar), normaliser))

# Passage en format long pour ggplot
radar_long <- moyennes_norm %>%
  pivot_longer(-clust, names_to = "dimension", values_to = "score_norm")

radar_long$dimension <- factor(radar_long$dimension,
                               levels = vars_radar,
                               labels = c("Anxiété\nmaths", "Résistance\nstress",
                                          "Appartenance", "Sécurité\nperçue",
                                          "Harcèlement", "Satisfaction\nvie"))

# Graphique en barres parallèles (alternative robuste au radar avec ggplot)
ggplot(radar_long, aes(x = dimension, y = score_norm,
                       color = clust, group = clust)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_color_manual(values = couleurs_profils, name = "Profil") +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
  labs(title    = "Profil normalisé des 3 clusters sur les dimensions de bien-être",
       subtitle = "Valeurs normalisées entre 0 % (min observé) et 100 % (max observé)",
       x        = NULL,
       y        = "Score normalisé",
       caption  = "Source : Enquête PISA 2022 – Élèves de 15 ans, Pays de l'OCDE") +
  theme_minimal(base_size = 12) +
  theme(plot.title    = element_text(face = "bold"),
        plot.subtitle = element_text(color = "grey40"),
        legend.position = "bottom")


# ══════════════════════════════════════════════════════════════════════════════
# BLOC 4 — VARIABLES DE CONTRÔLE : genre et milieu social selon les clusters
# Permet de vérifier si les profils reflètent simplement des inégalités
# préexistantes (ce que votre partie 4 analyse déjà pour l'ensemble)
# ══════════════════════════════════════════════════════════════════════════════

# ── 4a. Milieu social (ESCS) par cluster ────────────────────────────────────
ggplot(df_clust, aes(x = clust, y = ESCS, fill = clust)) +
  geom_boxplot(alpha = 0.7, outlier.size = 0.3, outlier.alpha = 0.3) +
  scale_fill_manual(values = couleurs_profils, guide = "none") +
  labs(title   = "Statut socio-économique selon les profils d'élèves",
       x       = NULL,
       y       = "Indice ESCS (statut socio-économique)",
       caption = "Source : Enquête PISA 2022") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

# ANOVA sur ESCS : les clusters diffèrent-ils par leur milieu social ?
anova_escs <- aov(ESCS ~ clust, data = df_clust)
cat("\n=== ANOVA : ESCS selon les clusters ===\n")
print(summary(anova_escs))
print(TukeyHSD(anova_escs))

# ── 4b. Répartition du genre par cluster (si ST004D01T disponible) ───────────
if ("ST004D01T" %in% colnames(df_clust)) {
  
  df_clust$genre <- factor(df_clust$ST004D01T,
                           levels = c(1, 2),
                           labels = c("Fille", "Garçon"))
  
  # Tableau croisé cluster × genre
  tab_genre <- table(df_clust$clust, df_clust$genre)
  cat("\n=== Tableau croisé cluster × genre ===\n")
  print(prop.table(tab_genre, margin = 1) * 100)  # % en ligne
  
  # Test du chi-² : la répartition genre est-elle uniforme entre clusters ?
  chi2_genre <- chisq.test(tab_genre)
  cat("\n=== Test chi-² : genre × cluster ===\n")
  print(chi2_genre)
  
  # Visualisation
  df_genre_long <- as.data.frame(prop.table(tab_genre, margin = 1)) %>%
    rename(clust = Var1, genre = Var2, proportion = Freq)
  
  ggplot(df_genre_long, aes(x = clust, y = proportion, fill = genre)) +
    geom_col(position = "fill", alpha = 0.85) +
    scale_fill_manual(values = c("#E8A0BF", "#7EC8E3"), name = "Genre") +
    scale_y_continuous(labels = percent_format()) +
    labs(title   = "Répartition du genre au sein de chaque profil d'élèves",
         x       = NULL,
         y       = "Proportion",
         caption = "Source : Enquête PISA 2022") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(face = "bold"))
}
