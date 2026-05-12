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
    Satis_Vie    = LIFESAT, 
    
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

