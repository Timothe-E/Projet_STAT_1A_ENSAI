'Analyse bivariée'

library(aws.s3)
BUCKET <- "kilianc"
FILE_KEY_1 <- "Projet_Stat_1A_ENSAI/stu_qqq.rds"
FILE_KEY_2 <- "Projet_Stat_1A_ENSAI/Base_France_BienEtre.rds"

install.packages("corrplot")
install.packages("FactoMineR")
library(ggplot2)
library(dplyr)
library(corrplot)
library(FactoMineR)


df_projet <- aws.s3::s3read_using(
  FUN = readRDS,
  object = FILE_KEY_2,
  bucket = BUCKET,
  opts = list("region" = "")
)

names(df_projet)


vars_etude <- c("Score_Maths", "Satisfaction_Vie", "Sentiment_Appartenance", 
                "Anxiete_Maths", "Exposition_Harcelement", "Statut_Social")

mat_corr <- cor(df_projet[, vars_etude], use = "complete.obs")

# Heatmap
rownames(mat_corr) <- c("Maths", "Satisfaction", "Appartenance", "Anxiété", "Harcèlement", "Social (ESCS)")
colnames(mat_corr) <- c("Maths", "Satisfaction", "Appartenance", "Anxiété", "Harcèlement", "Social (ESCS)")

# 3. Affichage optimisé
corrplot(mat_corr, 
         method = "color", 
         type = "upper",          # On garde juste le triangle du haut
         order = "hclust",        # On regroupe les variables qui se ressemblent
         addCoef.col = "black",   # Couleur des chiffres
         tl.col = "black",        # Couleur du texte
         tl.srt = 45,             # Rotation du texte à 45 degrés (CRUCIAL)
         tl.cex = 0.8,            # Taille du texte un peu réduite
         number.cex = 0.8,        # Taille des chiffres un peu réduite
         col = colorRampPalette(c("#D73027", "white", "#4575B4"))(200), # Palette Rouge-Blanc-Bleu lisible
         diag = FALSE,            # On enlève la diagonale de 1 (inutile)
         title = "Corrélations entre Bien-être et Performance",
         mar = c(0,0,2,0))        # Marges pour ne pas couper le titre

# LIEN ANXIÉTÉ / PERFORMANCE 
ggplot(df_projet, aes(x = Anxiete_Maths, y = Score_Maths)) +
  geom_point(alpha = 0.1, color = "steelblue") +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Impact de l'anxiété sur les résultats scolaires",
       subtitle = paste("Corrélation :", round(cor(df_projet$Anxiete_Maths, df_projet$Score_Maths, use="complete.obs"), 2)),
       x = "Indice d'anxiété mathématique",
       y = "Score en Mathématiques") +
  theme_minimal()

# DISPARITÉS DE GENRE
df_projet$Genre_Label <- as.factor(df_projet$Sexe) 

ggplot(df_projet, aes(x = Genre_Label, y = Anxiete_Maths, fill = Genre_Label)) +
  geom_boxplot(outlier.alpha = 0.2) +
  labs(title = "L'anxiété mathématique selon le genre",
       x = "Sexe (1 / 2)",
       y = "Niveau d'anxiété") +
  theme_light() +
  guides(fill = "none")

# INÉGALITÉS SOCIALES
df_projet_classes <- df_projet %>%
  mutate(Classe_Sociale = ntile(Statut_Social, 4))

ggplot(df_projet_classes, aes(x = as.factor(Classe_Sociale), y = Score_Maths, fill = as.factor(Classe_Sociale))) +
  geom_boxplot() +
  scale_x_discrete(labels = c("1" = "Défavorisés", "2" = "Moyens -", "3" = "Moyens +", "4" = "Favorisés")) +
  labs(title = "La réussite en maths dépend-elle du milieu social ?",
       x = "Quartiles de Statut Social (ESCS)",
       y = "Score en Mathématiques") +
  theme_minimal() +
  guides(fill = "none")

# Satisfaction Vie / Performance

ggplot(df_projet, aes(x = as.factor(Satisfaction_Vie), y = Score_Maths)) +
  geom_boxplot(fill = "lightblue", color = "darkblue") +
  labs(title = "Satisfaction de vie et réussite scolaire",
       x = "Note de satisfaction de vie (0 à 10)",
       y = "Score en Mathématiques") +
  theme_minimal()

%# Anxiété

df_projet_anx <- df_projet %>%
  mutate(Niveau_Anxiete = ntile(Anxiete_Maths, 3)) %>%
  mutate(Label_Anxiete = factor(Niveau_Anxiete, labels = c("Faible", "Moyen", "Fort")))

ggplot(df_projet_anx, aes(x = Label_Anxiete, y = Score_Maths, fill = Label_Anxiete)) +
  geom_boxplot(alpha = 0.7) +
  scale_fill_brewer(palette = "Reds") +
  labs(title = "Perte de performance selon le niveau d'anxiété",
       x = "Niveau d'anxiété mathématique",
       y = "Score en Mathématiques") +
  theme_light() +
  guides(fill = "none")

# Calcul des moyennes pour ton texte
aggregate(Score_Maths ~ Label_Anxiete, data = df_projet_anx, mean)
