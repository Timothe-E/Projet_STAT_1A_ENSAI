'Analyse bivariée'

library(aws.s3)
BUCKET <- "kilianc"
FILE_KEY_1 <- "Projet_Stat_1A_ENSAI/stu_qqq.rds"
FILE_KEY_2 <- "Projet_Stat_1A_ENSAI/Base_France_BienEtre.rds"

install.packages("corrplot")
install.packages("FactoMineR")
library(ggplot2)
library(tidyverse)
library(dplyr)
library(corrplot)
library(FactoMineR)

rm(list=ls())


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


cor(df_projet$Exposition_Harcelement, df_projet$Score_Maths, use = "complete.obs")
# LIEN ANXIÉTÉ / PERFORMANCE 
ggplot(df_projet, aes(x = Anxiete_Maths, y = Score_Maths)) +
  geom_point(alpha = 0.1, color = "steelblue") +
  geom_smooth(method = "lm", color = "red") +
  labs(title = "Impact de l'anxiété sur les résultats scolaires",
       subtitle = paste("Corrélation :", round(cor(df_projet$Anxiete_Maths, df_projet$Score_Maths, use="complete.obs"), 2)),
       x = "Indice d'anxiété mathématique",
       y = "Score en Mathématiques", 
      caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, monde")+
  theme_pisa

# DISPARITÉS DE GENRE
df_projet$Genre_Label <- as.factor(df_projet$Sexe) 

ggplot(df_projet, aes(x = Genre_Label, y = Anxiete_Maths, fill = Genre_Label)) +
  geom_boxplot(outlier.alpha = 0.2) +
  labs(title = "L'anxiété mathématique selon le genre",
       x = "Sexe (1 / 2)",
       y = "Niveau d'anxiété",
       caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France") +
  theme_light() +
  guides(fill = "none")

ggplot(df_projet, aes(x = Genre_Label, y = Score_Maths, fill = Genre_Label)) +
  geom_boxplot(outlier.alpha = 0.2) +
  labs(title = "La performance selon le genre",
       x = "Sexe (1 / 2)",
       y = "Score en mathématiques",
caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France")+
  theme_light() +
  guides(fill = "none")


ggplot(df_projet, aes(x = as.factor(Satisfaction_Vie), y = Score_Maths)) +
  geom_boxplot(fill = "lightblue", color = "darkblue") +
  labs(title = "Satisfaction de vie et réussite scolaire",
       x = "Note de satisfaction de vie (0 à 10)",
       y = "Score en Mathématiques",
       caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France") +
  theme_minimal()

# INÉGALITÉS SOCIALES
df_projet_classes <- df_projet %>%
  mutate(Classe_Sociale = ntile(Statut_Social, 4)) %>% drop_na(Classe_Sociale)

ggplot(df_projet_classes, aes(x = as.factor(Classe_Sociale), y = Score_Maths, fill = as.factor(Classe_Sociale))) +
  geom_boxplot() +
  scale_x_discrete(labels = c("1" = "Défavorisés", "2" = "Moyens -", "3" = "Moyens +", "4" = "Favorisés")) +
  labs(title = "La réussite en maths dépend-elle du milieu social ?",
       x = "Quartiles de Statut Social (ESCS)",
       y = "Score en Mathématiques",
      caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, Pays de l'OCDE") +
  theme_minimal() +
  guides(fill = "none")

# Satisfaction Vie / Performance

ggplot(df_projet, aes(x = as.factor(Satisfaction_Vie), y = Score_Maths)) +
  geom_boxplot(fill = "lightblue", color = "darkblue") +
  labs(title = "Satisfaction de vie et réussite scolaire",
       x = "Note de satisfaction de vie (0 à 10)",
       y = "Score en Mathématiques",
       caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France") +
  theme_pisa

# Anxiété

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

# Calcul des moyennes 
aggregate(Score_Maths ~ Label_Anxiete, data = df_projet_anx, mean)

modele <- lm(Score_Maths ~ Anxiete_Maths + Statut_Social + Sexe, data = df_projet)

modele2 <- lm(Score_Maths ~ Anxiete_Maths, data = df_projet)

summary(modele)
summary(modele2)
confint(modele2)



test_corr <- cor.test(df_projet$Exposition_Harcelement, df_projet$Score_Maths)

print("--- Résultat du test de corrélation (Harcèlement vs Maths) ---")
print(paste("Coefficient de corrélation (r) :", round(test_corr$estimate, 3)))
print(paste("P-value :", format.pval(test_corr$p.value)))
# Si r est proche de 0 (ex: -0.05), c'est qu'il n'y a pas de lien linéaire global.

# --- 2. L'ANALYSE PAR SEUILS (L'effet de seuil existe-t-il ?) ---
# On coupe la variable Harcèlement en 3 catégories pour voir si les "très harcelés" décrochent.
# Note : L'indice BULLIED est souvent centré sur 0.
df_detail <- df_projet %>%
  mutate(Classe_Harcelement = case_when(
    Exposition_Harcelement < -0.5 ~ "1. Pas/Peu Harcelé",
    Exposition_Harcelement >= -0.5 & Exposition_Harcelement < 1 ~ "2. Harcèlement Moyen",
    Exposition_Harcelement >= 1 ~ "3. Fortement Harcelé"
  )) %>%
  drop_na(Classe_Harcelement)

# Tableau des moyennes par groupe
print("--- Moyenne des notes selon le niveau de harcèlement ---")
print(aggregate(Score_Maths ~ Classe_Harcelement, data = df_detail, FUN = mean))

# Le Boxplot pour visualiser les différences
ggplot(df_detail, aes(x = Classe_Harcelement, y = Score_Maths, fill = Classe_Harcelement)) +
  geom_boxplot(alpha = 0.6) +
  scale_fill_manual(values = c("#66C2A5", "#FC8D62", "#8DA0CB")) +
  labs(
    title = "Impact du niveau de harcèlement sur la note en maths",
    subtitle = "Vérification d'un effet de seuil",
    x = "Niveau d'exposition au harcèlement",
    y = "Score en Mathématiques",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

modele <- lm(Score_Maths ~ Anxiete_Maths, data = df_projet)
summary(modele) # Pour voir le coefficient et la p-value
confint(modele) # Pour vérifier l'intervalle de confiance du coefficient

summary(lm(Score_Maths ~ Satisfaction_Vie, data = df_projet))
