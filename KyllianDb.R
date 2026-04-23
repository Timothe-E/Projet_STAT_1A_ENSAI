'Analyse note d_étape'
install.packages("FactoMineR")
library("FactoMineR")
install.packages("dplyr")
library("dplyr")
library(aws.s3)
library(ggplot2)
install.packages("corrplot")
library(corrplot)
library(tidyverse)

BUCKET <- "kylliandb"
#FILE_KEY_1 <- "Projet_Stat_1A_ENSAI/stu_qqq.rds"
FILE_KEY_2 <- "Projet_Stat_1A_ENSAI/Base_France_BienEtre.rds"
#FILE_KEY_3 <- "Projet_Stat_1A_ENSAI/Base_Statv2.rds"
FILE_KEY_4 <-"Projet_Stat_1A_ENSAI/base_monde_V1.rds"

df_projet_fr <- aws.s3::s3read_using(
  FUN = readRDS,
  object = FILE_KEY_2,
  bucket = BUCKET,
  opts = list("region" = "")
)

df_projet <- aws.s3::s3read_using(
  FUN = readRDS,
  object = FILE_KEY_4,
  bucket = BUCKET,
  opts = list("region" = "")
)

#généraux

theme_pisa <- theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "grey30"),
    plot.caption = element_text(size = 8, color = "grey50", face = "italic"),
    axis.title = element_text(size = 10)
  )


summary(df_projet)
summary(df_projet_fr)

#Figure 1 - Anxiété Mathématiques

ggplot(df_projet, aes(x = Anxiete_Maths)) +
  # Histogramme en orange (Y est par défaut le nombre d'élèves)
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#E67E22", color = "white", alpha = 0.8) +
  
  # Ligne verticale rouge pour la moyenne française
  #geom_vline(aes(xintercept = mean(Anxiete_Maths, na.rm = TRUE)), 
   #          color = "darkred", linetype = "dashed", linewidth = 1) +
  
  # Textes et Labels
  labs(
    subtitle = "Indice standardisé. Plus l'indice est élevé, plus l'anxiété est forte.",
    x = "Indice d'Anxiété (ANXMAT)",
    y = "Densité",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, Pays de l'OCDE"
  ) +
  theme_pisa

# Test de corrélation de Pearson entre l'anxiété et les notes
print("--- Test de Pearson : Anxiété et Maths ---")
cor.test(df_projet$Anxiete_Maths, df_projet$Score_Maths, use = "complete.obs")

#Figure 2 - Satisfaction de Vie

ggplot(df_projet, aes(x = factor(Satisfaction_Vie, exclude = NULL))) +
  # L'argument y = after_stat(prop) permet de passer en densité/proportion
  # L'argument group = 1 est obligatoire pour que R calcule la proportion sur le total
  geom_bar(aes(y = after_stat(prop), group = 1), fill = "lightblue", color = "white") +
  
  # On remplace scale_x_continuous par scale_x_discrete car on utilise un factor
  scale_x_discrete(na.translate = TRUE, labels = function(x) ifelse(is.na(x), "NA", x)) +
  
  labs(x = "Note (0-10) et Non-réponses",
       y = "Densité",
       caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, Pays de l'OCDE") +
  theme_pisa


#Figure 3 - Bivarié entre score mathématique et satisfaction de vie

ggplot(df_projet, aes(x = as.factor(Satisfaction_Vie), y = Score_Maths)) +
  geom_boxplot(fill = "lightblue", color = "darkblue") +
  labs(x = "Note de satisfaction de vie (0 à 10)",
       y = "Score en Mathématiques",
       caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, Pays de l'OCDE") +
  theme_minimal()

# 1. Base propre pour la satisfaction de vie
df_satisfaction <- df_projet %>%
  drop_na(Satisfaction_Vie, Score_Maths) %>%
  mutate(Satisfaction_Groupe = as.factor(Satisfaction_Vie))

# 2. Le test de l'ANOVA
anova_satisfaction <- aov(Score_Maths ~ Satisfaction_Groupe, data = df_satisfaction)

# 3. Affichage du résultat
summary(anova_satisfaction)

#Figure 4 - Distribution du sentiment d'appartenance

ggplot(df_projet, aes(x = Sentiment_Appartenance)) +
  # Histogramme en violet clair
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#9B59B6", color = "white", alpha = 0.7) +
  
  
  # Ligne verticale rouge pour montrer la moyenne française
  #geom_vline(aes(xintercept = mean(Sentiment_Appartenance, na.rm = TRUE)), 
   #          color = "red", linetype = "dashed", linewidth = 0.8) +
  
  # Textes et Labels
  labs(
    subtitle = "Indice standardisé. Une valeur négative indique un sentiment d'appartenance plus faible.",
    x = "Indice d'Appartenance (BELONG)",
    y = "Densité",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, Pays de l'OCDE"
  ) + theme_pisa

#Figure 5 - Expostion au harcélement scolaire

ggplot(df_projet, aes(x = Exposition_Harcelement)) +
  geom_histogram(aes(y = after_stat(density)),bins = 20, fill = "firebrick", color = "white") +
  labs(
    subtitle = "La majorité des élèves déclarent une exposition faible (valeurs négatives ou proches de 0)",
    x = "Indice d'exposition (BEINGBULLIED)",
    y = "Densité",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, Pays de L'OCDE"
  ) +
  theme_pisa

#Figure 6 (tableau est en Latex) - effet de seuil 

df_detail <- df_projet %>%
  mutate(Classe_Harcelement = case_when(
    Exposition_Harcelement < -1 ~ "1. Pas/Peu Harcelé",
    Exposition_Harcelement >= -1 & Exposition_Harcelement < 2 ~ "2. Harcèlement Moyen",
    Exposition_Harcelement >= 2 ~ "3. Fortement Harcelé"
  )) %>%
  drop_na(Classe_Harcelement)

# 1. Création de la base propre pour le harcèlement (en enlevant les NA)
df_harcelement <- df_projet %>%
  mutate(Classe_Harcelement = case_when(
    Exposition_Harcelement < -1 ~ "1. Pas/Peu Harcelé",
    Exposition_Harcelement >= -1 & Exposition_Harcelement < 2 ~ "2. Harcèlement Moyen",
    Exposition_Harcelement >= 2 ~ "3. Fortement Harcelé"
  )) %>%
  drop_na(Classe_Harcelement, Score_Maths)

# 2. Le test de l'ANOVA
anova_harc <- aov(Score_Maths ~ Classe_Harcelement, data = df_harcelement)

# 3. Afficher le résultat global
print("--- Résultat de l'ANOVA Globale ---")
summary(anova_harc)

# 4. Le test de Tukey (Le plus important pour ton effet de seuil !)
print("--- Différences détaillées entre chaque groupe (Test de Tukey) ---")
TukeyHSD(anova_harc)

# Tableau des moyennes par groupe
print("--- Moyenne des notes selon le niveau de harcèlement ---")
print(aggregate(Score_Maths ~ Classe_Harcelement, data = df_detail, FUN = mean))

# Le Boxplot pour visualiser les différences
ggplot(df_detail, aes(x = Classe_Harcelement, y = Score_Maths, fill = Classe_Harcelement)) +
  geom_boxplot(alpha = 0.6) +
  scale_fill_manual(values = c("#66C2A5", "#FC8D62", "#8DA0CB")) +
  labs(
    subtitle = "Vérification d'un effet de seuil",
    x = "Niveau d'exposition au harcèlement",
    y = "Score en Mathématiques",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, Pays de l'OCDE"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

modele <- lm(Score_Maths ~ Anxiete_Maths, data = df_projet)
summary(modele) # Pour voir le coefficient et la p-value
confint(modele) # Pour vérifier l'intervalle de confiance du coefficient

summary(lm(Score_Maths ~ Satisfaction_Vie, data = df_projet))


#Figure 7 - ACP, déjà le bon graphique mais si besoin de modifié j'ai plus le code donc s'inspirer de ça 
base_acp<-df_projet[,c("Score_Scientifique","Sentiment_Appartenance","Anxiete_Maths","Exposition_Harcelement","Statut_Social")]

base_acp<-df_projet[,c("Score_Maths","Sentiment_Appartenance","Anxiete_Maths","Exposition_Harcelement","Statut_Social")]

base_acp<-df_projet[,c("Score_Lecture","Score_Maths","Score_Scientifique","Sentiment_Appartenance","Anxiete_Maths","Exposition_Harcelement","Statut_Social")]

PCA(base_acp)

#Figure 8 - corrplot

vars_etude <- c("Score_Maths", "Sentiment_Appartenance", 
                "Anxiete_Maths", "Exposition_Harcelement", "Statut_Social","Score_Crea")

mat_corr <- cor(df_projet[, vars_etude], use = "complete.obs")

# Heatmap
rownames(mat_corr) <- c("Maths", "Appartenance", "Anxiété", "Harcèlement", "Social (ESCS)", "Créativité")
colnames(mat_corr) <- c("Maths", "Appartenance", "Anxiété", "Harcèlement", "Social (ESCS)", "Créativité")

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
         diag = FALSE)            # On enlève la diagonale de 1 (inutile)

mtext("Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, Pays de l'OCDE", 
      side = 1, line = 4, adj = 0.5, cex = 0.8)

#Figure 9 - Scores en maths selon le milieu social 

df_projet_classes <- df_projet %>%
  mutate(Classe_Sociale = ntile(Statut_Social, 4)) #%>% drop_na(Classe_Sociale)

ggplot(df_projet_classes, aes(x = as.factor(Classe_Sociale), y = Score_Maths, fill = as.factor(Classe_Sociale))) +
  geom_boxplot() +
  scale_x_discrete(labels = c("1" = "Défavorisés", "2" = "Moyens -", "3" = "Moyens +", "4" = "Favorisés")) +
  labs(subtitle = "Les élèves issus de milieux aisés réussissent en moyenne mieux que les autres.",
       x = "Quartiles de Statut Social (ESCS)",
       y = "Score en Mathématiques",
       caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, Pays de l'OCDE") +
  theme_minimal() +
  guides(fill = "none")

# Test de corrélation entre Milieu social (ESCS) et Anxiété
print("--- Corrélation ESCS et Anxiété ---")
cor.test(df_projet$Statut_Social, df_projet$Anxiete_Maths, use = "complete.obs")

# (Optionnel) ANOVA : Le niveau de harcèlement dépend-il du milieu social ?
print("--- Milieu social selon le niveau de harcèlement ---")
summary(aov(Statut_Social ~ Classe_Harcelement, data = df_harcelement))

#Figure 10 - Anxiété mathématiques selon le genre
df_projet$Genre_Label <- as.factor(df_projet$Sexe) 

df_projet %>%
  filter(!is.na(Genre_Label)) %>%  # supprime les lignes où le sexe est NA
  ggplot(aes(x = Genre_Label, y = Anxiete_Maths, fill = Genre_Label)) +
  geom_boxplot(outlier.alpha = 0.2) +  # plus besoin de na.rm ici pour y
  labs(x = "Sexe",
       y = "Niveau d'anxiété",
       caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, Pays de l'OCDE") +
  theme_light() +
  guides(fill = "none")

#Figure 11 -  mathématiques selon le genre

df_projet %>%
  filter(!is.na(Genre_Label)) %>%  # supprime les lignes où le sexe est NA
  ggplot(aes(x = Genre_Label, y = Score_Maths, fill = Genre_Label)) +
  geom_boxplot(outlier.alpha = 0.2) +  # plus besoin de na.rm ici pour y
  labs( x = "Sexe (1 / 2)",
       y = "Score en mathématiques",
       caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, Pays de l'OCDE") +
  theme_light() +
  guides(fill = "none")



