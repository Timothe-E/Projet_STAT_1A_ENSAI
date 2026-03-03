BUCKET <- "kilianc"
FILE_KEY_1 <- "Projet_Stat_1A_ENSAI/stu_qqq.rds"
FILE_KEY_2 <- "Projet_Stat_1A_ENSAI/Base_France_BienEtre.rds"
library(tidyverse)
library(aws.s3)
library(ggplot2)

stat <- aws.s3::s3read_using(
  FUN = readRDS,
  object = FILE_KEY_1,
  bucket = BUCKET,
  opts = list("region" = "")
)

df_projet <-
  aws.s3::s3read_using(
    FUN = readRDS,
    object = FILE_KEY_2,
    bucket = BUCKET,
    opts = list("region" = "")
  )

# Nettoyage et création de la base France
df_projet2 <- stat %>%
  select(
    ID_Eleve = CNTSTUID,
    Score_Maths = PV1MATH,
    Satisfaction_Vie = ST016Q01NA,
    Sentiment_Appartenance = BELONG,
    Anxiete_Maths = ANXMAT,
    Exposition_Harcelement = BULLIED,
    Sexe = ST004D01T,
    Statut_Social = ESCS
  ) %>%
  mutate(Sexe = factor(Sexe, labels = c("Fille", "Garçon")))

# Sauvegarde locale 
saveRDS(df_projet, "Base_France_BienEtre.rds")

# Statistiques descriptives
stats_desc <- df_projet %>%
  summarise(
    Moyenne_Maths = round(mean(Score_Maths, na.rm = TRUE), 1),
    EcartType_Maths = round(sd(Score_Maths, na.rm = TRUE), 1),
    Moyenne_Satisfaction = round(mean(Satisfaction_Vie, na.rm = TRUE), 1),
    Moyenne_Appartenance = round(mean(Sentiment_Appartenance, na.rm = TRUE), 2)
  )

print(stats_desc)

# Répartition Filles/Garçons en pourcentage
print(prop.table(table(df_projet$Sexe)) * 100)

#  Graphiques ggplot

theme_pisa <- theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "grey30"),
    plot.caption = element_text(size = 8, color = "grey50", face = "italic"),
    axis.title = element_text(size = 10)
  )

# --- Graphique pour l'Anxiété Mathématique (ANXMAT) ---

ggplot(df_projet, aes(x = Score_Maths)) +
  # Histogramme en arrière-plan
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#4E84C4", color = "white", alpha = 0.7) +
  # Ligne verticale pour la moyenne
  geom_vline(aes(xintercept = mean(Score_Maths, na.rm = TRUE)), color = "red", linetype = "dashed") +
  labs(
    title = "Distribution des scores en mathématique",
    subtitle = paste0("Moyenne : ", round(mean(df_projet$Score_Maths, na.rm=TRUE), 1), 
                      " | Écart-type : ", round(sd(df_projet$Score_Maths, na.rm=TRUE), 1)),
    x = "Score (Points PISA)",
    y = "Densité",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France"
  ) +
  theme_pisa

ggplot(df_projet2, aes(x = Anxiete_Maths)) +
  # Histogramme en orange (Y est par défaut le nombre d'élèves)
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#E67E22", color = "white", alpha = 0.8) +
  
  # Ligne verticale rouge pour la moyenne française
  geom_vline(aes(xintercept = mean(Anxiete_Maths, na.rm = TRUE)), 
             color = "darkred", linetype = "dashed", linewidth = 1) +
  
  # Textes et Labels
  labs(
    title = "Distribution de l'Anxiété liée aux Mathématiques",
    subtitle = "Indice standardisé. Plus l'indice est élevé, plus l'anxiété est forte.",
    x = "Indice d'Anxiété (ANXMAT)",
    y = "Densité",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France"
  ) +
  theme_pisa

summary(df_projet$Anxiete_Maths) # Donne le min, max, moyenne et médiane
hist(df_projet$Anxiete_Maths, main="Répartition de l'anxiété", xlab="Indice ANXMAT") # Pour voir la forme de la distribution

ggplot(df_projet, aes(x = Exposition_Harcelement)) +
  geom_histogram(aes(y = after_stat(density)),bins = 20, fill = "firebrick", color = "white") +
  geom_vline(aes(xintercept = mean(Exposition_Harcelement, na.rm = TRUE)), 
             color = "black", linetype = "dashed", linewidth = 1) +
  labs(
    title = "Exposition au harcèlement scolaire",
    subtitle = "La majorité des élèves déclarent une exposition faible (valeurs négatives ou proches de 0)",
    x = "Indice d'exposition (BEINGBULLIED)",
    y = "Nombre d'élèves",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France"
  ) +
  theme_pisa







# --- Graphique pour le Sentiment d'Appartenance (BELONG) ---

ggplot(df_projet, aes(x = Sentiment_Appartenance)) +
  # Histogramme en violet clair
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#9B59B6", color = "white", alpha = 0.7) +
  
  
  # Ligne verticale rouge pour montrer la moyenne française
  geom_vline(aes(xintercept = mean(Sentiment_Appartenance, na.rm = TRUE)), 
             color = "red", linetype = "dashed", linewidth = 0.8) +
  
  # Textes et Labels
  labs(
    title = "Distribution du Sentiment d'Appartenance à l'école",
    subtitle = "Indice standardisé (0 = Moyenne OCDE). Une valeur < 0 indique un sentiment d'appartenance plus faible.",
    x = "Indice d'Appartenance (BELONG)",
    y = "Densité",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France"
  ) +
  
  # Application du thème pro
  theme_pisa

# Distribution des scores en Mathématiques
ggplot(df_projet, aes(x = Score_Maths)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#4E84C4", color = "white") +
  geom_density(color = "red", linewidth = 1) +
  labs(title = "Distribution des scores en Mathématiques (France)",
       x = "Score PISA", y = "Densité") +
  theme_minimal()

# Distribution de la Satisfaction de vie

ggplot(df_projet, aes(x = factor(Satisfaction_Vie, exclude = NULL))) +
  # L'argument y = after_stat(prop) permet de passer en densité/proportion
  # L'argument group = 1 est obligatoire pour que R calcule la proportion sur le total
  geom_bar(aes(y = after_stat(prop), group = 1), fill = "lightblue", color = "white") +
  
  # On remplace scale_x_continuous par scale_x_discrete car on utilise un factor
  scale_x_discrete(na.translate = TRUE, labels = function(x) ifelse(is.na(x), "NA", x)) +
  
  labs(title = "Distribution de la Satisfaction de Vie",
       x = "Note (0-10) et Non-réponses",
       y = "Densité",
       caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France") +
  theme_pisa


ggplot(df_projet, aes(x = Satisfaction_Vie)) +
  geom_bar(fill = "steelblue", color = "white") +
  scale_x_continuous(breaks = 0:10) +
  labs(title = "Distribution de la Satisfaction de Vie",
       x = "Note (0-10)",
       y = "Effectif",
       caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France") +
  theme_pisa

# Boxplot de l'Anxiété
ggplot(df_projet, aes(y = Anxiete_Maths)) +
  geom_boxplot(fill = "orange", alpha = 0.6) +
  labs(title = "Dispersion de l'Anxiété Mathématique",
       y = "Indice d'Anxiété (ANXMAT)") +
  theme_minimal() +
  theme(axis.text.x = element_blank())
