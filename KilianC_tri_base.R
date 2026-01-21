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
df_projet <- stat %>%
  filter(CNT == "FRA") %>% 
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

# Distribution des scores en Mathématiques
ggplot(df_projet, aes(x = Score_Maths)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#4E84C4", color = "white") +
  geom_density(color = "red", linewidth = 1) +
  labs(title = "Distribution des scores en Mathématiques (France)",
       x = "Score PISA", y = "Densité") +
  theme_minimal()

# Distribution de la Satisfaction de vie
ggplot(df_projet, aes(x = Satisfaction_Vie)) +
  geom_bar(fill = "steelblue", color = "white") +
  scale_x_continuous(breaks = 0:10) +
  labs(title = "Distribution de la Satisfaction de Vie",
       x = "Note (0-10)", y = "Effectif") +
  theme_minimal()

# Boxplot de l'Anxiété
ggplot(df_projet, aes(y = Anxiete_Maths)) +
  geom_boxplot(fill = "orange", alpha = 0.6) +
  labs(title = "Dispersion de l'Anxiété Mathématique",
       y = "Indice d'Anxiété (ANXMAT)") +
  theme_minimal() +
  theme(axis.text.x = element_blank())