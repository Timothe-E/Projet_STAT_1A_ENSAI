# Chargement bases


library(aws.s3)
library(dplyr)
BUCKET <- "kilianc"
FILE_KEY_1 <- "Projet_Stat_1A_ENSAI/stu_qqq.rds"

pisa <- aws.s3::s3read_using(
  FUN = readRDS,
  object = FILE_KEY_1,
  bucket = BUCKET,
  opts = list("region" = "")
)
saveRDS(pisa, file="pisa.rds")


df_projet <- pisa %>% 
  select(
    # --- Identifiant ---
    ID_Eleve = CNTSTUID,
    
    # --- Score scolaire ---
    starts_with("PV") & ends_with("MATH"),
    starts_with("PV") & ends_with("READ"),
    starts_with("PV") & ends_with("SCIE"),
    #starts_with("PV") & ends_with("CREAT"),
    
    # --- Bien-être ---
    Satisfaction_Vie        = ST016Q01NA,
    Sentiment_Appartenance  = BELONG,
    Anxiete_Maths           = ANXMAT,
    Exposition_Harcelement  = BULLIED,
    Score_Crea = CREATSCH,
    
    # --- Variables de contrôle ---
    Sexe          = ST004D01T,
    Statut_Social = ESCS
  ) %>%
  mutate(
    # Moyenne des 10 valeurs plausibles — ligne par ligne avec rowMeans()
    Score_Maths    = rowMeans(across(PV1MATH:PV10MATH),   na.rm = TRUE),
    Score_Lecture  = rowMeans(across(PV1READ:PV10READ),   na.rm = TRUE),
    Score_Sciences = rowMeans(across(PV1SCIE:PV10SCIE),   na.rm = TRUE),
    #Score_Creat    = rowMeans(across(PV1CREA:PV10CREA), na.rm = TRUE),
    # Conversion du Sexe en "Facteur" (catégorie) pour qu'il soit propre sur les graphes
    Sexe = factor(Sexe, labels = c("Fille", "Garçon"))
  ) %>%
  # Supprimer les colonnes PV brutes devenues inutiles
  select(-c(PV1MATH:PV10MATH, PV1READ:PV10READ, PV1SCIE:PV10SCIE))