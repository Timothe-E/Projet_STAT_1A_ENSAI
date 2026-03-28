rm(list=ls())
library(dplyr)
pisa <- readRDS(file = "stu_qqq.rds")


df_projet <- pisa %>% 
  select(
    # --- Identifiant ---
    ID_Eleve = CNTSTUID,
    
    # --- PVMATH et PVREAD ---
    PV1MATH, PV2MATH, PV3MATH, PV4MATH, PV5MATH,
    PV6MATH, PV7MATH, PV8MATH, PV9MATH, PV10MATH,
    
    PV1READ, PV2READ, PV3READ, PV4READ, PV5READ,
    PV6READ, PV7READ, PV8READ, PV9READ, PV10READ,
    
    # --- Bien-être ---
    Satisfaction_Vie        = ST016Q01NA,
    Sentiment_Appartenance  = BELONG,
    Anxiete_Maths           = ANXMAT,
    Exposition_Harcelement  = BULLIED,
    
    # --- Variables de contrôle ---
    Sexe          = ST004D01T,
    Statut_Social = ESCS
  ) %>%
  mutate(
    # Moyenne des 10 valeurs plausibles — ligne par ligne avec rowMeans()
    PVMATH = rowMeans(across(PV1MATH:PV10MATH), na.rm = TRUE),
    PVREAD = rowMeans(across(PV1READ:PV10READ), na.rm = TRUE)
  ) %>%
  # Supprimer les colonnes PV brutes devenues inutiles
  select(-c(PV1MATH:PV10MATH, PV1READ:PV10READ)) %>%
  # Conversion du Sexe en "Facteur" (catégorie) pour qu'il soit propre sur les graphes
  mutate(Sexe = factor(Sexe, labels = c("Fille", "Garçon"))) 

saveRDS(df_projet, file="base_monde_V1.rds")
