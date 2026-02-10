'Analyse note d_étape'
rm(list=ls())
install.packages("FactoMineR")
install.packages("factoextra")
library(tidyverse)
library(dplyr)
library(aws.s3)
library(missMDA)
library(FactoMineR)
library(factoextra)
BUCKET <- "ayu"
FILE_KEY_1 <- "Projet_Stat_1A_ENSAI/stu_qqq.rds"
FILE_KEY_2 <- "Projet_Stat_1A_ENSAI/Base_France_BienEtre.rds"
FILE_KEY_3 <- "Projet_Stat_1A_ENSAI/Base_OCDE.rds"

pisa <- aws.s3::s3read_using(
  FUN = readRDS,
  object = FILE_KEY_1,
  bucket = BUCKET,
  opts = list("region" = "")
)

df_projet <- pisa %>% 
  select(
    # --- Identifiant ---
    ID_Eleve = CNTSTUID,    # Pour identifier chaque ligne si besoin
    
    # --- Performance (Y) ---
    Score_Maths = PV1MATH,  # La performance (Note : PISA 2022 est focus Maths)
    
    # --- Bien-être (X) ---
    # La question "Satisfaction de vie" (échelle 0-10)
    Satisfaction_Vie = ST016Q01NA, 
    
    # L'index de sentiment d'appartenance à l'école (calculé par l'OCDE)
    Sentiment_Appartenance = BELONG, 
    
    # L'index d'Anxiété liée aux mathématiques (Spécifique 2022)
    Anxiete_Maths = ANXMAT,
    
    # --- NOUVELLE VARIABLE AJOUTÉE ---
    Exposition_Harcelement = BULLIED,
    
    # --- Variables de Contrôle (Z) ---
    Sexe = ST004D01T,       # 1 = Fille, 2 = Garçon (à vérifier avec le label)
    Statut_Social = ESCS    # Niveau socio-économique (Indispensable)
  ) %>%
  # Conversion du Sexe en "Facteur" (catégorie) pour qu'il soit propre sur les graphes
  mutate(Sexe = factor(Sexe, labels = c("Fille", "Garçon"))) 

rm(pisa)
# 2. Sauvegarde immédiate pour ne plus recharger le gros fichier de 600 Mo
saveRDS(df_projet, "Base_OCDE.rds")

Base <- aws.s3::s3read_using(
  FUN = readRDS,
  object = FILE_KEY_3,
  bucket = BUCKET,
  opts = list("region" = "")
) # Base de donnée sur les pays de l'OCDE

#View(Base)

X_vars <- Base[, c("Satisfaction_Vie",      # qualitative
                 "Sentiment_Appartenance",# quantitative
                 "Anxiete_Maths",         # quantitative
                 "Exposition_Harcelement")] # quantitative (0/1)

# Supprimer les lignes avec NA si nécessaire
X_vars <- na.omit(X_vars)

# Convertir la variable qualitative en facteur
X_vars$Satisfaction_Vie <- factor(X_vars$Satisfaction_Vie)

# S'assurer que Exposition_Harcelement est quantitative
X_vars$Exposition_Harcelement <- as.numeric(X_vars$Exposition_Harcelement)

afm <- MFA(
  X_vars,
  group = c(1,3),               # 1 variable qualitative, 3 quantitatives
  type = c("n","s"),            # n = nominal (qualitative), s = scale (quantitative)
  name.group = c("Qualitative","Quantitatives"),
  graph = TRUE                  # générer le graphique
)

fviz_mfa_var(afm, choice = "group", repel = TRUE)

fviz_mfa_ind(afm, habillage = X_vars$Satisfaction_Vie, # colorer selon Satisfaction de vie
             repel = TRUE)

scores <- afm$ind$coord  # coordonnées sur les axes factoriels

# Ajouter au data frame original
df_afm <- cbind(df, scores)

# Exemple de régression avec Score_Maths
lm(Score_Maths ~ Dim.1 + Dim.2 + Sexe + ESCS, data = df_afm)




df_projet <- aws.s3::s3read_using(
  FUN = readRDS,
  object = FILE_KEY_3,
  bucket = BUCKET,
  opts = list("region" = "")
)


# base_acp<-df_projet[,c("Score_Scientifique","Sentiment_Appartenance","Anxiete_Maths","Exposition_Harcelement","Statut_Social")]

# base_acp<-df_projet[,c("Score_Maths","Sentiment_Appartenance","Anxiete_Maths","Exposition_Harcelement","Statut_Social")]

# base_acp<-df_projet[,c("Score_Lecture","Score_Maths","Score_Scientifique","Sentiment_Appartenance","Anxiete_Maths","Exposition_Harcelement","Statut_Social")]


pisav2 <- readRDS(file = "Base_Statv2.rds")

pisa_acp<-pisav2[,c("Score_Lecture","Score_Maths","Score_Scientifique","Sentiment_Appartenance","Anxiete_Maths","Exposition_Harcelement","Statut_Social")]

# Estimate optimal number of dimensions
nb <- estim_ncpPCA(pisa_acp)

# Imputation based on PCA model
pisa_acp.imp <- imputePCA(pisa_acp, ncp = nb$ncp)$completeObs

# Now PCA works
res <- PCA(pisa_acp.imp, scale.unit = TRUE)

# 1. Check dimensions
fviz_eig(res)

# 2. Individuals map
fviz_pca_ind(res, col.ind="cos2", repel=TRUE)

# 3. Variables map
fviz_pca_var(res, col.var="contrib")

# 4. Biplot
fviz_pca_biplot(res, repel=TRUE)
