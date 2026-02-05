'Analyse note d_étape'
install.packages("FactoMineR")
library("FactoMineR")
install.packages("dplyr")
library("dplyr")
library(aws.s3)
BUCKET <- "kylliandb"
#FILE_KEY_1 <- "Projet_Stat_1A_ENSAI/stu_qqq.rds"
#FILE_KEY_2 <- "Projet_Stat_1A_ENSAI/Base_France_BienEtre.rds"
FILE_KEY_3 <- "Projet_Stat_1A_ENSAI/Base_Statv2.rds"

#df_projet <- aws.s3::s3read_using(
  #FUN = readRDS,
  #object = FILE_KEY_2,
  #bucket = BUCKET,
  #opts = list("region" = "")
#)

#df_global <- aws.s3::s3read_using(
  #FUN = readRDS,
  #object = FILE_KEY_1,
  #bucket = BUCKET,
  #opts = list("region" = "")
#)

df_projet <- aws.s3::s3read_using(
  FUN = readRDS,
  object = FILE_KEY_3,
  bucket = BUCKET,
  opts = list("region" = "")
)


base_acp<-df_projet[,c("Score_Scientifique","Sentiment_Appartenance","Anxiete_Maths","Exposition_Harcelement","Statut_Social")]

base_acp<-df_projet[,c("Score_Maths","Sentiment_Appartenance","Anxiete_Maths","Exposition_Harcelement","Statut_Social")]

base_acp<-df_projet[,c("Score_Lecture","Score_Maths","Score_Scientifique","Sentiment_Appartenance","Anxiete_Maths","Exposition_Harcelement","Statut_Social")]

PCA(base_acp)


