'Analyse note d_étape'

library(aws.s3)
BUCKET <- "kylliandb"
#FILE_KEY_1 <- "Projet_Stat_1A_ENSAI/stu_qqq.rds"
FILE_KEY_2 <- "Projet_Stat_1A_ENSAI/Base_France_BienEtre.rds"

df_projet <- aws.s3::s3read_using(
  FUN = readRDS,
  object = FILE_KEY_2,
  bucket = BUCKET,
  opts = list("region" = "")
)

install.packages("FactoMineR")
library("FactoMineR")


base_acp<-df_projet[,c("Score_Maths","Sentiment_Appartenance","Anxiete_Maths","Exposition_Harcelement","Statut_Social")]

PCA(base_acp)


#ajout de résultats littéraires, scientifique ou créatifs

#Score lecture,PVREAD1

base<-readRDS("stu_qqq.rds")
base_t<-base[1:10,]
