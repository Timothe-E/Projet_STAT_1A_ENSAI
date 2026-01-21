'Analyse note d_étape'

library(aws.s3)
BUCKET <- "kiliandb"
FILE_KEY_1 <- "Projet_Stat_1A_ENSAI/stu_qqq.rds"
FILE_KEY_2 <- "Projet_Stat_1A_ENSAI/Base_France_BienEtre.rds"

df_projet <- aws.s3::s3read_using(
  FUN = readRDS,
  object = FILE_KEY_2,
  bucket = BUCKET,
  opts = list("region" = "")
)