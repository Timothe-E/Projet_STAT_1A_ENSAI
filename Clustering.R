# Clustering

# Chargement des packages ---
library(FactoMineR)
library(dplyr)
library(factoextra) 
library(dplyr)
library(FactoMineR)

# 1. Sélection des 18 variables qualitatives + les descriptives
df_clustering <- pisa %>%
  select(
    # --- LES 18 VARIABLES ACTIVES ---
    WB154Q04HA, WB154Q06HA, WB154Q09HA, # Santé mentale
    ST345Q03JA, ST345Q06JA, ST313Q04JA, # Stress
    WB171Q01HA, WB171Q02HA, WB171Q03HA, # Pauses
    WB166Q01HA, WB166Q03HA, WB166Q04HA, # Cours de maths
    ST324Q02JA, ST324Q07JA,             # Avenir
    WB163Q08HA, ST322Q06JA, ST322Q07JA, WB164Q01HA, # Facteurs
    
    # --- LES VARIABLES ILLUSTRATIVES) ---
    PV1MATH, ESCS
  )

# 2. Nettoyage et transformation
# On enlève les élèves qui ont zappé une question pour avoir des profils complets
df_clustering_clean <- na.omit(df_clustering) %>%
  mutate(across(starts_with("ST"), as.factor),
         across(starts_with("WB"), as.factor))

# 3. L'ACM
# Attention aux index : avec 18 variables actives, PV1MATH est la colonne 19 et ESCS la 20.
res_acm <- MCA(df_clustering_clean, quanti.sup = c(19, 20), graph = FALSE)

fviz_mca_var(res_acm,
             col.var       = "contrib", # Dégradé selon la contribution aux axes
             gradient.cols = c("#B0BEC5", "#F9A825", "#E53935"), 
             repel         = TRUE,      # Évite que les textes se chevauchent
             title         = "Graphique des variables – ACM")

# 4. Le HCPC (Classification)
res_hcpc <- HCPC(res_acm, nb.clust = 3, graph = FALSE)

# (Optionnel) Voir le pourcentage de variance expliquée par les axes
fviz_screeplot(res_acm, addlabels = TRUE, ylim = c(0, 20))

# Remplace "res_hcpc" par le nom exact de la variable qui contient ton clustering
print("--- ANOVA : Scores en maths selon les 3 profils psychologiques ---")
anova_clusters <- aov(PV1MATH ~ clust, data = res_hcpc$data.clust)
summary(anova_clusters)

print("--- Différences exactes de points entre les 3 profils (Tukey) ---")
TukeyHSD(anova_clusters)

# --- 3. La Classification (HCPC) ---
res_hcpc <- HCPC(res_acm, nb.clust = -1, graph = FALSE)

# La carte en 2D (Projection des élèves colorés par cluster)
fviz_cluster(res_hcpc, 
             geom = "point",             
             main = "Projection des profils d'élèves (ACM + HCPC)",
             palette = "jco")


res_hcpc$desc.var$category

by(df_clustering_clean$PV1MATH, res_hcpc$data.clust$clust, mean)






