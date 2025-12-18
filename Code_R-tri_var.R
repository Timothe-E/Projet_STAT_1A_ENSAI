library(aws.s3)
BUCKET <- "kilianc"
FILE_KEY_1 <- "Projet_Stat_1A_ENSAI/stu_qqq.rds"
FILE_KEY_2 <- "Projet_Stat_1A_ENSAI/Base_France_BienEtre.rds"

stat <-
  aws.s3::s3read_using(
    FUN = readRDS,
    # Mettre les options de FUN ici
    object = FILE_KEY_1,
    bucket = BUCKET,
    opts = list("region" = "")
  )

df_projet <-
  aws.s3::s3read_using(
    FUN = readRDS,
    # Mettre les options de FUN ici
    object = FILE_KEY_2,
    bucket = BUCKET,
    opts = list("region" = "")
  )


summary(stat)

str(stat)

attributes(stat$BELONG)$label

# Fonction pour chercher un mot-clé dans les étiquettes des variables
trouver_variable <- function(data, mot_cle) {
  # On parcourt chaque colonne
  for (col in names(data)) {
    # On récupère le label
    lbl <- attr(data[[col]], "label") 
    # Si le label existe et contient le mot clé (ignorer la casse)
    if (!is.null(lbl) && grepl(mot_cle, lbl, ignore.case = TRUE)) {
      cat(paste(col, ":", lbl, "\n"))
    }
  }
}

# --- Exemple d'utilisation pour ton sujet ---

# 1. Chercher la performance
# (Cherche "Math", "Read" ou "Science")
print("--- Variables de Performance ---")
trouver_variable(stat, "Math") 

# 2. Chercher le bien-être
# (Mots clés suggérés : "Satisfaction", "Happy", "Belong", "Anxiety", "Feel")
print("--- Variables de Bien-être ---")
trouver_variable(stat, "Satisfaction")
trouver_variable(stat, "Belong") # Sentiment d'appartenance
trouver_variable(stat, "Anxiety") # Anxiété (souvent liée à la performance)


library(tidyverse)

# Exemple de sélection (adapte les noms ST... selon tes résultats de recherche)
df_etude <- stat %>%
  select(
    CNT,                  # Pays
    Score_Math = PV1MATH, # Renommer pour que ce soit plus clair
    Satisfaction_Vie = ST016Q01NA, # Vérifie ce code
    Appartenance = BELONG,         # Index déjà calculé par l'OCDE (souvent)
    Statut_Social = ESCS,
    Sexe = ST004D01T
  ) %>%
  filter(CNT == "FRA") %>% # Si tu te concentres sur la France
  drop_na() # Enlève les lignes incomplètes pour simplifier au début

str(df_etude)

# --- 1. Création d'un dictionnaire des variables ---
# On extrait le Code et l'Étiquette (Label) de chaque colonne
dic_vars <- data.frame(
  Code = names(stat),
  Description = sapply(stat, function(x) {
    lbl <- attr(x, "label")
    # Si pas de label, on met NA, sinon on prend le label
    if (is.null(lbl)) return(NA) else return(lbl)
  }),
  stringsAsFactors = FALSE
)

# --- 2. Définition des mots-clés pour ton sujet ---
# J'ai inclus les termes techniques PISA 2022 (souvent en anglais dans les bases)
mots_cles <- c(
  # --- Performance ---
  "PV1MATH", "PV1READ", "PV1SCIE", # Les scores (Plausible Values)
  
  # --- Bien-être & Psychologie ---
  "Satisfaction", "Life",       # Satisfaction de vie (Life Satisfaction)
  "Belong",                     # Sentiment d'appartenance (Sense of Belonging)
  "Anxiety", "Worry", "Stress", # Anxiété (souvent Math Anxiety en 2022)
  "Feel", "Happy",              # Émotions
  "Health",                     # Santé (parfois lié au bien-être)
  "Bullied",                    # Harcèlement (impact fort sur le bien-être)
  "Social",                     # Soutien social
  
  # --- Indices calculés par l'OCDE (Très utiles !) ---
  "ESCS",    # Statut social (Incontournable)
  "SWBP",    # Subjective Well-Being (Indice spécifique)
  "ANXMAT",  # Anxiety in Mathematics
  
  # --- Identité ---
  "Gender", "Sex", "Student ID"
)

# Création d'une expression régulière pour chercher tout ça d'un coup
# (Le "|" signifie OU)
pattern <- paste(mots_cles, collapse = "|")

# --- 3. Filtrage ---
# On cherche ces mots soit dans le CODE, soit dans la DESCRIPTION
vars_interet <- dic_vars %>% 
  filter(grepl(pattern, Code, ignore.case = TRUE) | 
           grepl(pattern, Description, ignore.case = TRUE))

# --- 4. Affichage du résultat propre ---
# Ouvre une fenêtre type Excel dans RStudio pour que tu puisses choisir
View(vars_interet)

print(vars_interet)

saveRDS(vars_interet, file = "vars_interet.rds")

noms_a_garder <- intersect(vars_interet$Code, names(stat))

# 2. On crée la petite base de données légère
df_analyse <- stat %>%
  select(all_of(noms_a_garder))

# 3. Vérification
dim(df_analyse) 
# Tu devrais voir quelque chose comme : X lignes et 20-30 colonnes (au lieu de 1278 !)

# write.csv2 est adapté aux ordis français (utilise des points-virgules)
write.csv2(vars_interet, file = "liste_variables_pisa.csv", row.names = FALSE)

# Fonction pour afficher la signification d'une variable
info <- function(nom_variable) {
  # Vérifie si la variable existe dans 'stat'
  if (nom_variable %in% names(stat)) {
    label <- attr(stat[[nom_variable]], "label")
    cat("------------------------------------------------\n")
    cat("Variable :", nom_variable, "\n")
    cat("Label    :", label, "\n")
    cat("Type     :", class(stat[[nom_variable]]), "\n") # Te dit si c'est un nombre ou du texte
    cat("------------------------------------------------\n")
  } else {
    cat("Erreur : La variable", nom_variable, "n'existe pas dans la base 'stat'.\n")
  }
}

# --- Essaie-la tout de suite ---
info("ST261Q04JA")
info("ESCS")
info("PV1MATH")

library(tidyverse)

# 1. Sélection et Renommage (La partie la plus importante)
df_projet <- stat %>%
  filter(CNT == "FRA") %>%  # On garde uniquement la France (~6770 élèves selon ton doc)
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

# 2. Sauvegarde immédiate pour ne plus recharger le gros fichier de 600 Mo
saveRDS(df_projet, "Base_France_BienEtre.rds")

# 3. Vérification
dim(df_projet) 
# Tu devrais voir environ 6770 lignes et 7 colonnes.
head(df_projet)

# Statistiques descriptives pour les variables numériques
tableau_stats <- df_projet %>%
  summarise(
    Moyenne_Maths = round(mean(Score_Maths, na.rm = TRUE), 1), # Arrondi à 1 décimale
    Moyenne_Satisfaction = round(mean(Satisfaction_Vie, na.rm = TRUE), 1),
    Moyenne_Appartenance = round(mean(Sentiment_Appartenance, na.rm = TRUE), 2),
    EcartType_Maths = round(sd(Score_Maths, na.rm = TRUE), 1)
  )

# Afficher le résultat dans la console pour le noter
print(tableau_stats)

library(ggplot2)

ggplot(df_projet, aes(x = Satisfaction_Vie)) +
  geom_bar(fill = "steelblue", color = "white") + # Barres bleues
  labs(
    title = "Distribution de la Satisfaction de Vie des élèves",
    subtitle = "Échelle de 0 (Insatisfait) à 10 (Très satisfait)",
    x = "Note de Satisfaction (0-10)",
    y = "Nombre d'élèves",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France" # OBLIGATOIRE
  ) +
  theme_minimal() + # Thème propre pour le rapport
  scale_x_continuous(breaks = 0:10) # Force l'affichage de 0 à 10

table(df_projet$Sexe)


library(ggplot2)

ggplot(df_projet, aes(x = Score_Maths)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "#4E84C4", color = "white") +
  geom_density(color = "red", size = 1) + # Ajoute la courbe de densité pour voir la forme
  labs(
    title = "Distribution des scores en Mathématiques (France)",
    subtitle = "La distribution suit une loi normale (courbe en cloche)",
    x = "Score en Mathématiques (Points PISA)",
    y = "Densité",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France"
  ) +
  theme_minimal()


ggplot(df_projet, aes(x = factor(Satisfaction_Vie))) +
  geom_bar(fill = "mediumseagreen", color = "white") +
  labs(
    title = "Niveau de satisfaction de vie des élèves",
    x = "Note donnée par l'élève (0 à 10)",
    y = "Nombre d'élèves",
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France"
  ) +
  theme_minimal()


ggplot(df_projet, aes(y = Anxiete_Maths)) +
  geom_boxplot(fill = "orange", alpha = 0.5) +
  labs(
    title = "Dispersion de l'Anxiété liée aux Mathématiques",
    subtitle = "Une valeur > 0 indique une anxiété supérieure à la moyenne OCDE",
    y = "Indice d'Anxiété (ANXMAT)",
    x = "", # Pas d'axe x nécessaire ici
    caption = "Source : Enquête PISA 2022 - Champ : Élèves de 15 ans, France"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_blank()) # Cache le texte de l'axe X


prop.table(table(df_projet$Sexe)) * 100
# Cela te donnera le % de Filles et Garçons (ex: 50.2% / 49.8%)
