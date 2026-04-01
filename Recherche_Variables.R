# Clustering


library(tidyverse)

dic_vars <- data.frame(
  Code = names(pisa),
  Description = sapply(pisa, function(x) {
    lbl <- attr(x, "label")
    # Si pas de label, on met NA, sinon on prend le label
    if (is.null(lbl)) return(NA) else return(lbl)
  }),
  stringsAsFactors = FALSE
)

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

pattern <- paste(mots_cles, collapse = "|")

vars_interet <- dic_vars %>% 
  filter(grepl(pattern, Code, ignore.case = TRUE) | 
           grepl(pattern, Description, ignore.case = TRUE))

View(vars_interet)

print(vars_interet)
