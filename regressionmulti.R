rm(list=ls())
library(dplyr)
df <- readRDS(file = "base_monde_V1.rds")
str(df)

# =============================================================================
# Régression multiple OLS — Scores académiques (PISA-like)
# Outcomes : Score_Maths, Score_Lecture, Score_Sciences
# =============================================================================

library(tidyverse)
library(broom)
library(car)       # vif(), Anova()
library(lmtest)    # bptest() — hétéroscédasticité
library(sandwich)  # vcovHC() — erreurs robustes
library(psych)     # describe()
library(ggcorrplot)

# -----------------------------------------------------------------------------
# 0. Chargement (adapter le chemin)
# -----------------------------------------------------------------------------
# df <- read_rds("votre_fichier.rds")
# ou si vous avez déjà df en mémoire, passez directement à l'étape 1.

# -----------------------------------------------------------------------------
# 1. Exploration et nettoyage
# -----------------------------------------------------------------------------

# Résumé rapide
psych::describe(df) %>% print(digits = 2)

# Taux de NA par variable
df %>%
  summarise(across(everything(), ~ mean(is.na(.)) * 100)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "pct_NA") %>%
  arrange(desc(pct_NA)) %>%
  print()

# Matrice de corrélations (variables numériques)
df_num <- df %>%
  select(where(is.numeric)) %>%
  select(-ID_Eleve)

cor_mat <- cor(df_num, use = "pairwise.complete.obs")
ggcorrplot(cor_mat,
           method   = "circle",
           type     = "lower",
           lab      = TRUE,
           lab_size = 3,
           title    = "Corrélations entre variables numériques")

# -----------------------------------------------------------------------------
# 2. Préparation des données
# -----------------------------------------------------------------------------

# Option A : listwise deletion (simple, perd des observations)
df_clean <- df %>%
  select(-ID_Eleve) %>%
  drop_na()

cat("Observations après listwise deletion :", nrow(df_clean), "\n")
cat("Proportion conservée :", round(nrow(df_clean) / nrow(df) * 100, 1), "%\n")

# Option B (alternative recommandée pour grandes données) :
# library(mice)
# df_imp <- mice(df %>% select(-ID_Eleve), m = 5, method = "pmm", seed = 42)
# Puis pool() les résultats des 5 modèles.

# Encodage : Sexe est déjà un factor (Fille = référence par ordre alphabétique)
# Pour mettre Garçon en référence :
# df_clean <- df_clean %>% mutate(Sexe = relevel(Sexe, ref = "Garçon"))

# Satisfaction_Vie : échelle ordinale 1–10 → encodée en factor ordonné.
# Modalité de référence = 5 (valeur médiane, facilite l'interprétation des contrastes).
# Chaque coefficient β indique l'écart au score académique par rapport aux élèves
# ayant une satisfaction de 5, toutes choses égales par ailleurs.
df_clean <- df_clean %>%
  mutate(
    Satisfaction_Vie = factor(Satisfaction_Vie,
                              levels  = 1:10,
                              ordered = FALSE),               # dummy coding, pas de contraste polynomial
    Satisfaction_Vie = relevel(Satisfaction_Vie, ref = "5")  # référence = médiane
  )

# Vérification de la distribution des modalités
cat("Distribution Satisfaction_Vie :\n")
print(table(df_clean$Satisfaction_Vie, useNA = "always"))

# Standardisation des prédicteurs continus uniquement
# (Satisfaction_Vie et Sexe sont désormais des factors — pas à standardiser)
standardize <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

df_std <- df_clean %>%
  mutate(across(c(Sentiment_Appartenance, Anxiete_Maths, Exposition_Harcelement,
                  Score_Crea, Statut_Social),
                standardize,
                .names = "{.col}_z"))

# -----------------------------------------------------------------------------
# 3. Formule commune
# -----------------------------------------------------------------------------

# Satisfaction_Vie entre dans le modèle comme factor à 10 modalités.
# R génère automatiquement 9 dummies (modalité 5 = référence omise).
# Chaque coefficient = écart vs "satisfaction = 5", toutes choses égales.
formule_base <- ~ Sentiment_Appartenance_z + Anxiete_Maths_z +
  Exposition_Harcelement_z + Score_Crea_z +
  Sexe + Statut_Social_z + Satisfaction_Vie

# -----------------------------------------------------------------------------
# 4. Régressions OLS — trois outcomes
# -----------------------------------------------------------------------------

mod_maths    <- lm(update(formule_base, Score_Maths    ~ .), data = df_std)
mod_lecture  <- lm(update(formule_base, Score_Lecture  ~ .), data = df_std)
mod_sciences <- lm(update(formule_base, Score_Sciences ~ .), data = df_std)

# Résumés
summary(mod_maths)
summary(mod_lecture)
summary(mod_sciences)

# -----------------------------------------------------------------------------
# 5. Tableau comparatif des coefficients (β standardisés + IC 95%)
# -----------------------------------------------------------------------------

extraire_resultats <- function(modele, outcome) {
  tidy(modele, conf.int = TRUE) %>%
    filter(term != "(Intercept)") %>%
    mutate(outcome = outcome,
           sig = case_when(
             p.value < .001 ~ "***",
             p.value < .01  ~ "**",
             p.value < .05  ~ "*",
             TRUE           ~ ""
           ))
}

resultats <- bind_rows(
  extraire_resultats(mod_maths,    "Maths"),
  extraire_resultats(mod_lecture,  "Lecture"),
  extraire_resultats(mod_sciences, "Sciences")
)

# Affichage lisible
resultats %>%
  select(outcome, term, estimate, conf.low, conf.high, p.value, sig) %>%
  mutate(across(c(estimate, conf.low, conf.high), ~ round(.x, 3))) %>%
  print(n = Inf)

# -----------------------------------------------------------------------------
# 6. R² de chaque modèle
# -----------------------------------------------------------------------------

tibble(
  Outcome  = c("Maths", "Lecture", "Sciences"),
  R2       = c(summary(mod_maths)$r.squared,
               summary(mod_lecture)$r.squared,
               summary(mod_sciences)$r.squared),
  R2_adj   = c(summary(mod_maths)$adj.r.squared,
               summary(mod_lecture)$adj.r.squared,
               summary(mod_sciences)$adj.r.squared)
) %>%
  mutate(across(starts_with("R"), ~ round(.x, 4))) %>%
  print()

# -----------------------------------------------------------------------------
# 7. Diagnostics
# -----------------------------------------------------------------------------

## 7a. Multicolinéarité — VIF (valeurs < 5 acceptables, < 10 tolérées)
cat("=== VIF — Maths ===\n");    print(vif(mod_maths))
cat("=== VIF — Lecture ===\n");  print(vif(mod_lecture))
cat("=== VIF — Sciences ===\n"); print(vif(mod_sciences))

## 7b. Hétéroscédasticité — test de Breusch-Pagan
bptest(mod_maths)
bptest(mod_lecture)
bptest(mod_sciences)
# Si p < .05 → utiliser des erreurs robustes (voir 7c)

## 7c. Erreurs robustes (HC3) — à utiliser si hétéroscédasticité détectée
# ou par précaution avec N très grand

coeftest(mod_maths,    vcov = vcovHC(mod_maths,    type = "HC3"))
coeftest(mod_lecture,  vcov = vcovHC(mod_lecture,  type = "HC3"))
coeftest(mod_sciences, vcov = vcovHC(mod_sciences, type = "HC3"))

## 7d. Graphiques de diagnostic (résidus)
par(mfrow = c(2, 2))
plot(mod_maths,    main = "Maths")
plot(mod_lecture,  main = "Lecture")
plot(mod_sciences, main = "Sciences")
par(mfrow = c(1, 1))

# -----------------------------------------------------------------------------
# 8. MANOVA (optionnel — teste l'effet conjoint sur les 3 outcomes)
# -----------------------------------------------------------------------------

Y <- cbind(df_std$Score_Maths, df_std$Score_Lecture, df_std$Score_Sciences)

manova_mod <- manova(
  Y ~ Sentiment_Appartenance_z + Anxiete_Maths_z +
    Exposition_Harcelement_z + Score_Crea_z +
    Sexe + Statut_Social_z + Satisfaction_Vie,
  data = df_std
)

summary(manova_mod, test = "Wilks")   # Wilks' Λ — le plus courant
summary(manova_mod, test = "Pillai")  # Pillai — plus robuste aux violations

# Univariate follow-ups (déjà faits avec lm() ci-dessus)
summary.aov(manova_mod)

# -----------------------------------------------------------------------------
# 9. Visualisation — Forest plot des β par outcome
# -----------------------------------------------------------------------------

ggplot(resultats, aes(x = estimate, y = term, colour = outcome)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.25, position = position_dodge(width = 0.6)) +
  geom_point(size = 2.5, position = position_dodge(width = 0.6)) +
  scale_colour_manual(values = c(Maths = "#1D9E75", Lecture = "#378ADD",
                                 Sciences = "#D85A30")) +
  labs(title    = "Coefficients β standardisés (IC 95%)",
       subtitle = "OLS — prédicteurs centrés-réduits",
       x        = "β standardisé",
       y        = NULL,
       colour   = "Outcome") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

ggsave("forest_plot_beta.png", width = 9, height = 6, dpi = 150)

# -----------------------------------------------------------------------------
# 10. Visualisation spécifique — effet de Satisfaction_Vie par modalité
# -----------------------------------------------------------------------------
# Satisfaction_Vie génère 9 dummies dans le modèle. Ce graphique montre
# l'évolution des scores prédit selon chaque niveau de satisfaction,
# toutes les autres variables maintenues à leur moyenne.

library(marginaleffects)  # install.packages("marginaleffects") si absent

# Prédictions marginales moyennes par niveau de Satisfaction_Vie
pred_sv <- bind_rows(
  predictions(mod_maths,    by = "Satisfaction_Vie") %>% mutate(outcome = "Maths"),
  predictions(mod_lecture,  by = "Satisfaction_Vie") %>% mutate(outcome = "Lecture"),
  predictions(mod_sciences, by = "Satisfaction_Vie") %>% mutate(outcome = "Sciences")
)

ggplot(pred_sv, aes(x = as.integer(as.character(Satisfaction_Vie)),
                    y = estimate, colour = outcome, fill = outcome)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.12, colour = NA) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 1:10) +
  scale_colour_manual(values = c(Maths = "#1D9E75", Lecture = "#378ADD",
                                 Sciences = "#D85A30")) +
  scale_fill_manual(values   = c(Maths = "#1D9E75", Lecture = "#378ADD",
                                 Sciences = "#D85A30")) +
  labs(title    = "Score prédit selon la satisfaction de vie",
       subtitle = "Moyennes marginales (autres prédicteurs à leur moyenne)",
       x        = "Satisfaction de vie (1–10)",
       y        = "Score prédit",
       colour   = NULL, fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

ggsave("satisfaction_vie_effets.png", width = 8, height = 5, dpi = 150)

# Test F global de Satisfaction_Vie (toutes modalités simultanément) via car::Anova
cat("=== Test F global — Satisfaction_Vie (Type III) ===\n")
car::Anova(mod_maths,    type = "III")["Satisfaction_Vie", ]
car::Anova(mod_lecture,  type = "III")["Satisfaction_Vie", ]
car::Anova(mod_sciences, type = "III")["Satisfaction_Vie", ]

# =============================================================================
# Notes d'interprétation
# =============================================================================
# - Les β des prédicteurs continus (_z) sont comparables entre eux.
# - Satisfaction_Vie génère 9 coefficients (dummies vs modalité 5).
#   Interpréter chacun comme : "les élèves avec satisfaction = X ont un score
#   de β points de plus/moins que ceux avec satisfaction = 5, toutes choses égales".
# - Le test F global (étape 10) est plus informatif que les 9 t-tests individuels
#   pour décider si Satisfaction_Vie contribue au modèle.
# - Avec N > 600 000, même β = 0.01 sera significatif : privilegier la taille
#   d'effet pratique (β > 0.10 = petit, > 0.30 = moyen, > 0.50 = grand).
# - Si Breusch-Pagan est significatif (très probable ici), rapporter les IC HC3.
# - Prochain pas logique : modèle multiniveau (lme4::lmer) si un identifiant
#   d'établissement ou de pays est disponible.
# =============================================================================

# =============================================================
# Vérification complète des hypothèses — mod_maths en exemple
# Répéter pour mod_lecture et mod_sciences
# =============================================================

# H1 — Linéarité + H2 — Homoscédasticité + H3 — Normalité + H6 — Influence
par(mfrow = c(2, 2))
plot(mod_maths)
par(mfrow = c(1, 1))

# H1 — Linéarité par prédicteur (composante partielle)
car::crPlots(mod_maths)

# H2 — Test de Breusch-Pagan (hétéroscédasticité)
lmtest::bptest(mod_maths)
# Si p < .05 → utiliser systématiquement les erreurs robustes HC3

# H3 — Q-Q plot propre (meilleur que plot(mod, which=2) avec grand N)
ggplot(data.frame(r = residuals(mod_maths)), aes(sample = r)) +
  stat_qq() + stat_qq_line(colour = "firebrick") +
  labs(title = "Q-Q plot des résidus — Maths") +
  theme_minimal()

# H4 — Indépendance : estimer l'ICC par établissement
# (nécessite une variable ID_Etablissement dans vos données)
library(lme4)
mod_null <- lmer(Score_Maths ~ 1 + (1 | ID_Etablissement), data = df_std)
performance::icc(mod_null)
# ICC > 0.05 = structure hiérarchique non négligeable → passer à lmer()

# H5 — Multicolinéarité
car::vif(mod_maths)
# GVIF^(1/(2*Df)) est la colonne pertinente pour les factors
# Seuil : < 2.24 (équivalent VIF < 5) pour les factors à plusieurs modalités

# H6 — Valeurs influentes (distance de Cook)
plot(mod_maths, which = 4)
# Avec N = 613k, peu critique — regarder surtout si un pays entier est influent

# =============================================================================
# R² individuel — chaque variable explicative vs chaque score académique
# À exécuter après avoir préparé df_std (voir script principal)
# =============================================================================

library(tidyverse)
library(broom)
library(ggplot2)

# -----------------------------------------------------------------------------
# 1. Définition des variables et outcomes
# -----------------------------------------------------------------------------

# Variables continues (standardisées dans df_std)
vars_continues <- c(
  "Sentiment_Appartenance_z",
  "Anxiete_Maths_z",
  "Exposition_Harcelement_z",
  "Score_Crea_z",
  "Statut_Social_z"
)

# Variables qualitatives (non standardisées — factor)
vars_quali <- c("Sexe", "Satisfaction_Vie")

vars_toutes <- c(vars_continues, vars_quali)

outcomes <- c("Score_Maths", "Score_Lecture", "Score_Sciences")

# -----------------------------------------------------------------------------
# 2. Calcul du R² pour chaque paire (prédicteur × outcome)
#    Régression simple : outcome ~ prédicteur (1 seule variable à la fois)
#    → R² "brut", non contrôlé par les autres variables
# -----------------------------------------------------------------------------

calculer_r2 <- function(outcome, predicteur, data) {
  formule <- as.formula(paste(outcome, "~", predicteur))
  mod     <- lm(formule, data = data)
  s       <- summary(mod)
  tibble(
    outcome    = outcome,
    predicteur = predicteur,
    R2         = s$r.squared,
    R2_adj     = s$adj.r.squared
  )
}

r2_table <- expand_grid(outcome = outcomes, predicteur = vars_toutes) %>%
  pmap_dfr(~ calculer_r2(..1, ..2, data = df_std))

# Affichage du tableau complet
r2_table %>%
  mutate(across(c(R2, R2_adj), ~ round(.x, 4))) %>%
  arrange(outcome, desc(R2)) %>%
  print(n = Inf)

# -----------------------------------------------------------------------------
# 3. Heatmap R² — grille prédicteurs × outcomes
# -----------------------------------------------------------------------------


r2_plot <- r2_table %>%
  mutate(
    predicteur_label = case_match(
      predicteur,
      "Sentiment_Appartenance_z"  ~ "Sentiment d'appartenance",
      "Anxiete_Maths_z"           ~ "Anxiété maths",
      "Exposition_Harcelement_z"  ~ "Exposition harcèlement",
      "Score_Crea_z"              ~ "Environnement créatif",
      "Statut_Social_z"           ~ "Statut social (ESCS)",
      "Sexe"                      ~ "Sexe",
      "Satisfaction_Vie"          ~ "Satisfaction de vie",
      .default = predicteur       # garde la valeur brute si non listé
    ),
    predicteur_label = fct_reorder(predicteur_label, R2, .fun = mean, .desc = TRUE)
  )

ggplot(r2_plot, aes(x = outcome, y = predicteur_label, fill = R2)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = sprintf("%.3f", R2)),
            size = 4, fontface = "bold",
            colour = ifelse(r2_plot$R2 > 0.15, "white", "grey20")) +
  scale_fill_gradientn(
    colours = c("#E6F1FB", "#378ADD", "#0C447C"),
    limits  = c(0, NA),
    name    = "R²"
  ) +
  scale_x_discrete(labels = c(
    Score_Maths    = "Maths",
    Score_Lecture  = "Lecture",
    Score_Sciences = "Sciences"
  )) +
  labs(
    title    = "R² entre chaque prédicteur et chaque score académique",
    subtitle = "Régressions simples (un prédicteur à la fois) — R² brut non contrôlé",
    x        = NULL,
    y        = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid   = element_blank(),
    axis.text.x  = element_text(face = "bold", size = 12),
    legend.position = "right"
  )

ggsave("heatmap_r2.png", width = 8, height = 5, dpi = 150)

# -----------------------------------------------------------------------------
# 4. Graphique en barres — comparaison des R² par outcome
# -----------------------------------------------------------------------------

ggplot(r2_plot, aes(x = R2, y = predicteur_label, fill = outcome)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(aes(label = sprintf("%.3f", R2)),
            position = position_dodge(width = 0.7),
            hjust = -0.1, size = 3.2,
            colour = "grey30") +
  scale_fill_manual(
    values = c(Score_Maths    = "#1D9E75",
               Score_Lecture  = "#378ADD",
               Score_Sciences = "#D85A30"),
    labels = c("Maths", "Lecture", "Sciences")
  ) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title    = "R² par prédicteur et par outcome",
    subtitle = "Régressions simples — plus la barre est longue, plus la relation est forte",
    x        = "R²",
    y        = NULL,
    fill     = "Outcome"
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

ggsave("barres_r2.png", width = 9, height = 5, dpi = 150)

# -----------------------------------------------------------------------------
# 5. R² du modèle complet (toutes variables simultanément) — rappel
# -----------------------------------------------------------------------------

r2_complet <- tibble(
  Outcome  = c("Maths", "Lecture", "Sciences"),
  R2_complet = c(
    summary(mod_maths)$r.squared,
    summary(mod_lecture)$r.squared,
    summary(mod_sciences)$r.squared
  ),
  R2_adj_complet = c(
    summary(mod_maths)$adj.r.squared,
    summary(mod_lecture)$adj.r.squared,
    summary(mod_sciences)$adj.r.squared
  )
)

cat("\n=== R² du modèle complet (tous prédicteurs) ===\n")
print(r2_complet %>% mutate(across(starts_with("R2"), ~ round(.x, 4))))

# Attention : R²_complet ≠ somme des R² individuels
# car les prédicteurs sont corrélés entre eux (variance partagée)
cat("\nNote : R²_complet < somme des R² individuels\n")
cat("Variance partagée entre prédicteurs :",
    round(sum(r2_table %>%
                filter(outcome == "Score_Maths") %>%
                pull(R2)) - r2_complet$R2_complet[1], 4),
    "(pour Maths)\n")
