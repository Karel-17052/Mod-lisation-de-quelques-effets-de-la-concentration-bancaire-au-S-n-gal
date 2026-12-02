library(tidyverse)
library(dplyr)
library(readxl)
library(lmtest)
library(sandwich)

racine <- normalizePath(getwd(), winslash = "/")
while (!dir.exists(file.path(racine, "Données"))) { #trouver le dossier 03donnee et se positionner
  parent <- dirname(racine)
  if (parent == racine) stop("Ouvrez ce fichier depuis le dossier du cours (SEP) ou l'un de ses sous-dossiers.")
  racine <- parent
}
don <- file.path(racine, "Données")

df <- read_excel(file.path(don,"Base_agregee_concentration_bancaire.xlsx"))
df <- df %>%
  mutate(crise = ifelse(annee %in% c(2007, 2008, 2020), 1, 0))

# Modèle 3
quadratic_model_3_ROA_inflation <- lm(`ROA_agrege_%` ~ HHI + `croissance_PIB_%` + `inflation_%` +I(`inflation_%`^2), data = df)
coeftest(quadratic_model_3_ROA_inflation, vcov. = vcovHC, type = "HC1")

quadratic_model_3_ROA_croissance <- lm(`ROA_agrege_%` ~ HHI + `inflation_%` + `croissance_PIB_%` +I(`croissance_PIB_%`^2), data = df)
coeftest(quadratic_model_3_ROA_croissance, vcov. = vcovHC, type = "HC1")

quadratic_model_4_coef_exploit_deb2 <- lm(`coef_exploitation_agrege_%` ~ HHI + `taux_debiteur_moyen_%` + `inflation_%` +I(`taux_net_degradation_%`^2), data = df)
quadratic_model_4_ROA_deb2 <- lm(`ROA_agrege_%` ~ HHI + `taux_debiteur_moyen_%` + `taux_net_degradation_%` +`inflation_%`^2, data = df)


quadratic_model_3_ROA_crise <- lm(`ROA_agrege_%` ~ HHI + `croissance_PIB_%` + crise +I(`inflation_%`^2), data = df)
coeftest(quadratic_model_3_ROA_crise, vcov. = vcovHC, type = "HC1")

quadratic_model_3_coef_exploit <- lm(`coef_exploitation_agrege_%` ~ HHI + `croissance_PIB_%` + `inflation_%` +I(`inflation_%`^2), data = df)

#avec taux débiteurs
quadratic_model_4_coef_exploit_deb <- lm(`coef_exploitation_agrege_%` ~ HHI + `taux_debiteur_moyen_%` + `taux_net_degradation_%` +I(`inflation_%`^2), data = df)
quadratic_model_4_ROA_deb <- lm(`ROA_agrege_%` ~ HHI + `taux_debiteur_moyen_%` + `taux_net_degradation_%` +`inflation_%`^2, data = df)

#avec taux créditeurs
quadratic_model_4_coef_exploit_cred <- lm(`coef_exploitation_agrege_%` ~ HHI + `taux_crediteur_moyen_%` + `taux_net_degradation_%` +I(`inflation_%`^2), data = df)
quadratic_model_4_ROA_cred <- lm(`ROA_agrege_%` ~ HHI + `taux_crediteur_moyen_%` + `taux_net_degradation_%` +I(`inflation_%`^2), data = df)

# obtain the model summary
coeftest(quadratic_model_3_coef_exploit, vcov. = vcovHC, type = "HC1")
coeftest(quadratic_model_4_coef_exploit_cred, vcov. = vcovHC, type = "HC1")
coeftest(quadratic_model_4_ROA_cred, vcov. = vcovHC, type = "HC1")
