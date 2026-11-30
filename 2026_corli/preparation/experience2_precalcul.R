# Calcule à l'avance les réponses utilisées dans experience2_dialogue.Rmd.
# À lancer depuis la racine du dépôt : Rscript preparation/experience2_precalcul.R
library(dplyr)
library(readr)
library(tidyr)
setwd("corli2026")
source("../preparation/funs.R")

questions <- read_csv("donnees/experience2_questions.csv", show_col_types = FALSE)

grille <- crossing(
  questions,
  modele = c("qwen3:8b", "huihui_ai/qwen3-abliterated:8b"),
  raisonnement = c(TRUE, FALSE)
)

res <- vector("list", nrow(grille))
for (i in seq_len(nrow(grille))) {
  cat(i, "/", nrow(grille), grille$modele[i], grille$sujet[i], grille$langue[i], "\n")
  res[[i]] <- poser(grille$question[i], modele = grille$modele[i],
                    raisonnement = grille$raisonnement[i])
}
reponses <- bind_cols(select(grille, sujet, langue), bind_rows(res))
write_csv(reponses, "donnees/experience2_reponses.csv")

# Variabilité : la même question, cinq graines, deux températures
var <- crossing(temperature = c(0, 1), graine = 1:5)
res <- vector("list", nrow(var))
for (i in seq_len(nrow(var))) {
  res[[i]] <- poser("Propose un seul mot français qui rime avec « linguistique ». Réponds par ce mot seulement.",
                    raisonnement = FALSE,
                    temperature = var$temperature[i], graine = var$graine[i])
}
write_csv(bind_cols(var, bind_rows(res)), "donnees/experience1_variabilite.csv")
