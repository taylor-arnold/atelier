# Prépare l'échantillon et les réponses utilisés dans experience4_composes.Rmd.
# Depuis la racine du dépôt : Rscript preparation/experience4_precalcul.R
library(dplyr)
library(readr)
setwd("corli2026")
source("../preparation/funs.R")

cp <- bind_rows(
  read_csv("donnees/compoundpiece_wiktionary_train.csv", show_col_types = FALSE),
  read_csv("donnees/compoundpiece_wiktionary_valid.csv", show_col_types = FALSE)
)

exemples <- c("Handschuh", "Arbeitszimmer", "Fenster", "portefeuille", "tournesol", "maison")
set.seed(2026)
ech <- cp |>
  filter(lang %in% c("fr", "de"), !word %in% exemples) |>
  distinct(word, lang, .keep_all = TRUE) |>
  group_by(lang, type) |>
  slice_sample(n = 100) |>
  group_by(lang) |>
  filter(type == "positive" | row_number() <= 150) |>
  ungroup() |>
  mutate(
    id = sprintf("%s_%03d", lang, row_number()),
    langue = c(fr = "français", de = "allemand")[lang],
    tokens = tokeniser(word)
  ) |>
  select(id, lang, langue, type, word, norm, segmentation, tokens)
write_csv(ech, "donnees/experience4_echantillon.csv")
print(count(ech, lang, type))

cons <- jsonlite::fromJSON("donnees/experience4_consignes.json")
res <- list()
for (m in c("qwen3:8b", "qwen3:4b-instruct")) for (k in seq_len(nrow(cons))) {
  r <- interroger(ech, cons$utilisateur[k], cons$systeme[k], modele = m,
                  raisonnement = FALSE, max_tokens = 100)
  res[[length(res) + 1]] <- r |>
    mutate(consigne = cons$consigne[k]) |>
    select(id, consigne, modele, reponse, output_tokens, duree)
}
write_csv(bind_rows(res), "donnees/experience4_reponses.csv")
