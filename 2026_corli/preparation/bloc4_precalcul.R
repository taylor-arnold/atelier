# Prépare la partition, les consignes et les réponses de bloc4_cecrl.Rmd.
# Depuis la racine du dépôt : Rscript preparation/bloc4_precalcul.R
library(dplyr)
library(readr)
library(stringr)
setwd("corli2026")
source("funs.R")

niveaux <- c("A1", "A2", "B1", "B2", "C1", "C2")

# 1. Partition : 200 textes de calibration, 400 textes de test, le reste en réserve
celva <- read_csv("donnees/celvasp_2018_2023.csv", show_col_types = FALSE) |>
  filter(!is.na(CECRL))
set.seed(2026)
partition <- celva |>
  mutate(alea = sample(n())) |>
  arrange(Date_ajout, pseudo) |>
  mutate(
    id = sprintf("T%03d", row_number()),
    partie = case_when(alea <= 200 ~ "calibration", alea <= 600 ~ "test", TRUE ~ "reserve")
  ) |>
  select(pseudo, id, partie)
write_csv(partition, "donnees/bloc4_partition.csv")

textes <- celva |>
  inner_join(partition, by = "pseudo") |>
  mutate(texte = str_squish(str_remove_all(Texte_etudiant, "<[^>]+>")))

# 2. Consignes : plan factoriel 2 x 3 inspiré de Corsi et al. (2026)
#    A = précision des critères ; B = calibration
base <- "You are an experienced examiner of English as a foreign language. You will read a short text written in English by a university student in France. Assign the CEFR level (A1, A2, B1, B2, C1 or C2) that best describes the writing proficiency shown in the text."

txt_A <- c(
  A1 = "",
  A2 = paste(
    "Use the following condensed descriptors of written production:",
    "A1: isolated words and very simple phrases; very limited vocabulary; frequent basic errors that often obscure meaning.",
    "A2: short, simple sentences linked with 'and', 'but', 'because'; everyday vocabulary; systematic basic errors, but the message is usually clear.",
    "B1: straightforward connected text on familiar topics; enough vocabulary to get by, with circumlocutions; reasonably accurate in common structures, with noticeable first-language influence.",
    "B2: clear, detailed text that develops an argument; a good range of vocabulary; good grammatical control, with errors that do not cause misunderstanding.",
    "C1: well-structured text on complex subjects; a broad vocabulary used flexibly; consistently high accuracy, with rare errors.",
    "C2: fluent, precise text with an effective logical structure and an appropriate style; mastery of idiom and nuance; virtually no errors.",
    sep = "\n"
  )
)

taux <- textes |>
  filter(partie == "calibration") |>
  count(CECRL) |>
  mutate(pct = round(100 * n / sum(n)))
taux_txt <- paste0(taux$CECRL, " ", taux$pct, "%", collapse = ", ")

txt_B <- c(
  B1 = "",
  B2 = paste0("In a sample of comparable texts from the same population, expert raters assigned the levels in these proportions: ", taux_txt, "."),
  B3 = paste0("In a sample of comparable texts from the same population, expert raters assigned the levels in these proportions: ", taux_txt, ".\nAutomatic raters tend to compress their ratings towards the middle of the scale. Use the full range of levels: give the lowest and the highest levels whenever the text warrants them.")
)

fin <- "Answer with the level only, with no explanation."

consignes <- expand.grid(A = names(txt_A), B = names(txt_B), stringsAsFactors = FALSE) |>
  as_tibble() |>
  mutate(
    consigne = paste(A, B, sep = "-"),
    systeme = mapply(function(a, b) { p <- c(base, txt_A[[a]], txt_B[[b]], fin); paste(p[p != ""], collapse = "\n\n") }, A, B),
    utilisateur = "Text:\n{texte}"
  ) |>
  select(consigne, A, B, systeme, utilisateur)
jsonlite::write_json(consignes, "donnees/bloc4_consignes.json", pretty = TRUE, auto_unbox = TRUE)

# 3. Réponses sur les 400 textes de test
test <- filter(textes, partie == "test") |> select(id, texte)
sortie <- "donnees/bloc4_reponses.csv"
res <- list()
lancer <- function(k, modele, temperature = 0, graine = 1) {
  cat(modele, consignes$consigne[k], temperature, graine, "\n")
  interroger(test, consignes$utilisateur[k], consignes$systeme[k], modele = modele,
             raisonnement = FALSE, temperature = temperature, graine = graine,
             max_tokens = 20) |>
    mutate(consigne = consignes$consigne[k], temperature = temperature, graine = graine) |>
    select(id, consigne, modele, temperature, graine, reponse, tokens_entree, tokens_sortie, duree)
}
for (m in c("qwen3:8b", "qwen3:4b-instruct")) for (k in seq_len(nrow(consignes))) {
  res[[length(res) + 1]] <- lancer(k, m)
  write_csv(bind_rows(res), sortie)
}
# test-retest : la consigne A2-B1, trois tirages à température 1
k <- match("A2-B1", consignes$consigne)
for (g in 1:3) {
  res[[length(res) + 1]] <- lancer(k, "qwen3:8b", temperature = 1, graine = g)
  write_csv(bind_rows(res), sortie)
}
