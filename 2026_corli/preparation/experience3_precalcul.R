# Calcule à l'avance les réponses utilisées dans experience3_imperfectif.Rmd.
# Depuis la racine du dépôt :
#   Rscript preparation/experience3_precalcul.R qwen3:8b
#   Rscript preparation/experience3_precalcul.R qwen3:4b-instruct
#   Rscript preparation/experience3_precalcul.R qwen2.5:7b
#   Rscript preparation/experience3_precalcul.R assembler
library(dplyr)
library(readr)
job <- commandArgs(trailingOnly = TRUE)[1]
dir.create("preparation/experience3_brut", showWarnings = FALSE)
brut <- normalizePath("preparation/experience3_brut", mustWork = TRUE)
setwd("corli2026")
source("../preparation/funs.R")

if (job == "assembler") {
  fichiers <- list.files(brut, full.names = TRUE)
  tout <- bind_rows(lapply(fichiers, read_csv, show_col_types = FALSE,
                           col_types = cols(trace = col_character())))
  write_csv(tout, "donnees/experience3_reponses.csv.bz2")
  print(count(tout, modele, consigne, raisonnement, temperature, graine))
  quit()
}

nli <- as_tibble(jsonlite::fromJSON("donnees/imperfectiveNLI.json"))
cons <- jsonlite::fromJSON("donnees/experience3_consignes.json")

lancer <- function(consigne, modele, raisonnement = FALSE, temperature = 0, graine = 1) {
  nom <- sprintf("%s/%s_%s_%s_t%s_g%s.csv", brut, gsub("[:.]", "-", modele), consigne,
                 if (raisonnement) "r" else "nr", temperature, graine)
  if (file.exists(nom)) return(invisible())
  k <- match(consigne, cons$consigne)
  r <- interroger(nli, cons$utilisateur[k], cons$systeme[k], modele = modele,
                  raisonnement = raisonnement, temperature = temperature,
                  graine = graine, max_tokens = if (raisonnement) 4096 else 512)
  r |>
    mutate(consigne = consigne, temperature = temperature, graine = graine) |>
    select(id, consigne, modele, raisonnement, temperature, graine,
           trace, reponse, input_tokens, output_tokens, duree) |>
    write_csv(nom)
}

for (cs in c("zero-shot", "dap", "cot")) lancer(cs, job)
if (job == "qwen3:8b") {
  for (g in 1:3) lancer("zero-shot", job, temperature = 1, graine = g)
  lancer("zero-shot", job, raisonnement = TRUE)
}
