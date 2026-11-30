# Fonctions utilisées par les scripts de pré-calcul (preparation/*_precalcul.R).
# Les expériences de la formation ne s'en servent plus : elles appellent ellmer
# directement.

library(ellmer)
library(tibble)

# Pose une question à un modèle Ollama et renvoie un tableau d'une ligne
# avec la réponse, la trace du raisonnement, le nombre de tokens et la durée.
#
#   question      : le texte envoyé au modèle
#   modele        : le nom du modèle dans Ollama (voir `ollama list`)
#   raisonnement  : TRUE pour laisser le modèle « réfléchir », FALSE sinon
#   systeme       : consigne système (facultative)
#   temperature   : 0 = réponse la plus probable ; plus haut = plus variable
#   graine        : graine aléatoire, pour pouvoir refaire le même tirage
#   max_tokens    : nombre maximal de tokens produits (NULL = pas de limite)
#   base_url      : adresse du serveur (par défaut, Ollama sur votre machine)
poser <- function(question,
                  modele = "qwen3:8b",
                  raisonnement = TRUE,
                  systeme = NULL,
                  temperature = 0,
                  graine = 1,
                  max_tokens = NULL,
                  base_url = Sys.getenv("OLLAMA_BASE_URL", "http://localhost:11434/v1")) {
  conv <- chat_openai_compatible(
    system_prompt = systeme,
    base_url = base_url,
    model = modele,
    params = params(
      temperature = temperature,
      seed = graine,
      max_tokens = max_tokens,
      reasoning_effort = if (raisonnement) NULL else "none"
    )
  )
  debut <- Sys.time()
  conv$chat(question)
  duree <- as.numeric(difftime(Sys.time(), debut, units = "secs"))

  tour <- conv$last_turn()
  est_trace <- vapply(tour@contents, inherits, logical(1), what = ContentThinking)
  trace <- vapply(tour@contents[est_trace], function(x) x@thinking, character(1))
  texte <- vapply(tour@contents[!est_trace], function(x) x@text, character(1))

  tibble(
    modele = modele,
    raisonnement = raisonnement,
    question = question,
    trace = trimws(paste(trace, collapse = "\n")),
    reponse = trimws(paste(texte, collapse = "\n")),
    input_tokens = unname(tour@tokens[["input"]]) + unname(tour@tokens[["cached_input"]]),
    output_tokens = unname(tour@tokens[["output"]]),
    duree = round(duree, 2)
  )
}

# Pose une question par ligne d'un tableau et renvoie le tableau complété.
#
#   donnees      : un tableau, une ligne par item
#   utilisateur  : un gabarit de question ; les noms de colonnes entre
#                  accolades, par exemple {premise}, sont remplacés par la
#                  valeur de la ligne ; les autres accolades sont laissées
#                  telles quelles
#   systeme      : consigne système (facultative)
#   ...          : arguments passés à poser() : modele, raisonnement,
#                  temperature, graine, max_tokens, base_url
#
# Les colonnes ajoutées sont : modele, raisonnement, trace, reponse,
# input_tokens, output_tokens, duree.
interroger <- function(donnees, utilisateur, systeme = NULL, ...) {
  n <- nrow(donnees)
  questions <- rep(utilisateur, n)
  for (col in names(donnees)) {
    balise <- paste0("{", col, "}")
    if (grepl(balise, utilisateur, fixed = TRUE)) {
      questions <- stringi::stri_replace_all_fixed(questions, balise, as.character(donnees[[col]]))
    }
  }
  res <- vector("list", n)
  for (i in seq_len(n)) {
    res[[i]] <- poser(questions[i], systeme = systeme, ...)
    cat("\r", i, "/", n)
  }
  cat("\n")
  res <- dplyr::bind_rows(res)
  res$question <- NULL
  dplyr::bind_cols(donnees, res)
}

# Découpe des mots en tokens avec le tokeniseur de Qwen3 (package `tok`).
# Renvoie, pour chaque mot, les tokens séparés par une barre verticale :
#   tokeniser("Zitronenbaum")   donne   "Z|it|ron|en|baum"
tokeniser <- function(mots, fichier = "donnees/tokeniseur/qwen3_tokenizer.json") {
  tk <- tok::tokenizer$from_file(fichier)
  vapply(mots, function(m) {
    ids <- tk$encode(m, add_special_tokens = FALSE)$ids
    paste(vapply(ids, function(i) tk$decode(i), character(1)), collapse = "|")
  }, character(1), USE.NAMES = FALSE)
}
