# Produit les versions HTML des cinq expériences dans notes/ (liées depuis index.qmd).
# À lancer depuis la racine du dépôt, avec Ollama démarré :
#   Rscript preparation/rendre_html.R
sortie <- file.path(getwd(), "notes")
dir.create(sortie, showWarnings = FALSE)
experiences <- list.files("corli2026", pattern = "^experience.*\\.Rmd$", full.names = TRUE)
for (f in experiences) {
  rmarkdown::render(
    f,
    output_dir = sortie,
    output_options = list(toc = TRUE, toc_float = TRUE, toc_depth = 2,
                          theme = "cosmo", df_print = "paged"),
    envir = new.env(),
    quiet = TRUE
  )
  message("ok : ", f)
}
