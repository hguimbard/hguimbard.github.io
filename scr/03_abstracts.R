# 03_abstracts.R : résumés des publications, pour research.qmd et policy.qmd
#
# Entrées : _sources/publications/pub_links.csv (liens relevés sur la page perso CEPII,
#           onglets Working Papers, Journal Articles, Reports, CEPII Publications)
#           + DOI des articles (vérifiés sur Crossref le 21/12/2026)
# Sortie  : _sources/publications/abstracts.csv (titre, lien, résumé)
#
# Les pages research.qmd et policy.qmd sont écrites à la main à partir de ce fichier
# et du CV (C:/Projects/cv/cv_guimbard.tex) : ce script ne les écrit pas.
#
# Lancer depuis la racine du projet :
#   Rscript scr/03_abstracts.R

source("scr/utils.R")
setwd(root_dir())
dir_pub <- "_sources/publications"

# -- 1. Publications CEPII : BibTeX avec résumé ------------------------------------
links <- read_csv(file.path(dir_pub, "pub_links.csv"), show_col_types = FALSE) |>
  filter(str_detect(href, "NoDoc=\\d+"), !str_detect(href, "panorama")) |>
  mutate(type = str_match(href, "publications/([a-z]+)/")[, 2],
         nodoc = str_match(href, "NoDoc=(\\d+)")[, 2],
         url = str_c("https://www.cepii.fr", href)) |>
  distinct(nodoc, .keep_all = TRUE)

bib_abstract <- function(type, nodoc) {
  f <- file.path(dir_pub, "bibtex", str_glue("{type}_{nodoc}.html"))
  fetch(str_glue("https://www.cepii.fr/CEPII/en/publications/{type}/BibTeX.asp?abstract=true&NoDoc={nodoc}"), f)
  if (!file.exists(f)) return(NA_character_)
  txt <- read_file(f)
  ab <- str_match(txt, "(?s)abstract=\\{(.*?)\\},?\\s*<br")[, 2]
  if (is.na(ab)) return(NA_character_)
  read_html(str_c("<p>", ab, "</p>")) |> html_text2() |> str_squish()
}

cepii <- links |>
  mutate(abstract = map2_chr(type, nodoc, bib_abstract), source = "CEPII") |>
  select(source, type, title = txt, url, abstract)

# -- 2. Articles : résumés Crossref (quand l'éditeur les dépose) ----------------------
dois <- c(
  "10.3917/reof.189.0173", "10.1016/j.dib.2022.108668", "10.1016/j.jinteco.2022.103593",
  "10.1093/erae/jbaa016", "10.1007/s10290-019-00346-1",
  "10.1177/0973801018812524", "10.1093/ajae/aay030", "10.1111/1477-9552.12281",
  "10.1016/S2110-7017(13)60046-3",
  "10.1142/9789813226487_0007")

crossref <- map(dois, \(d) {
  f <- file.path(dir_pub, "crossref", str_c(str_replace_all(d, "[/()]", "_"), ".json"))
  fetch(str_c("https://api.crossref.org/works/", d), f)
  if (!file.exists(f)) return(NULL)
  j <- tryCatch(jsonlite::fromJSON(f), error = \(e) NULL)
  if (is.null(j)) return(tibble(source = "Crossref", type = "doi", title = NA, url = str_c("https://doi.org/", d), abstract = NA))
  ab <- j$message$abstract %||% NA_character_
  if (!is.na(ab)) ab <- read_html(str_c("<div>", ab, "</div>")) |> html_text2() |> str_remove("^Abstract\\s*") |> str_squish()
  tibble(source = "Crossref", type = "doi", title = j$message$title[1] %||% NA_character_,
         url = str_c("https://doi.org/", d), abstract = ab)
}) |> list_rbind()

bind_rows(cepii, crossref) |> write_csv(file.path(dir_pub, "abstracts.csv"))
bind_rows(cepii, crossref) |> mutate(n = nchar(abstract)) |> select(source, title, n) |> print(n = Inf)
