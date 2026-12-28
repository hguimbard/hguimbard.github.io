# utils.R : fonctions communes aux scripts du site (à sourcer, jamais recopier).
# Lancer les scripts depuis la racine du projet (C:/Projects/website).

suppressPackageStartupMessages({
  library(tidyverse)
  library(rvest)
  library(xml2)
})

# Racine du projet : le dossier parent de scr/
root_dir <- function() {
  wd <- normalizePath(getwd(), winslash = "/")
  if (basename(wd) == "scr") dirname(wd) else wd
}

# Mois français -> numéro (dates des billets CEPII : « du 1er septembre 2025 »)
mois_fr <- c(janvier = 1, `février` = 2, mars = 3, avril = 4, mai = 5, juin = 6,
             juillet = 7, `août` = 8, septembre = 9, octobre = 10,
             novembre = 11, `décembre` = 12)

parse_date_fr <- function(x) {
  m <- str_match(str_to_lower(x), "(\\d{1,2})(?:er)?\\s+([a-zéû]+)\\s+(\\d{4})")
  make_date(as.integer(m[, 4]), unname(mois_fr[m[, 3]]), as.integer(m[, 2]))
}

# Slug ASCII court pour les noms de dossiers de billets
slugify <- function(x, n_words = 7) {
  x |>
    iconv(to = "ASCII//TRANSLIT") |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9]+", " ") |>
    str_squish() |>
    word(1, pmin(n_words, str_count(str_squish(x), "\\S+")), sep = " ") |>
    str_replace_all(" ", "-")
}

# Téléchargement poli (une seule fois : ne retélécharge pas un fichier présent)
fetch <- function(url, dest, overwrite = FALSE) {
  if (file.exists(dest) && !overwrite) return(invisible(dest))
  dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
  ok <- tryCatch({
    utils::download.file(url, dest, mode = "wb", quiet = TRUE,
                         headers = c(`User-Agent` = "Mozilla/5.0"))
    TRUE
  }, error = function(e) FALSE)
  Sys.sleep(0.3)
  if (!ok) warning("échec du téléchargement : ", url)
  invisible(if (ok) dest else NA_character_)
}

# Convertit une image en PNG si le format n'est pas lisible par les navigateurs (bmp)
to_web_image <- function(path) {
  if (is.na(path) || !file.exists(path)) return(path)
  if (str_detect(str_to_lower(path), "\\.(bmp|tif|tiff)$")) {
    out <- str_replace(path, "\\.[A-Za-z]+$", ".png")
    magick::image_read(path) |> magick::image_write(out, format = "png")
    file.remove(path)
    return(out)
  }
  path
}

# Pandoc fourni par Quarto
pandoc_bin <- function() {
  p <- Sys.which("quarto")
  if (p == "") p <- "C:/Program Files/Quarto/bin/quarto.exe"
  p
}

html_to_markdown <- function(html) {
  tmp_in <- tempfile(fileext = ".html")
  tmp_out <- tempfile(fileext = ".md")
  write_file(html, tmp_in)
  system2(pandoc_bin(),
          c("pandoc", shQuote(tmp_in), "-f", "html",
            "-t", "markdown-raw_html-native_divs-native_spans-fenced_divs-bracketed_spans-header_attributes-link_attributes",
            "--wrap=none", "-o", shQuote(tmp_out)))
  read_file(tmp_out) |> str_replace_all("\r\n?", "\n")
}

# Échappe une chaîne pour un champ YAML entre guillemets doubles
yaml_str <- function(x) str_c('"', str_replace_all(str_squish(x), '(["\\\\])', "\\\\\\1"), '"')

# Date en anglais indépendante de la locale : « March 19, 2025 »
date_en <- function(d) str_glue("{month.name[month(d)]} {day(d)}, {year(d)}")

# Nettoyage du markdown produit par pandoc depuis le HTML du CEPII
clean_md <- function(md) {
  md |>
    str_replace_all("\r\n?", "\n") |>
    str_replace_all("\u00a0", " ") |>
    str_replace_all("(?m)^[ \\t]+$", "") |>                 # lignes d'espaces (ex-&nbsp;)
    str_replace_all("(?m)^\\\\$", "") |>                     # sauts forcés isolés
    str_replace_all("\\\\\\n(?=[ \\t]*\\n)", "\n") |>        # saut forcé en fin de paragraphe
    str_replace_all("\\\\\\s*$", "") |>
    str_replace_all("\\n{3,}", "\n\n") |>
    str_trim()
}

# Notes de bas de page des billets du blog du CEPII (01_cepii_blog.R, 08_billets_fr.R)
# Deux balisages : « #ancre N » (billets récents) et Word « #_ftnN / #_ftnrefN ».
mark_footnotes <- function(node) {
  links <- xml_find_all(node, ".//a")
  walk(links, \(a) {
    href <- xml_attr(a, "href") %||% ""
    nm <- coalesce(xml_attr(a, "name"), xml_attr(a, "id"), "")
    ref <- str_match(href, "^#(?:ancre ?|_ftn)(\\d+)$")[, 2]
    def <- coalesce(str_match(href, "^#_ftnref(\\d+)$")[, 2],
                    if (href == "") str_match(nm, "^ancre ?(\\d+)$")[, 2] else NA_character_)
    if (!is.na(ref) || !is.na(def)) {
      lab <- if (!is.na(ref)) str_glue("ZZFNREF{ref}ZZ") else str_glue("ZZFNDEF{def}ZZ")
      xml_replace(a, read_xml(str_glue("<span>{lab}</span>")))
    }
  })
  node
}

finish_footnotes <- function(md) {
  md <- md |>
    str_replace_all("\\\\?\\[?\\^?ZZFNREF(\\d+)ZZ\\^?\\\\?\\]?", "[^\\1]")
  if (!str_detect(md, "ZZFNDEF")) return(md)
  pos <- str_locate(md, "ZZFNDEF")[1, 1]
  body <- str_sub(md, 1, pos - 1)
  notes <- str_sub(md, pos)
  defs <- str_match_all(notes, "ZZFNDEF(\\d+)ZZ([\\s\\S]*?)(?=ZZFNDEF|$)")[[1]]
  defs_md <- map2_chr(defs[, 2], defs[, 3], \(n, txt) {
    txt <- txt |> str_remove_all("^[\\s\\\\\\]\\^]+") |> str_replace_all("\\s*\\n\\s*", " ") |>
      str_remove_all("\\\\$") |> str_squish()
    str_glue("[^{n}]: {txt}")
  })
  # Fin du corps : retire les lignes vides, séparateurs et sauts forcés résiduels
  body <- body |> str_remove("[\\s\\\\_*-]*(\\^)?$")
  str_c(body, "\n\n", str_c(defs_md, collapse = "\n\n"), "\n")
}

# Date en français : « 12 mars 2012 », « 1er mai 2026 »
date_fr <- function(d) str_glue("{if_else(day(d) == 1, \"1er\", as.character(day(d)))} {names(mois_fr)[month(d)]} {year(d)}")
