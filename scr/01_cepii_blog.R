# 01_cepii_blog.R : billets de Houssein Guimbard sur le blog du CEPII -> posts/ (Quarto)
#
# Entrée  : https://www.cepii.fr/BLOG/{en,fr}/post.asp?IDcommunique=<id>
#           (copies brutes gardées dans _sources/cepii_blog/html/<id>_{en,fr}.html)
# Sorties : posts/<date>-<slug>/index.qmd + vignette (thumbnail.png) + figures
#           _sources/cepii_blog/md/<id>_<lang>.md : conversion brute (avant traduction)
#
# Règles :
# - version anglaise du CEPII quand elle existe, sinon la française ; les billets
#   seulement en français sont traduits à la main dans posts/ (champ `translated: true`)
#   et ne sont JAMAIS réécrits par ce script (sauf overwrite_translated = TRUE) ;
# - 1215, 1224 et 1226 sont des reprises des billets IFE (blog de l'OFCE) : traités par
#   02_ife_blog.R, pas ici ;
# - la vignette du billet CEPII sert d'image (listing du blog et page du billet).
#
# Lancer depuis la racine du projet :
#   Rscript scr/01_cepii_blog.R

source("scr/utils.R")
setwd(root_dir())

overwrite_translated <- FALSE
base_url <- "https://www.cepii.fr/BLOG/%s/post.asp?IDcommunique=%s"
dir_html <- "_sources/cepii_blog/html"
dir_md <- "_sources/cepii_blog/md"
dir.create(dir_md, showWarnings = FALSE, recursive = TRUE)

# Liste des billets (page contributeur, consultée le 21/12/2026) et slug anglais
billets <- tribble(
  ~id,    ~slug,
  63,     "tariffs-non-reciprocity",
  185,    "tariff-protection-eu-3-us-2",
  239,    "tariffs-penalise-low-price-agricultural-exports",
  254,    "agricultural-exports-quality-advantage-france",
  416,    "tpp-liberalising-sensitive-sectors",
  426,    "tpp-targeted-consequences-european-exports",
  478,    "eu-australia-new-zealand-asymmetric-stakes",
  479,    "eu-australia-new-zealand-fallback-ttip",
  579,    "agriculture-exposed-post-brexit-negotiations",
  581,    "brexit-trade-record-agriculture",
  852,    "rcep-asian-integration-challenges-us",
  1062,   "tariffs-are-coming-trump-ii",
  1074,   "tariff-protection-by-industry-transatlantic",
  1083,   "liberation-day-every-nation-own-tariff",
  1096,   "transatlantic-negotiation-positive-negative-lists",
  1098,   "rise-us-protectionism-trade-chaos",
  1099,   "will-trump-apply-tariffs-july-9",
  1101,   "european-agri-food-sectoral-contrasts",
  1169,   "india-eu-fta-new-market-opportunities",
  1212,   "trump-tariff-wall-brick-by-brick"
)

type_en <- c("Billet" = "Post", "Faits & Chiffres" = "Facts & Figures",
             "LE Graphique / THE Chart" = "The Chart")

# -- 1. Téléchargement (une fois) ---------------------------------------------
walk(billets$id, \(id) walk(c("en", "fr"), \(lg)
  fetch(sprintf(base_url, lg, id), file.path(dir_html, str_glue("{id}_{lg}.html")))))

# -- 2. Notes de bas de page : mark_footnotes() et finish_footnotes() dans utils.R

# -- 3. Conversion d'un billet ------------------------------------------------
convert_one <- function(id, slug) {
  h_en <- read_html(file.path(dir_html, str_glue("{id}_en.html")))
  h_fr <- read_html(file.path(dir_html, str_glue("{id}_fr.html")))
  has_en <- !is.na(html_element(h_en, ".contenu_billet")) &&
    nchar(html_text2(html_element(h_en, ".contenu_billet"))) > 200
  lg <- if (has_en) "en" else "fr"
  h <- if (has_en) h_en else h_fr

  title <- html_text2(html_element(h, "h2.titre_billet")) |> str_squish()
  chapo <- html_text2(html_element(h, ".presentation_billet")) |> str_squish()
  authors <- html_elements(h, "span.pttgrasgauche a") |> html_text2() |> str_squish() |> unique()
  entete_fr <- html_text2(html_element(h_fr, ".theme_gauche"))
  date <- parse_date_fr(entete_fr)
  type <- html_text2(html_element(h_fr, ".theme_gauche a")) |> str_squish()
  type <- coalesce(unname(type_en[type]), "Post")

  dir_post <- file.path("posts", str_glue("{date}-{slug}"))
  qmd <- file.path(dir_post, "index.qmd")
  if (file.exists(qmd) && !overwrite_translated &&
      any(str_detect(read_lines(qmd, n_max = 40), "^translated: true"))) {
    message(id, " : traduit à la main, conservé")
    return(tibble(id, lg, date, title, dir_post, statut = "traduit conservé"))
  }
  dir.create(dir_post, showWarnings = FALSE, recursive = TRUE)

  # Vignette
  vsrc <- html_attr(html_element(h, ".vignette_billet img"), "src")
  vign <- NA_character_
  if (!is.na(vsrc)) {
    vurl <- url_absolute(vsrc, "https://www.cepii.fr/BLOG/fr/")
    ext <- str_to_lower(str_extract(URLdecode(vurl), "\\.[A-Za-z]+$"))
    vign <- fetch(vurl, file.path(dir_post, str_c("thumbnail", ext))) |> to_web_image()
  }

  # Corps
  body <- html_element(h, ".contenu_billet")
  xml_find_all(body, ".//script|.//style") |> xml_remove()
  imgs <- xml_find_all(body, ".//img")
  k <- 0
  walk(imgs, \(im) {
    src <- xml_attr(im, "src")
    if (is.na(src) || str_detect(src, "count\\.gif|counter\\.")) return(xml_remove(im))
    k <<- k + 1
    url <- url_absolute(src, "https://www.cepii.fr/BLOG/fr/")
    ext <- str_to_lower(coalesce(str_extract(str_remove(URLdecode(url), "\\?.*$"), "\\.[A-Za-z]{3,4}$"), ".jpg"))
    f <- fetch(url, file.path(dir_post, str_glue("fig-{k}{ext}"))) |> to_web_image()
    xml_attr(im, "src") <- basename(f)
    walk(c("style", "width", "height", "border", "hspace", "vspace"), \(a) xml_attr(im, a) <- NULL)
  })
  # Titres : h1 -> h2, h2 -> h3 (le titre du billet est le seul h1)
  walk(xml_find_all(body, ".//h2"), \(n) xml_name(n) <- "h3")
  walk(xml_find_all(body, ".//h1"), \(n) xml_name(n) <- "h2")
  walk(xml_find_all(body, ".//*[@style]"), \(n) xml_attr(n, "style") <- NULL)
  body <- mark_footnotes(body)

  md <- html_to_markdown(as.character(body)) |>
    finish_footnotes() |>
    clean_md()
  write_file(md, file.path(dir_md, str_glue("{id}_{lg}.md")))

  url_orig <- sprintf(base_url, lg, id)
  note <- if (lg == "en") {
    str_glue("*Originally published on the [CEPII blog]({url_orig}) on {date_en(date)}.*")
  } else {
    str_glue("*Translated from French. Originally published on the [CEPII blog]({url_orig}) on {date_en(date)}.*")
  }
  yaml <- c(
    "---",
    str_c("title: ", yaml_str(title)),
    str_c("date: ", date),
    "author:", str_c("  - ", authors),
    str_c("description: ", yaml_str(chapo)),
    str_glue('categories: ["CEPII blog", "{type}"]'),
    if (!is.na(vign)) str_c("image: ", basename(vign)),
    str_c("original-url: ", url_orig),
    str_c("lang: ", lg),
    if (lg == "fr") "translated: false   # passer à true une fois le texte traduit en anglais",
    "---"
  )
  write_lines(c(yaml, "", note, "", md), qmd)
  tibble(id, lg, date, title, dir_post, statut = "converti")
}

bilan <- pmap(billets, convert_one) |> list_rbind()
write_csv(bilan, "_sources/cepii_blog/bilan_conversion.csv")
print(bilan, n = Inf)
