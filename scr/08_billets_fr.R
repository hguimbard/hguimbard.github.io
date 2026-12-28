# 08_billets_fr.R : version française des 25 billets (posts_fr/) et catégories thématiques
#
# - Billets du CEPII (20) : texte et figures de la page française du blog du CEPII
#   (_sources/cepii_blog/html/<id>_fr.html, images téléchargées une fois), telle que publiée.
# - Billets IFE (5) : qmd français publié (_sources/ife_blog/<dossier>/publie/), graphiques et
#   tableaux interactifs produits par le même make_graph.R que la version anglaise, en français.
# - Catégories : source (blog) + thèmes, en anglais dans posts/, en français dans posts_fr/ ;
#   la catégorie de format du CEPII (« Post », « Facts & Figures ») est abandonnée.
# - Lien croisé dans la marge de chaque billet : « Version française » / « English version ».
# Même nom de dossier dans posts/ et posts_fr/. À relancer après 01, 02 et 06 (qui réécrivent posts/).
#
# Lancer depuis la racine du projet : Rscript scr/08_billets_fr.R

source(file.path(if (basename(getwd()) == "scr") ".." else ".", "scr", "utils.R"))
setwd(root_dir())

dir_html <- "_sources/cepii_blog/html"
dir_ife  <- "_sources/ife_blog"
url_cepii <- "https://www.cepii.fr/BLOG/fr/post.asp?IDcommunique=%s"
url_ofce  <- "https://ife.eco/ofce/blog2024/fr/2026/%s/index.html"

# -- 1. Catégories -------------------------------------------------------------------
cat_fr <- c("CEPII blog" = "Blog du CEPII", "IFE blog" = "Blog de l'IFE", "IFE EcoGraph" = "EcoGraph de l'IFE",
            "Trade policy" = "Politique commerciale", "Trade agreements" = "Accords commerciaux",
            "Agriculture" = "Agriculture", "United States" = "États-Unis", "European Union" = "Union européenne",
            "Developing countries" = "Pays en développement", "Asia-Pacific" = "Asie-Pacifique",
            "Brexit" = "Brexit")

themes <- tribble(
  ~dir,                                                   ~source,        ~themes,
  "2012-03-12-tariffs-non-reciprocity",                   "CEPII blog",   "Trade policy; European Union",
  "2013-02-21-tariff-protection-eu-3-us-2",               "CEPII blog",   "Trade policy; European Union; United States",
  "2013-09-16-tariffs-penalise-low-price-agricultural-exports", "CEPII blog", "Agriculture; Trade policy; Developing countries",
  "2013-10-25-agricultural-exports-quality-advantage-france", "CEPII blog", "Agriculture; European Union",
  "2015-10-14-tpp-liberalising-sensitive-sectors",        "CEPII blog",   "Trade agreements; Asia-Pacific",
  "2015-10-26-tpp-targeted-consequences-european-exports", "CEPII blog",  "Trade agreements; Asia-Pacific; European Union",
  "2016-09-20-eu-australia-new-zealand-asymmetric-stakes", "CEPII blog",  "Trade agreements; European Union; Asia-Pacific",
  "2016-09-20-eu-australia-new-zealand-fallback-ttip",    "CEPII blog",   "Trade agreements; European Union; Asia-Pacific",
  "2018-01-09-agriculture-exposed-post-brexit-negotiations", "CEPII blog", "Brexit; Agriculture; European Union",
  "2018-01-15-brexit-trade-record-agriculture",           "CEPII blog",   "Brexit; Agriculture; European Union",
  "2020-11-20-rcep-asian-integration-challenges-us",      "CEPII blog",   "Trade agreements; Asia-Pacific; United States",
  "2025-02-10-tariffs-are-coming-trump-ii",               "CEPII blog",   "Trade policy; United States",
  "2025-03-19-tariff-protection-by-industry-transatlantic", "CEPII blog", "Trade policy; United States; European Union",
  "2025-04-08-liberation-day-every-nation-own-tariff",    "CEPII blog",   "Trade policy; United States",
  "2025-07-01-transatlantic-negotiation-positive-negative-lists", "CEPII blog", "Trade policy; United States; European Union",
  "2025-07-17-rise-us-protectionism-trade-chaos",         "CEPII blog",   "Trade policy; United States",
  "2025-08-05-will-trump-apply-tariffs-july-9",           "CEPII blog",   "Trade policy; United States",
  "2025-09-01-european-agri-food-sectoral-contrasts",     "CEPII blog",   "Agriculture; European Union; Trade agreements",
  "2026-02-05-india-eu-fta-new-market-opportunities",     "CEPII blog",   "Trade agreements; European Union; Asia-Pacific",
  "2026-07-23-trump-tariff-wall-brick-by-brick",          "CEPII blog",   "Trade policy; United States",
  "2026-09-30-trump-tariff-wall-new-bricks-same-height",  "IFE EcoGraph", "Trade policy; United States",
  "2026-10-28-us-largest-agricultural-importer",          "IFE blog",     "Agriculture; United States",
  "2026-11-09-us-tariffs-end-of-industrial-free-trade",   "IFE blog",     "Trade policy; United States; Developing countries",
  "2026-12-01-eu-indonesia-agreement",                    "IFE blog",     "Trade agreements; European Union; Asia-Pacific",
  "2026-12-15-critical-raw-materials-eu-trade-agreements", "IFE blog",    "Trade agreements; European Union"
) |>
  mutate(cats_en = map2(source, themes, \(s, t) c(s, str_split_1(t, "; "))),
         cats_fr = map(cats_en, \(x) unname(cat_fr[x])))
stopifnot(!anyNA(unlist(themes$cats_fr)), setequal(themes$dir, basename(list.dirs("posts", recursive = FALSE))))

yaml_cats  <- \(x) str_c("categories: [", str_c('"', x, '"', collapse = ", "), "]")
yaml_lien  <- \(texte, vers, dir) c("other-links:", str_c("  - text: ", texte), "    icon: translate",
                                    str_glue("    href: ../../{vers}/{dir}/index.html"))
cats_de    <- \(d, lg) themes |> filter(dir == d) |> pull(str_c("cats_", lg)) |> pluck(1)

# -- 2. Billets du CEPII ----------------------------------------------------------------
cepii <- read_csv("_sources/cepii_blog/bilan_conversion.csv", show_col_types = FALSE) |>
  transmute(id, date, dir = basename(dir_post))

convert_fr <- function(id, date, dir) {
  h <- read_html(file.path(dir_html, str_glue("{id}_fr.html")))
  d <- file.path("posts_fr", dir)
  dir.create(d, showWarnings = FALSE, recursive = TRUE)

  title   <- html_text2(html_element(h, "h2.titre_billet")) |> str_squish()
  chapo   <- html_text2(html_element(h, ".presentation_billet")) |> str_squish()
  authors <- html_elements(h, "span.pttgrasgauche a") |> html_text2() |> str_squish() |> unique()

  vsrc <- html_attr(html_element(h, ".vignette_billet img"), "src")
  vign <- NA_character_
  if (!is.na(vsrc)) {
    vurl <- url_absolute(vsrc, "https://www.cepii.fr/BLOG/fr/")
    ext <- str_to_lower(str_extract(URLdecode(vurl), "\\.[A-Za-z]+$"))
    vign <- fetch(vurl, file.path(d, str_c("thumbnail", ext))) |> to_web_image()
  }

  body <- html_element(h, ".contenu_billet")
  xml_find_all(body, ".//script|.//style") |> xml_remove()
  k <- 0
  walk(xml_find_all(body, ".//img"), \(im) {
    src <- xml_attr(im, "src")
    if (is.na(src) || str_detect(src, "count\\.gif|counter\\.")) return(xml_remove(im))
    k <<- k + 1
    url <- url_absolute(src, "https://www.cepii.fr/BLOG/fr/")
    ext <- str_to_lower(coalesce(str_extract(str_remove(URLdecode(url), "\\?.*$"), "\\.[A-Za-z]{3,4}$"), ".jpg"))
    f <- fetch(url, file.path(d, str_glue("fig-{k}{ext}"))) |> to_web_image()
    xml_attr(im, "src") <- basename(f)
    walk(c("style", "width", "height", "border", "hspace", "vspace"), \(a) xml_attr(im, a) <- NULL)
  })
  walk(xml_find_all(body, ".//h2"), \(n) xml_name(n) <- "h3")
  walk(xml_find_all(body, ".//h1"), \(n) xml_name(n) <- "h2")
  walk(xml_find_all(body, ".//*[@style]"), \(n) xml_attr(n, "style") <- NULL)
  md <- mark_footnotes(body) |> as.character() |> html_to_markdown() |> finish_footnotes() |> clean_md()

  url <- sprintf(url_cepii, id)
  extra <- if (id == 1212) ", et repris de [The Conversation](https://theconversation.com/le-mur-tarifaire-de-donald-trump-brique-apres-brique-288065)" else ""
  yaml <- c("---",
            str_c("title: ", yaml_str(title)),
            str_c("date: ", date),
            "author:", str_c("  - ", authors),
            str_c("description: ", yaml_str(chapo)),
            yaml_cats(cats_de(dir, "fr")),
            if (!is.na(vign)) str_c("image: ", basename(vign)),
            str_c("original-url: ", url),
            "lang: fr",
            yaml_lien("English version", "posts", dir),
            "---")
  note <- str_glue("*Publié sur le [blog du CEPII]({url}) le {date_fr(date)}{extra}.*")
  write_lines(c(yaml, "", note, "", md), file.path(d, "index.qmd"))
  tibble(dir, figures = k)
}

bilan_cepii <- pmap(cepii, convert_fr) |> list_rbind()

# -- 3. Billets IFE ---------------------------------------------------------------------
yaml_of <- function(qmd) {
  y <- read_file(qmd) |> str_replace_all("\r\n?", "\n") |> str_match("^---\\n([\\s\\S]*?)\\n---\\n")
  yaml::yaml.load(y[, 2])
}
chunk_opt <- \(chunk, opt) str_match(chunk, str_glue("#\\|\\s*{opt}:\\s*\"?([^\"\\n]*)\"?"))[, 2]

# Bloc setup de la version anglaise du site (mêmes fichiers, même initialisation)
setup_en <- function(dir) {
  read_file(file.path("posts", dir, "index.qmd")) |>
    str_extract("```\\{r\\}\\n#\\| label: setup[\\s\\S]*?\\n```")
}

# Corps du qmd français publié : blocs R remplacés (setup du site, figures et tableaux en français)
corps_fr <- function(qmd, dir, figs = list(), tables = list()) {
  txt <- read_file(qmd) |> str_replace_all("\r\n?", "\n")
  body <- str_remove(txt, "^---\\n[\\s\\S]*?\\n---\\n") |> str_remove_all("<!--[\\s\\S]*?-->") |>
    str_remove_all("\\[[^\\]]*\\]\\{\\.content-hidden\\}")
  chunks <- str_extract_all(body, "```\\{r[^}]*\\}[\\s\\S]*?\\n```")[[1]]
  for (ch in chunks) {
    lab <- chunk_opt(ch, "label")
    rep <- if (identical(lab, "setup")) {
      setup_en(dir)
    } else if (!is.na(lab) && lab %in% names(figs)) {
      str_c("```{r}\n#| label: ", lab, "\n#| fig-cap: \"", chunk_opt(ch, "fig-cap"), "\"\n#| fig-asp: ",
            chunk_opt(ch, "fig-asp"), "\nafficher(", figs[[lab]], ")\n```")
    } else if (!is.na(lab) && lab %in% names(tables)) {
      str_c("::: {#", lab, "}\n\n```{r}\n", tables[[lab]], "\n```\n\n", chunk_opt(ch, "tbl-cap"), "\n\n:::")
    } else ""
    body <- str_replace(body, fixed(ch), rep)
  }
  chapo <- str_match(body, "\\n\\*\\*([^\\n]*)\\*\\*\\n")[, 2]
  if (!is.na(chapo) && str_squish(chapo) == str_squish(yaml_of(qmd)$description %||% "")) {
    body <- str_remove(body, fixed(str_c("**", chapo, "**")))
  }
  body |>
    str_replace_all("(?m)^(#+) ", "#\\1 ") |>
    str_replace_all("\\n{3,}", "\n\n") |>
    str_trim()
}

ecrire_ife <- function(dir, qmd, body, image, note, bib = NULL, extra_files = character()) {
  m <- yaml_of(qmd)
  d <- file.path("posts_fr", dir)
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  # fichiers de la version anglaise du site (make_graph.R, données), sans les sorties
  src <- file.path("posts", dir)
  fichiers <- list.files(src, all.files = FALSE) |>
    discard(\(f) str_detect(f, "^index\\.|_files$|^orig$|\\.(png|jpg)$|^references"))
  file.copy(file.path(src, fichiers), d, recursive = TRUE, overwrite = TRUE)
  file.copy(c(image, bib, extra_files), d, overwrite = TRUE)
  yaml <- c("---",
            str_c("title: ", yaml_str(m$title)),
            str_c("date: ", m$date),
            "author:", "  - Houssein Guimbard",
            str_c("description: ", yaml_str(m$description)),
            yaml_cats(cats_de(dir, "fr")),
            str_c("image: ", basename(image)),
            if (!is.null(bib)) str_c("bibliography: ", basename(bib)),
            str_c("original-url: ", str_extract(note, "https://ife[^)]*")),
            "lang: fr",
            yaml_lien("English version", "posts", dir),
            "---")
  write_lines(c(yaml, "", note, "", body), file.path(d, "index.qmd"))
  tibble(dir, figures = NA_integer_)
}

note_ofce <- \(code, date, id_cepii = NULL) str_glue(
  "*Publié sur le [blog de l'OFCE]({sprintf(url_ofce, code)}) (IFE) le {date_fr(as.Date(date))}",
  "{if (is.null(id_cepii)) '' else str_c(', et repris sur le [blog du CEPII](', sprintf(url_cepii, id_cepii), ')')}.*")

bilan_ife <- list(
  # EcoGraph : texte du bloc texte-fr ; figure en français par plot_fig1("fr")
  local({
    dir <- "2026-09-30-trump-tariff-wall-new-bricks-same-height"
    q <- file.path(dir_ife, "20260930_HG_eg_ecograph_mur_tarifaire/publie/20260930_HG_eg.qmd")
    texte <- read_file(q) |> str_replace_all("\r\n?", "\n") |>
      str_match('label: texte-fr[\\s\\S]*?cat\\(r"\\(\\n([\\s\\S]*?)\\n\\)"\\)')
    paras <- texte[, 2] |> str_split_1("\\n\\n") |> map_chr(str_squish) |> str_c(collapse = "\n\n")
    body <- str_c(setup_en(dir), "\n\n```{r}\n#| label: fig-ecograph\n",
                  "#| fig-cap: \"Droit de douane moyen appliqué par les États-Unis, par base légale\"\n",
                  "#| fig-asp: 0.85\nafficher(plot_fig1(\"fr\"))\n```\n\n", paras)
    ecrire_ife(dir, q, body, file.path(dir_ife, "20260930_HG_eg_ecograph_mur_tarifaire/publie/image.png"),
               note_ofce("20260930_HG_eg", "2026-09-30", 1215))
  }),
  local({
    dir <- "2026-10-28-us-largest-agricultural-importer"
    p <- file.path(dir_ife, "20261028_HG_blog_agri/publie")
    q <- file.path(p, "20261028_HG.qmd")
    ecrire_ife(dir, q, corps_fr(q, dir, figs = list(`fig-agri` = 'make_plot("fr")')),
               file.path(p, "fig-agri.png"), note_ofce("20261028_HG", "2026-10-28", 1224),
               bib = file.path(p, "references.bib"))
  }),
  local({
    dir <- "2026-11-09-us-tariffs-end-of-industrial-free-trade"
    p <- file.path(dir_ife, "20261106_HG_blog_dvt/publie")
    q <- file.path(p, "20261106_HG_dvt.qmd")
    ecrire_ife(dir, q, corps_fr(q, dir, figs = list(`fig-dvt` = 'make_plot("fr")')),
               file.path(p, "image.png"), note_ofce("20261106_HG", "2026-11-09", 1226))
  }),
  local({
    dir <- "2026-12-01-eu-indonesia-agreement"
    p <- file.path(dir_ife, "20261201_HG_blog_ue_indonesie/publie")
    q <- file.path(p, "20261201_HG.qmd")
    ecrire_ife(dir, q, corps_fr(q, dir, tables = list(`tbl-ue` = 'tableau_blog(tab, "918", "fr") |> largeur_pdf()',
                                                       `tbl-idn` = 'tableau_blog(tab, "360", "fr") |> largeur_pdf()')),
               file.path(p, "image.jpg"), note_ofce("20261201_HG", "2026-12-01"),
               bib = file.path(p, "references.bib"))
  }),
  local({
    dir <- "2026-12-15-critical-raw-materials-eu-trade-agreements"
    p <- file.path(dir_ife, "20261215_HG_critical_materials/publie")
    q <- file.path(p, "20261128_HG.qmd")
    ecrire_ife(dir, q, corps_fr(q, dir, figs = list(`fig-regimes` = "plot_fig1_fr()")),
               file.path(p, "fig-regimes.png"), note_ofce("20261215_HG", "2026-12-15"),
               bib = file.path(p, "references.bib"))
  })
) |> list_rbind()

file.copy("posts/_metadata.yml", "posts_fr/_metadata.yml", overwrite = TRUE)

# -- 4. Version anglaise : catégories et lien vers la version française ---------------------
maj_en <- function(dir) {
  f <- file.path("posts", dir, "index.qmd")
  l <- read_lines(f)
  fin <- which(l == "---")[2]
  y <- l[1:fin]
  # retire un lien croisé déjà posé (rejouable)
  debut_lien <- which(y == "other-links:")
  if (length(debut_lien) == 1) y <- y[-(debut_lien:(debut_lien + 3))]
  y[str_starts(y, "categories:")] <- yaml_cats(cats_de(dir, "en"))
  y <- append(y, yaml_lien("Version française", "posts_fr", dir), after = length(y) - 1)
  write_lines(c(y, l[-(1:fin)]), f)
}
walk(themes$dir, maj_en)

bind_rows(bilan_cepii, bilan_ife) |> print(n = Inf)
