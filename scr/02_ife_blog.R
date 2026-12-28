# 02_ife_blog.R : billets IFE publiés sur le blog de l'OFCE -> posts/ (Quarto statique)
#
# Sources (version publiée = version qui fait foi) :
# - C:/Projects/blogs/saved/<dossier>/publie/ (archive locale du dépôt ofceweb/webblog) ;
# - 20261215_HG (matières premières critiques), publié après la constitution de saved/ :
#   lu en lecture seule dans ofceweb/webblog (gh api) et copié dans _sources/ife_blog/.
# Copie complète des sources dans _sources/ife_blog/<dossier>/ (sauvegarde locale).
#
# Les billets d'origine exécutent du R (paquet ofce, graphiques ggiraph). Sur le site
# personnel, ils deviennent du Quarto statique (aucun code exécuté au rendu) :
# - figure = PNG anglais publié, ou régénéré depuis make_graph.R (billet dvt) ;
# - tableaux = HTML produit par flextable (billet UE-Indonésie) ;
# - bibliographie .bib conservée (citeproc, sans R).
# La version interactive reste en ligne : lien en tête de chaque billet.
#
# Lancer depuis la racine du projet :
#   Rscript scr/02_ife_blog.R

source("scr/utils.R")
setwd(root_dir())

saved <- "C:/Projects/blogs/saved"
dir_src <- "_sources/ife_blog"
url_ofce <- "https://ife.eco/ofce/blog2024/%s/2026/%s/index.html"

# -- 1. Sauvegarde locale des sources -----------------------------------------
copy_dir <- function(from, to) {
  dir.create(to, showWarnings = FALSE, recursive = TRUE)
  file.copy(list.files(from, full.names = TRUE), to, recursive = TRUE, overwrite = TRUE)
}
walk(c("20260930_HG_eg_ecograph_mur_tarifaire", "20261028_HG_blog_agri",
       "20261106_HG_blog_dvt", "20261201_HG_blog_ue_indonesie"), \(d) {
  walk(c("publie", "en_ligne", "relecture_depot_EcoGraph"), \(s) {
    if (dir.exists(file.path(saved, d, s))) copy_dir(file.path(saved, d, s), file.path(dir_src, d, s))
  })
})
# 20261215_HG : déjà copié depuis ofceweb/webblog
stopifnot(file.exists(file.path(dir_src, "20261215_HG_critical_materials/publie/20261128_HG.en.qmd")))

# -- 2. Conversion qmd exécutable -> qmd statique -------------------------------
chunk_opt <- function(chunk, opt) {
  str_match(chunk, str_glue("#\\|\\s*{opt}:\\s*\"?([^\"\\n]*)\"?"))[, 2]
}

static_body <- function(qmd, figs = list(), tables = list()) {
  txt <- read_file(qmd) |> str_replace_all("\r\n?", "\n")
  body <- str_remove(txt, "^---\\n[\\s\\S]*?\\n---\\n")
  body <- str_remove_all(body, "<!--[\\s\\S]*?-->")
  body <- str_remove_all(body, "\\[[^\\]]*\\]\\{\\.content-hidden\\}")
  chunks <- str_extract_all(body, "```\\{r[^}]*\\}[\\s\\S]*?\\n```")[[1]]
  for (ch in chunks) {
    lab <- chunk_opt(ch, "label")
    rep <- ""
    if (!is.na(lab) && lab %in% names(figs)) {
      cap <- chunk_opt(ch, "fig-cap")
      rep <- str_glue("![{cap}]({figs[[lab]]}){{#{lab}}}")
    } else if (!is.na(lab) && lab %in% names(tables)) {
      cap <- chunk_opt(ch, "tbl-cap")
      rep <- str_c("::: {#", lab, "}\n\n```{=html}\n", tables[[lab]], "\n```\n\n", cap, "\n\n:::")
    }
    body <- str_replace(body, fixed(ch), rep)
  }
  body <- body |>
    str_remove_all("```\\{=html\\}\\s*```") |>         # blocs vidés (notes désactivées)
    str_trim()
  # Chapô en gras : retiré seulement s'il répète la description (affichée sous le titre)
  chapo <- str_match(body, "^\\*\\*([^\\n]*)\\*\\*\\n")[, 2]
  desc <- yaml_of(qmd)$description %||% ""
  if (!is.na(chapo) && str_squish(chapo) == str_squish(desc)) {
    body <- str_remove(body, "^\\*\\*[^\\n]*\\*\\*\\n")
  }
  body |>
    str_replace_all("(?m)^(#+) ", "#\\1 ") |>          # titres : # -> ## (le h1 est le titre)
    str_replace_all("\\n{3,}", "\n\n") |>
    str_trim()
}

yaml_of <- function(qmd) {
  y <- read_file(qmd) |> str_replace_all("\r\n?", "\n") |> str_match("^---\\n([\\s\\S]*?)\\n---\\n")
  yaml::yaml.load(y[, 2])
}

write_post <- function(slug, meta, body, files, note) {
  d <- file.path("posts", str_glue("{meta$date}-{slug}"))
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  walk2(files, names(files), \(from, to) file.copy(from, file.path(d, to), overwrite = TRUE))
  yml <- c(
    "---",
    str_c("title: ", yaml_str(meta$title)),
    str_c("date: ", meta$date),
    "author:", "  - Houssein Guimbard",
    str_c("description: ", yaml_str(meta$description)),
    str_c("categories: [", str_c('"', meta$categories, '"', collapse = ", "), "]"),
    str_c("image: ", meta$image),
    if (!is.null(meta$bibliography)) str_c("bibliography: ", meta$bibliography),
    str_c("original-url: ", meta$url),
    "lang: en",
    "---"
  )
  write_lines(c(yml, "", note, "", body), file.path(d, "index.qmd"))
  message("écrit : ", d)
}

note_ofce <- function(url, date, extra = "") {
  str_glue("*Originally published on the [OFCE blog]({url}) (IFE) on {date_en(date)}{extra}. ",
           "The online version has an interactive chart.*")
}

# -- 3. Billets ------------------------------------------------------------------

# 3.1 Agriculture (28/10/2026, publié le 28/10, repris sur le blog du CEPII le 04/11)
src <- file.path(dir_src, "20261028_HG_blog_agri")
q <- file.path(src, "publie/20261028_HG.en.qmd")
m <- yaml_of(q)
u <- sprintf(url_ofce, "en", "20261028_HG")
write_post(
  "us-largest-agricultural-importer",
  list(title = m$title, date = as.Date(m$date), description = m$description,
       categories = c("IFE blog", "Agriculture", "United States"),
       image = "fig-agri.png", bibliography = "references_en.bib", url = u),
  static_body(q, figs = list(`fig-agri` = "fig-agri.png")),
  c(`fig-agri.png` = file.path(src, "en_ligne/en/fig-agri.png"),
    `references_en.bib` = file.path(src, "publie/references_en.bib")),
  note_ofce(u, as.Date(m$date),
            ", and republished on the [CEPII blog](https://www.cepii.fr/BLOG/en/post.asp?IDcommunique=1224)"))

# 3.2 Niveau de développement (09/11/2026) : figure anglaise régénérée depuis make_graph.R
src <- file.path(dir_src, "20261106_HG_blog_dvt")
q <- file.path(src, "publie/20261106_HG_dvt.en.qmd")
m <- yaml_of(q)
fig_dvt <- file.path(src, "dvt_decomp_en.png")
if (!file.exists(fig_dvt)) {
  wd <- getwd()
  tmp <- file.path(tempdir(), "dvt"); copy_dir(file.path(src, "publie"), tmp)
  setwd(tmp)
  env <- new.env()
  sys.source("make_graph.R", envir = env)
  options(ofce.marquee = TRUE, ofce.caption.ofce = FALSE)
  ggsave("dvt_decomp_en.png", env$make_plot("en"), width = 10, height = 8.5, dpi = 200, bg = "white")
  setwd(wd)
  file.copy(file.path(tmp, "dvt_decomp_en.png"), fig_dvt)
}
u <- sprintf(url_ofce, "en", "20261106_HG")
write_post(
  "us-tariffs-end-of-industrial-free-trade",
  list(title = m$title, date = as.Date(m$date), description = m$description,
       categories = c("IFE blog", "Trade policy", "United States"),
       image = "fig-dvt.png", url = u),
  static_body(q, figs = list(`fig-dvt` = "fig-dvt.png")),
  c(`fig-dvt.png` = fig_dvt),
  note_ofce(u, as.Date(m$date),
            ", and republished on the [CEPII blog](https://www.cepii.fr/BLOG/en/post.asp?IDcommunique=1226)"))

# 3.3 Accord UE-Indonésie (01/12/2026) : tableaux flextable -> HTML
src <- file.path(dir_src, "20261201_HG_blog_ue_indonesie")
q <- file.path(src, "publie/20261201_HG.en.qmd")
m <- yaml_of(q)
env <- new.env()
sys.source(file.path(src, "publie/tableau_flextable.R"), envir = env)
tab <- read_csv(file.path(src, "publie/tab_blog.csv"),
                col_types = cols(importateur = "c", exportateur = "c", ligne = "c"))
tbl_html <- \(imp) env$tableau_blog(tab, imp, "en") |> flextable::htmltools_value() |> as.character()
u <- sprintf(url_ofce, "en", "20261201_HG")
write_post(
  "eu-indonesia-agreement",
  list(title = m$title, date = as.Date(m$date), description = m$description,
       categories = c("IFE blog", "Trade agreements", "European Union"),
       image = "image.jpg", bibliography = "references.bib", url = u),
  static_body(q, tables = list(`tbl-ue` = tbl_html("918"), `tbl-idn` = tbl_html("360"))),
  c(`image.jpg` = file.path(src, "publie/image.jpg"),
    `references.bib` = file.path(src, "publie/references.bib")),
  str_glue("*Originally published on the [OFCE blog]({u}) (IFE) on {date_en(as.Date(m$date))}.*"))

# 3.4 Matières premières critiques (15/12/2026)
src <- file.path(dir_src, "20261215_HG_critical_materials")
q <- file.path(src, "publie/20261128_HG.en.qmd")
m <- yaml_of(q)
u <- sprintf(url_ofce, "en", "20261215_HG")
write_post(
  "critical-raw-materials-eu-trade-agreements",
  list(title = m$title, date = as.Date(m$date), description = m$description,
       categories = c("IFE blog", "Trade agreements", "European Union"),
       image = "fig-regimes.png", bibliography = "references.bib", url = u),
  static_body(q, figs = list(`fig-regimes` = "fig-regimes.png")),
  c(`fig-regimes.png` = file.path(src, "publie/fig-regimes.png"),
    `references.bib` = file.path(src, "publie/references.bib")),
  note_ofce(u, as.Date(m$date)))

# 3.5 EcoGraph n° 1 (30/09/2026) : publié en français seulement. Texte anglais = version
# anglaise préparée dans OFCE/EcoGraph (relecture_depot_EcoGraph, non publiée), figure
# anglaise nofig-ecograph-en.png de ce même dépôt.
src <- file.path(dir_src, "20260930_HG_eg_ecograph_mur_tarifaire")
q <- file.path(src, "relecture_depot_EcoGraph/20260930_HG_eg.en.qmd")
txt_en <- read_file(q) |> str_replace_all("\r\n?", "\n") |>
  str_match("\\n::: analyse\\n([\\s\\S]*?)\\n:::")   # texte anglais dans le bloc « analyse »
txt_en <- str_trim(txt_en[, 2]) |>
  str_split("\\n\\n") |> pluck(1) |> str_replace_all("\\s*\\n\\s*", " ") |> str_c(collapse = "\n\n")
u_fr <- sprintf(url_ofce, "fr", "20260930_HG_eg")
cap <- str_c("Average tariff applied by the United States to all its imports, in percentage points, ",
             "weighted by MAcMap-HS6 reference trade (Guimbard et al., 2012), broken down by the legal ",
             "basis invoked for each point of duty. Last date covered: 22 August 2026. Source: IFE-CEPII, ",
             "\"US import tariffs 2025-2026\" database; MAcMap-HS6 (ITC-IFE-CEPII); USITC DataWeb.")
write_post(
  "trump-tariff-wall-new-bricks-same-height",
  list(title = "Donald Trump's tariff wall changes bricks, not height", date = as.Date("2026-09-30"),
       description = str_c("Summer 2026 rebuilt the U.S. tariff wall without changing its height: ",
                           "0.4 point gained since the temporary balance-of-payments surcharge expired."),
       categories = c("IFE EcoGraph", "Trade policy", "United States"),
       image = "fig-ecograph.png", url = u_fr),
  str_c(str_glue("![{cap}](fig-ecograph.png){{#fig-ecograph}}"), "\n\n", txt_en),
  c(`fig-ecograph.png` = file.path(src, "relecture_depot_EcoGraph/nofig-ecograph-en.png")),
  str_glue("*English version of the EcoGraph published in French on the [OFCE blog]({u_fr}) (IFE) ",
           "on {date_en(as.Date('2026-09-30'))}, and on the ",
           "[CEPII blog](https://www.cepii.fr/BLOG/fr/post.asp?IDcommunique=1215). ",
           "The online version has an interactive chart.*"))
