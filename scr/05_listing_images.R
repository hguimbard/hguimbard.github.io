# 05_listing_images.R : image de chaque billet dans la liste du blog (champ image:)
# Règle de l'auteur (26/12/2026) : le graphique du billet ; à défaut, un extrait
# (haut) du tableau ; ni graphique ni tableau : pas d'image.
#  - "fig"   : figure du billet (graphique) utilisée telle quelle ;
#  - "crop"  : tableau publié en image -> haut de l'image recadré (listing.png) ;
#  - "shot"  : tableau en markdown/HTML -> capture du premier tableau rendu (listing.png) ;
#  - "none"  : ligne image: retirée.
# À relancer après 01_cepii_blog.R (qui remet les vignettes CEPII) et après un
# `quarto render` (le mode "shot" lit les pages de _site/).

source(file.path(if (basename(getwd()) == "scr") ".." else ".", "scr", "utils.R"))
setwd(root_dir())
library(magick)

edge <- "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe"
ratio <- 2 / 3   # hauteur / largeur de l'extrait

plan <- tribble(
  ~post,                                                         ~mode,  ~src,
  "2012-03-12-tariffs-non-reciprocity",                          "fig",  "fig-1.png",
  "2013-02-21-tariff-protection-eu-3-us-2",                      "crop", "fig-1.png",
  "2013-09-16-tariffs-penalise-low-price-agricultural-exports",  "shot", NA,
  "2013-10-25-agricultural-exports-quality-advantage-france",    "crop", "fig-1.png",
  "2015-10-14-tpp-liberalising-sensitive-sectors",               "shot", NA,
  "2015-10-26-tpp-targeted-consequences-european-exports",       "shot", NA,
  "2016-09-20-eu-australia-new-zealand-asymmetric-stakes",       "crop", "fig-1.png",
  "2016-09-20-eu-australia-new-zealand-fallback-ttip",           "crop", "fig-1.png",
  "2018-01-09-agriculture-exposed-post-brexit-negotiations",     "crop", "fig-1.png",
  "2018-01-15-brexit-trade-record-agriculture",                  "fig",  "fig-1.png",
  "2020-11-20-rcep-asian-integration-challenges-us",             "crop", "fig-1.jpg",
  "2025-02-10-tariffs-are-coming-trump-ii",                      "none", NA,
  "2025-03-19-tariff-protection-by-industry-transatlantic",      "fig",  "fig-1.png",
  "2025-04-08-liberation-day-every-nation-own-tariff",           "fig",  "fig-1.png",
  "2025-07-01-transatlantic-negotiation-positive-negative-lists","fig",  "fig-1.png",
  "2025-07-17-rise-us-protectionism-trade-chaos",                "fig",  "fig-1.png",
  "2025-08-05-will-trump-apply-tariffs-july-9",                  "fig",  "fig-1.png",
  "2025-09-01-european-agri-food-sectoral-contrasts",            "fig",  "fig-1.png",
  "2026-02-05-india-eu-fta-new-market-opportunities",            "fig",  "fig-1.png",
  "2026-07-23-trump-tariff-wall-brick-by-brick",                 "fig",  "fig-1-en.png",
  "2026-09-30-trump-tariff-wall-new-bricks-same-height",         "fig",  "fig-ecograph.png",
  "2026-10-28-us-largest-agricultural-importer",                 "fig",  "fig-agri.png",
  "2026-11-09-us-tariffs-end-of-industrial-free-trade",          "fig",  "fig-dvt.png",
  "2026-12-01-eu-indonesia-agreement",                           "shot", NA,
  "2026-12-15-critical-raw-materials-eu-trade-agreements",       "fig",  "fig-regimes.png"
)

# Haut de l'image, au format largeur x (largeur * ratio)
crop_top <- function(img) {
  i <- image_info(img)
  h <- min(i$height, round(i$width * ratio))
  image_crop(img, str_glue("{i$width}x{h}+0+0"))
}

# Capture du premier tableau de la page rendue (styles bootstrap du site)
shot_table <- function(post) {
  page <- file.path("_site/posts", post, "index.html")
  tbl <- read_html(page) |> html_element("table")
  css <- list.files("_site/site_libs/bootstrap", pattern = "^bootstrap-.*\\.min\\.css$")[1]
  tmp <- file.path("_site/posts", post, "_listing_shot.html")
  str_glue('<!DOCTYPE html><html><head><meta charset="utf-8">',
           '<link rel="stylesheet" href="../../site_libs/bootstrap/{css}">',
           '<style>body{{background:#fff;padding:10px;width:880px}} table{{font-size:15px}}</style>',
           '</head><body>{as.character(tbl)}</body></html>') |>
    write_lines(tmp)
  png <- file.path(tempdir(), str_glue("{post}.png"))
  system2(edge, c("--headless", "--disable-gpu", "--hide-scrollbars",
                  "--window-size=900,900", str_glue('--screenshot="{normalizePath(png, winslash = "/", mustWork = FALSE)}"'),
                  str_glue('"file:///{normalizePath(tmp, winslash = "/")}"')),
          stdout = FALSE, stderr = FALSE)
  file.remove(tmp)
  image_read(png) |> image_trim(fuzz = 2) |> image_border("white", "12x12")
}

set_image <- function(post, value) {
  qmd <- file.path("posts", post, "index.qmd")
  x <- read_lines(qmd)
  x <- x[!str_detect(x, "^image:")]
  if (!is.na(value)) {
    pos <- which(str_detect(x, "^categories:"))[1]
    x <- append(x, str_glue("image: {value}"), after = pos)
  }
  write_lines(x, qmd)
}

plan |>
  pwalk(\(post, mode, src) {
    dir <- file.path("posts", post)
    value <- switch(mode,
      fig  = src,
      crop = { image_read(file.path(dir, src)) |> crop_top() |>
                 image_write(file.path(dir, "listing.png"), format = "png"); "listing.png" },
      shot = { shot_table(post) |> crop_top() |>
                 image_write(file.path(dir, "listing.png"), format = "png"); "listing.png" },
      none = NA_character_)
    set_image(post, value)
    message(post, " -> ", value)
  })
