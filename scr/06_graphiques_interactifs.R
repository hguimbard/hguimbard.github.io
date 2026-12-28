# 06_graphiques_interactifs.R -- remplace les images des graphiques et tableaux des billets par leur version interactive
# (make_graph.R du billet, format du blog de l'OFCE) et garde l'original dans orig/, lié sous le graphique.
# Rejouable : un billet déjà traité (bloc « source("make_graph.R") » présent) est laissé tel quel.

source("scr/utils.R")

plan <- tribble(
  ~billet,                                                        ~img,          ~label,         ~asp, ~cap,
  "2012-03-12-tariffs-non-reciprocity",                           "fig-1.png",   "fig-protection", 0.65,
    "Bilateral applied protection between the EU27 and developing Asia, other developing countries and the rest of the world, 2007 (%)",
  "2025-03-19-tariff-protection-by-industry-transatlantic",       "fig-1.png",   "fig-industry", 0.6,
    "Average tariffs by industry group applied to imports from all partners in 2022 (%)",
  "2025-04-08-liberation-day-every-nation-own-tariff",            "fig-1.png",   "fig-tariffs",  0.6,
    "Average U.S. tariffs before Donald Trump's inauguration and since, including Liberation Day, by partner (%)",
  "2025-07-01-transatlantic-negotiation-positive-negative-lists", "fig-1.png",   "fig-positive", 1.1,
    "The EU's \"positive\" list with respect to the United States: number of non-dependent EU products for which the EU accounts for 20% or more of U.S. exports, by section of the Harmonized System",
  "2025-07-17-rise-us-protectionism-trade-chaos",                 "fig-1.png",   "fig-average",  0.55,
    "The average U.S. tariff in 2025 (%)",
  "2025-08-05-will-trump-apply-tariffs-july-9",                   "fig-1.png",   "fig-methods",  0.6,
    "Evolution of average U.S. tariffs, by averaging method (%)",
  "2026-02-05-india-eu-fta-new-market-opportunities",             "fig-1.png",   "fig-india",    0.6,
    "EU27 - India: average level of applied bilateral tariffs in 2022 (%)",
  "2026-07-23-trump-tariff-wall-brick-by-brick",                  "fig-1-en.png", "fig-wall",    0.6,
    "Average U.S. tariff broken down by legal basis"
)

inserer <- function(billet, img, label, asp, cap) {
  f <- file.path("posts", billet, "index.qmd")
  x <- read_lines(f)
  if (any(str_detect(x, fixed('source("make_graph.R")')))) return(invisible(str_glue("{billet} : déjà fait")))
  i <- which(str_starts(x, fixed("![")) & str_detect(x, fixed(str_c("](", img, ")"))))
  stopifnot(length(i) == 1)
  dir.create(file.path("posts", billet, "orig"), showWarnings = FALSE)
  orig <- str_glue("orig/{tools::file_path_sans_ext(img)}-cepii.{tools::file_ext(img)}")
  file.copy(file.path("posts", billet, img), file.path("posts", billet, orig), overwrite = TRUE) |> stopifnot()
  bloc <- c("```{r}", "#| label: setup", "#| include: false", 'source("make_graph.R")', "```", "",
            "```{r}", str_glue("#| label: {label}"), str_glue('#| fig-cap: "{str_replace_all(cap, fixed("\\""), "\\\\\\"")}"'),
            str_glue("#| fig-asp: {asp}"), "afficher(plot_fig1())", "```", "",
            "::: {.content-visible when-format=\"html\"}", str_glue("*[Original chart published on the CEPII blog]({orig}).*"), ":::")
  write_lines(c(x[seq_len(i - 1)], bloc, x[-seq_len(i)]), f)
  invisible(str_glue("{billet} : inséré"))
}

pwalk(plan, \(...) message(inserer(...)))

# Tableaux publiés en image : remplacés par des tableaux reactable (tabN() du make_graph.R du billet).
# La légende reprend le texte alternatif de l'image, sans « Table N. » ni « (table in French) ».
tableaux <- tribble(
  ~billet,                                                  ~img,        ~fun,
  "2013-02-21-tariff-protection-eu-3-us-2",                 "fig-1.png", "tab1",
  "2013-02-21-tariff-protection-eu-3-us-2",                 "fig-2.png", "tab2",
  "2013-10-25-agricultural-exports-quality-advantage-france", "fig-1.png", "tab1",
  "2013-10-25-agricultural-exports-quality-advantage-france", "fig-2.png", "tab2",
  "2016-09-20-eu-australia-new-zealand-asymmetric-stakes",  "fig-1.png", "tab1",
  "2016-09-20-eu-australia-new-zealand-asymmetric-stakes",  "fig-2.png", "tab2",
  "2016-09-20-eu-australia-new-zealand-fallback-ttip",      "fig-1.png", "tab1",
  "2016-09-20-eu-australia-new-zealand-fallback-ttip",      "fig-2.png", "tab2",
  "2016-09-20-eu-australia-new-zealand-fallback-ttip",      "fig-3.png", "tab3",
  "2018-01-09-agriculture-exposed-post-brexit-negotiations", "fig-1.png", "tab1",
  "2020-11-20-rcep-asian-integration-challenges-us",        "fig-1.jpg", "tab1"
)

inserer_tableau <- function(billet, img, fun) {
  f <- file.path("posts", billet, "index.qmd")
  x <- read_lines(f)
  i <- which(str_starts(x, fixed("![")) & str_detect(x, fixed(str_c("](", img, ")"))))
  if (length(i) == 0) return(invisible(str_glue("{billet} {img} : déjà fait")))
  stopifnot(length(i) == 1)
  cap <- x[i] |> str_remove("^!\\[") |> str_remove(fixed(str_c("](", img, ")"))) |>
    str_remove("^Table \\d+\\. ") |> str_remove(" \\(table in French\\)") |> str_replace_all(fixed("\""), "\\\"")
  dir.create(file.path("posts", billet, "orig"), showWarnings = FALSE)
  orig <- str_glue("orig/{tools::file_path_sans_ext(img)}-cepii.{tools::file_ext(img)}")
  file.copy(file.path("posts", billet, img), file.path("posts", billet, orig), overwrite = TRUE) |> stopifnot()
  setup <- if (any(str_detect(x, fixed('source("make_graph.R")')))) character() else
    c("```{r}", "#| label: setup", "#| include: false", 'source("make_graph.R")', "```", "")
  bloc <- c(setup, "```{r}", str_glue("#| label: tbl-{str_remove(fun, 'tab')}"), str_glue('#| tbl-cap: "{cap}"'),
            str_glue("{fun}()"), "```", "", "::: {.content-visible when-format=\"html\"}",
            str_glue("*[Original table published on the CEPII blog]({orig}).*"), ":::")
  write_lines(c(x[seq_len(i - 1)], bloc, x[-seq_len(i)]), f)
  invisible(str_glue("{billet} {img} : inséré"))
}

pwalk(tableaux, \(...) message(inserer_tableau(...)))

# Billets IFE : l'image fixe du site est remplacée par le graphique interactif publié (code et données des
# billets publiés, copiés dans le dossier du billet). Le png reste dans le dossier : c'est la vignette de la liste.
ife <- tribble(
  ~billet,                                                  ~img,                ~label,         ~asp, ~appel,                       ~cap,
  "2026-09-30-trump-tariff-wall-new-bricks-same-height",    "fig-ecograph.png",  "fig-ecograph", 0.85, "afficher(plot_fig1())",
    "Average tariff applied by the United States, by legal basis",
  "2026-10-28-us-largest-agricultural-importer",            "fig-agri.png",      "fig-agri",     0.85, "afficher(make_plot(\"en\"))", NA,
  "2026-11-09-us-tariffs-end-of-industrial-free-trade",     "fig-dvt.png",       "fig-dvt",      0.85, "afficher(make_plot(\"en\"))", NA,
  "2026-12-15-critical-raw-materials-eu-trade-agreements",  "fig-regimes.png",   "fig-regimes",  0.9,  "afficher(plot_fig1())",       NA
)

inserer_ife <- function(billet, img, label, asp, appel, cap) {
  f <- file.path("posts", billet, "index.qmd")
  x <- read_lines(f)
  if (any(str_detect(x, fixed('source("make_graph.R")')))) return(invisible(str_glue("{billet} : déjà fait")))
  i <- which(str_starts(x, fixed("![")) & str_detect(x, fixed(str_c("](", img, ")"))))
  stopifnot(length(i) == 1)
  if (is.na(cap)) cap <- x[i] |> str_remove("^!\\[") |> str_remove(fixed(str_c("](", img, ")"))) |> str_remove("\\{#.*\\}$")
  cap <- str_replace_all(cap, fixed("\""), "\\\"")
  bloc <- c("```{r}", "#| label: setup", "#| include: false", 'source("../../R/graph_utils.R")', 'source("make_graph.R")',
            "```", "", "```{r}", str_glue("#| label: {label}"), str_glue('#| fig-cap: "{cap}"'), str_glue("#| fig-asp: {asp}"),
            appel, "```")
  write_lines(c(x[seq_len(i - 1)], bloc, x[-seq_len(i)]), f)
  invisible(str_glue("{billet} : inséré"))
}

pwalk(ife, \(...) message(inserer_ife(...)))
