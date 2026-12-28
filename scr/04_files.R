# 04_files.R : copie locale des fichiers liés depuis le site (hors git, dossier files/)
#  - publications CEPII citées dans research.qmd, policy.qmd, data.qmd (wp, pb, lettre,
#    reports) : PDF anglais (page /en/) et PDF français (page /fr/) quand ils diffèrent ;
#  - fichiers de données liés dans data.qmd (lignes « Download »).
# Sorties : files/publications/<type>/*.pdf, files/data/<base>/*,
#           _sources/publications/pdf_links.csv (correspondance page -> PDF EN / FR).
# Le zip MAcMap-HS6 (2,7 Go, Dropbox) n'est téléchargé que si big = TRUE.

source(file.path(if (basename(getwd()) == "scr") ".." else ".", "scr", "utils.R"))
setwd(root_dir())
options(timeout = 7200)
big <- FALSE

cepii <- "https://www.cepii.fr"

# 1. Publications CEPII citées --------------------------------------------------
pubs <- c("research.qmd", "policy.qmd", "data.qmd") |>
  map(read_lines) |>
  unlist() |>
  str_extract_all("https://www\\.cepii\\.fr/CEPII/en/publications/(wp|pb|lettre|reports)/abstract\\.asp\\?NoDoc=\\d+") |>
  unlist() |>
  unique() |>
  tibble(url_en = _) |>
  mutate(type  = str_match(url_en, "publications/([a-z]+)/")[, 2],
         nodoc = str_extract(url_en, "\\d+$"),
         url_fr = str_replace(url_en, "/CEPII/en/", "/CEPII/fr/"))

# PDF principal d'une page de résumé CEPII : premier lien PDF_PUB, sinon premier PDF
# externe (rapports pour le Parlement européen, hébergés sur europarl.europa.eu).
# PDF_PUB/wp_nts/ ne contient qu'une notice de 2 pages : le texte complet est sous PDF_PUB/wp/.
pdf_of <- function(url, type, nodoc, lang) {
  dest <- file.path("_sources/publications/pages", str_glue("{type}_{nodoc}_{lang}.html"))
  fetch(url, dest)
  if (!file.exists(dest)) return(NA_character_)
  hrefs <- read_html(dest) |>
    html_elements("a") |>
    html_attr("href") |>
    str_trim() |>
    keep(\(h) !is.na(h) && str_detect(h, "(?i)\\.pdf$"))
  # ordre de préférence : PDF du CEPII, étude europarl (RegData/etudes), autre PDF
  href <- c(keep(hrefs, \(h) str_detect(h, "PDF_PUB/")),
            keep(hrefs, \(h) str_detect(h, "RegData/etudes")),
            hrefs) |>
    first()
  if (is.na(href)) return(NA_character_)
  url_absolute(href, cepii) |>
    str_replace("/PDF_PUB/wp_nts/", "/PDF_PUB/wp/") |>
    str_replace("^http://", "https://")
}

pdfs <- pubs |>
  mutate(pdf_en = pmap_chr(list(url_en, type, nodoc), \(u, t, n) pdf_of(u, t, n, "en")),
         pdf_fr = pmap_chr(list(url_fr, type, nodoc), \(u, t, n) pdf_of(u, t, n, "fr")),
         french_version = !is.na(pdf_fr) & pdf_fr != pdf_en)

# Téléchargement : un fichier par PDF distinct
pdfs |>
  select(type, pdf_en, pdf_fr) |>
  pivot_longer(c(pdf_en, pdf_fr), values_to = "pdf") |>
  filter(!is.na(pdf)) |>
  # europarl refuse les téléchargements automatiques (403) : PDF à récupérer à la main
  filter(!str_detect(pdf, "europarl\\.europa\\.eu")) |>
  distinct(type, pdf) |>
  mutate(dest = file.path("files/publications", type, basename(URLdecode(pdf)))) |>
  pwalk(\(type, pdf, dest) fetch(pdf, dest))

pdfs |>
  mutate(local_en = file.path("files/publications", type, basename(URLdecode(pdf_en))),
         local_fr = if_else(french_version,
                            file.path("files/publications", type, basename(URLdecode(pdf_fr))),
                            NA_character_)) |>
  write_csv("_sources/publications/pdf_links.csv", na = "")

# 2. Fichiers de données liés dans data.qmd -----------------------------------
data_files <- tribble(
  ~base,          ~url,
  "usa_tariffs",  "https://www.cepii.fr/DATA_DOWNLOAD/usa_tariffs/usa_tariffs_20260907.zip",
  "protee",       "https://www.cepii.fr/DATA_DOWNLOAD/ProTEE/ProTEE_0_1.csv",
  "fdimap",       "https://www.cepii.fr/anglaisgraph/bdd/fdi/data/CEPII_FDI_stocks_v1_1.xlsx",
  "fdimap",       "https://www.cepii.fr/anglaisgraph/bdd/fdi/data/CEPII_FDI_flows%20_v1_1.xlsx",
  "fdimap",       "https://www.cepii.fr/anglaisgraph/bdd/fdi/data/CEPII_FDI_flows_neg_v1_1.xlsx",
  "fdimap",       "https://www.cepii.fr/anglaisgraph/bdd/fdi/data/CEPII_FDI_stocks_v1_0.xlsx",
  "fdimap",       "https://www.cepii.fr/anglaisgraph/bdd/fdi/data/CEPII_FDI_flows_v1_0.xlsx",
  "ntm_map",      "https://www.cepii.fr/DATA_DOWNLOAD/NTM-MAP/201511/NTM_MAP_Country.csv",
  "ntm_map",      "https://www.cepii.fr/DATA_DOWNLOAD/NTM-MAP/201511/NTM_MAP_CountryHS2.csv",
  "ntm_map",      "https://www.cepii.fr/DATA_DOWNLOAD/NTM-MAP/201511/NTM_MAP_CountryHS_S.csv",
  "ntm_map",      "https://www.cepii.fr/DATA_DOWNLOAD/NTM-MAP/201511/NTM-MAP's%20Update%20(2015%2011).pdf",
  "macmap_hs6",   "https://www.dropbox.com/scl/fi/rfow5essm4b5kt30o0gdx/Tariffs_2001_2019.zip?rlkey=yd3d66fegws2yv58ng0kmlryl&dl=1"
) |>
  mutate(dest = file.path("files/data", base,
                          url |> str_remove("\\?.*$") |> basename() |> URLdecode() |>
                            str_replace_all(" ", "_")))

data_files |>
  filter(big | base != "macmap_hs6") |>
  pwalk(\(base, url, dest) fetch(url, dest))

# Bilan
tibble(path = list.files("files", recursive = TRUE, full.names = TRUE)) |>
  mutate(mo = round(file.size(path) / 2^20, 1)) |>
  print(n = Inf)
pdfs |> count(type, french_version) |> print()
