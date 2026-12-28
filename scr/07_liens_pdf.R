# 07_liens_pdf.R : liens directs vers les PDF des publications (research.qmd, policy.qmd, data.qmd)
#  - cible = "cepii" : PDF hébergés par le CEPII (le site ne stocke aucun PDF) ;
#    cible = "local" : PDF servis par le site (dossier pdf/, versionné et mis en ligne avec le site ; choix du 28/12/2026) ;
#    cible = "ife"   : PDF de l'IFE quand ses liens existeront (colonne ife de docs), sinon repli sur le CEPII.
#    On passe d'une cible à l'autre en relançant le script : toutes les formes d'un lien sont reconnues.
#  - pdf/ est toujours rempli (sauvegarde) : copie de files/publications/<type>/*.pdf (04_files.R) et PDF
#    hors CEPII retrouvés (rapport Brexit 2017 pour le Parlement européen, extrait des Carnets graphiques
#    2018 p. 44-47, chapitre IV de L'économie mondiale 2024) ; BIS Economics Paper (2011) gardé dans files/
#    seulement, lien vers la page gov.uk ; /pdf/ est ajouté à .gitignore sauf en cible "local".
# Le site du CEPII doit fermer en 2027 : passer alors à cible = "ife" (ou "local").

source(file.path(if (basename(getwd()) == "scr") ".." else ".", "scr", "utils.R"))
setwd(root_dir())

cible <- "local"

pages <- c("research.qmd", "policy.qmd", "data.qmd")

# 1. PDF CEPII déjà téléchargés ----------------------------------------------------
cepii <- list.files("files/publications", pattern = "\\.pdf$", recursive = TRUE, full.names = TRUE) |>
  keep(\(f) !str_detect(f, "/autres/"))
dest_cepii <- str_replace(cepii, "^files/publications", "pdf")
walk(unique(dirname(dest_cepii)), dir.create, recursive = TRUE, showWarnings = FALSE)
stopifnot(all(file.copy(cepii, dest_cepii, overwrite = TRUE)))

# 2. PDF hors CEPII ------------------------------------------------------------------
fetch("https://assets.publishing.service.gov.uk/government/uploads/system/uploads/attachment_data/file/83815/economic_consequences_for_the_UK_and_the_EU_of_completing_the_Single_Market.pdf",
      "files/publications/autres/bis_economics_paper_11.pdf")
fetch("https://www.cepii.fr/PDF_PUB/autres/40ans_carnetsGraphiques/40ans_carnetsGraphiques.pdf",
      "files/publications/autres/40ans_carnetsGraphiques.pdf")
fetch("https://www.cepii.fr/PDF_PUB/em/2024/em2024-04.pdf", "files/publications/autres/em2024-04.pdf")
# europarl refuse les téléchargements automatiques : copie trouvée dans la bibliothèque locale
file.copy("C:/Projects/biblio/others/a_identifier/trade_policies/IPOL_STU(2017)602008_EN.pdf",
          "files/publications/autres/ipol_stu_2017_602008_en.pdf")

dir.create("pdf/chapters", showWarnings = FALSE)
stopifnot(
  file.copy("files/publications/autres/ipol_stu_2017_602008_en.pdf", "pdf/reports/", overwrite = TRUE),
  file.copy("files/publications/autres/em2024-04.pdf", "pdf/chapters/", overwrite = TRUE))
# Carnets : pages 25-26 du PDF (planches doubles) = p. 44-47 imprimées, les deux textes de l'auteur
qpdf::pdf_subset("files/publications/autres/40ans_carnetsGraphiques.pdf", pages = 25:26,
                 output = "pdf/chapters/carnets_graphiques_2018_guimbard.pdf")

# 3. Correspondance : chaque document sous toutes ses formes (page de résumé, PDF local, PDF CEPII, PDF IFE)
liens <- read_csv("_sources/publications/pdf_links.csv", col_types = cols(.default = "c"))

docs <- bind_rows(
  # PDF anglais (ou seul PDF) ; rapports pour le Parlement européen : PDF europarl, liés par le CEPII
  liens |>
    transmute(abstract = url_en,
              local = case_when(nodoc == "14621" ~ NA_character_,   # à télécharger à la main
                                nodoc == "10613" ~ "pdf/reports/ipol_stu_2017_602008_en.pdf",
                                .default = str_replace(local_en, "^files/publications", "pdf")),
              cepii = pdf_en),
  # PDF français du CEPII
  liens |>
    filter(french_version == "TRUE") |>
    transmute(abstract = NA_character_, local = str_replace(local_fr, "^files/publications", "pdf"), cepii = pdf_fr),
  # Chapitres d'ouvrages diffusés par le CEPII (le site du CEPII n'a que l'ouvrage entier des Carnets)
  tribble(
    ~abstract, ~local, ~cepii,
    NA, "pdf/chapters/carnets_graphiques_2018_guimbard.pdf",
    "https://www.cepii.fr/PDF_PUB/autres/40ans_carnetsGraphiques/40ans_carnetsGraphiques.pdf",
    NA, "pdf/chapters/em2024-04.pdf", "https://www.cepii.fr/PDF_PUB/em/2024/em2024-04.pdf")
) |>
  mutate(ife = NA_character_)   # PDF hébergés par l'IFE : à remplir quand les liens existeront

stopifnot(docs |> filter(!is.na(local)) |> pull(local) |> file.exists() |> all())

# Lien visé selon la cible ; repli sur le CEPII (puis le local) quand la forme visée n'existe pas
docs <- docs |>
  mutate(vise = case_when(cible == "local" ~ coalesce(local, cepii),
                          cible == "ife"   ~ coalesce(ife, cepii, local),
                          .default         = coalesce(cepii, local)))

regles <- docs |>
  pivot_longer(c(abstract, local, cepii, ife), values_to = "de") |>
  filter(!is.na(de), de != vise) |>
  distinct(de, vers = vise)
stopifnot(!anyDuplicated(regles$de))
# parenthèses du lien Markdown : évite qu'un NoDoc soit le début d'un autre
regles <- regles |> mutate(de = str_c("(", de, ")"), vers = str_c("(", vers, ")"))

# Modifications ponctuelles déjà faites (gardées pour rejouer depuis les pages d'origine) ; la cible est
# appliquée ensuite
ponctuel <- tribble(
  ~page, ~de, ~vers,
  "research.qmd",
  "Most papers have a freely available working-paper version on the [CEPII website](https://www.cepii.fr/CEPII/en/page_perso/wp.asp?nom_complet=Houssein+Guimbard).",
  "Most papers have a freely available working-paper version, linked below each reference.",
  "research.qmd",
  "**The Economic Consequences for the UK and the EU of Completing the Single Market**\\",
  "[**The Economic Consequences for the UK and the EU of Completing the Single Market**](https://www.gov.uk/government/publications/completing-the-single-market-economic-consequences-for-the-uk-and-the-eu)\\",
  "research.qmd",
  "**Droits de douane. Une baisse considérable** and **OMC. À la recherche d'un nouveau souffle**\\",
  "[**Droits de douane. Une baisse considérable**](pdf/chapters/carnets_graphiques_2018_guimbard.pdf) and [**OMC. À la recherche d'un nouveau souffle**](pdf/chapters/carnets_graphiques_2018_guimbard.pdf)\\",
  "research.qmd",
  "**Environnement et sécurité nationale : un tournant pour les politiques commerciales**\\",
  "[**Environnement et sécurité nationale : un tournant pour les politiques commerciales**](pdf/chapters/em2024-04.pdf)\\",
  "research.qmd",
  "in CEPII (ed.) *L'économie mondiale.* Paris: La Découverte (in French).",
  "in CEPII (ed.) *L'économie mondiale 2024* (pp. 59--72). Paris: La Découverte (in French)."
)

# 4. Application ---------------------------------------------------------------------
remplacer <- function(page) {
  txt <- read_file(page)
  avant <- txt
  pt <- ponctuel |> filter(page == !!page)
  txt <- reduce2(pt$de, pt$vers, \(t, d, v) {
    n <- str_count(t, fixed(d))
    stopifnot(n <= 1)
    if (n == 1) str_replace(t, fixed(d), v) else t
  }, .init = txt)
  txt <- reduce2(regles$de, regles$vers, \(t, d, v) str_replace_all(t, fixed(d), v), .init = txt)
  if (txt != avant) write_file(txt, page)
  tibble(page, pages_resume_cepii = str_count(txt, "cepii\\.fr/CEPII/../publications/[a-z]+/abstract"),
         pdf_cepii = str_count(txt, "\\]\\(https://www\\.cepii\\.fr/PDF_PUB"),
         pdf_local = str_count(txt, "\\]\\(pdf/"))
}

map(pages, remplacer) |> list_rbind() |> print()

# 5. Dépôt git : pdf/ versionné seulement si le site sert les PDF
gi <- read_lines(".gitignore")
gi <- if (cible == "local") discard(gi, \(l) l == "/pdf/") else union(gi, "/pdf/")
write_lines(gi, ".gitignore")
