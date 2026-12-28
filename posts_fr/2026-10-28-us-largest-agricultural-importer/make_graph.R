# make_graph.R -- graphique du billet « Premier importateur agricole du monde, les États-Unis ménagent leur assiette,
# mais pas toute » (H. Guimbard, IFE-CEPII, octobre 2026), format du blog de l'OFCE.
# Deux panneaux par chapitre du SH (01-24) : droit moyen appliqué au 29/09/2026 par base juridique (gauche), part des
# États-Unis dans les importations mondiales en 2024 (droite).
# Données : agri_tarifs_chapitres_20260929.csv (même dossier ; base IFE-CEPII « US import tariffs 2025-2026 », millésime
# du 20 octobre 2026, et BACI).
# Sourcé par les .qmd (fonctions make_plot(), interactif()) et par master.R (save_graphs(), make_image()).

library(tidyverse)
library(ofce)
library(ggiraph)

chap <- read_csv("agri_tarifs_chapitres_20260929.csv", show_col_types = FALSE)
ag   <- chap |> filter(niveau == "agriculture")
c2   <- \(n) chap |> filter(niveau == "chapitre", hs2 == n)

postes <- tribble(
  ~poste,     ~label_fr,                                        ~label_en,                                        ~couleur,
  "avant",    "Avant 2025 (NPF/préf., S301 Chine, sanctions)",  "Before 2025 (MFN/pref., S301 China, sanctions)", "#4FC3F7",
  "s301fl",   "Section 301 travail forcé",                      "Section 301 forced labor",                       "#8DB600",
  "s301_bra", "Section 301 Brésil",                             "Section 301 Brazil",                             "#00897B",
  "s338",     "Section 338 Canada",                             "Section 338 Canada",                             "#EF6C00")

# espace insécable U+00A0 avant « % » : l'espace fine U+202F fait échouer le SVG de ggiraph
fmt_num <- \(v, lg, d = 1) scales::number(v, accuracy = 10^-d, big.mark = "", decimal.mark = if (lg == "fr") "," else ".")
fmt_pct <- \(v, lg, d = 1) str_c(fmt_num(v, lg, d), if (lg == "fr") " %" else "%")
URL_G12 <- "https://www.sciencedirect.com/science/article/pii/S2110701713600463"   # Guimbard et al. (2012)

LOC <- list(
  fr = list(
    p1 = "Droit moyen appliqué au 29/09/2026 (%)",
    p2 = "Part des États-Unis dans les importations mondiales, 2024\n(%, hors intra-UE)",
    tip_tot = "Droit moyen", tip_part = "Part des États-Unis",
    lecture = str_glue(
      "au 29 septembre 2026, les États-Unis appliquent en moyenne {fmt_pct(c2(2)$ave_20260929, 'fr')} aux importations ",
      "de viandes, dont {fmt_num(c2(2)$s301fl, 'fr')} points au titre de la section 301 « travail forcé » ; ils ",
      "absorbent {fmt_pct(c2(2)$part_usa_monde, 'fr')} des importations mondiales de viandes."),
    note = str_glue(
      "produits agricoles : chapitres 01 à 24 du Système harmonisé, produits de la mer compris. Droit moyen appliqué ",
      "aux importations de toutes origines, décomposé par base juridique ; « Avant 2025 » : droit NPF ou préférentiel, ",
      "section 301 visant la Chine depuis 2018-2019 et sanctions. Agrégation par la méthode des groupes ",
      "de référence ([Guimbard et al., 2012]({URL_G12})). Part des États-Unis : importations américaines en part des ",
      "importations mondiales du chapitre, hors échanges entre pays de l'Union européenne. Traits pointillés : à gauche, ",
      "droit moyen appliqué par les États-Unis à l'ensemble des produits agricoles au 29 septembre 2026 ",
      "({fmt_pct(ag$ave_20260929, 'fr')}) ; à droite, part des États-Unis dans les importations agricoles mondiales ",
      "en 2024 ({fmt_pct(ag$part_usa_monde, 'fr')})."),
    source = str_c(
      "IFE-CEPII, base de données « US import tariffs 2025-2026 » (millésime du 20 octobre 2026) ; MAcMap-HS6 ",
      "(ITC-IFE-CEPII) pour les droits NPF et préférentiels ; BACI (CEPII) pour le commerce 2024 ; calculs de l'auteur.")),
  en = list(
    p1 = "Average applied tariff on 29/09/2026 (%)",
    p2 = "U.S. share of world imports, 2024\n(%, excluding intra-EU)",
    tip_tot = "Average tariff", tip_part = "U.S. share",
    lecture = str_glue(
      "on 29 September 2026, the United States applies an average {fmt_pct(c2(2)$ave_20260929, 'en')} to meat ",
      "imports, of which {fmt_num(c2(2)$s301fl, 'en')} points under Section 301 “forced labor”; it absorbs ",
      "{fmt_pct(c2(2)$part_usa_monde, 'en')} of world meat imports."),
    note = str_glue(
      "agricultural products: chapters 01 to 24 of the Harmonized System, including seafood. Average tariff applied to ",
      "imports from all origins, broken down by legal basis; “Before 2025”: MFN or preferential tariff, Section 301 ",
      "on China since 2018-2019 and sanctions. Aggregation by the reference-group method ([Guimbard et al., 2012]({URL_G12})). ",
      "U.S. share: U.S. imports as a share of world imports of the chapter, excluding trade between EU countries. Dashed ",
      "lines: left, average U.S. tariff on all agricultural products on 29 September 2026 ",
      "({fmt_pct(ag$ave_20260929, 'en')}); right, U.S. share of world agricultural imports in 2024 ",
      "({fmt_pct(ag$part_usa_monde, 'en')})."),
    source = str_c(
      "IFE-CEPII, “US import tariffs 2025-2026” database (vintage of 20 October 2026); MAcMap-HS6 (ITC-IFE-CEPII) ",
      "for MFN and preferential tariffs; BACI (CEPII) for 2024 trade; author's calculations.")))

make_plot <- function(lg = "fr") {
  L    <- LOC[[lg]]
  labp <- set_names(postes[[str_c("label_", lg)]], postes$poste)
  pans <- c(L$p1, L$p2)
  d <- chap |>
    filter(niveau == "chapitre") |>
    mutate(chapitre = str_c(str_pad(hs2, 2, pad = "0"), " ", .data[[str_c("label_", lg)]]),
           chapitre = fct_reorder(chapitre, ave_20260929))
  gauche <- d |>
    select(chapitre, ave_20260929, all_of(postes$poste)) |>
    pivot_longer(all_of(postes$poste), names_to = "poste", values_to = "pp") |>
    filter(pp > 1e-9) |>
    mutate(poste = factor(labp[poste], levels = rev(labp)), panneau = factor(L$p1, pans),
           tooltip = str_c("<b>", chapitre, "</b><br/>", poste, " : <b>", fmt_num(pp, lg, 2), " pp</b><br/>",
                           L$tip_tot, " : ", fmt_pct(ave_20260929, lg)))
  droite <- d |>
    transmute(chapitre, x = part_usa_monde, panneau = factor(L$p2, pans),
              tooltip = str_c("<b>", chapitre, "</b><br/>", L$tip_part, " : ", fmt_pct(part_usa_monde, lg)))
  moy <- tibble(x = c(ag$ave_20260929, ag$part_usa_monde), panneau = factor(pans, pans))

  g <- ggplot() +
    geom_vline(data = moy, aes(xintercept = x), linetype = "dashed", colour = "grey45", linewidth = 0.4) +
    geom_col_interactive(data = gauche, aes(x = pp, y = chapitre, fill = poste, tooltip = tooltip,
                                            data_id = str_c(chapitre, poste)), width = 0.75) +
    geom_col_interactive(data = droite, aes(x = x, y = chapitre, tooltip = tooltip, data_id = str_c(chapitre, "part")),
                         fill = "grey65", width = 0.75) +
    geom_text(data = droite, aes(x = x, y = chapitre, label = fmt_num(x, lg)), hjust = -0.15,
              size = 6.5, size.unit = "pt", colour = "grey20") +
    facet_wrap(vars(panneau), scales = "free_x") +
    scale_fill_manual(values = set_names(postes$couleur, labp), breaks = unname(labp), name = NULL,
                      guide = guide_legend(nrow = 2, byrow = TRUE, keywidth = unit(0.55, "cm"),
                                           keyheight = unit(0.35, "cm"))) +
    scale_x_continuous(labels = \(v) fmt_num(v, lg, 0), expand = expansion(mult = c(0, 0.12))) +
    labs(x = NULL, y = NULL) +
    theme(legend.position = "top", legend.justification = "left", legend.margin = margin(b = 6),
          panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
          panel.spacing.x = unit(14, "pt"),
          strip.text = element_text(lineheight = 1.1, vjust = 0)   # site : titre sur 2 lignes
          ) +
    ofce_caption(lecture = L$lecture, note = L$note, source = L$source, wrap= 0, lang = lg)   # site : lang ajouté 
  g
}

# bloc Lecture/Note/Sources et licence ; version interactive (ggiraph) pour les .qmd
# habille    <- \(g) g + licence_auteur("Houssein Guimbard (IFE-CEPII)")
interactif <- \(g) girafy(g)
