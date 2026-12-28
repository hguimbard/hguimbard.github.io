# make_graph.R -- graphique du billet « Droits de douane américains : fin du libre-échange industriel pour les pays riches,
# pas d'aubaine pour le Sud » (H. Guimbard, IFE-CEPII, octobre 2026), format du blog de l'OFCE.
# Deux panneaux (agriculture, hors agriculture) : droit moyen appliqué par les États-Unis au 29/09/2026, par niveau de
# développement de l'exportateur et base juridique ; sous chaque groupe, part de ses exportations destinée aux États-Unis
# en 2024.
# Données : dvt_tarifs_niveaux_20260929.csv (même dossier ; base IFE-CEPII « US import tariffs 2025-2026 », millésime
# du 20 octobre 2026, BACI ; copie de dvt_202610ife/data_raw).
# Sourcé par les .qmd (fonctions make_plot(), interactif()) et par master.R (save_graphs(), make_image()).
# Repris de dvt_202610ife/scr/02_make_graph.R, mis au format de agri_202610ife_final (ofce_caption, pas de licence), puis
# (28/10/2026) à la mise en forme des éditeurs du blog (20261028_HG/make_graph.R : theme_ofce(marquee = "munch"), wrap = 0).
# Version précédente : make_graph_20261028_14h26.R.

library(tidyverse)
library(ofce)
library(ggiraph)

niv <- read_csv("dvt_tarifs_niveaux_20260929.csv", show_col_types = FALSE)
g   <- \(p, n) niv |> filter(prod == p, pvd == n)

postes <- tribble(
  ~poste,     ~label_fr,                                        ~label_en,                                        ~couleur,
  "avant",    "Avant 2025 (NPF/préf., S301 Chine, sanctions)",  "Before 2025 (MFN/pref., S301 China, sanctions)", "#4FC3F7",
  "s232",     "Section 232",                                    "Section 232",                                    "#1B5E20",
  "s301fl",   "Section 301 travail forcé",                      "Section 301 forced labor",                       "#8DB600",
  "s301_bra", "Section 301 Brésil",                             "Section 301 Brazil",                             "#00897B",
  "s338",     "Section 338 Canada",                             "Section 338 Canada",                             "#EF6C00")

# espace insécable U+00A0 avant « % » : l'espace fine U+202F fait échouer le SVG de ggiraph
fmt_num <- \(v, lg, d = 1) scales::number(v, accuracy = 10^-d, big.mark = "", decimal.mark = if (lg == "fr") "," else ".")
fmt_pct <- \(v, lg, d = 1) str_c(fmt_num(v, lg, d), if (lg == "fr") " %" else "%")
URL_G12 <- "https://www.sciencedirect.com/science/article/pii/S2110701713600463"   # Guimbard et al. (2012)

LOC <- list(
  fr = list(
    niv = "niveau_fr", prod = "produit_fr", exp = "des exportations vers les É.-U.", tip_tot = "Droit moyen",
    lecture = str_glue(
      "au 29 septembre 2026, les États-Unis appliquent en moyenne {fmt_pct(g('nonagri', 1)$ave_20260929, 'fr')} aux ",
      "produits non agricoles des pays en développement (hors PMA), dont {fmt_num(g('nonagri', 1)$s232, 'fr')} points ",
      "au titre de la section 232 ; ces pays destinent {fmt_pct(g('nonagri', 1)$part_vers_usa, 'fr')} de leurs ",
      "exportations non agricoles aux États-Unis."),
    note = str_glue(
      "agriculture : chapitres 01 à 24 du Système harmonisé. Pays les moins avancés (PMA) : les 44 pays de la liste des ",
      "Nations unies (octobre 2026). Droits : droits NPF et préférentiels de MAcMap-HS6 (CCI-CEPII), droits additionnels ",
      "issus des décrets et proclamations américains, agrégation par la méthode des groupes de référence ",
      "([Guimbard et al., 2012]({URL_G12})) ; « Avant 2025 » : droit NPF ou préférentiel, section 301 Chine de 2018-2019 ",
      "et sanctions. Sous chaque groupe : part de ses exportations du bloc de produits destinées aux États-Unis en 2024, ",
      "hors échanges entre pays de l'Union européenne (BACI)."),
    source = str_c(
      "IFE-CEPII, base de données « US import tariffs 2025-2026 » (millésime du 20 octobre 2026) ; MAcMap-HS6 ",
      "(ITC-IFE-CEPII) pour les droits NPF et préférentiels ; BACI (CEPII) pour le commerce 2024 ; Nations unies ",
      "(UN-OHRLLS) pour la liste des PMA ; calculs de l'auteur.")),
  en = list(
    niv = "niveau_en", prod = "produit_en", exp = "of exports to the U.S.", tip_tot = "Average tariff",
    lecture = str_glue(
      "on 29 September 2026, the United States applies an average {fmt_pct(g('nonagri', 1)$ave_20260929, 'en')} to ",
      "the non-agricultural products of developing countries (excluding LDCs), of which ",
      "{fmt_num(g('nonagri', 1)$s232, 'en')} points under Section 232; these countries send ",
      "{fmt_pct(g('nonagri', 1)$part_vers_usa, 'en')} of their non-agricultural exports to the United States."),
    note = str_glue(
      "agriculture: chapters 01 to 24 of the Harmonized System. Least developed countries (LDCs): the 44 countries on ",
      "the United Nations list (October 2026). Tariffs: MFN and preferential tariffs from MAcMap-HS6 (ITC-CEPII), ",
      "additional duties from U.S. executive orders and proclamations, aggregation by the reference-group method ",
      "([Guimbard et al., 2012]({URL_G12})); “Before 2025”: MFN or preferential tariff, Section 301 on China from ",
      "2018-2019 and sanctions. Under each group: share of its exports of the product block going to the United States ",
      "in 2024, excluding trade between EU countries (BACI)."),
    source = str_c(
      "IFE-CEPII, “US import tariffs 2025-2026” database (vintage of 20 October 2026); MAcMap-HS6 (ITC-IFE-CEPII) ",
      "for MFN and preferential tariffs; BACI (CEPII) for 2024 trade; United Nations (UN-OHRLLS) for the list of LDCs; ",
      "author's calculations.")))

make_plot <- function(lg = "fr") {
  L    <- LOC[[lg]]
  labp <- set_names(postes[[str_c("label_", lg)]], postes$poste)
  d <- niv |>
    filter(prod != "tout") |>
    mutate(groupe  = str_c(.data[[L$niv]], "\n", fmt_pct(part_vers_usa, lg), " ", L$exp),
           groupe  = fct_reorder(groupe, match(pvd, c(9, 2, 1, 0))),
           panneau = .data[[L$prod]])
  long <- d |>
    select(panneau, groupe, ave_20260929, all_of(postes$poste)) |>
    pivot_longer(all_of(postes$poste), names_to = "poste", values_to = "pp") |>
    filter(pp > 1e-9) |>
    mutate(poste = factor(labp[poste], levels = rev(labp)),
           tooltip = str_c("<b>", str_replace(groupe, "\n", " – "), "</b><br/>", poste, " : <b>", fmt_num(pp, lg, 2),
                           " pp</b><br/>", L$tip_tot, " : ", fmt_pct(ave_20260929, lg)))

  # construction comme 20261028_HG/make_graph.R : ggplot() vide, données passées couche par couche
  g <- ggplot() +
    geom_col_interactive(data = long, aes(x = pp, y = groupe, fill = poste, tooltip = tooltip,
                                          data_id = str_c(panneau, groupe, poste)), width = 0.7) +
    geom_text(data = d, aes(x = ave_20260929, y = groupe, label = fmt_pct(ave_20260929, lg)),
              hjust = -0.15, size = 7, size.unit = "pt", colour = "grey20") +
    facet_wrap(vars(panneau), ncol = 1, scales = "free_y") +
    scale_fill_manual(values = set_names(postes$couleur, labp), breaks = unname(labp), name = NULL,
                      guide = guide_legend(nrow = 2, byrow = TRUE, keywidth = unit(0.55, "cm"),
                                           keyheight = unit(0.35, "cm"))) +
    # unité sur l'axe (« 10 % ») plutôt qu'un titre d'axe, qui chevauchait la note dans la version interactive
    scale_x_continuous(labels = \(v) fmt_pct(v, lg, 0), expand = expansion(mult = c(0, 0.12))) +
    labs(x = NULL, y = NULL) +
    # mise en forme des éditeurs du blog (20261028_HG/make_graph.R) : rendu munch, wrap = 0
    theme(legend.position = "top", legend.justification = "left", legend.location = "plot",
          legend.margin = margin(b = 6), plot.caption.position = "plot",
          panel.grid.major.y = element_blank(), 
          panel.grid.minor = element_blank()) +
    ofce_caption(lecture = L$lecture, note = L$note, source = L$source, wrap = 0,
                 lang = lg, ofce = FALSE)   # « Reading », « Note », « Sources » en anglais
  g
}

# version interactive (ggiraph) pour les .qmd ; pas de licence (comme agri_202610ife_final)
interactif <- \(g) girafy(g)

# fichiers plats (ratio 0,85) : dvt_decomp_{fr,en}.{jpg,png,pdf} dans le dossier courant
save_graphs <- function() {
  options(ofce.marquee = TRUE, ofce.caption.ofce = FALSE)
  expand_grid(lg = c("fr", "en"), ext = c("jpg", "png", "pdf")) |>
    pwalk(\(lg, ext) {
      f <- str_glue("dvt_decomp_{lg}.{ext}")
      g <- make_plot(lg)
      if (ext == "pdf") ggsave(f, g, width = 10, height = 8.5, device = cairo_pdf, bg = "white")
      else              ggsave(f, g, width = 10, height = 8.5, dpi = 200, bg = "white")
    })
}

# vignette du menu du blog (image.jpg, 640 x 400 pixels) : sans légende ni bloc de texte
make_image <- function() {
  g <- make_plot("fr") + theme(
    legend.position = "none", 
    plot.caption = element_blank())
  ggsave("image.jpg", g, width = 6.4, height = 4, dpi = 100, bg = "white")
}
