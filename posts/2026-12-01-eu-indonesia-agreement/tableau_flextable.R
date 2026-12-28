# Mise en forme des deux tableaux du billet (droits de douane et commerce par chapitre).
# Utilisé par les fichiers .qmd du billet.

library(tidyverse)
library(flextable)
library(officer)

# tab : données des tableaux (tab_blog.csv)
# imp : pays importateur, "918" pour l'UE, "360" pour l'Indonésie
# lg  : langue, "fr" ou "en"
tableau_blog <- function(tab, imp, lg) {
  ue <- imp == "918"

  # Format des nombres selon la langue
  dec <- if (lg == "fr") "," else "."
  mil <- if (lg == "fr") " " else ","
  f1 <- \(x) formatC(x, format = "f", digits = 1, decimal.mark = dec)
  f0 <- \(x) formatC(round(x), format = "d", big.mark = mil)

  # Libellés des trois premières lignes
  tot <- if (lg == "fr") {
    c(tot = "Ensemble", agr = "Agriculture", ind = "Industrie")
  } else {
    c(tot = "All goods", agr = "Agriculture", ind = "Manufacturing and mining")
  }

  # Lignes du tableau : total, agriculture, industrie, puis chapitres SH avec leur code entre parenthèses
  d <- tab |>
    filter(importateur == imp) |>
    arrange(ordre) |>
    mutate(chap = if_else(ligne %in% names(tot), tot[ligne],
                          str_c(if (lg == "fr") lib_fr else lib_en, " (", ligne, ")")))

  # Titres des colonnes
  ent <- if (lg == "fr") {
    c(chap = "Chapitre SH (code)",
      x = "Importations 2024 (M USD)",
      part_xm = str_c("Part ", if (ue) "de l'Indonésie" else "de l'UE", " dans les exportations mondiales (%)"),
      part_m = str_c("Part ", if (ue) "de l'Indonésie dans les importations extra-UE" else "de l'UE dans les importations indonésiennes", " (%)"),
      npf = "Droit NPF (%)",
      app = "Droit appliqué 2022, avec SPG (%)",
      final = "Droit final de l'accord (%)")
  } else {
    c(chap = "HS chapter (code)",
      x = "2024 imports (USD m)",
      part_xm = str_c(if (ue) "Indonesia's" else "EU", " share of world exports (%)"),
      part_m = str_c(if (ue) "Indonesia's share of extra-EU imports" else "EU share of Indonesian imports", " (%)"),
      npf = "MFN tariff (%)",
      app = "2022 applied tariff, with GSP (%)",
      final = "Final agreement tariff (%)")
  }

  # La colonne du droit SPG n'existe que pour l'UE
  cols <- c("chap", "x", "part_xm", "part_m", "npf", if (ue) "app", "final")

  # Valeurs mises en forme. Espaces insécables dans les libellés : ils restent sur une seule ligne.
  out <- d |>
    transmute(chap = str_replace_all(chap, " ", " "),
              x = f0(x), part_xm = f1(part_xm), part_m = f1(part_m),
              npf = f1(npf), app = f1(app), final = f1(final)) |>
    select(all_of(cols))

  trait <- fp_border(color = "#3d3c37", width = 1)

  flextable(out) |>
    set_header_labels(values = as.list(ent[cols])) |>
    # Tableau sur toute la largeur du texte
    set_table_properties(layout = "autofit", width = 1) |>
    # Tailles de police : chiffres, libellés, titres de colonnes
    fontsize(size = 11, part = "body") |>
    fontsize(j = "chap", size = 10.5, part = "body") |>
    fontsize(size = 9.5, part = "header") |>
    bold(part = "header") |>
    bold(i = 1, part = "body") |>
    align(j = cols[-1], align = "right", part = "all") |>
    align(j = "chap", align = "left", part = "all") |>
    valign(valign = "bottom", part = "header") |>
    # Trait sous la ligne « Industrie »
    hline(i = 3, border = fp_border(color = "#8a8980", width = 0.75)) |>
    padding(padding.top = 1, padding.bottom = 1, part = "all") |>
    border_outer(border = trait, part = "header") |>
    border_outer(border = trait, part = "body") |>
    # Note et sources sous le tableau
    add_footer_lines(values = as_paragraph(as_i(pied[[lg]]$note_lib), pied[[lg]]$sep,
                                           if (ue) pied[[lg]]$note_ue else pied[[lg]]$note_idn)) |>
    add_footer_lines(values = as_paragraph(as_i(pied[[lg]]$src_lib), pied[[lg]]$sep, pied[[lg]]$sources)) |>
    fontsize(size = 9, part = "footer") |>
    align(align = "left", part = "footer") |>
    padding(padding.top = 3, padding.bottom = 1, part = "footer")
}

# Textes de la note et des sources, en français et en anglais
pied <- list(
  fr = list(
    note_lib = "Note", src_lib = "Sources", sep = " : ",
    note_ue = str_c("droits moyens (%) pondérés par les poids du groupe de référence de MAcMap-HS6 ; les produits ",
                    "agricoles sont définis au sens de l'accord de l'OMC sur l'agriculture. Le tableau retient les douze ",
                    "premiers chapitres du système harmonisé (SH) par valeur des importations. Les ",
                    "exportations mondiales sont calculées hors commerce intra-UE. Droit final : droit une fois le ",
                    "calendrier de l'accord entièrement appliqué (15 ans après l'entrée en vigueur) ; les lignes exclues ",
                    "et les contingents gardent le droit NPF."),
    note_idn = "voir le tableau 1. L'Indonésie n'accorde aucune préférence à l'UE : son droit appliqué est le droit NPF.",
    sources = str_c("MAcMap-HS6 2022 (ITC-IFE-CEPII), BACI (v202601, IFE-CEPII), texte de l'accord (Commission ",
                    "européenne) ; calculs de l'auteur.")),
  en = list(
    note_lib = "Note", src_lib = "Sources", sep = ": ",
    note_ue = str_c("average tariffs (%) weighted by MAcMap-HS6 reference-group weights; agricultural products are ",
                    "defined as in the WTO Agreement on Agriculture. The table shows the twelve largest Harmonized System ",
                    "(HS) chapters by import value. World exports are computed excluding intra-EU trade. ",
                    "Final tariff: tariff once the agreement's schedule is fully implemented (15 years after entry into ",
                    "force); excluded lines and tariff-rate quotas keep the MFN duty."),
    note_idn = "see Table 1. Indonesia grants no preference to the EU: its applied tariff is the MFN tariff.",
    sources = str_c("MAcMap-HS6 2022 (ITC-IFE-CEPII), BACI (v202601, IFE-CEPII), text of the agreement (European ",
                    "Commission); author's calculations."))
)
