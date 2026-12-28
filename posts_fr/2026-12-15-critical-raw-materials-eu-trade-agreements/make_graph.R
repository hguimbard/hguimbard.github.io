# Graphique du billet « Critical raw materials: what are the EU's trade agreements for? », format du blog de l'OFCE.
# Code et données repris du billet publié (C:/Projects/blogs/saved, matières critiques ; data/regimes.R inchangé).

source("../../R/graph_utils.R")

regimes_crm <- local({ owd <- setwd("data"); on.exit(setwd(owd)); source("regimes.R", local = TRUE)$value })

nb_en  <- \(x, d = 1) scales::number(x, accuracy = 10^-d, big.mark = ",", decimal.mark = ".")
pct_en <- \(x, d = 1) str_c(nb_en(x, d), "%")

plot_fig1 <- function() {
  
  ordre_regime <- c("ALE en vigueur", "ALE à venir", "SPG", "NPF seul")
  ordre_classe <- c("NPF nul", "NPF > 0, préférence", "NPF > 0, droit payé")
  # y axis uses marquee (theme_ofce): "  \n" forces a line break (a bare "\n" is ignored),
  # and vjust = 0.5 (in theme() below) centres multi-line labels
  lib_regime <- c("ALE en vigueur" = "FTA in force",
                  "ALE à venir"    = "Upcoming FTA  \n(Mercosur, India,  \nIndonesia, Australia)",
                  "SPG"            = "GSP (incl. EBA)",
                  "NPF seul"       = "MFN only  \n(China, United States,  \nRussia...)")
  lib_classe <- c("NPF nul"             = "Zero MFN duty",
                  "NPF > 0, préférence" = "MFN duty > 0, preference (reduced or zero duty)",
                  "NPF > 0, droit payé" = "MFN duty > 0, duty paid")
  lib_champ  <- c("Périmètre principal"      = "All (USD 65 bn)",
                  "Hors aluminium et cuivre" = "Excluding aluminium and copper (USD 29 bn)")
  couleurs <- c("NPF nul" = "grey75", set_names(ofce::ofce_palette(n = 2), ordre_classe[2:3]))
  
  f_regime <- \(x) factor(x, levels = rev(ordre_regime), labels = rev(lib_regime[ordre_regime]))
  f_champ  <- \(x) factor(x, levels = names(lib_champ), labels = lib_champ)
  
  barres <- regimes_crm$parts |>
    mutate(tooltip = str_c("<b>", lib_classe[classe], "</b><br/>",
                           "Imports: USD ", nb_en(v, 0), " m<br/>",
                           "Share of panel: ", pct_en(part_tot)),
           data_id = str_c(champ, regime_lib, classe),
           regime_lib = f_regime(regime_lib),
           classe = factor(classe, levels = rev(ordre_classe)),
           champ = f_champ(champ))
  
  etiquettes <- regimes_crm$regimes |>
    transmute(champ = f_champ(champ), regime_lib = f_regime(regime_lib), part_v,
              lab = str_c(pct_en(part_v, 1), " of imports, average duty ",
                          map2_chr(appl_wrg, if_else(appl_wrg < 0.1, 2, 1), pct_en)))
  
  g_regimes <- ggplot(barres, aes(x = part_tot, y = regime_lib, fill = classe)) +
    geom_col_interactive(aes(tooltip = tooltip, data_id = data_id),
                         width = 0.62, colour = "white", linewidth = 0.4) +
    geom_text(data = etiquettes, aes(x = part_v + 1.5, y = regime_lib, label = lab),
              inherit.aes = FALSE, hjust = 0, size = 3) +
    facet_wrap(vars(champ), ncol = 1) +
    coord_cartesian(clip = "off") +
    scale_fill_manual(values = couleurs, breaks = ordre_classe, labels = lib_classe[ordre_classe],
                      name = NULL, guide = guide_legend(nrow = 2, byrow = TRUE)) +
    scale_x_continuous(limits = c(0, 92), breaks = seq(0, 60, 20), labels = \(x) pct_en(x, 0),
                       expand = expansion(mult = c(0, 0.02))) +
    labs(x = NULL, y = NULL) +
    theme(legend.position = "top", legend.justification = "left",
          panel.grid.major.y = element_blank(),
          axis.text.y = marquee::element_marquee(vjust = 0.5)) +
    ofce::ofce_caption(
      note = "2022 tariffs (ad valorem equivalents, MAcMap-HS6), 2024 imports (BACI HS22). Average duty: average applied duty, aggregated by the reference-group method (note 3). EU 2023 list of critical raw materials, JRC trade codes (Georgitzikis, 2023), extraction and refining, excluding generic codes, coking coal, phosphates, phosphorus and helium.",
      source = "IFE-CEPII (BACI, MAcMap-HS6), WTO (Regional Trade Agreements database), European Commission; author's calculations",
      ofce = FALSE, lang = "en")
  
  g_regimes
}

# Version française : code du bloc fig-regimes du billet français publié (20261128_HG.qmd), tel quel
nb_fr  <- \(x, d = 1) scales::number(x, accuracy = 10^-d, big.mark = " ", decimal.mark = ",")
pct_fr <- \(x, d = 1) str_c(nb_fr(x, d), " %")

plot_fig1_fr <- function() {
  ordre_regime <- c("ALE en vigueur", "ALE à venir", "SPG", "NPF seul")
  ordre_classe <- c("NPF nul", "NPF > 0, préférence", "NPF > 0, droit payé")
  # axe y en marquee (theme_ofce) : "  \n" force le retour à la ligne ("\n" seul est ignoré),
  # et vjust = 0.5 (dans theme() plus bas) centre les étiquettes sur plusieurs lignes
  lib_regime <- c("ALE en vigueur" = "Accord en vigueur",
                  "ALE à venir"    = "Accord à venir  \n(Mercosur, Inde,  \nIndonésie, Australie)",
                  "SPG"            = "SPG (y c. TSA)",
                  "NPF seul"       = "NPF seul  \n(Chine, États-Unis,  \nRussie...)")
  lib_classe <- c("NPF nul"             = "Droit NPF nul",
                  "NPF > 0, préférence" = "Droit NPF > 0, préférence (droit réduit ou nul)",
                  "NPF > 0, droit payé" = "Droit NPF > 0, droit payé")
  lib_champ  <- c("Périmètre principal"      = "Ensemble (65 Md USD)",
                  "Hors aluminium et cuivre" = "Hors aluminium et cuivre (29 Md USD)")
  # gris pour les flux déjà en franchise NPF, palette OFCE pour les deux autres classes
  couleurs <- c("NPF nul" = "grey75", set_names(ofce::ofce_palette(n = 2), ordre_classe[2:3]))

  f_regime <- \(x) factor(x, levels = rev(ordre_regime), labels = rev(lib_regime[ordre_regime]))
  f_champ  <- \(x) factor(x, levels = names(lib_champ), labels = lib_champ)

  barres <- regimes_crm$parts |>
    mutate(tooltip = str_c("<b>", lib_classe[classe], "</b><br/>",
                           "Importations : ", nb_fr(v, 0), " M USD<br/>",
                           "Part du panneau : ", pct_fr(part_tot)),
           data_id = str_c(champ, regime_lib, classe),
           regime_lib = f_regime(regime_lib),
           classe = factor(classe, levels = rev(ordre_classe)),
           champ = f_champ(champ))

  # part à une décimale ; droit moyen (w_rg) à deux décimales sous 0,1 % (0,07 % comme dans le texte)
  etiquettes <- regimes_crm$regimes |>
    transmute(champ = f_champ(champ), regime_lib = f_regime(regime_lib), part_v,
              lab = str_c(pct_fr(part_v, 1), " des imports, droit moyen ",
                          map2_chr(appl_wrg, if_else(appl_wrg < 0.1, 2, 1), pct_fr)))

  g_regimes <- ggplot(barres, aes(x = part_tot, y = regime_lib, fill = classe)) +
    geom_col_interactive(aes(tooltip = tooltip, data_id = data_id),
                         width = 0.62, colour = "white", linewidth = 0.4) +
    geom_text(data = etiquettes, aes(x = part_v + 1.5, y = regime_lib, label = lab),
              inherit.aes = FALSE, hjust = 0, size = 3) +
    facet_wrap(vars(champ), ncol = 1) +
    coord_cartesian(clip = "off") +
    scale_fill_manual(values = couleurs, breaks = ordre_classe, labels = lib_classe[ordre_classe],
                      name = NULL, guide = guide_legend(nrow = 2, byrow = TRUE)) +
    scale_x_continuous(limits = c(0, 92), breaks = seq(0, 60, 20), labels = \(x) pct_fr(x, 0),
                       expand = expansion(mult = c(0, 0.02))) +
    labs(x = NULL, y = NULL) +
    theme(legend.position = "top", legend.justification = "left",
          panel.grid.major.y = element_blank(),
          axis.text.y = marquee::element_marquee(vjust = 0.5)) +
    ofce::ofce_caption(
      note = "droits 2022 (équivalents ad valorem, MAcMap-HS6), importations 2024 (BACI HS22). Droit moyen : droit appliqué moyen, agrégé par la méthode des groupes de référence (note 3). Liste UE 2023 des matières premières critiques, codes du JRC (Georgitzikis, 2023), extraction et raffinage, hors codes génériques, charbon à coke, phosphates, phosphore et hélium.",
      source = "IFE-CEPII (BACI, MAcMap-HS6), OMC (base des accords commerciaux régionaux), Commission européenne ; calculs de l'auteur",
      ofce = FALSE)
  g_regimes
}
