# Graphique 1 du billet « Matières premières critiques : à quoi servent les accords
# commerciaux de l'UE ? » (H. Guimbard, IFE-CEPII, décembre 2026).
#
# Données (produites par l'auteur) :
#   - g1_donnees.csv          : parts des importations par régime et classe de droit
#                               (scr/06_indicateurs.R)
#   - t3_regimes.csv          : parts de commerce par régime, BACI 2024 (scr/06_indicateurs.R)
#   - t17e_graphique_wrg.csv  : droit moyen appliqué, pondéré par les groupes de référence
#                               (w_rg, scr/17_moyennes_wrg.R, section 5)
#
# Exécuté depuis le dossier data/ par ofce::source_data("data/regimes.R").
# Renvoie une liste : parts (barres) et regimes (étiquettes).

parts   <- readr::read_csv("g1_donnees.csv", show_col_types = FALSE)
regimes <- readr::read_csv("t3_regimes.csv", show_col_types = FALSE)
wrg     <- readr::read_csv("t17e_graphique_wrg.csv", show_col_types = FALSE)

# Contrôle : t17e et t3 décrivent les mêmes flux (importations par régime et panneau)
controle <- dplyr::inner_join(regimes, wrg, by = c("champ", "regime_lib"))
stopifnot(nrow(controle) == nrow(regimes),
          nrow(regimes) == 8,
          all(abs(controle$v_musd.x - controle$v_musd.y) < 1e-6))

# Les parts de commerce restent celles de BACI 2024 (t3) ; le droit moyen des étiquettes
# est celui en poids du groupe de référence (appl_wrg), comme dans le texte du billet
regimes <- dplyr::left_join(regimes,
                            dplyr::select(wrg, champ, regime_lib, appl_wrg),
                            by = c("champ", "regime_lib"))

# Contrôle : la somme des parts vaut 100 dans chaque panneau
sommes <- tapply(parts$part_tot, parts$champ, sum)
stopifnot(all(abs(sommes - 100) < 1e-6))

list(parts = parts, regimes = regimes)
