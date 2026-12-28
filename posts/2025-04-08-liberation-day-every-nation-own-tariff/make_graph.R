# Graphique du billet « The Liberation Day: Every Nation Gets Its Own Tariff », format du blog de l'OFCE.
# Données : fig-1.csv, valeurs du graphique publié sur le blog du CEPII (8 avril 2025).

source("../../R/graph_utils.R")

d1 <- read_csv("fig-1.csv", show_col_types = FALSE)
stopifnot(nrow(d1) == 30, d1 |> filter(serie != "Before inauguration") |> with(all(valeur > 0)))

plot_fig1 <- \() barres_groupees(d1, couleurs = c("#2a78d6", "#eb6834"), angle_x = 45) +
  caption_billet(source = "CEPII (MAcMap-HS6); authors' calculations")
