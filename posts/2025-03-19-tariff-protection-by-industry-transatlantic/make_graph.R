# Graphique du billet « Tariff Protection by Industry Group: A Transatlantic Comparison », format du blog de l'OFCE.
# Données : fig-1.csv, valeurs du graphique publié sur le blog du CEPII (19 mars 2025).

source("../../R/graph_utils.R")

d1 <- read_csv("fig-1.csv", show_col_types = FALSE)
stopifnot(nrow(d1) == 22)

plot_fig1 <- \() barres_groupees(d1, couleurs = c("#2a78d6", "#f2b84b"), angle_x = 45) +
  caption_billet(source = "CEPII (MAcMap-HS6); authors' calculations")
