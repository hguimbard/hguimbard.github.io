# Graphique du billet « Rise in American Protectionism: A Certainty Amid Trade Chaos », format du blog de l'OFCE.
# Données : fig-1.csv, valeurs du graphique publié sur le blog du CEPII (17 juillet 2025).

source("../../R/graph_utils.R")

d1 <- read_csv("fig-1.csv", show_col_types = FALSE)
stopifnot(nrow(d1) == 3)

plot_fig1 <- \() barres_groupees(d1, couleurs = "#2a78d6") +
  theme(legend.position = "none") +
  caption_billet(source = "Bouët, Guimbard, Mitaritonna, de Vaulchier and Zheng (2025), La Lettre du CEPII No. 456")
