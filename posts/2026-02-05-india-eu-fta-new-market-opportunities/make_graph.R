# Graphique du billet « Indo-European Free Trade Agreement: New Market Opportunities », format du blog de l'OFCE.
# Données : fig-1.csv, valeurs du graphique publié sur le blog du CEPII (5 février 2026).

source("../../R/graph_utils.R")

d1 <- read_csv("fig-1.csv", show_col_types = FALSE)
stopifnot(nrow(d1) == 6)

plot_fig1 <- \() barres_groupees(d1, couleurs = c("#2a78d6", "#f2b84b")) +
  caption_billet(source = "CEPII (MAcMap-HS6, V2022); author's calculations")
