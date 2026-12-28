# Graphique du billet « Transatlantic Tariff Negotiation: Positive versus Negative List Strategy », format du blog de l'OFCE.
# Données : fig-1.csv, valeurs du graphique publié sur le blog du CEPII (1er juillet 2025).

source("../../R/graph_utils.R")

d1 <- read_csv("fig-1.csv", show_col_types = FALSE) |> rename(categorie = section)
stopifnot(nrow(d1) == 28, sum(d1$valeur) == 815)

plot_fig1 <- \() barres_h(d1 |> mutate(categorie = str_trunc(categorie, 55)), tip_v = "Number of products") +
  caption_billet(source = "Bouët, Fontagné, Guimbard, Wibaux and Zheng (2025), CEPII Policy Brief No. 51")
