# Graphique du billet « Tariffs: Non-Reciprocity Is Not Always Where You Think », format du blog de l'OFCE.
# Données : fig-1.csv, valeurs du graphique publié sur le blog du CEPII (12 mars 2012).

source("../../R/graph_utils.R")

d1 <- read_csv("fig-1.csv", show_col_types = FALSE)
stopifnot(nrow(d1) == 18)

plot_fig1 <- \() barres_groupees(d1 |> mutate(categorie = str_wrap(categorie, 18)),
                                 couleurs = c("#2a78d6", "#c0392b", "#6aa84f")) +
  caption_billet(source = "MAcMap-HS6 2007; authors' calculations")
