# Graphique du billet « Will Donald Trump apply the tariffs on July 9? », format du blog de l'OFCE.
# Données : fig-1.csv, reprises de C:/Projects/trump/clef/aranger/blog_hg.csv (données du graphique publié).

source("../../R/graph_utils.R")

d1 <- read_csv("fig-1.csv", show_col_types = FALSE)
stopifnot(nrow(d1) == 15)

plot_fig1 <- \() barres_groupees(d1 |> mutate(categorie = str_wrap(categorie, 20)),
                                 couleurs = c("#2a78d6", "#c0392b", "#6aa84f")) +
  caption_billet(note = "The most recent U.S. tariff increase on steel and aluminium is not included",
                 source = "CEPII (MAcMap-HS6); author's calculations")
