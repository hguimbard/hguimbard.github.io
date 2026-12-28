# Tableau du billet « RCEP: Trade Integration in Asia Challenges U.S. Ambitions », format du blog de l'OFCE.
# Données : tab-1.csv, valeurs du tableau publié sur le blog du CEPII (20 novembre 2020).

source("../../R/graph_utils.R")

t1 <- read_csv("tab-1.csv", show_col_types = FALSE) |> mutate(moy = as.integer(country == "RCEP (average)"))
stopifnot(nrow(t1) == 16, sum(t1$asean) == 10)

tab1 <- \() tableau(t1, list(country = list(name = "In %", width = 170),
                             mfn = list(name = "MFN tariff, 2016", dec = 1, width = 100),
                             rcep_tariff = list(name = "Tariff applied to RCEP members before the agreement, 2016", dec = 1, width = 150),
                             rcep_share = list(name = "RCEP share in foreign trade, 2018", dec = 1, width = 120)),
                    gras = "moy", italique = "asean")
