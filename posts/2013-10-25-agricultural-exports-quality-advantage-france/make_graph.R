# Tableaux du billet « Agricultural Exports: A Quality Advantage for France? », format du blog de l'OFCE.
# Données : tab-1.csv, tab-2.csv, valeurs des tableaux publiés sur le blog du CEPII (25 octobre 2013).

source("../../R/graph_utils.R")

t1 <- read_csv("tab-1.csv", show_col_types = FALSE)
t2 <- read_csv("tab-2.csv", show_col_types = FALSE)
stopifnot(nrow(t1) == 17, nrow(t2) == 21)

tab1 <- \() tableau(t1, list(sector = list(name = "Sector", width = 110),
                             product = list(name = "Product (HS6)", width = 360),
                             cv = list(name = "Coefficient of variation (by product)", dec = 0, width = 120)))

tab2 <- \() tableau(t2, list(sector = list(name = "Sector (HS2)", width = 230),
                             fr_price = list(name = "Relative price indicator (by product)", dec = 2),
                             fr_share = list(name = "World market share", dec = 1),
                             fr_agri = list(name = "Share in total agricultural exports", dec = 1),
                             de_price = list(name = "Relative price indicator (by product)", dec = 2),
                             de_share = list(name = "World market share", dec = 1),
                             de_agri = list(name = "Share in total agricultural exports", dec = 1)),
                    groupes = list(colGroup("France", c("fr_price", "fr_share", "fr_agri")),
                                   colGroup("Germany", c("de_price", "de_share", "de_agri"))))
