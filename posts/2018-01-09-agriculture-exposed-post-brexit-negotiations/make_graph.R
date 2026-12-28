# Tableau du billet « Agriculture, a Highly Exposed Sector in the Negotiation of Post-Brexit Trade Relations », format du blog de l'OFCE.
# Données : tab-1.csv, valeurs du tableau publié sur le blog du CEPII (9 janvier 2018).

source("../../R/graph_utils.R")

t1 <- read_csv("tab-1.csv", show_col_types = FALSE)
stopifnot(nrow(t1) == 10, !is.unsorted(rev(t1$revenue)))

tab1 <- \() tableau(t1, list(sector = list(name = "Sector", width = 220),
                             gtap = list(name = "GTAP code", width = 70),
                             value = list(name = "Value (USD million)", dec = 0, width = 90),
                             share_eu = list(name = "% of EU exports", dec = 1),
                             ntm_pre = list(name = "NTMs (%, pre-Brexit)", dec = 1),
                             mfn = list(name = "MFN (%)", dec = 1),
                             ntm_post = list(name = "NTMs (%, post-Brexit)", dec = 1),
                             revenue = list(name = "Virtual tariff revenue", dec = 0, width = 90)),
                    groupes = list(colGroup("Trade", c("value", "share_eu")),
                                   colGroup("Protection", c("ntm_pre", "mfn", "ntm_post", "revenue"))))
