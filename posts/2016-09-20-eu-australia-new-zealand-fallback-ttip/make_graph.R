# Tableaux du billet « EU-Australia-New Zealand Trade Agreement: A Fallback if TTIP Is Not Signed? », format du blog de l'OFCE.
# Données : tab-1.csv à tab-3.csv, valeurs des tableaux publiés sur le blog du CEPII (20 septembre 2016).

source("../../R/graph_utils.R")

t1 <- read_csv("tab-1.csv", show_col_types = FALSE)
t2 <- read_csv("tab-2.csv", show_col_types = FALSE)
t3 <- read_csv("tab-3.csv", show_col_types = FALSE)
stopifnot(nrow(t1) == 35, sum(t1$total) == 4, nrow(t2) == 2, nrow(t3) == 2)

tab1 <- \() tableau(t1, list(sector = list(name = "Sector", width = 150),
                             eu_init = list(name = "Initial value", dec = 1, width = 78),
                             eu_share = list(name = "Share in total exports", dec = 2),
                             eu_var = list(name = "Change (%)", dec = 1),
                             anz_init = list(name = "Initial value", dec = 1, width = 78),
                             anz_share = list(name = "Share in total exports", dec = 2),
                             anz_var = list(name = "Change (%)", dec = 1)),
                    groupes = list(colGroup("Exporter: EU28", c("eu_init", "eu_share", "eu_var")),
                                   colGroup("Exporter: ANZCERTA", c("anz_init", "anz_share", "anz_var"))),
                    gras = "total")

tab2 <- \() tableau(t2, list(region = list(name = "", width = 110),
                             agri_init = list(name = "Initial (USD bn)", dec = 0),
                             agri_var = list(name = "Change (%)", dec = 2),
                             ind_init = list(name = "Initial (USD bn)", dec = 0),
                             ind_var = list(name = "Change (%)", dec = 2),
                             serv_init = list(name = "Initial (USD bn)", dec = 0),
                             serv_var = list(name = "Change (%)", dec = 2),
                             income_var = list(name = "Change (%)", dec = 2)),
                    groupes = list(colGroup("Value added: agriculture", c("agri_init", "agri_var")),
                                   colGroup("Value added: industry", c("ind_init", "ind_var")),
                                   colGroup("Value added: services", c("serv_init", "serv_var")),
                                   colGroup("Real income", "income_var")),
                    neg_rouge = TRUE)

tab3 <- \() tableau(t3, list(region = list(name = "", width = 110),
                             s2 = list(name = "(2) No NTMs", dec = 2, width = 90),
                             s3 = list(name = "(3) TPP only", dec = 2, width = 90),
                             s4 = list(name = "(4) TPP + TTIP", dec = 2, width = 90),
                             s5 = list(name = "(5) TTIP only", dec = 2, width = 90),
                             s6 = list(name = "(6) TPP + TTIP + EUAUNZ", dec = 2, width = 110),
                             s7 = list(name = "(7) EUAUNZ only", dec = 2, width = 90)),
                    groupes = list(colGroup("Scenarios", str_c("s", 2:7))), neg_rouge = TRUE)
