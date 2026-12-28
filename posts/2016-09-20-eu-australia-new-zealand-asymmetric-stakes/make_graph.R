# Tableaux du billet « EU-Australia-New Zealand Trade Agreement: Asymmetric Stakes », format du blog de l'OFCE.
# Données : tab-1.csv, tab-2.csv, valeurs des tableaux publiés sur le blog du CEPII (20 septembre 2016).

source("../../R/graph_utils.R")

t1 <- read_csv("tab-1.csv", show_col_types = FALSE)
t2 <- read_csv("tab-2.csv", show_col_types = FALSE)
stopifnot(nrow(t1) == 20, nrow(t2) == 20)

cols <- \(de, vers) list(
  sector = list(name = "Sector", width = 200),
  tariff = list(name = "Tariff (%) (a)", dec = 1),
  ntm = list(name = "Tariff equivalent of NTMs (%) (b)", dec = 1, width = 100),
  imports = list(name = str_glue("Imports from {de} (USD million) (c)"), dec = 1, width = 110),
  share_world = list(name = str_glue("{de} share in world exports (%) (d)"), dec = 1, width = 110),
  share_partner = list(name = str_glue("{de} share in {vers} imports (%) (e)"), dec = 1, width = 110))

tab1 <- \() tableau(t1, cols("the EU", "ANZCERTA"))
tab2 <- \() tableau(t2, cols("ANZCERTA", "EU"))
