# Tableaux du billet « Tariff Protection: European Union 3 – United States 2 », format du blog de l'OFCE.
# Données : tab-1.csv, tab-2.csv, valeurs des tableaux publiés sur le blog du CEPII (21 février 2013).

source("../../R/graph_utils.R")

lire <- \(f) read_csv(f, show_col_types = FALSE) |> mutate(agr = as.integer(row_number() <= 3))
t1 <- lire("tab-1.csv"); t2 <- lire("tab-2.csv")
stopifnot(nrow(t1) == 28, nrow(t2) == 28)

cols <- \(de, vers) list(
  sector = list(name = "Sector (HS2)", width = 260),
  tariff = list(name = "Tariff (%)", dec = 1),
  imports = list(name = str_glue("Imports from {de} (USD million)"), dec = 0, width = 110),
  share_world = list(name = str_glue("{de} share in world exports (%)"), dec = 1, width = 110),
  share_partner = list(name = str_glue("{de} share in {vers} imports (%)"), dec = 1, width = 110))

tab1 <- \() tableau(t1, cols("the EU27", "U.S."), gras = "agr")
tab2 <- \() tableau(t2 |> mutate(imports = round(imports)), cols("the U.S.", "EU27"), gras = "agr")
