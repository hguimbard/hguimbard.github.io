# Graphique de l'EcoGraph « Donald Trump's tariff wall: new bricks, same height », format du blog de l'OFCE.
# Code et données repris de l'EcoGraph publié (C:/Projects/blogs/saved/20260930_HG_eg_ecograph_mur_tarifaire),
# versions anglaise et française (plot_fig1(lg)), sans titre ni logo.

source("../../R/graph_utils.R")

LG <- "en"
fmt_num_eg <- function(v, lg, digits = 1) trimws(formatC(v, format = "f", digits = digits, decimal.mark = LOC[[lg]]$dec))
fmt_pct_eg <- function(v, lg, digits = 1) paste0(fmt_num_eg(v, lg, digits), LOC[[lg]]$pct)


## Glossaire par poste : la note complete est sous le graphique, l'infobulle
## n'en reprend que la ligne qui concerne le poste survole.
NOTES_INSTR <- tribble(
  ~bucket,          ~note_fr,                                                                                                                                                    ~note_en,
  "t_initial",      "NPF : droit de la nation la plus favorisée, le barème de droit commun.",                                                                                     "MFN: most-favoured-nation tariff, the standard schedule.",
  "t_s301_china",   "Section 301 du « Trade Act » de 1974, invoquée contre la Chine depuis 2018.",                                                                                "Section 301 of the Trade Act of 1974, invoked against China since 2018.",
  "t_sanctions",    "Droits dits « de la colonne 2 » : barème non préférentiel applicable aux pays privés des relations commerciales normales.",                                  "“Column 2” duties: the non-preferential schedule applied to countries denied normal trade relations.",
  "t_s232",         "Section 232 du « Trade Expansion Act » de 1962, au titre de la sécurité nationale.",                                                                         "Section 232 of the Trade Expansion Act of 1962, on national security grounds.",
  "t_fentanyl",     "IEEPA : « International Emergency Economic Powers Act », la loi sur les pouvoirs économiques d'urgence.",                                                    "IEEPA: the International Emergency Economic Powers Act.",
  "t_usmca",        "IEEPA : « International Emergency Economic Powers Act », la loi sur les pouvoirs économiques d'urgence ; ACEUM : Accord Canada–États-Unis–Mexique.",         "IEEPA: the International Emergency Economic Powers Act; USMCA: United States–Mexico–Canada Agreement.",
  "t_deals",        "Droits issus des accords-cadres négociés bilatéralement.",                                                                                                   "Duties arising from bilaterally negotiated framework deals.",
  "t_brazil_india", "IEEPA : « International Emergency Economic Powers Act », la loi sur les pouvoirs économiques d'urgence.",                                                    "IEEPA: the International Emergency Economic Powers Act.",
  "t_s122",         "Section 122 du « Trade Act » de 1974, surtaxe temporaire de balance des paiements.",                                                                         "Section 122 of the Trade Act of 1974, a temporary balance-of-payments surcharge.",
  "t_s338",         "Section 338 du « Tariff Act » de 1930, contre les discriminations commerciales.",                                                                            "Section 338 of the Tariff Act of 1930, against trade discrimination.",
  "t_s301fl",       "Section 301 du « Trade Act » de 1974, ici au titre du travail forcé.",                                                                                       "Section 301 of the Trade Act of 1974, here on forced-labour grounds.",
  "t_ieepa",        "IEEPA : « International Emergency Economic Powers Act », la loi sur les pouvoirs économiques d'urgence.",                                                    "IEEPA: the International Emergency Economic Powers Act.")


# -- 1. Donnees -------------------------------------------------------------
data  <- read.csv(file.path("data", "us_tariff_contributions.csv")) |> 
  mutate(date = as.Date(str_c(str_extract(date_i,"^(\\d{4})(\\d{2})(\\d{2})$",group = 1),"-",
                              str_extract(date_i,"^(\\d{4})(\\d{2})(\\d{2})$",group = 2),"-",
                              str_extract(date_i,"^(\\d{4})(\\d{2})(\\d{2})$",group = 3))))

meta <- read.csv(file.path("data", "us_tariff_contributions_meta.csv")) |> 
  left_join(NOTES_INSTR, by = "bucket")


BUCKETS <- meta$bucket

data_long <- data |> 
  pivot_longer(cols = -c("date_i", "total_rate", "date"), names_to = "bucket" ) |> 
  left_join(meta , by = "bucket")

# -- 2. Palettes ------------------------------------------------------------
## (a) couleurs actuelles, reprises du script d'origine : une teinte par instrument
PAL_INSTR <- c(
  t_initial      = "#4FC3F7", t_s301_china   = "#AD1457",
  t_sanctions    = "#FDD835", t_s232         = "#1B5E20",
  t_fentanyl     = "#FF1744", t_usmca        = "#FFA000",
  t_deals        = "#000000", t_brazil_india = "#6A1B9A",
  t_s122         = "#5D4037", t_s338         = "#EF6C00",
  t_s301fl       = "#8DB600", t_ieepa        = "#1565C0")

##     nuances par fondement juridique (IEEPA en bleus, socle en gris, etc.)
PAL_FAM <- c(
  ## socle anterieur au second mandat : gris-bleus
  t_initial      = "#B0BEC5", t_s301_china   = "#78909C", t_sanctions = "#455A64",
  ## Section 232 : vert
  t_s232         = "#1B5E20",
  ## IEEPA : quatre bleus, du plus clair au plus fonce
  t_fentanyl     = "#90CAF9", t_usmca        = "#42A5F5",
  t_brazil_india = "#1976D2", t_ieepa        = "#0D47A1",
  ## accords-cadres : sable
  t_deals        = "#C8A165",
  ## sections 122, 338, 301 : trois oranges-rouges distincts
  t_s122         = "#EF6C00", t_s338         = "#B71C1C", t_s301fl = "#8DB600")

##     (c) variante « douce » : gris et bleus conserves, le reste repris sur un
##     eventail chaud (or, terre cuite, lie-de-vin, prune) plus un vert franc.
##     Ecarts adjacents verifies pour la vision normale et les trois dichromaties.
PAL_DOUX <- c(
  ## socle : trois gris neutres (teinte 72 deg, chroma < 0.011), pas de bleu
  t_initial      = "#DAD6D1", t_s301_china   = "#A5A09A", t_sanctions = "#6B6660",
  ## Section 232 : vert clair, eclairci a partir du vert de Joyful
  t_s232         = "#EEE3AB",
  ## IEEPA : quatre bleus a pas constant (teinte OKLCH 256, luminance 0.92 -> 0.40)
  t_fentanyl     = "#BAE8FF", t_usmca        = "#75AFFC",
  t_brazil_india = "#4479BF", t_ieepa        = "#274874",
  ## accords-cadres : le vert de Joyful
  t_deals        = "#CD96CD",
  ## sections 122, 338, 301 : prune (framboise assombrie), creme et framboise
  t_s122         = "#8FBC8F", t_s301fl = "#C8A165", t_s338 = "#B71C1C")   # jaune
# c("#F50E0A", "#CD96CD", "#F0E68C", "#8FBC8F")
# -- 3. Habillage par langue ------------------------------------------------
LOC <- list(
  fr = list(
    y        = "Droit de douane moyen appliqué (%)",
    qlab     = c("T1", "T2", "T3", "T4"),
    dec      = ",",
    pct      = " %",              # espace insecable fine avant le %
    tip_tot  = "Droit moyen total",
    tip_pp   = " pp",
    lecture  =("Au 22 août 2026, les droits de douane de la section 301 appliqués à 60 pays pour défaut de lutte effective contre les importations issues du travail forcé contribuent à hauteur de 3,36 points au taux moyen de 14,9 % appliqué par les États-Unis au reste du monde."),
    ## Glossaire, en ligne « Note » distincte : noye en fin de « Lecture »,
    ## il passait inapercu.
    notes = "Droit de douane moyen appliqué par les États-Unis (en %), et contribution de chaque base légale (en points de pourcentage) à l'ensemble de leurs importations pondéré par les échanges de référence MAcMap-HS6. Les sigles sont explicités dans l'info-bulle. Dernière date couverte : 22 août 2026.",
    # sigles   = "NPF, droit de la nation la plus favorisée ; IEEPA, « International Emergency Economic Powers Act », la loi sur les pouvoirs économiques d'urgence ; ACEUM, Accord Canada–États-Unis–Mexique. Les sections renvoient aux articles correspondants du droit commercial américain : 122 et 301 au « Trade Act » de 1974, 232 au « Trade Expansion Act » de 1962, 338 au « Tariff Act » de 1930. Les droits dits « de la colonne 2 » sont le barème non préférentiel applicable aux pays privés des relations commerciales normales : Cuba, Corée du Nord, et depuis 2022 la Russie et la Biélorussie.",
    source   = ("IFE-CEPII, base de données « US import tariffs 2025-2026 », MAcMap-HS6 (ITC-IFE-CEPII), USITC DataWeb"),
    lab_col  = "label_fr",
    subtitle = "*Réalisé par Houssein Guimbard*"),
  
  
  en = list(
    y        = "Average applied tariff (%)",
    qlab     = c("Q1", "Q2", "Q3", "Q4"),
    dec      = ".",
    pct      = "%",
    tip_tot  = "Total average tariff",
    tip_pp   = " pp",
    lecture  = "Average tariff applied by the United States to all its imports, in percentage points, weighted by MAcMap-HS6 reference trade (Guimbard et al., 2012), broken down by the legal basis invoked for each point of duty. Last date covered: 22 August 2026.",
    # sigles   = "MFN, most-favoured-nation tariff; IEEPA, International Emergency Economic Powers Act; USMCA, United States–Mexico–Canada Agreement. The Sections refer to the corresponding provisions of U.S. trade law: 122 and 301 to the Trade Act of 1974, 232 to the Trade Expansion Act of 1962, 338 to the Tariff Act of 1930. “Column 2” duties are the non-preferential schedule applied to countries denied normal trade relations: Cuba, North Korea, and since 2022 Russia and Belarus.",
    source   = "IFE-CEPII, \"US import tariffs 2025-2026\" database; MAcMap-HS6 (ITC-IFE-CEPII) for reference applied protection; USITC DataWeb for USMCA preference utilisation.",
    lab_col  = "label_en",
    subtitle = "*Created by Houssein Guimbard*")
  )


# -- 4. Reperes des mesures marquantes -------------------------------------
## /!\ « Liberation Day » = 5 avril 2025 (23,3 %), entree en vigueur du
##     plancher universel de +10 pp -- et NON le pic du 9 avril (27,7 %).
## « Droits reciproques revises » = 7 aout 2025 (21,1 %), pas le 1er aout.
EVENTS <- data.frame(
  date = as.Date(c("2025-04-05", "2025-08-07", "2026-02-24", "2026-07-24", "2026-08-22")),
  lab_fr = c("Liberation Day",
             "Droits réciproques\n révisés",
             "Section 122 balance\n des paiements",
             "Section 301 travail forcé",
             "Section 338 Canada"),
  lab_en = c("Liberation Day",
             "New reciprocal tariffs",
             "Section 122 balance of payments",
             "Section 301 forced labour",
             "Section 338 Canada")) |>
  left_join(data |> select(date_i, date, total_rate) , by = "date") |> 
  arrange(date)

data_graph <- data_long |>
  arrange(date) |>
  mutate(
    fin = lead(date, default = max(date) + 30),
    w   = as.numeric(fin - date),
    x   = date + w / 2,
    .by = bucket) |>
  # Les postes sont regroupes par fondement juridique, les familles se suivant
  # dans l'ordre de leur premier poste : socle, 232, IEEPA, accords, 122, 338, 301.
  mutate(
    famille = fct_reorder(famille, ordre, .fun = min),
    bucket  = fct_reorder(bucket, 100 * as.integer(famille) + ordre))

# -- 5. Trait du total ------------------------------------------------------
## geom_step s'arrete au dernier point : on ajoute la fin du dernier palier
## pour que l'escalier aille jusqu'au bord droit du graphique.
total_step <- data_graph |>
  distinct(date, fin, total_rate) |>
  arrange(date)
total_step <- bind_rows(
  total_step,
  slice_tail(total_step, n = 1) |> mutate(date = fin))

## Hauteur commune des reperes : sous la legende, au-dessus du pic (27,7).
Y_REPERE <- 30

# Mois en clair (site : pas de locale française, LC_TIME = C ; même rendu que l'EcoGraph publié)
MOIS <- list(
  fr = list(long = c("janvier", "février", "mars", "avril", "mai", "juin", "juillet", "août", "septembre",
                     "octobre", "novembre", "décembre"),
            court = c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août", "sept.", "oct.",
                      "nov.", "déc.")),
  en = list(long = month.name, court = month.abb))

# Graphique : code du bloc graph_new de l'EcoGraph ; lg = "en" ou "fr" (site : langue en paramètre)
plot_fig1 <- function(lg = "en") {
  L <- LOC[[lg]]
  M <- MOIS[[lg]]
  # Palette et libellés indexés par le code du poste
  labs_instr <- set_names(meta[[str_c("label_", lg)]], meta$bucket)
  labs_instr["t_sanctions"] <- "Sanctions"
  ev <- EVENTS |>
    mutate(lab = .data[[str_c("lab_", lg)]],
           tooltip = str_c("<b> ", format(date, "%d"), " ", M$court[month(date)], " ", year(date), " </b> <br>",
                           str_remove(lab, "\n")))
  dg <- data_graph |>
    mutate(tooltip = enc2utf8(str_c(
      "<b>", day(date), " ", M$long[month(date)], " ", year(date), "</b><br/>",
      .data[[str_c("label_", lg)]], ": <b>", fmt_num_eg(value, lg, 2), L$tip_pp, "</b><br/>",
      L$tip_tot, ": ", fmt_pct_eg(total_rate, lg, 1),
      "<br/><i>", .data[[str_c("note_", lg)]], "</i>")))
  cap <- if (lg == "fr") ofce_caption(lecture = L$lecture, note = L$notes, source = L$source, lang = "fr", ofce = FALSE) else
    ofce_caption(note = L$lecture, source = L$source, lang = "en", ofce = FALSE)
  dg |>
  filter(value > 1e-7) |>
  ggplot(aes(x = x, y = value)) +
  geom_col_interactive(
    aes(fill = bucket, colour = bucket, width = w,
        tooltip = tooltip, data_id = str_c(date_i, "_", bucket)),
    position = position_stack(reverse = TRUE), linewidth = 0.245) +
  scale_fill_manual(values = PAL_DOUX, labels = labs_instr) +
  scale_colour_manual(values = PAL_DOUX, guide = "none") +
  geom_step(data = total_step, aes(x = date, y = total_rate),
            direction = "hv", linewidth = 0.25, colour = "grey15", inherit.aes = FALSE) +
  geom_segment_interactive(data = ev,
                           aes(x = date, xend = date, y = 0, yend = Y_REPERE, tooltip = tooltip, data_id = date),
                           colour = "grey25", linewidth = 0.3, inherit.aes = FALSE) +
  geom_point_interactive(data = ev, aes(x = date, y = total_rate, tooltip = tooltip, data_id = date),
                         colour = "grey15", size = 1, inherit.aes = FALSE) +
  geom_label(data = ev, aes(x = date, y = Y_REPERE, label = lab),
             angle = 90, hjust = 1, vjust = 0, lineheight = 0.95,
             size = 6.25, size.unit = "pt", colour = "grey15", alpha = 0.6,
             fill = "grey96", linewidth = 0.15,
             label.padding = unit(0.15, "lines"), label.r = unit(0.1, "lines"), inherit.aes = FALSE) +
  scale_ofce_date(date_breaks = "3 months", labels = \(d) str_c(M$court[month(d)], " ", year(d)), expand = expansion(mult = c(0, 0.01))) +
  scale_y_continuous(labels = scales::label_percent(scale = 1, accuracy = 1, suffix = L$pct),
                     breaks = seq(0, 30, 5), expand = expansion(mult = c(0, 0.02))) +
  guides(fill = guide_legend(reverse = FALSE, nrow = 4)) +
  labs(x = NULL, y = L$y, fill = NULL) +
  theme(legend.position = "top", legend.justification = c(0, 1)) +
  cap
}
