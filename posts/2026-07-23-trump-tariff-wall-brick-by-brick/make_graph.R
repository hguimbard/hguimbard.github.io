# Graphique du billet « Donald Trump's tariff wall, brick by brick », format du blog de l'OFCE.
# Données : fig-1.csv, copie de trump/projects/blog/trump_202607/output/tariffs_contribution_escalier_final_v5_fr.csv
# (données du graphique publié sur le blog du CEPII le 23 juillet 2026).

source("../../R/graph_utils.R")

composantes <- c(tariff_initial = "Initial (MFN/Pref)", tariff_s301_china = "S301 China (initial)",
                 tariff_sanctions = "Sanctions", tariff_s232 = "Section 232",
                 tariff_fentanyl = "IEEPA Fentanyl China", tariff_usmca = "IEEPA USMCA", tariff_deals = "Deals",
                 tariff_brazil_india = "IEEPA Brazil-India", tariff_s122 = "Section 122", tariff_ieepa = "IEEPA")
couleurs <- c("#607d8b", "#b0245e", "#6d4c41", "#2e6b30", "#ff2a52", "#ffa31a", "#111111", "#7b2fa8",
              "#fddc44", "#5bc4f5") |> set_names(composantes)

d0 <- read_csv("fig-1.csv", show_col_types = FALSE) |>
  mutate(debut = ymd(date), fin = lead(debut, default = ymd("2026-03-15")))
stopifnot(d0 |> mutate(s = rowSums(pick(all_of(names(composantes))))) |> with(all(abs(s - total_rate) < 1e-6)))

d1 <- d0 |>
  pivot_longer(names(composantes), names_to = "comp", values_to = "valeur") |>
  mutate(comp = factor(composantes[comp], levels = composantes)) |>
  arrange(debut, comp) |>
  mutate(ymax = cumsum(valeur), ymin = ymax - valeur, .by = debut) |>
  filter(valeur > 1e-9) |>
  mutate(tooltip = str_c("<b>", format(debut, "%B %d, %Y"), "</b><br/>", comp, ": ", fmt_num(valeur, 1),
                         " pp<br/>Total: ", fmt_pct(total_rate, 2)),
         data_id = str_c(date, comp))

evenements <- tribble(~date, ~nom,
  20250402, "Lib. Day", 20250731, "New recip. tariffs", 20251114, "Last IEEPA", 20260224, "S.122") |>
  left_join(d0, by = "date") |>
  mutate(lab = str_c(nom, "\n", fmt_pct(total_rate, 1)))
stopifnot(nrow(evenements) == 4, !anyNA(evenements$total_rate))

plot_fig1 <- \() ggplot(d1) +
  geom_rect_interactive(aes(xmin = debut, xmax = fin, ymin = ymin, ymax = ymax, fill = comp,
                            tooltip = tooltip, data_id = data_id), colour = NA) +
  geom_step(data = d0 |> bind_rows(d0 |> slice_tail(n = 1) |> mutate(debut = fin)),
            aes(x = debut, y = total_rate), linewidth = 0.8, colour = "grey25") +
  geom_segment(data = evenements, aes(x = debut, xend = debut, y = 38, yend = total_rate + 0.6),
               linewidth = 0.3, colour = "grey30", arrow = arrow(length = unit(1.5, "mm"))) +
  geom_label(data = evenements, aes(x = debut, y = 38, label = lab), size = 2.2, lineheight = 0.9,
             label.size = 0.2, fill = "white") +
  scale_fill_manual(values = couleurs, name = NULL, breaks = rev(unname(composantes))) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b %Y", expand = expansion(mult = 0.01)) +
  scale_y_continuous(labels = \(v) str_c(v, "%"), expand = expansion(mult = c(0, 0.04))) +
  labs(x = NULL, y = NULL) +
  theme_billet() +
  theme(legend.position = "right", axis.text.x = element_text(angle = 45, hjust = 1)) +
  caption_billet(source = "MAcMap-HS6 (ITC-CEPII), U.S. executive orders and proclamations; authors' calculations")
