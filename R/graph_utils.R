# Fonctions communes aux graphiques des billets (format du blog de l'OFCE, en anglais).

library(tidyverse)
library(ofce)
library(ggiraph)

# Équivalent anglais de ofce::init_qmd() (rinit.r du paquet) : polices, thème et options OFCE,
# sans OutDec = "," ni locale française, et sans copier rinit.r dans le projet
init_ofce_en <- function() {
  if (isTRUE(getOption("knitr.in.progress")))
    knitr::opts_chunk$set(dev = "svg", dev.args = list(bg = "transparent"), out.width = "100%", fig.showtext = TRUE)
  systemfonts::add_fonts(system.file("fonts", "OpenSans", "OpenSans-Regular.ttf", package = "ofce"))
  systemfonts::add_fonts(list.files(system.file("fonts", "Arimo", package = "ofce"), full.names = TRUE))
  options(OutDec = ".", ofce.base_size = 12, ofce.background_color = "transparent", ofce.caption.ofce = FALSE,
          ofce.marquee = TRUE, ofce.caption.srcplus = NULL, ofce.caption.wrap = 0, ofce.savegrah = FALSE)
  showtext::showtext_opts(dpi = 120)
  showtext::showtext_auto()
  ggplot2::set_theme(theme_ofce())
  ggplot2::update_theme(text = element_text(size = 10))
  invisible(Sys.setlocale("LC_TIME", "C"))
}
init_ofce_en()

# Graphique : interactif en HTML, image fixe dans les autres formats (PDF Typst)
afficher <- \(p) if (knitr::is_html_output()) girafy(p) else p

fmt_num <- \(v, d = 1) scales::number(v, accuracy = 10^-d, big.mark = ",", decimal.mark = ".")
fmt_pct <- \(v, d = 1) str_c(fmt_num(v, d), "%")

theme_billet <- function() {
  theme_ofce(marquee = "munch") +
    theme(legend.position = "top", legend.justification = "left", legend.location = "plot",
          plot.caption.position = "plot",
          panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          axis.text = element_text(size = 7),
          plot.caption = munch::element_md(size = 7.4, lineheight = 1.15, margin = margin(t = 15)))
}

caption_billet <- \(source, note = NULL) ofce_caption(note = note, source = source, wrap = 0, lang = "en", ofce = FALSE)

# Barres groupées verticales : x catégorie, fill série, valeur affichée au-dessus
barres_groupees <- function(d, couleurs, unite = "%", d_lab = 1, angle_x = 0) {
  d <- d |>
    mutate(tooltip = str_c("<b>", categorie, "</b><br/>", serie, ": ", fmt_num(valeur, d_lab), unite),
           data_id = str_c(categorie, serie),
           categorie = fct_inorder(categorie), serie = fct_inorder(serie))
  ggplot(d, aes(x = categorie, y = valeur, fill = serie, group = serie)) +
    geom_col_interactive(aes(tooltip = tooltip, data_id = data_id),
                         position = position_dodge(width = 0.8), width = 0.75) +
    geom_text(aes(label = fmt_num(valeur, d_lab)), position = position_dodge(width = 0.8),
              vjust = -0.4, size = 2.2) +
    scale_fill_manual(values = couleurs, name = NULL) +
    scale_y_continuous(labels = \(v) str_c(v, unite), expand = expansion(mult = c(0, 0.08))) +
    labs(x = NULL, y = NULL) +
    theme_billet() +
    theme(axis.text.x = element_text(angle = angle_x, hjust = if (angle_x) 1 else 0.5))
}

# Barres horizontales triées (une série) : y catégorie, valeur affichée au bout
barres_h <- function(d, couleur = "#2a78d6", unite = "", d_lab = 0, tip_v = "Value") {
  d <- d |>
    mutate(tooltip = str_c("<b>", categorie, "</b><br/>", tip_v, ": ", fmt_num(valeur, d_lab), unite),
           categorie = fct_reorder(categorie, valeur))
  ggplot(d, aes(x = valeur, y = categorie)) +
    geom_col_interactive(aes(tooltip = tooltip, data_id = categorie), fill = couleur, width = 0.7) +
    geom_text(aes(label = fmt_num(valeur, d_lab)), hjust = -0.2, size = 2.2) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.08))) +
    labs(x = NULL, y = NULL) +
    theme_billet() +
    theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line())
}

# Tableaux interactifs (reactable) : colonnes triables, lignes d'agrégats en gras, négatifs en rouge
library(reactable)

tableau <- function(d, cols, groupes = NULL, gras = NULL, italique = NULL, neg_rouge = FALSE) {
  defs <- imap(cols, \(x, nm) {
    if (is.null(x$dec)) return(colDef(name = x$name, minWidth = x$width %||% 180, sticky = "left"))
    colDef(name = x$name, align = "right", minWidth = x$width %||% 64,
           format = colFormat(digits = x$dec, separators = TRUE, locales = "en-US"),
           style = if (neg_rouge) \(v) if (!is.na(v) && v < 0) list(color = "#c0392b") else NULL)
  })
  b <- if (is.null(gras)) rep(FALSE, nrow(d)) else d[[gras]] == 1
  it <- if (is.null(italique)) rep(FALSE, nrow(d)) else d[[italique]] == 1
  if (!knitr::is_html_output()) return(tableau_pdf(d, cols, groupes, b, it))
  reactable(d |> select(all_of(names(cols))), columns = defs, columnGroups = groupes,
            sortable = TRUE, pagination = FALSE, compact = TRUE, highlight = TRUE, striped = TRUE,
            rowStyle = \(i) c(if (b[i]) list(fontWeight = "bold"), if (it[i]) list(fontStyle = "italic")),
            defaultColDef = colDef(headerStyle = list(fontSize = "0.8rem", verticalAlign = "bottom")),
            style = list(fontSize = "0.85rem"), theme = reactableTheme(stripedColor = "#f6f8fa"))
}

# Version PDF (Typst) des tableaux : flextable, en-têtes groupés, largeurs ajustées au contenu
tableau_pdf <- function(d, cols, groupes, b, it) {
  num <- map_lgl(cols, \(x) !is.null(x$dec))
  dd <- d |> select(all_of(names(cols))) |>
    mutate(across(all_of(names(cols)[num]), \(v) {
      k <- cols[[cur_column()]]$dec
      if_else(is.na(v), "", scales::number(v, accuracy = 10^-k, big.mark = ","))
    }))
  ft <- flextable::flextable(dd) |>
    flextable::set_header_labels(values = map(cols, "name")) |>
    flextable::align(j = which(num), align = "right", part = "all")
  if (!is.null(groupes)) {
    g <- map_chr(names(cols), \(k) { h <- keep(groupes, \(gr) k %in% gr$columns); if (length(h)) h[[1]]$name else "" })
    r <- rle(g)
    ft <- ft |> flextable::add_header_row(values = r$values, colwidths = r$lengths) |>
      flextable::align(i = 1, align = "center", part = "header")
  }
  if (any(b)) ft <- flextable::bold(ft, i = which(b), part = "body")
  if (any(it)) ft <- flextable::italic(ft, i = which(it), part = "body")
  ft |> flextable::bold(part = "header") |> flextable::fontsize(size = 7.5, part = "all") |>
    flextable::padding(padding.top = 1, padding.bottom = 1, part = "all") |>
    flextable::set_table_properties(layout = "autofit", width = 1)
}
