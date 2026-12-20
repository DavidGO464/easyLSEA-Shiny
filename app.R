# =============================================================================
# easyLSEA Shiny App  ·  professional orange + blue theme
# A point-and-click front end for the CRAN package `easyLSEA`
# (Structure-Aware Lipid Set Enrichment Analysis).
#
# Author: David Guardamino Ojeda
# License: MIT (same as the easyLSEA package)
#
# Run locally:   shiny::runApp()   (from this folder)
# UI11 for easyLSEA 0.3.1
# =============================================================================

# ---- Dependencies -----------------------------------------------------------
library(shiny)
library(bslib)
library(DT)
library(easyLSEA)

# fgsea is a Suggests dependency of easyLSEA (Bioconductor), used by the fgsea
# enrichment engine at runtime. easyLSEA calls it internally, so it never
# appears as an explicit reference here · which means rsconnect's dependency
# scanner would skip it and the deployed app would silently lose the fgsea
# engine. This never-run reference forces rsconnect to bundle it.
if (FALSE) fgsea::fgsea

# Optional at runtime: bsicons (icons), colourpicker (colour inputs),
# openxlsx / rmarkdown / knitr (export formats).
has_pkg <- function(p) requireNamespace(p, quietly = TRUE)

# null-coalescing (base R has it from 4.4.0; define for older versions)
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

# --- Internationalisation (EN / Latin-American ES) --------------------------
stopifnot(as.character(packageVersion("easyLSEA")) == "0.3.1")
if(FALSE){limma::camera; openxlsx::write.xlsx; rmarkdown::render; knitr::knit}
HAS_I18N <- TRUE
dictionary <- jsonlite::fromJSON("translation.json")$translation
translate <- function(x,lang){
  idx <- match(x,dictionary$en)
  if(identical(lang,"es") && length(idx)==1 && !is.na(idx)) dictionary$es[idx] else x
}
tr <- function(x) translate(x,tryCatch(shiny::getDefaultReactiveDomain()$input$lang,error=function(e) "en"))

options(shiny.maxRequestSize = 30 * 1024^2)

RANK_CHOICES <- c("A", "B", "C", "D", "E", "P")

# -----------------------------------------------------------------------------
# App theme
# -----------------------------------------------------------------------------
# The signature brand orange + blue, with clean typography.
BRAND <- list(
  primary   = "#F7931E",  # brand orange
  secondary = "#3499CD",  # brand blue
  accent    = "#3499CD",  # blue (hero gradient end)
  ink       = "#1A1A1A",  # near-black text
  mist      = "#FFF4E8"   # soft orange tint
)

FONT_CHOICES <- c("Inter", "Nunito Sans", "Source Sans 3",
                  "Roboto", "Lato", "Work Sans")

# Friendly labels for the LSEA plot level suffixes and plot-type prefixes.
LSEA_LEVELS <- c("01_Class" = "Lipid class",
                 "02_LMAPS" = "LIPID MAPS category",
                 "03_Functional" = "Functional category")
LSEA_TYPES <- c("bubble_ks" = "Bubble (KS)",
                "bubble_fgsea" = "Bubble (fgsea)",
                "bubble_camera" = "Bubble (CAMERA)",
                "bubble_combined" = "Bubble (combined)",
                "barplot" = "Barplot", "running_sum" = "Running sum",
                "dist" = "Distribution (all sets)",
                "dist_sig" = "Distribution (highlighted only)")
LSEA_TYPES_ES <- c(bubble_ks="Burbujas (KS)", bubble_fgsea="Burbujas (fgsea)",
                bubble_camera="Burbujas (CAMERA)", bubble_combined="Burbujas (combinado)",
                barplot="Barras", running_sum="Suma acumulada",
                dist="Distribución (todos)", dist_sig="Distribución (solo resaltados)")
source("bubbles.R",local=TRUE,encoding="UTF-8")
source("distribution.R",local=TRUE,encoding="UTF-8")
source("replay.R",local=TRUE,encoding="UTF-8")
source("coverage.R",local=TRUE,encoding="UTF-8")

# Groups that are annotation catch-alls, not biologically coherent sets.
UNKNOWN_GROUPS <- c("Unknown", "Unclassified")



# Map the plot-name level suffix to the actual grouping column in the data.
LEVEL_TO_COL <- c("01_Class" = "LipidClass",
                  "02_LMAPS" = "LipidCategory_LMAPS",
                  "03_Functional" = "LipidCategory_functional")

# Custom CSS. Colours reference Bootstrap CSS vars so they follow the theme.
brand_css <- function(mode = "light") {
  surface <- if (mode == "dark") "#0b1220" else "#ffffff";
  soft    <- if (mode == "dark") "rgba(56,189,248,.10)" else BRAND$mist
  sprintf('
    .brand-hero {
      background: linear-gradient(135deg, var(--bs-primary), %s);
      color: #fff; border-radius: .85rem;
      padding: .75rem 1.3rem; margin-bottom: .6rem;
      box-shadow: 0 6px 16px rgba(14,165,233,.22);
      display: flex; align-items: center; justify-content: space-between;
      gap: 1.25rem; flex-wrap: wrap;
    }
    .brand-hero-main { flex: 1 1 320px; }
    .brand-hero h2 { margin: 0; font-weight: 800; letter-spacing:-.5px;
      font-size: 1.55rem; line-height: 1.15; }
    .brand-hero p  { margin: .2rem 0 0; opacity: .92; font-size: .9rem; }
    .brand-hero-logo { flex: 0 0 auto; }
    .brand-hero-logo img {
      height: 86px; width: auto; background: #fff;
      border-radius: 12px; padding: 5px;
      box-shadow: 0 4px 12px rgba(0,0,0,.18);
    }
    .brand-hero a.gh {
      color:#fff; text-decoration:none;
      border-bottom:1px dotted rgba(255,255,255,.75);
    }
    .brand-hero a.gh:hover { border-bottom-style:solid; }
    .brand-badge {
      display:inline-block; background: rgba(255,255,255,.18);
      border:1px solid rgba(255,255,255,.35); color:#fff;
      padding:.15rem .6rem; border-radius:999px; font-size:.78rem;
      margin-right:.35rem;
    }
    .card { border-radius: .9rem; border-color: rgba(2,132,199,.15); }
    .nav-tabs .nav-link { padding: .4rem .55rem; font-size: .9rem; }
    .nav-tabs .nav-link .bi, .nav-tabs .nav-link .fa,
    .nav-tabs .nav-link svg { margin-right: .25rem; }
    .nav-tabs .nav-link.active { color: var(--bs-primary);
      border-bottom: 3px solid var(--bs-primary); font-weight: 600; }
    .btn-primary { --bs-btn-bg: var(--bs-primary);
      --bs-btn-border-color: var(--bs-primary); }
    .accordion-button:not(.collapsed) {
      color: var(--bs-primary); background: %s; }
    .form-label { font-weight: 600; }
    .sidebar { background: %s; }
    /* Breathing room for the DataTables toolbar controls */
    .dtsb-searchBuilder { margin: .25rem 0 .75rem; }
    .dt-buttons { margin: 0 0 .75rem; }
    .dataTables_length { margin: .25rem 0 .75rem; }
    .dataTables_length select { margin: 0 .4rem; }
    .dataTables_length label, .dataTables_filter label { font-weight: 600; }
    .dataTables_filter { margin-bottom: .5rem; }
  ', BRAND$accent, soft, surface)
}

make_theme <- function(primary  = BRAND$primary,
                        secondary = BRAND$secondary,
                        font     = "Inter",
                        base_size = 15,
                        mode      = "light") {
  base_preset <- if (mode == "dark") "darkly" else "flatly"
  ff <- c(font, "Arial", "sans-serif")
  bslib::bs_theme(
    version = 5,
    preset  = base_preset,
    primary = primary,
    secondary = secondary,
    "border-radius" = "0.6rem",
    base_font = ff,
    heading_font = ff
  ) |>
    bslib::bs_add_variables("body-bg" = if (mode == "dark") "#0b1220" else "#fbfeff") |>
    bslib::bs_add_rules(brand_css(mode))
}

# ggplot overlay so package graphics match the app theme.
# base_size scales all text; bold = TRUE makes axis/legend text bold.
brand_gg <- function(p, primary = BRAND$primary, mode = "light",
                       base_size = 13, bold = FALSE,
                       title_size = NULL, subtitle_size = NULL,
                       title_pos = "tl", title_col = NULL) {
  if (is.null(title_col))
    title_col <- if (mode == "dark") "#E5E7EB" else BRAND$ink
  fg <- if (mode == "dark") "#E5E7EB" else BRAND$ink
  bg <- if (mode == "dark") "#0b1220" else "#ffffff"
  grid <- grDevices::adjustcolor(fg, alpha.f = 0.12)
  face <- if (isTRUE(bold)) "bold" else "plain"
  if (is.null(title_size))    title_size    <- base_size + 3
  if (is.null(subtitle_size)) subtitle_size <- base_size - 1
  hj <- switch(title_pos, tl = 0, tr = 1, 0.5)   # tc / bc -> centred
  # Bottom-centre: move the title text into a (bottom) caption slot.
  if (identical(title_pos, "bc") && !is.null(p$labels$title)) {
    ttl <- p$labels$title
    p$labels$title <- NULL
    if(is.character(p$labels$caption) && nzchar(p$labels$caption))
      p <- p + ggplot2::labs(subtitle=paste(p$labels$subtitle,p$labels$caption,sep="\n"))
    p <- p + ggplot2::labs(caption = ttl)
  }
  th_extra <- if (identical(title_pos, "bc"))
    ggplot2::theme(
      plot.caption = ggplot2::element_text(hjust = 0.5, face = "bold",
                                           colour = title_col, size = title_size),
      plot.caption.position = "plot")
  else ggplot2::theme()
  p +
    ggplot2::theme(
      plot.title.position = "plot",
      text             = ggplot2::element_text(colour = fg, size = base_size),
      # set axis.text AND the specific x/y children so we override any sizes
      # the package plots set explicitly (otherwise the parent is ignored).
      axis.text        = ggplot2::element_text(colour = fg, size = base_size,
                                               face = face),
      axis.text.x      = ggplot2::element_text(colour = fg, size = base_size,
                                               face = face),
      axis.text.y      = ggplot2::element_text(colour = fg, size = base_size,
                                               face = face),
      axis.title       = ggplot2::element_text(size = base_size + 1, face = face),
      axis.title.x     = ggplot2::element_text(size = base_size + 1, face = face),
      axis.title.y     = ggplot2::element_text(size = base_size + 1, face = face),
      legend.text      = ggplot2::element_text(size = base_size, face = face),
      legend.title     = ggplot2::element_text(size = base_size, face = face),
      strip.text       = ggplot2::element_text(size = base_size, face = face),
      plot.title       = ggplot2::element_text(face = "bold", colour = title_col,
                                               size = title_size, hjust = hj),
      plot.subtitle    = ggplot2::element_text(colour = fg, size = subtitle_size,
                                               hjust = hj),
      panel.background = ggplot2::element_rect(fill = bg, colour = NA),
      plot.background  = ggplot2::element_rect(fill = bg, colour = NA),
      legend.background = ggplot2::element_rect(fill = bg, colour = NA),
      legend.key       = ggplot2::element_rect(fill = bg, colour = NA),
      panel.grid.major = ggplot2::element_line(colour = grid),
      panel.grid.minor = ggplot2::element_blank()
    ) +
    th_extra
}

# Adjust the in-plot text layers (e.g. tile counts, bubble labels) of a ggplot
# that was built elsewhere (the easyLSEA package plots). Lets the user resize,
# embolden, or hide those annotations without rebuilding the plot.
tweak_text <- function(g, size = NULL, bold = FALSE, show = TRUE, angle = 0,
                       recenter = FALSE) {
  tryCatch({
    if (length(g$layers)) {
      keep <- rep(TRUE, length(g$layers))
      for (i in seq_along(g$layers)) {
        ly <- g$layers[[i]]
        is_text <- inherits(ly$geom, "GeomText") ||
                   inherits(ly$geom, "GeomLabel")
        if (is_text) {
          if (!isTRUE(show)) { keep[i] <- FALSE; next }
          if (!is.null(size)) ly$aes_params$size <- size
          ly$aes_params$fontface <- if (isTRUE(bold)) "bold" else "plain"
          if (!is.null(angle)) {
            ly$aes_params$angle <- angle
            # Only re-centre on rotation where asked (distribution boxplots),
            # so we don't clobber label offsets used elsewhere (e.g. bars).
            if (isTRUE(recenter)) {
              ly$aes_params$hjust <- 0.5
              ly$aes_params$vjust <- if(angle==0) 0 else 0.5
            }
          }
        }
      }
      g$layers <- g$layers[keep]
    }
    g
  }, error = function(e) g)
}

# Nudge the stat-label layers of a plot by (dx, dy) so they sit at an
# adjustable distance from the bubble/box. Only touches label position (never
# the data); clip = "off" lets labels extend into the margin.
nudge_labels <- function(g, dx = 0, dy = 0, left_align = FALSE) {
  tryCatch({
    changed <- FALSE
    for (i in seq_along(g$layers)) {
      gm <- g$layers[[i]]$geom
      if (inherits(gm, "GeomText") || inherits(gm, "GeomLabel")) {
        g$layers[[i]]$position <- ggplot2::position_nudge(x = dx, y = dy)
        if (isTRUE(left_align)) g$layers[[i]]$aes_params$hjust <- 0
        changed <- TRUE
      }
    }
    if (changed) g <- g + ggplot2::coord_cartesian(clip = "off")
    g
  }, error = function(e) g)
}

# Grow the y-scale so nudged labels stay inside the panel.
# ggplot trains the scale BEFORE position adjustments are applied, so a label
# pushed up by position_nudge() ends up outside the plotting area (and with
# clip = "off" it is drawn over the title). Build the plot, look at where the
# label layers actually landed, and expand the limits to include them plus a
# small margin for the text height.
fit_label_headroom <- function(g, pad = 0.12) {
  tryCatch({
    b <- ggplot2::ggplot_build(g)
    ys <- unlist(lapply(b$data, function(d) {
      if (!is.data.frame(d) || !nrow(d)) return(numeric(0))
      cols <- intersect(c("y", "ymin", "ymax", "yend"), names(d))
      v <- suppressWarnings(as.numeric(unlist(d[cols])))
      v[is.finite(v)]
    }))
    if (!length(ys)) return(g)
    rng  <- range(ys)
    span <- diff(rng)
    if (!is.finite(span) || span <= 0) span <- max(abs(rng), 1)
    g + ggplot2::expand_limits(y = rng[2] + pad * span)
  }, error = function(e) g)
}

# Remove rows belonging to given group labels (e.g. Unknown / Unclassified)
# from a built ggplot's data and layers, and drop the now-empty factor levels
# so the category disappears from the axis. Best-effort, wrapped in tryCatch.
drop_groups <- function(g, labels) {
  if (!length(labels)) return(g)
  tryCatch({
    filt <- function(d) {
      if (!is.data.frame(d) || !nrow(d)) return(d)
      keep <- rep(TRUE, nrow(d))
      for (col in names(d)) {
        v <- d[[col]]
        if (is.character(v) || is.factor(v))
          keep <- keep & !(as.character(v) %in% labels)
      }
      # Never empty a layer: if every row would be dropped, leave it untouched
      # (the column probably isn't the group column we intended to filter).
      if (!any(keep)) return(d)
      d <- d[keep, , drop = FALSE]
      d[] <- lapply(d, function(v) if (is.factor(v)) droplevels(v) else v)
      d
    }
    if (is.data.frame(g$data)) g$data <- filt(g$data)
    for (i in seq_along(g$layers)) {
      if (is.data.frame(g$layers[[i]]$data))
        g$layers[[i]]$data <- filt(g$layers[[i]]$data)
    }
    g
  }, error = function(e) g)
}

# Use only visible sets. A set can have many lipid rows in a distribution.
reading_guide <- function(g, type, tab, threshold, primary, pair=TRUE, es=FALSE) {
  txt <- function(en,sp) if(es) sp else en
  dist <- type %in% c("dist","dist_sig")
  if (!(dist || identical(type,"bubble_combined"))) return(NULL)
  if (!all(c("FDR_KS","FDR_fgsea","Concordance") %in% names(tab))) return(NULL)
  visible <- tab[tab$Group %in% as.character(g$data$Group),,drop=FALSE]
  if(!nrow(visible)) return(NULL)
  pr <- unname(bubble_engine[primary])
  main <- if (dist) {
    count <- length(unique(as.character(g$data$Group[g$data$Highlighted %in% TRUE])))
    sprintf(txt("Dot color summarizes both tests for each set. The border and shading follow your selection. %d of %d sets highlighted.",
                "El color de los puntos resume ambas pruebas para cada conjunto. El borde y el sombreado siguen tu selección. Conjuntos resaltados: %d de %d."),
            count,nrow(visible))
  } else if(pair) {
    txt("Both panels repeat the same symbol for each set. Its position shows the score on that axis. Color and shape summarize both tests.",
        "El símbolo se repite en ambos paneles. Su posición indica el valor en cada eje. El color y la forma resumen las dos pruebas.")
  } else {
    sprintf(txt("The axis shows the %s score. Color and shape show which of KS and fgsea passed the FDR cutoff.",
                "El eje muestra el valor de %s. El color y la forma indican qué pruebas cumplen el umbral de FDR entre KS y fgsea."),pr)
  }
  if (primary=="camera") main <- paste(main,txt("CAMERA is the primary test and is separate from the color key.",
                                               "CAMERA es la prueba principal y se interpreta por separado del color."))
  ks <- visible$FDR_KS
  fg <- visible$FDR_fgsea
  diff <- which(is.finite(ks) & is.finite(fg) & xor(ks<threshold,fg<threshold))
  example <- NULL
  if(length(diff)) {
    # Prefer an example that passes only the sensitivity test.
    i <- diff[order(visible$Significant[diff],as.character(visible$Group[diff]))[1]]
    only_ks <- ks[i]<threshold
    test <- if(only_ks) "KS" else "fgsea"
    other <- if(only_ks) "fgsea" else "KS"
    example <- sprintf(txt("%s passes %s only. Its %s FDR is at least %s.",
                           "%s solo cumple el umbral en %s. Su FDR de %s es mayor o igual a %s."),
                       visible$Group[i],test,other,threshold)
  }
  list(main=main,example=example)
}

# Use the package's observed categories, including single-engine results.
conv_values_of <- function(g) {
  values <- unique(as.character(g$data$conc))
  values[!is.na(values)]
}
# Tile-specific label handling: rebuilds the count-number layer of a tile plot
# so we can set its size, weight and · importantly · its colour based on each
# tile's actual fill luminance (dark tiles get white text, light tiles black).
# mode: "auto" (per-tile contrast), "white", "black", "outline" (black + halo).
relative_luminance <- function(hex) {
  v <- grDevices::col2rgb(hex) / 255
  0.299 * v[1, ] + 0.587 * v[2, ] + 0.114 * v[3, ]
}
style_tiles <- function(g, size = 3.2, bold = FALSE, show = TRUE,
                        mode = "auto") {
  tryCatch({
    is_txt <- function(l) inherits(l$geom, "GeomText") ||
                          inherits(l$geom, "GeomLabel")
    text_i <- which(vapply(g$layers, is_txt, logical(1)))
    if (!length(text_i)) return(g)
    if (!isTRUE(show)) { g$layers[text_i] <- NULL; return(g) }

    built <- ggplot2::ggplot_build(g)
    ld <- built$data
    txtd <- ld[[text_i[1]]]
    if (is.null(txtd) || !nrow(txtd)) return(g)
    face <- if (isTRUE(bold)) "bold" else "plain"

    if (mode %in% c("white", "black")) {
      col <- rep(mode, nrow(txtd))
    } else {
      # auto / outline: derive contrast colour from the underlying tile fill
      is_tile <- function(l) inherits(l$geom, "GeomTile") ||
                             inherits(l$geom, "GeomRect")
      tile_i <- which(vapply(g$layers, is_tile, logical(1)))
      col <- rep("black", nrow(txtd))
      if (length(tile_i)) {
        td <- ld[[tile_i[1]]]
        for (r in seq_len(nrow(txtd))) {
          j <- which.min((td$x - txtd$x[r])^2 + (td$y - txtd$y[r])^2)
          L <- as.numeric(relative_luminance(td$fill[j]))
          col[r] <- if (!is.na(L) && L < 0.5) "white" else "black"
        }
      }
    }

    newlab <- data.frame(x = txtd$x, y = txtd$y,
                         label = as.character(txtd$label),
                         col = col, stringsAsFactors = FALSE)
    g$layers[text_i] <- NULL

    if (mode == "outline" && has_pkg("shadowtext")) {
      g + shadowtext::geom_shadowtext(
        data = newlab, ggplot2::aes(x = x, y = y, label = label),
        colour = "black", bg.colour = "white", bg.r = 0.16,
        size = size, fontface = face, inherit.aes = FALSE,
        show.legend = FALSE)
    } else {
      g + ggplot2::geom_text(
        data = newlab,
        ggplot2::aes(x = x, y = y, label = label, colour = col),
        size = size, fontface = face, inherit.aes = FALSE,
        show.legend = FALSE) +
        ggplot2::scale_colour_identity()
    }
  }, error = function(e) g)
}

# small helper: colour input that degrades to a text field if colourpicker absent
colour_field <- function(id, label, value) {
  if (has_pkg("colourpicker")) {
    colourpicker::colourInput(id, label, value = value)
  } else {
    tags$div(class = "mb-2",
      tags$label(class = "form-label", label),
      tags$input(type = "color", id = id, value = value,
                 class = "form-control form-control-color"))
  }
}

icon_or_null <- function(name) if (has_pkg("bsicons")) bsicons::bs_icon(name) else NULL

# Per-plot appearance controls (unique IDs via prefix) so each plot tab can be
# styled independently, right next to its figure.
plot_style_ui <- function(p) {
  htmltools::tagList(
    selectInput(paste0(p,"_theme"),bi("Theme for this tab","Tema de esta pestaña"),
      setNames(c("inherit","easyLSEA","Classic","Minimal","Light","Dark","BW"),
               c(bi("Use Appearance setting","Usar tema de Apariencia"),"easyLSEA","Classic","Minimal","Light","Dark","BW"))),
    sliderInput(paste0(p, "_width"),  tr("Plot width (px)"),  400, 1200, 800, 20),
    sliderInput(paste0(p, "_height"), tr("Plot height (px)"), 380, 900, 560, 20),
    sliderInput(paste0(p, "_font"),   tr("Axis / legend font size"), 9, 24, 13, 1),
    sliderInput(paste0(p, "_title"),  tr("Title font size"), 10, 32, 16, 1),
    selectInput(paste0(p, "_titlepos"), tr("Title position"),
                stats::setNames(c("tl", "tc", "tr", "bc"),
                                c(tr("Top left"), tr("Top center"),
                                  tr("Top right"), tr("Bottom center"))),
                selected = "tl"),
    colour_field(paste0(p, "_titlecol"), tr("Title color"), BRAND$ink),
    sliderInput(paste0(p, "_subtitle"), tr("Subtitle font size"), 8, 24, 12, 1),
    checkboxInput(paste0(p, "_bold"), tr("Bold axis text"), FALSE),
    tags$hr(),
    conditionalPanel(if(p=="l") "input.lsea_type != 'bubble_combined'" else "true",
    checkboxInput(paste0(p, "_show_labels"), tr("Show data labels"), TRUE),
    if(p=="l") tagList(
      conditionalPanel("/^dist/.test(input.lsea_type)",sliderInput("dist_size",tr("Label size"),2,10,2.5,0.1)),
      conditionalPanel("!/^dist/.test(input.lsea_type)",sliderInput("l_label_size",tr("Label size"),2,10,4,0.1))
    ) else sliderInput(paste0(p, "_label_size"), tr("Label size"), 2, 10, 4, 0.1),
    sliderInput(paste0(p, "_label_angle"), tr("Label angle (°)"), 0, 90, 0, 15),
    checkboxInput(paste0(p, "_label_bold"), tr("Bold labels"), FALSE)),
    tags$div(class = "mt-1",
             actionLink(paste0(p, "_reset"), tr("↺ Reset plot settings")))
  )
}

# Default values for the per-plot style controls (used by the reset buttons).
PLOT_STYLE_DEFAULTS <- list(
  width = 800, height = 560, font = 13, title = 16, titlepos = "tl",
  subtitle = 12, bold = FALSE, show_labels = TRUE, label_size = 4,
  label_angle = 0, label_bold = FALSE)

# The easyLSEA `$plots` slot can be a nested list (lsea / chains groups, with
# chain plots nested under tile / trend). Flatten it to a single named list of
# ggplot objects, keyed by each plot's own name (e.g. "bubble_ks", "tile_PC").
collect_ggplots <- function(x) {
  found <- list()
  rec <- function(node, name) {
    if (inherits(node, "ggplot")) {
      key <- if (nzchar(name)) name else paste0("plot_", length(found) + 1L)
      found[[key]] <<- node
    } else if (is.list(node)) {
      nms <- names(node)
      if (is.null(nms)) nms <- rep("", length(node))
      for (i in seq_along(node)) {
        child <- if (nzchar(nms[i])) nms[i] else name
        rec(node[[i]], child)
      }
    }
  }
  rec(x, "")
  found
}

# Build a volcano plot from a limma-style table (logFC + p/FDR column).
build_volcano <- function(df, fc_col, p_col, label_col,
                          fc_cut = 1, sig_cut = 0.05,
                          col_up = BRAND$primary, col_down = BRAND$secondary,
                          col_ns = "#B0B0B0",
                          point_size = 3, point_alpha = 0.85,
                          show_lines = TRUE, n_labels = 10,
                          y_lab = "-log10(p-value)", title = "Volcano plot",
                          primary = BRAND$primary, mode = "light",
                          base_size = 13, bold = FALSE,
                          title_size = NULL, subtitle_size = NULL,
                          label_size = 4, label_bold = FALSE,
                          show_labels = TRUE,
                          dash_lwd = 1, dash_col = "grey55",
                          title_pos = "tl", title_col = NULL,
                          colour_by = "sig", class_col = NULL,
                          keep_groups = NULL, class_name = "Lipid class") {
  stopifnot(fc_col %in% names(df), p_col %in% names(df))
  has_class <- !is.null(class_col) && class_col %in% names(df)
  d <- data.frame(
    VX  = suppressWarnings(as.numeric(df[[fc_col]])),
    VP  = suppressWarnings(as.numeric(df[[p_col]])),
    LAB = as.character(df[[label_col]]),
    CLASS = if (has_class) as.character(df[[class_col]]) else NA_character_,
    stringsAsFactors = FALSE
  )
  d <- d[is.finite(d$VX) & is.finite(d$VP), , drop = FALSE]
  if (!nrow(d))
    stop(tr("No numeric rows for the chosen fold-change / significance columns."))
  pos <- d$VP[d$VP > 0]
  floor_p <- if (length(pos)) min(pos) / 10 else 1e-300
  d$VP[d$VP <= 0] <- floor_p                    # avoid -log10(0) = Inf
  d$VY <- -log10(d$VP)
  d$VSIG <- ifelse(abs(d$VX) >= fc_cut & d$VP <= sig_cut,
                   ifelse(d$VX > 0, "Up", "Down"), "NS")
  d$VSIG <- factor(d$VSIG, levels = c("Up", "Down", "NS"))

  by_class <- !identical(colour_by, "sig") && has_class && !all(is.na(d$CLASS))
  # Optional filter: keep only selected annotation groups.
  if (by_class && length(keep_groups)) {
    d <- d[!is.na(d$CLASS) & d$CLASS %in% keep_groups, , drop = FALSE]
    if (!nrow(d)) stop(tr("No lipids in the selected group(s)."))
  }
  if (by_class) {
    d$CLASS <- factor(d$CLASS)
    lv  <- levels(d$CLASS)
    pal <- grDevices::hcl.colors(max(3L, length(lv)), "Dark 3")[seq_along(lv)]
    g <- ggplot2::ggplot(d, ggplot2::aes(x = VX, y = VY, colour = CLASS)) +
      ggplot2::geom_point(size = point_size, alpha = point_alpha) +
      ggplot2::scale_colour_manual(values = stats::setNames(pal, lv),
                                   name = class_name) +
      ggplot2::labs(x = "log2 fold-change", y = y_lab, title = title)
  } else {
    cols <- c(Up = col_up, Down = col_down, NS = col_ns)
    g <- ggplot2::ggplot(d, ggplot2::aes(x = VX, y = VY, colour = VSIG)) +
      ggplot2::geom_point(size = point_size, alpha = point_alpha) +
      ggplot2::scale_colour_manual(values = cols, drop = FALSE, name = NULL) +
      ggplot2::labs(x = "log2 fold-change", y = y_lab, title = title)
  }

  if (isTRUE(show_lines)) {
    g <- g +
      ggplot2::geom_vline(xintercept = c(-fc_cut, fc_cut),
                          linetype = "dashed", colour = dash_col,
                          linewidth = dash_lwd) +
      ggplot2::geom_hline(yintercept = -log10(sig_cut),
                          linetype = "dashed", colour = dash_col,
                          linewidth = dash_lwd)
  }
  lab_face <- if (isTRUE(label_bold)) "bold" else "plain"
  lab_col  <- if (mode == "dark") "#E5E7EB" else BRAND$ink
  if (isTRUE(show_labels) && n_labels > 0) {
    lab <- d[d$VSIG != "NS", , drop = FALSE]
    if (nrow(lab)) {
      lab <- lab[order(lab$VY, decreasing = TRUE), , drop = FALSE]
      lab <- lab[seq_len(min(n_labels, nrow(lab))), , drop = FALSE]
      if (has_pkg("ggrepel")) {
        g <- g + ggrepel::geom_text_repel(
          data = lab, ggplot2::aes(label = LAB),
          size = label_size, fontface = lab_face,
          max.overlaps = Inf, show.legend = FALSE, colour = lab_col)
      } else {
        g <- g + ggplot2::geom_text(
          data = lab, ggplot2::aes(label = LAB),
          size = label_size, fontface = lab_face,
          vjust = -0.6, show.legend = FALSE, colour = lab_col)
      }
    }
  }
  brand_gg(g, primary = primary, mode = mode,
             base_size = base_size, bold = bold,
             title_size = title_size, subtitle_size = subtitle_size,
             title_pos = title_pos, title_col = title_col)
}

# Lipidome composition bar plots (diversity by species count, or abundance from
# an AveExpr-style column). Returns a raw ggplot (themed by the caller).
build_composition <- function(df, level_col, lipid_col,
                              metric = "count", abund_col = NULL,
                              is_log = TRUE, view = "per_group", top_n = 20,
                              primary = BRAND$primary,
                              level_name = "Lipid class",
                              hide_unknown = FALSE, label_gap = 0.3) {
  if (!level_col %in% names(df)) stop(tr("Grouping column not found."))
  df <- df[!is.na(df[[level_col]]) &
             nzchar(as.character(df[[level_col]])), , drop = FALSE]
  if (isTRUE(hide_unknown))
    df <- df[!(as.character(df[[level_col]]) %in% UNKNOWN_GROUPS), , drop = FALSE]
  if (!nrow(df)) stop(tr("No rows to summarize."))

  if (identical(metric, "count")) {
    tb <- as.data.frame(table(grp = as.character(df[[level_col]])),
                        stringsAsFactors = FALSE)
    names(tb) <- c("grp", "val")
    tb <- tb[order(tb$val), , drop = FALSE]
    tb$grp <- factor(tb$grp, levels = tb$grp)
    return(
      ggplot2::ggplot(tb, ggplot2::aes(x = val, y = grp)) +
        ggplot2::geom_col(fill = primary) +
        ggplot2::geom_text(ggplot2::aes(label = val), hjust = -label_gap,
                           size = 3.2) +
        ggplot2::labs(x = "Number of species", y = level_name,
                      title = "Lipidome composition · species per group") +
        ggplot2::scale_x_continuous(
          expand = ggplot2::expansion(mult = c(0, 0.06 + 0.12 * label_gap))))
  }

  if (is.null(abund_col) || !abund_col %in% names(df))
    stop(tr("Pick a valid abundance (AveExpr) column."))
  ab <- suppressWarnings(as.numeric(df[[abund_col]]))
  if (isTRUE(is_log)) ab <- 2^ab
  df$.ab <- ab
  df <- df[is.finite(df$.ab), , drop = FALSE]
  if (!nrow(df)) stop(tr("No finite abundance values in that column."))

  if (identical(view, "top_lipids")) {
    lc <- if (lipid_col %in% names(df)) lipid_col else names(df)[1]
    d2 <- df[order(df$.ab, decreasing = TRUE), , drop = FALSE]
    d2 <- d2[seq_len(min(top_n, nrow(d2))), , drop = FALSE]
    d2$.lab <- factor(as.character(d2[[lc]]),
                      levels = rev(as.character(d2[[lc]])))
    lv <- sort(unique(as.character(d2[[level_col]])))
    pal <- grDevices::hcl.colors(max(3L, length(lv)), "Dark 3")[seq_along(lv)]
    ggplot2::ggplot(d2, ggplot2::aes(x = .ab, y = .lab,
                                     fill = .data[[level_col]])) +
      ggplot2::geom_col() +
      ggplot2::scale_fill_manual(values = stats::setNames(pal, lv),
                                 name = level_name) +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
      ggplot2::labs(x = "Relative abundance (linear)", y = NULL,
                    title = sprintf("Top %d most abundant lipids", nrow(d2)))
  } else {
    tot <- tapply(df$.ab, as.character(df[[level_col]]), sum)
    tb <- data.frame(grp = names(tot), val = as.numeric(tot),
                     stringsAsFactors = FALSE)
    tb$pct <- 100 * tb$val / sum(tb$val)
    tb <- tb[order(tb$pct), , drop = FALSE]
    tb$grp <- factor(tb$grp, levels = tb$grp)
    ggplot2::ggplot(tb, ggplot2::aes(x = pct, y = grp)) +
      ggplot2::geom_col(fill = primary) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f%%", pct)),
                         hjust = -label_gap, size = 3.2) +
      ggplot2::labs(x = "Relative abundance (%)", y = level_name,
                    title = "Lipidome composition · abundance per group") +
      ggplot2::scale_x_continuous(
        expand = ggplot2::expansion(mult = c(0, 0.08 + 0.14 * label_gap)))
  }
}

# -----------------------------------------------------------------------------
# UI
# -----------------------------------------------------------------------------
ui <- function(request) {
  # Read the chosen language from ?lang= and build the whole UI in it, so the
  # entire interface is translated consistently (not just some elements).
  lang <- "en"
  if (HAS_I18N) {
    q <- shiny::parseQueryString(request$QUERY_STRING)
    if (!is.null(q$lang) && q$lang %in% c("en", "es")) lang <- q$lang
    tr <- function(x) translate(x,lang)
    bi <- function(en,es) if(lang=="es") es else en
    environment(plot_style_ui) <- environment()
  }
  page_sidebar(
  title = NULL,
  theme = make_theme(),
  tags$script(HTML("$(function(){
    $(document).on('change','input[type=color]',function(){Shiny.setInputValue(this.id,this.value)});
    Shiny.addCustomMessageHandler('resetBoxes',function(message){
      $('#sig_border').val('#000000').trigger('change');
      $('#sig_fill').val('#fff0cf').trigger('change');
    });
  });")) ,
  tags$head(tags$style(HTML("@font-face{font-family:Inter;src:url('inter.woff2') format('woff2');font-weight:100 900;font-display:swap}
  body{-webkit-font-smoothing:antialiased;text-rendering:optimizeLegibility}
  .test-info{background:rgba(52,153,205,.09);border-left:3px solid #3499cd;
    border-radius:8px;padding:11px 13px;line-height:1.48}
  .test-info summary{cursor:pointer;font-weight:600}
  .test-info summary:focus-visible{outline:2px solid currentColor;outline-offset:2px}
  .test-info p{margin:5px 0}
  .test-info details{margin-top:6px}
  #lang img{vertical-align:middle;border-radius:2px;margin:0 3px 2px 0}
  #lang .radio-inline{white-space:nowrap}
  .shiny-image-output img{image-rendering:auto} .chain-pair img{max-width:100%;height:auto!important} .chain-pair{min-width:900px}"))),

  sidebar = sidebar(
    width = 350,
    open = "open",

    if (HAS_I18N) radioButtons(
      "lang", NULL,
      choiceNames=list(tags$span(tags$img(src="us.svg",alt="",width=22,height=16)," English"),
                       tags$span(tags$img(src="pe.svg",alt="",width=22,height=16)," Español")),
      choiceValues=c("en","es"),
      selected = lang, inline = TRUE),

    accordion(
      open = tr("Data"),

      accordion_panel(
        tr("Data"), icon = icon_or_null("table"),
        htmltools::tagQuery(radioButtons(
          "data_source", tr("Input data"),
          setNames(c("example","example2","upload","demo","matrix"),
            c(tr("Example 1"),tr("Example 2"),bi("Differential table","Tabla diferencial"),
              bi("Synthetic samples","Muestras simuladas"),bi("My samples","Mis muestras"))),
          selected=character(0)
        ))$find("input")$addAttrs(autocomplete="off")$allTags(),
        conditionalPanel("input.data_source == 'matrix' || input.data_source == 'demo'",
          helpText(bi("Normalized log2 abundance, one lipid per row. Match Sample and Group to the two labels in Columns.",
            "Abundancia log2 normalizada, un lípido por fila. Sample identifica cada muestra. Group debe coincidir con las etiquetas de Columnas.")),
          tags$a(href="abundance.csv",download=NA,bi("Matrix template","Plantilla de matriz"))," · ",
          tags$a(href="groups.csv",download=NA,bi("Metadata template","Metadatos")),
          conditionalPanel("input.data_source == 'matrix'",
            fileInput("matrix_csv",bi("Abundance CSV","Matriz CSV"),accept=".csv"),
            fileInput("groups",bi("Metadata CSV","Metadatos CSV"),accept=".csv")),
          selectInput("covars",bi("Covariates","Covariables"),NULL,multiple=TRUE)) ,
        conditionalPanel(
          "input.data_source == 'upload'",
          fileInput("file", tr("CSV file"), accept = c(".csv", ".txt", ".tsv")),
          checkboxInput("header", tr("First row is a header"), TRUE),
          radioButtons("sep", tr("Separator"),
                       c(Comma = ",", Semicolon = ";", Tab = "\t"),
                       selected = ",", inline = TRUE)
        )
      ),

      accordion_panel(
        tr("Columns"), icon = icon_or_null("list-columns"),
        conditionalPanel("input.data_source != 'matrix' && input.data_source != 'demo'",
        selectInput("lipid_col", tr("Lipid name column"), choices = NULL),
        selectInput("fc_col", tr("log2 fold-change column"), choices = NULL),
        selectInput("pval_col", tr("P-value column (optional)"), choices = NULL),
        ),
        textInput("case_lbl", tr("Case label"), value = "Case"),
        textInput("ref_lbl", tr("Reference label"), value = "Reference")
      ),

      accordion_panel(
        tr("Enrichment"), icon = icon_or_null("sliders"),
        conditionalPanel("input.data_source == 'demo' || input.data_source == 'matrix'",
          div(id="camera_intro",class="test-info small mb-3",
            tags$strong(bi("Primary test · CAMERA","Prueba principal · CAMERA")),
            tags$p(bi("Sample-level data let CAMERA estimate how lipids in each set are correlated. It uses this estimate to adjust the enrichment test.",
              "Con datos por muestra, CAMERA estima la correlación entre lípidos de cada conjunto y ajusta la prueba de enriquecimiento.")),
            tags$p(bi("The additional tests below are sensitivity analyses.",
              "Las pruebas adicionales de abajo son análisis de sensibilidad.")),
            tags$details(
              tags$summary(bi("Why CAMERA?","¿Por qué CAMERA?")),
              tags$p(bi("When lipids vary together, treating them as independent can increase false positives. CAMERA accounts for this shared variation after adjusting for the study design.",
                "Si varios lípidos varían juntos, tratarlos como independientes puede aumentar los falsos positivos. CAMERA considera la variación compartida que queda tras ajustar por el diseño del estudio.")),
              tags$p(bi("For example, CAMERA compares TG species as a group with the remaining lipids. Chain heatmaps and trend tests are separate.",
                "Por ejemplo, CAMERA compara las especies de TG en conjunto con los demás lípidos. Los mapas de calor y las pruebas de tendencia de cadenas se calculan por separado.")),
              tags$a(href="https://doi.org/10.1093/nar/gks461",target="_blank",rel="noopener noreferrer",
                "Wu & Smyth (2012)")))),
        conditionalPanel("input.engine == 'both' && input.data_source != 'demo' && input.data_source != 'matrix'",
          selectInput("primary_test",bi("Primary test","Prueba principal"),c("fgsea","KS"="ks"))),
        radioButtons("engine",bi("Enrichment tests","Pruebas de enriquecimiento"),
                     c("KS + fgsea"="both","KS"="ks","fgsea"="fgsea"),selected="both"),
        checkboxInput("sets",bi("Within-group structural sets","Conjuntos estructurales intragrupo"),TRUE),
        if(has_pkg("lipidAnnotator")) selectInput("annotator", tr("Annotator"),
                    stats::setNames(c("internal", "lipidAnnotator"),
                                    c(tr("Internal (built-in)"),
                                      tr("lipidAnnotator (optional pkg)")))),
        numericInput("min_n", tr("Minimum set size"), 3, min = 2, step = 1),
        numericInput("n_perm", tr("KS permutations"), 2000, min = 100, step = 100),
        numericInput("fgsea_nperm", tr("fgsea permutations"), 10000,
                     min = 1000, step = 1000),
        numericInput("fdr_thresh", tr("FDR threshold"), 0.05,
                     min = 0.001, max = 0.5, step = 0.005),
        numericInput("seed", tr("Random seed"), 42, step = 1),
        checkboxGroupInput("bubble_label", tr("Bubble labels"),
                           c("FDR", "g / D"="DS", "NES", "n"),
                           selected = c("FDR", "DS", "NES", "n"), inline = TRUE)
      ),

      accordion_panel(
        tr("Chain analysis"), icon = icon_or_null("diagram-3"),
        checkboxInput("run_chains", tr("Run fatty-acid chain analysis"), TRUE),
        conditionalPanel(
          "input.run_chains == true",
          numericInput("trend_n",bi("Trend permutations","Permutaciones de tendencia"),2000,100,100000,100),
          numericInput("trend_seed",bi("Trend seed","Semilla de tendencia"),42,min=0,step=1),
          selectInput("conf_col", tr("Confidence-rank column"), choices = NULL),
          conditionalPanel(
            "input.conf_col != '__none__'",
            selectInput("min_rank", tr("Minimum confidence rank"),
                        RANK_CHOICES, selected = "E")
          ),
          uiOutput("conf_note"),
          div(class = "text-muted small",
              tr("Smoothing, ribbon and trend options are on the Chain plots tab."))
        )
      ),

      accordion_panel(
        tr("Appearance"), icon = icon_or_null("palette"),
        selectInput("plot_theme",bi("Plot theme","Tema de gráficos"),c("easyLSEA","Classic","Minimal","Light","Dark","BW")),
        selectInput("dpi","PNG (dpi)",c(150,300,600),selected=300),
        radioButtons("mode", tr("Mode"),
                     stats::setNames(c("light", "dark"),
                                     c(tr("Light"), tr("Dark"))),
                     selected = "light", inline = TRUE),
        colour_field("primary", tr("Primary color"), BRAND$primary),
        colour_field("secondary", tr("Accent color"), BRAND$secondary),
        selectInput("font", tr("Font"), FONT_CHOICES, selected = "Inter"),
        sliderInput("base_size", tr("Base text size"), min = 12, max = 18,
                    value = 15, step = 1),
        checkboxInput("style_plots", tr("Match plots to theme"), TRUE),
        radioButtons("dl_format", tr("Download plots as"),
                     c("PNG" = "png", "PDF" = "pdf"),
                     selected = "png", inline = TRUE),
        div(class = "text-muted small",
            tr("Size, fonts and labels of each plot are set inside its own tab.")),
        actionLink("reset_theme", tr("Reset to default theme"))
      )
    ),

    hr(),
    actionButton("run", tr("Run analysis"), icon = icon("play"), class="btn-primary w-100",
                 disabled = TRUE, autocomplete = "off", `aria-describedby` = "source_hint"),
    uiOutput("run_note"),
    actionButton("reset_all", tr("Start over"), icon = icon("arrows-rotate"),
                 class = "btn-outline-secondary btn-sm mt-2 w-100"),
    tags$div(id="source_hint", class="shiny-text-output text-muted small mt-2",
             role="status", `aria-live`="polite")
  ),

  # Hero header (logo appears automatically once www/logo.png exists)
  htmltools::div(
    class = "brand-hero",
    htmltools::div(
      class = "brand-hero-main",
      htmltools::tags$h2("easyLSEA"),
      htmltools::tags$p(bi("Structure-aware lipid set enrichment · 0.3.1","Enriquecimiento por estructura lipídica · 0.3.1")),
      htmltools::div(
        htmltools::span(class = "brand-badge", tr("Class")),
        htmltools::span(class = "brand-badge", tr("LIPID MAPS category")),
        htmltools::span(class = "brand-badge", tr("Functional category")),
        htmltools::span(class = "brand-badge", tr("Chain analysis"))
      ),
      htmltools::tags$p(
        class = "mt-2 mb-0 small",
        htmltools::tags$a(
          class = "gh", target = "_blank", rel = "noopener",
          href = "https://github.com/DavidGO464/easyLSEA",
          "github.com/DavidGO464/easyLSEA"
        )
      )
    ),
    if (file.exists(file.path("www", "logo.png")))
      htmltools::div(
        class = "brand-hero-logo",
        htmltools::tags$img(src = "logo.png", alt = "easyLSEA logo")
      )
  ),

  navset_card_tab(
    id = "main_tabs",

    nav_panel(
      tr("Overview"), icon = icon_or_null("info-circle"),
      uiOutput("status_box"),
      uiOutput("overview_report"),
      uiOutput("overview_tail")
    ),
    nav_panel(
      tr("LSEA results"), icon = icon_or_null("table"),
      uiOutput("test_context"),
      div(
        class = "d-flex flex-wrap align-items-center gap-3",
        radioButtons("res_which", NULL,
                     setNames(c("combined","results"),c(bi("Combined","Combinada"),bi("By test","Por prueba"))),
                     selected = "combined", inline = TRUE),
        conditionalPanel(
          "input.res_which == 'results'",
          radioButtons("res_engine", NULL,
                       choices=character(),selected=character(),inline=TRUE)
        ),
        checkboxInput("res_show_unknown",
                      tr("Show Unknown / Unclassified groups"), FALSE)
      ),
      DT::DTOutput("results_tbl", fill = FALSE)
    ),
    nav_panel(bi("Structure & QC","Estructura y QC"),
      div(class="d-flex flex-wrap align-items-center gap-3",
        selectInput("audit",NULL,setNames(c("structure","trends","molecular","species","lipids","counts","removed","duplicates","identical","failed","camera","sensitivity"),
          if(lang=="es") c("Conjuntos estructurales","Tendencias","Cadenas y posición sn","Composición suma","Lípidos","Resumen QC","Excluidos","Duplicados","Estadísticas idénticas","Fallos estructurales","CAMERA","Sensibilidad cameraPR") else
          c("Structural sets","Trends","Chains and sn position","Sum composition","Lipids","QC summary","Excluded","Duplicates","Identical statistics","Structural failures","CAMERA","cameraPR sensitivity"))),
        downloadButton("audit_csv","CSV")),
      p(bi("Unknown sn positions are flagged assumptions. Inspect sn_position before interpreting remodeling.",
           "Las posiciones sn desconocidas se marcan como supuestas. Revisa sn_position antes de interpretar el remodelado.")),
      DT::DTOutput("audit_table",fill=FALSE),
      tags$details(tags$summary(bi("Analysis methods","Métodos del análisis")),verbatimTextOutput("methods"))),

    nav_panel(
      tr("LSEA plots"), icon = icon_or_null("graph-up"),
      layout_sidebar(
        sidebar = sidebar(
          title = tr("Plot settings"), width = 300, open = "open",
          selectInput("lsea_level", tr("Annotation level"), choices = NULL),
          selectInput("lsea_type", tr("Plot type"), choices = NULL),
          conditionalPanel("/^bubble_/.test(input.lsea_type)",
            radioButtons("bubble_scope",bi("Show sets","Mostrar conjuntos"),
              setNames(c("all","sig"),c(bi("All sets","Todos"),bi("Significant only","Solo significativos"))),
              selected="all"),
            conditionalPanel("input.lsea_type == 'bubble_combined'",
              conditionalPanel("input.bubble_scope == 'sig'",
                selectInput("combined_rule",bi("Filter by","Filtrar por"),
                  setNames(c("primary","either","both"),c(bi("Primary test","Prueba principal"),
                    bi("At least one of KS or fgsea","KS o fgsea (al menos una)"),
                    bi("Both KS and fgsea","KS y fgsea (ambas)"))))),
              selectInput("combined_layout",bi("Comparison","Comparación"),
                setNames(c("pair","primary"),c(bi("Two panels","Dos paneles"),
                  bi("Primary axis only","Solo eje principal"))))),
            conditionalPanel("input.lsea_type == 'bubble_ks' || (input.lsea_type == 'bubble_combined' && input.combined_layout == 'pair')",
              selectInput("ks_metric",bi("KS panel","Gráfico KS"),
                setNames(c("g","D"),c(bi("Hedges' g (signed)","g de Hedges (con signo)"),
                  bi("KS D (unsigned)","D de KS (sin signo)"))))),
            uiOutput("bubble_help"),
            conditionalPanel("input.lsea_type == 'bubble_combined'",
              sliderInput("combined_size",bi("Legend symbol size","Tamaño del símbolo en la leyenda"),2,8,4.5,.5))),
          checkboxInput("lsea_show_unknown",
                        tr("Show Unknown / Unclassified"), FALSE),
          conditionalPanel(
            "input.lsea_type == 'dist' || input.lsea_type == 'dist_sig'",
            conditionalPanel("output.has_camera_dual",
              radioButtons("box_mode",bi("Highlight by","Resaltar por"),
                setNames(c("primary","comparison"),c(bi("Primary test (CAMERA)","Prueba principal (CAMERA)"),
                bi("Compare KS and fgsea","Comparar KS y fgsea"))),selected="primary")),
            conditionalPanel("output.has_dual && (!output.has_camera_dual || input.box_mode == 'comparison')",
              radioButtons("box_rule",bi("Highlight boxes","Resaltar cajas"),
                choices=dist_rules(data.frame(Concordance=character()),"fgsea",lang=="es") |> 
                  (function(x) setNames(names(x),unname(x)))(),selected="both"),
              helpText(bi("KS and fgsea each include all sets significant in that test. Both requires significance in each test.",
                          "KS y fgsea incluyen todos los conjuntos significativos en la prueba elegida. Ambas exige significación en las dos."))),
            helpText(bi("Highlighting changes the figure only. The primary test stays the same.",
                       "El resaltado solo cambia la figura. La prueba principal se mantiene.")),
            sliderInput("key_size",bi("Legend point size","Tamaño en la leyenda"),1,7,3.3,.1,ticks=FALSE),
            sliderInput("dot_size",bi("Lipid point size","Tamaño de los puntos"),.4,5,1.3,.1,ticks=FALSE),
            colour_field("sig_border",bi("Highlight border","Borde del resaltado"),"#000000"),
            colour_field("sig_fill",bi("Highlight fill","Relleno del resaltado"),"#FFF0CF")
          ),
          conditionalPanel(
            "/^(bubble|dist)/.test(input.lsea_type) && input.lsea_type != 'bubble_combined'",
            sliderInput("l_label_gap", tr("Label distance"), min = 0, max = 0.6,
                        value = 0.15, step = 0.03, ticks = FALSE)
          ),
          hr(),
          plot_style_ui("l")
        ),
        uiOutput("lsea_reading", `aria-live`="polite"),
        div(style = "overflow:auto;", uiOutput("lsea_plot_ui")),
        div(class = "mt-2",
            downloadButton("dl_lsea", tr("Download this plot"),
                           class = "btn-primary"))
      )
    ),
    nav_panel(
      tr("Chain plots"), icon = icon_or_null("bar-chart-steps"),
      layout_sidebar(
        sidebar = sidebar(
          title = tr("Plot settings"), width = 320, open = "open",
          selectInput("chain_level",bi("Resolution","Resolución"),setNames(c("molecular","species"),c(bi("Individual chains","Cadenas individuales"),bi("Sum composition","Composición suma")))),
          radioButtons("chain_type", tr("Analysis"),
                       stats::setNames(
                         c("tile", "trend_length", "trend_unsat"),
                         c(tr("Unified: Chain Unsaturation × Chain Length"),
                           tr("Chain Length Trend: Chain Length × FC"),
                           tr("Chain Unsaturation Trend: Chain Unsaturation × FC"))),
                       selected = "tile"),
          selectInput("chain_class", tr("Lipid class"), choices = NULL),
          checkboxInput("compare",bi("Compare two classes","Comparar dos clases"),FALSE),
          conditionalPanel("input.compare",
            selectInput("second_class",bi("Second lipid class","Segunda clase lipídica"),NULL),
            helpText(bi("Shared axes. Blank cells can be unobserved or filtered out. Each class has its own trend test.",
              "Ejes compartidos. Las celdas vacías pueden estar sin datos o filtradas. Cada clase tiene su prueba de tendencia."))),
          tags$hr(),
          conditionalPanel(
            "input.chain_type == 'tile'",
            conditionalPanel("input.chain_level == 'molecular'",
              selectInput("coverage_target",bi("Chain coverage","Cobertura de cadenas"),
                setNames(c("100","99","95","90","custom"),c("100%","99%","95%","90%",bi("Custom","Personalizada"))),
                selected="100"),
              conditionalPanel("input.coverage_target == 'custom'",
                numericInput("coverage_custom",bi("Target (%)","Objetivo (%)"),95,min=.01,max=100,step=.01)),
              selectInput("coverage_basis",bi("Coverage based on","Calcular cobertura por"),
                setNames(c("frequency","abundance"),c(bi("Chain frequency","Frecuencia de cadenas"),
                  bi("Lipid abundance","Abundancia lipídica")))),
              uiOutput("coverage_status"),
              div(class="text-muted small mb-2",bi(
                "Each class keeps all ties at the cutoff. This filter only changes the heatmap.",
                "Se conservan los empates en cada clase. El filtro solo modifica el mapa de calor.")),
              conditionalPanel("input.coverage_basis == 'abundance'",
                helpText(bi("Each chain occurrence contributes its lipid's relative signal. Cell averaging is independent.",
                  "Cada aparición aporta la señal relativa de su lípido. La media de la celda se elige por separado."))),
              tags$hr()),
            selectInput("weight",bi("Cell mean","Media por celda"),setNames(c("none","abundance"),c(bi("Arithmetic","Aritmética"),bi("Abundance-weighted","Ponderada por abundancia")))),
            conditionalPanel("input.weight == 'none'",helpText(bi(
              "Each chain occurrence has equal weight. A repeated chain in a TG counts twice if it occurs twice.",
              "Cada aparición pesa igual. Si una cadena aparece dos veces en un TG, contribuye dos veces."))),
            conditionalPanel("input.weight == 'abundance'",helpText(bi(
              "Each occurrence uses its lipid’s abundance. Strong signals can dominate. Check the subtitle for the weights used.",
              "Cada aparición se pondera por la abundancia del lípido. Las señales altas pueden dominar. Revisa los pesos en el subtítulo."))),
            selectInput("palette",bi("Color scale","Escala de color"),c("easyLSEA","Classic","Viridis","Custom")),
            conditionalPanel("input.palette == 'Custom'",
              colour_field("lo",bi("Decrease","Disminución"),"#2166AC"),
              colour_field("mid",bi("Zero","Cero"),"#FFFFFF"),
              colour_field("hi",bi("Increase","Aumento"),"#B2182B")),
            conditionalPanel("input.palette != 'easyLSEA'",numericInput("limit",bi("Symmetric limit (0 = auto)","Límite simétrico (0 = auto)"),0,min=0,step=.1)),
            selectInput("c_tilelabel", tr("Cell text"),
                        stats::setNames(
                          c("both", "n", "sig", "none"),
                          c(tr("Count + significant"), tr("Count only"),
                            tr("Significant only"), tr("None"))),
                        selected = "both"),
            selectInput("c_tile_col", tr("Number color"),
                        stats::setNames(
                          c("auto", "white", "black", "outline"),
                          c(tr("Auto (contrast with fill)"), tr("White"),
                            tr("Black"), tr("Black + white outline"))),
                        selected = "auto"),
            div(class = "text-muted small",
                tr("Auto picks white or black per cell from the tile's darkness."))
          ),
          conditionalPanel(
            "input.chain_type != 'tile'",
            checkboxInput("weighted_curve",bi("Weight curve by lipid count per position","Ponderar por número de lípidos por posición"),TRUE),
            sliderInput("trend_key",bi("Legend point size","Tamaño en la leyenda"),1,7,3.3,.1,ticks=FALSE),
            sliderInput("trend_dot",bi("Lipid point size","Tamaño de los puntos"),.4,5,1.8,.1,ticks=FALSE),
            helpText(bi("Curve and ribbon are descriptive. See Structure & QC for permutation tests.","Curva y banda descriptivas. Consulta las permutaciones en Estructura y QC.")),
            radioButtons("c_smooth", tr("Smoothing"),
                         stats::setNames(c("loess", "lm"),
                                         c(tr("loess (curve)"), tr("lm (line)"))),
                         selected = "loess", inline = TRUE),
            uiOutput("curve_note"),
            conditionalPanel(
              "input.c_smooth == 'loess'",
              sliderInput("c_span", tr("loess span"), 0.3, 1.2, 0.75, 0.05)
            ),
            checkboxInput("c_se", tr("Show 95% CI ribbon"), TRUE),
            checkboxInput("c_points", tr("Show individual lipids"), TRUE),
            radioButtons("c_trend", tr("Trend statistic"),
                         stats::setNames(c("spearman", "lm", "none"),
                                         c(tr("Spearman"), tr("Linear (lm)"),
                                           tr("None"))),
                         selected = "spearman", inline = TRUE)
          ),
          tags$hr(),
          plot_style_ui("c")
        ),
        div(style = "overflow:auto;", uiOutput("chain_plot_ui")),
        div(class = "mt-2",
            downloadButton("dl_chain", tr("Download this plot"),
                           class = "btn-primary"))
      )
    ),

    nav_panel(
      tr("Volcano"), icon = icon("volcano"),
      layout_sidebar(
        sidebar = sidebar(
          title = tr("Volcano settings"), width = 300, open = "open",
          selectInput("v_fc", tr("log2FC column"), choices = NULL),
          radioButtons("v_metric", tr("Significance metric"),
                       stats::setNames(c("fdr", "raw"),
                                       c(tr("FDR / adj. p-value"),
                                         tr("Raw p-value"))),
                       selected = "fdr"),
          selectInput("v_sigcol", tr("Significance column"), choices = NULL),
          hr(),
          numericInput("v_fc_cut", tr("Fold-change cutoff (FC)"), 2,
                       min = 1, step = 0.25),
          div(class = "text-muted small mb-2",
              textOutput("v_fc_note", inline = TRUE)),
          numericInput("v_sig_cut", tr("Cutoff (p / FDR)"), 0.05,
                       min = 0, max = 1, step = 0.005),
          numericInput("v_nlab", tr("Label top N hits"), 10, min = 0, step = 1),
          numericInput("v_psize", tr("Point size"), 3, min = 0.5, step = 0.1),
          sliderInput("v_alpha", tr("Point opacity"), 0.2, 1, 0.85, 0.05),
          checkboxInput("v_lines", tr("Show threshold lines"), TRUE),
          sliderInput("dash_lwd", tr("Dashed line width"), 0.2, 2, 1, 0.1),
          colour_field("dash_col", tr("Dashed line color"), "#8C8C8C"),
          hr(),
          radioButtons("v_colour_by", tr("Color points by"),
                       stats::setNames(c("sig", "annotation"),
                                       c(tr("Significance (Up/Down/NS)"),
                                         tr("Lipid annotation (explore)"))),
                       selected = "sig"),
          conditionalPanel(
            "input.v_colour_by == 'annotation'",
            selectInput("v_annlevel", tr("Annotation level"),
                        stats::setNames(
                          c("LipidClass", "LipidCategory_LMAPS", "LipidCategory"),
                          c(tr("Lipid class"), tr("LIPID MAPS category"),
                            tr("Functional category"))),
                        selected = "LipidClass"),
            selectizeInput("v_keep", tr("Show groups (empty = all)"),
                           choices = NULL, multiple = TRUE),
            div(class = "text-muted small",
                tr("Groups come from easyLSEA's annotate_lipids()."))
          ),
          conditionalPanel(
            "input.v_colour_by == 'sig'",
            colour_field("v_up", tr("Up color"), BRAND$primary),
            colour_field("v_down", tr("Down color"), BRAND$secondary),
            colour_field("v_ns", tr("Non-sig. color"), "#B0B0B0")
          ),
          hr(),
          plot_style_ui("v")
        ),
        p(class = "text-muted",
          tr("Drawn straight from your uploaded (e.g. limma) table. No need to run the LSEA pipeline first.")),
        div(style = "overflow:auto;", uiOutput("volcano_plot_ui")),
        div(class = "mt-2",
            downloadButton("dl_volcano", tr("Download volcano"),
                           class = "btn-primary"))
      )
    ),

    nav_panel(
      tr("Composition"), icon = icon_or_null("bar-chart"),
      layout_sidebar(
        sidebar = sidebar(
          title = tr("Composition settings"), width = 320, open = "open",
          radioButtons("comp_metric", tr("Show"),
                       stats::setNames(c("count", "abundance"),
                                       c(tr("Species count (diversity)"),
                                         tr("Abundance (AveExpr)"))),
                       selected = "count"),
          selectInput("comp_level", tr("Group by"),
                      stats::setNames(
                        c("LipidClass", "LipidCategory_LMAPS", "LipidCategory"),
                        c(tr("Lipid class"), tr("LIPID MAPS category"),
                          tr("Functional category"))),
                      selected = "LipidClass"),
          checkboxInput("comp_show_unknown",
                        tr("Show Unknown / Unclassified"), FALSE),
          colour_field("comp_bar_col", tr("Bar color"), BRAND$primary),
          sliderInput("comp_label_gap", tr("Label distance"), min = 0, max = 1.5,
                      value = 0.3, step = 0.1, ticks = FALSE),
          conditionalPanel(
            "input.comp_metric == 'abundance'",
            selectInput("abund_col", tr("Abundance column (AveExpr)"),
                        choices = NULL),
            checkboxInput("abund_log", tr("Values are log2 (back-transform)"), TRUE),
            radioButtons("abund_view", tr("View"),
                         stats::setNames(c("per_group", "top_lipids"),
                                         c(tr("Relative abundance per group"),
                                           tr("Top N most abundant lipids"))),
                         selected = "per_group"),
            conditionalPanel(
              "input.abund_view == 'top_lipids'",
              numericInput("comp_topn", tr("Top N"), 20, min = 5, step = 5)
            ),
            div(class = "text-muted small",
                tr("Relative abundance from the MS signal (e.g. limma AveExpr) · a within-dataset proportion, not an absolute concentration."))
          ),
          hr(),
          plot_style_ui("comp")
        ),
        p(class = "text-muted",
          "Descriptive view of the measured lipidome · built from the ",
          "annotation, independent of the enrichment."),
        div(style = "overflow:auto;", uiOutput("comp_plot_ui")),
        div(class = "mt-2",
            downloadButton("dl_comp", tr("Download this plot"),
                           class = "btn-primary"))
      )
    ),

    nav_panel(
      tr("Annotation"), icon = icon_or_null("tags"),
      p(tr("Unified per-chain table: each lipid's annotation (class, LIPID MAPS & functional category, from"), " ",
        tags$code("annotate_lipids()"), " ",
        tr("joined with its acyl-chain breakdown (from"), " ",
        tags$code("parse_lipid_chains()"), " ",
        tr(") · one row per fatty-acyl chain, with sn position, carbons and double bonds. Built straight from your uploaded table.")),
      div(
        class = "mb-3",
        downloadButton("dl_unified", tr("Download unified table (CSV)"),
                       class = "btn-primary"),
        downloadButton("dl_annot", tr("Download per-lipid annotation (CSV)"),
                       class = "btn-outline-primary ms-2")
      ),
      h6(tr("Unified table (preview)")),
      DT::DTOutput("annot_tbl", fill = FALSE)
    ),

    nav_panel(
      bi("R code","Código R"),icon=icon_or_null("code"),
      div(style="max-width:1040px;margin:0 auto;padding:8px 0",
        h4(bi("Reproduce your analysis","Reproduce tu análisis")),
        conditionalPanel("!output.replay_ready",
          div(class="alert alert-info",bi("Select your data and run the analysis. After changing analysis settings, run it again to update the code.",
            "Selecciona los datos y ejecuta el análisis. Si cambias sus parámetros, vuelve a ejecutarlo para actualizar el código."))),
        conditionalPanel("output.replay_ready",
          p(bi("Download and extract the ZIP. In RStudio, set the extracted folder as your working directory and run reproduce.R with easyLSEA 0.3.1.",
               "Descarga y extrae el ZIP. En RStudio, usa la carpeta extraída como directorio de trabajo y ejecuta reproduce.R con easyLSEA 0.3.1.")),
          div(class="d-flex flex-wrap gap-2 align-items-center mb-2",
            downloadButton("replay_zip",bi("Code and inputs (.zip)","Código y datos (.zip)"),class="btn-primary"),
            downloadButton("replay_script","reproduce.R"),
            tags$button(type="button",class="btn btn-outline-secondary",id="copy_code",
              `data-done`=bi("Copied","Copiado"),`data-manual`=bi("Press Ctrl+C or Cmd+C","Pulsa Ctrl+C o Cmd+C"),
              onclick="const b=this, el=document.getElementById('replay_code'), msg=document.getElementById('copy_feedback');
                const manual=()=>{const r=document.createRange();r.selectNodeContents(el);const sel=window.getSelection();sel.removeAllRanges();sel.addRange(r);msg.textContent=b.dataset.manual};
                if(navigator.clipboard && navigator.clipboard.writeText){navigator.clipboard.writeText(el.textContent).then(()=>{msg.textContent=b.dataset.done;setTimeout(()=>msg.textContent='',2500)}).catch(manual)}else{manual()}",
              bi("Copy code","Copiar código")),
            span(id="copy_feedback",role="status",class="small")),
          div(class="alert alert-warning py-2",bi(
            "The script needs analysis_inputs.rds from the ZIP. This file contains your input data. Keep it private.",
            "El script necesita analysis_inputs.rds del ZIP. Este archivo contiene tus datos de entrada. Mantenlo privado.")),
          div(style="max-height:52vh;overflow:auto;border-radius:10px",verbatimTextOutput("replay_code")),
          p(class="text-muted small mt-2",bi(
            "This code repeats the statistical analysis. Use Export to save the customized Shiny figures and display settings.",
            "Este código reproduce el análisis estadístico. Usa Exportar para guardar las figuras personalizadas y los ajustes de visualización."))))
    ),

    nav_panel(
      tr("Export"), icon = icon_or_null("download"),
      p(tr("Download a timestamped results bundle produced by"), " ",
        tags$code("export_lsea()"), "."),
      checkboxGroupInput("export_fmt", tr("Formats"),
                         stats::setNames(
                           c("csv", "excel", "pdf", "png", "html"),
                           c(tr("CSV tables"), tr("Excel workbook"),
                             tr("PDF plots"), tr("PNG plots"),
                             tr("HTML report"))),
                         selected = c("csv", "pdf"), inline = TRUE),
      div(class="alert alert-warning",bi("The ZIP includes input data and a script to repeat the analysis. PNG and PDF save the selected views. Keep the archive private.",
      "El ZIP incluye datos de entrada y un script para repetir el análisis. PNG y PDF guardan las vistas seleccionadas. Mantén el archivo privado.")),
      uiOutput("export_notes"),
      downloadButton("download_bundle", tr("Download results (.zip)"),
                     class = "btn-primary")
    ),

    nav_panel(
      tr("Cite"), icon = icon_or_null("quote"),
      h5(tr("How to cite easyLSEA")),
      p(tr("If you find"), " ", tags$b("easyLSEA"), " ",
        tr("useful for your research, please cite it as follows:")),
      h6(tr("Reference")),
      tags$blockquote(
        class = "blockquote",
        "Guardamino Ojeda, D. (2026). easyLSEA: Structure-Aware Lipid Set Enrichment Analysis. GitHub: ",
        tags$a(href = "https://github.com/DavidGO464/easyLSEA",
               target = "_blank", rel = "noopener",
               "https://github.com/DavidGO464/easyLSEA"),
        ". DOI: ",
        tags$a(href = "https://doi.org/10.32614/CRAN.package.easyLSEA",
               target = "_blank", rel = "noopener",
               "10.32614/CRAN.package.easyLSEA")
      ),
      h6(tr("BibTeX")),
      tags$pre(
"@misc{easyLSEA,
  title  = {easyLSEA: Structure-Aware Lipid Set Enrichment Analysis},
  author = {Guardamino Ojeda, David},
  year   = {2026},
  doi    = {10.32614/CRAN.package.easyLSEA},
  url    = {https://github.com/DavidGO464/easyLSEA},
}"
      ),
      h6(tr("Underlying methods")),
      tags$ul(
        tags$li(tags$a(href="https://doi.org/10.1093/nar/gks461",target="_blank",rel="noopener noreferrer",
                       "Wu & Smyth (2012). Camera. Nucleic Acids Research. doi:10.1093/nar/gks461")),
        tags$li("Subramanian et al. (2005) PNAS. doi:10.1073/pnas.0506580102 ",
                tr("· gene set enrichment analysis (KS-based).")),
        tags$li("Korotkevich et al. (2021) bioRxiv. doi:10.1101/060012 ",
                tr("· fast gene set enrichment analysis (fgsea)."))
      ),
      tags$p(class = "text-muted small",
             tr("Source & issues:"), " ",
             tags$a(href = "https://github.com/DavidGO464/easyLSEA",
                    target = "_blank", rel = "noopener",
                    "github.com/DavidGO464/easyLSEA"))
    )
  )
  )
}

# -----------------------------------------------------------------------------
# Server
# -----------------------------------------------------------------------------
server <- function(input, output, session) {

  # Language switch: reload the app under ?lang= so the whole UI rebuilds in
  tr <- function(x) translate(x,input$lang %||% "en")
  # the chosen language (reliable full translation; resets the current run).
  if (HAS_I18N) observeEvent(input$lang, {
    cur <- shiny::parseQueryString(session$clientData$url_search)$lang %||% "en"
    if (!identical(input$lang, cur)) {
      updateQueryString(paste0("?lang=", input$lang), mode = "replace")
      session$reload()
    }
  }, ignoreInit = TRUE)

  # --- Plot helpers (defined first so all sections can use them) ----------
  # Read the per-plot appearance settings for a tab (prefix "l"/"c"/"v").
  style_of <- function(p) {
    gv <- function(s, d) input[[paste0(p, s)]] %||% d
    list(
      tab = p,
      width    = gv("_width", 800) * if(p=="c" && isTRUE(input$compare)) 2 else 1,
      height   = gv("_height", 560),
      font     = gv("_font", 13),
      title    = gv("_title", 16),
      titlepos = gv("_titlepos", "tl"),
      titlecol = gv("_titlecol", BRAND$ink),
      subtitle = gv("_subtitle", 12),
      bold     = isTRUE(input[[paste0(p, "_bold")]]),
      show_labels = if (is.null(input[[paste0(p, "_show_labels")]])) TRUE
                    else isTRUE(input[[paste0(p, "_show_labels")]]),
      label_size = gv("_label_size", 4),
      label_angle = gv("_label_angle", 0),
      label_bold = isTRUE(input[[paste0(p, "_label_bold")]])
    )
  }
  # Apply theme + per-plot font/label settings to a package ggplot.
  # tiles_mode != NULL routes label handling through style_tiles (contrast).
  # Replace the ratio-looking " / " in case/reference labels with " vs ".
  relabel_vs <- function(g) {
    tryCatch({
      for (k in c("x", "y", "title", "subtitle", "caption")) {
        v <- g$labels[[k]]
        if (is.character(v) && length(v) == 1)
          g$labels[[k]] <- gsub("[\u2013\u2014]", "·", gsub(" / ", " vs ", v, fixed = TRUE))
      }
      g
    }, error = function(e) g)
  }
  apply_theme <- function(g,tab="v"){
    nm <- input[[paste0(tab,"_theme")]] %||% "inherit"
    if(nm=="inherit") nm <- input$plot_theme %||% "easyLSEA"
    fn <- switch(nm,Classic=ggplot2::theme_classic,Minimal=ggplot2::theme_minimal,
                 Light=ggplot2::theme_light,Dark=ggplot2::theme_dark,BW=ggplot2::theme_bw)
    if(is.null(fn)) return(g)
    old <- g$theme
    keep <- intersect(names(old),c("text","axis.text","axis.text.x","axis.text.y","axis.title.x","axis.title.y","legend.text","legend.title","plot.title","plot.subtitle","plot.caption","legend.position","plot.title.position","strip.text","strip.background","legend.key.height"))
    th <- fn()
    for(k in keep) th[[k]] <- old[[k]]
    if(identical(input$mode,"dark")){
       th <- th + ggplot2::theme(panel.background=ggplot2::element_rect(fill="#0b1220"),plot.background=ggplot2::element_rect(fill="#0b1220"),legend.background=ggplot2::element_rect(fill="#0b1220"),axis.line=ggplot2::element_line(colour="white"))
    }
    g + th
  }
  themed <- function(g, st, tiles_mode = NULL, recenter = FALSE) {
    g <- relabel_vs(g)
    if (isTRUE(input$style_plots))
      g <- brand_gg(g, input$primary %||% BRAND$primary,
                      input$mode %||% "light",
                      base_size = st$font, bold = st$bold,
                      title_size = st$title, subtitle_size = st$subtitle,
                      title_pos = st$titlepos, title_col = st$titlecol)
    g <- apply_theme(g,st$tab)
    if (is.null(tiles_mode))
      tweak_text(g, size = st$label_size, bold = st$label_bold,
                 show = st$show_labels, angle = st$label_angle,
                 recenter = recenter)
    else
      style_tiles(g, size = st$label_size, bold = st$label_bold,
                  show = st$show_labels, mode = tiles_mode)
  }
  # Save any ggplot honouring the plot's width/height and PNG/PDF format.
  save_plot <- function(file,g,st,fmt=input$dl_format %||% "png"){

    w_in <- max(3, (st$width  %||% 800) / 96)
    h_in <- max(3, (st$height %||% 560) / 96)
    bg   <- if (identical(input$mode, "dark")) "#0b1220" else "white"
    ggplot2::ggsave(file, g, device = fmt, width = w_in, height = h_in,
                    dpi = as.numeric(input$dpi %||% 300), bg = bg, limitsize = FALSE)
  }
  ext <- function() input$dl_format %||% "png"

  # Two physical pixels per CSS pixel, with the same dimensions as export.
  preview <- function(plot_fn,id) renderImage({
    g <- plot_fn()
    req(g)
    st <- style_of(id)
    path <- tempfile(fileext=".png")
    bg <- if(identical(input$mode,"dark")) "#0b1220" else "white"
    device <- if(requireNamespace("ragg",quietly=TRUE)) {
      function(filename,width,height,bg,...) ragg::agg_png(filename,width=width,height=height,
        units="in",res=192,background=bg)
    } else "png"
    ggplot2::ggsave(path,g,device=device,width=st$width/96,height=st$height/96,
                    units="in",dpi=192,bg=bg)
    list(src=path,contentType="image/png",width=st$width,height=st$height,
         alt=as.character(g$labels$title %||% "easyLSEA"))
  },deleteFile=TRUE)

  # Container that reserves the plot's chosen on-screen width/height, so the
  # download button always sits below (never over) the figure.
  plot_box <- function(plot_id, p) renderUI({
    st <- style_of(p)
    if(p=="c" && isTRUE(input$compare))
      return(div(class="chain-pair",imageOutput(plot_id,width="100%",height="auto")))
    imageOutput(plot_id,
               width  = paste0(st$width,  "px"),
               height = paste0(st$height, "px"))
  })

  # Register a "reset plot settings" handler for a style prefix.
  register_reset <- function(p) {
    force(p)   # bind p now, not lazily (avoids all observers seeing the last p)
    observeEvent(input[[paste0(p, "_reset")]], {
      if(p=="l") updateSliderInput(session,"dist_size",value=2.5)
      updateSelectInput(session,paste0(p,"_theme"),selected="inherit")
      if(p=="c"){
        updateSliderInput(session,"trend_key",value=3.3)
        updateSliderInput(session,"trend_dot",value=1.8)
      }
      d <- PLOT_STYLE_DEFAULTS
      updateSliderInput(session, paste0(p, "_width"), value = d$width)
      updateSliderInput(session, paste0(p, "_height"), value = d$height)
      updateSliderInput(session, paste0(p, "_font"), value = d$font)
      updateSliderInput(session, paste0(p, "_title"), value = d$title)
      updateSelectInput(session, paste0(p, "_titlepos"), selected = d$titlepos)
      updateSliderInput(session, paste0(p, "_subtitle"), value = d$subtitle)
      updateCheckboxInput(session, paste0(p, "_bold"), value = d$bold)
      updateCheckboxInput(session, paste0(p, "_show_labels"),
                          value = d$show_labels)
      updateSliderInput(session, paste0(p, "_label_size"), value = d$label_size)
      updateSliderInput(session, paste0(p, "_label_angle"), value = d$label_angle)
      updateCheckboxInput(session, paste0(p, "_label_bold"), value = d$label_bold)
      cpick <- has_pkg("colourpicker")
      if (cpick)
        colourpicker::updateColourInput(session, paste0(p, "_titlecol"),
                                        value = BRAND$ink)
      # Per-tab extras (appearance + the tab's own plot options).
      if (identical(p, "l")) {
        updateRadioButtons(session,"box_rule",selected="both")
        updateRadioButtons(session,"box_mode",selected="primary")
        updateSliderInput(session,"combined_size",value=4.5)
        updateRadioButtons(session,"bubble_scope",selected="all")
        updateSelectInput(session,"combined_rule",selected="primary")
        updateSelectInput(session,"combined_layout",selected="pair")
        updateSelectInput(session,"ks_metric",selected="g")
        updateSliderInput(session,"dot_size",value=1.3)
        updateSliderInput(session,"key_size",value=3.3)
        if(cpick){
          colourpicker::updateColourInput(session,"sig_border",value="#000000")
          colourpicker::updateColourInput(session,"sig_fill",value="#FFF0CF")
        } else session$sendCustomMessage("resetBoxes",TRUE)
        updateSliderInput(session, "l_label_gap", value = 0.15)
        updateCheckboxInput(session, "lsea_show_unknown", value = FALSE)
      } else if (identical(p, "comp")) {
        updateSliderInput(session, "comp_label_gap", value = 0.3)
        updateCheckboxInput(session, "comp_show_unknown", value = FALSE)
        if (cpick)
          colourpicker::updateColourInput(session, "comp_bar_col",
                                          value = BRAND$primary)
      } else if (identical(p, "c")) {
        updateSelectInput(session, "c_tile_col", selected = "auto")
        updateSelectInput(session,"weight",selected="none")
        updateSelectInput(session,"coverage_target",selected="100")
        updateSelectInput(session,"coverage_basis",selected="frequency")
        updateNumericInput(session,"coverage_custom",value=95)
      } else if (identical(p, "v")) {
        # Appearance
        updateNumericInput(session, "v_psize", value = 3)
        updateSliderInput(session, "v_alpha", value = 0.85)
        updateSliderInput(session, "dash_lwd", value = 1)
        if (cpick) {
          colourpicker::updateColourInput(session, "v_up", value = BRAND$primary)
          colourpicker::updateColourInput(session, "v_down", value = BRAND$secondary)
          colourpicker::updateColourInput(session, "v_ns", value = "#B0B0B0")
          colourpicker::updateColourInput(session, "dash_col", value = "#8C8C8C")
        }
        # Plot options / selections
        updateRadioButtons(session, "v_colour_by", selected = "sig")
        updateSelectInput(session, "v_annlevel", selected = "LipidClass")
        updateSelectizeInput(session, "v_keep", selected = character(0))
        updateRadioButtons(session, "v_metric", selected = "fdr")
        updateNumericInput(session, "v_fc_cut", value = 2)
        updateNumericInput(session, "v_sig_cut", value = 0.05)
        updateNumericInput(session, "v_nlab", value = 10)
        updateCheckboxInput(session, "v_lines", value = TRUE)
      }
    }, ignoreInit = TRUE)
  }
  for (pfx in c("l", "c", "v", "comp")) register_reset(pfx)

  # --- Live theming -------------------------------------------------------
  # The initial theme is already set by page_sidebar(theme = make_theme()), so
  # we only re-theme when the user actually changes an Appearance control
  # (ignoreInit = TRUE). Wrapped in tryCatch so a theming hiccup never crashes
  # the whole app.
  observeEvent(
    list(input$primary, input$secondary, input$font,
         input$base_size, input$mode),
    {
      tryCatch(
        session$setCurrentTheme(
          make_theme(
            primary   = input$primary   %||% BRAND$primary,
            secondary = input$secondary %||% BRAND$secondary,
            font      = input$font      %||% "Inter",
            base_size = input$base_size %||% 15,
            mode      = input$mode      %||% "light"
          )
        ),
        error = function(e) warning("Theme update skipped: ", conditionMessage(e))
      )
    },
    ignoreInit = TRUE
  )

  # Full restart: reload the app to a clean state (clears data + results).
  observeEvent(input$reset_all, {
    showNotification(tr("Starting over…"), duration = 2, type = "message")
    session$reload()
  })

  observeEvent(input$reset_theme, {
    updateSelectInput(session,"plot_theme",selected="easyLSEA")
    updateSelectInput(session,"palette",selected="easyLSEA")
    updateRadioButtons(session, "mode", selected = "light")
    updateSelectInput(session, "font", selected = "Inter")
    updateSliderInput(session, "base_size", value = 15)
    if (has_pkg("colourpicker")) {
      colourpicker::updateColourInput(session, "primary", value = BRAND$primary)
      colourpicker::updateColourInput(session, "secondary", value = BRAND$secondary)
    }
  })

  # --- Data ---------------------------------------------------------------
  # Wait for an explicit choice and any files needed by that input type.
  source_hint <- reactive({
    switch(input$data_source %||% "",
      example =, example2 =, demo = "",
      upload = if (isTruthy(input$file)) "" else tr("Upload a differential table to continue."),
      matrix = if (isTruthy(input$matrix_csv) && isTruthy(input$groups)) "" else
        tr("Upload both the abundance matrix and the sample metadata."),
      tr("Choose an input under Data to get started."))
  })
  output$source_hint <- renderText(source_hint())
  observe({
    updateActionButton(session, "run", disabled = nzchar(source_hint()))
  })

  raw_data <- reactive({
    req(input$data_source)
    if(isTRUE(matrix_mode())) { fit <- safe_result(); req(fit); return(fit$input$data[,c("Molecule","logFC","AveExpr","t","P.Value","adj.P.Val","B")]) }
    if (input$data_source %in% c("example", "example2")) {
      # Read the public lipidr contrasts from the pinned easyLSEA release.
      first <- identical(input$data_source, "example")
      filename <- if (first) "lipidr_example1.csv" else "lipidr_example2.csv"
      path <- system.file("extdata", filename, package="easyLSEA", mustWork=TRUE)
      tab <- utils::read.csv(path, stringsAsFactors=FALSE, check.names=FALSE)
      if (first) tab <- tab[c("Molecule","logFC","AveExpr","t","P.Value","adj.P.Val","B")]
      return(tab)
    }
    req(identical(input$data_source, "upload"), input$file)
    utils::read.csv(input$file$datapath, header = isTRUE(input$header),
                    sep = input$sep, stringsAsFactors = FALSE,
                    check.names = FALSE)
  })

  observeEvent(raw_data(), {
    cols <- names(raw_data())
    guess <- function(cands, pool) {
      hit <- pool[tolower(pool) %in% tolower(cands)]
      if (length(hit)) hit[1] else pool[1]
    }
    updateSelectInput(session, "lipid_col", choices = cols,
                      selected = guess(c("LipidName", "Lipid", "Molecule", "name"), cols))
    updateSelectInput(session, "fc_col", choices = cols,
                      selected = guess(c("logFC", "log2FC", "FC"), cols))
    updateSelectInput(session, "pval_col", choices = c("(none)", cols),
                      selected = guess(c("P.Value", "pvalue", "p"),
                                       c("(none)", cols)))
    # Confidence-rank column: user picks it explicitly, or "(none)".
    has_conf <- "Confidence_rank" %in% cols
    conf_choices <- stats::setNames(
      c("__none__", cols),
      c(tr("(none · analyze all lipids)"), cols))
    updateSelectInput(session, "conf_col", choices = conf_choices,
                      selected = if (has_conf) "Confidence_rank" else "__none__")
  }, ignoreInit = FALSE)

  output$conf_note <- renderUI({
    cc <- input$conf_col %||% "__none__"
    if (identical(cc, "__none__"))
      div(class = "text-muted small",
          tr("No confidence column → all lipids included in chain analysis."))
    else
      div(class = "text-muted small",
          sprintf(tr("Filtering chain analysis by “%s” at rank ≥ %s."),
                  cc, input$min_rank %||% "E"))
  })

  # Apply the confidence-rank choice: rename the chosen column to the name the
  # package expects ("Confidence_rank"), or remove it so all lipids are kept.
  prepared_data <- reactive({
    df <- raw_data()
    cc <- input$conf_col %||% "__none__"
    if (!identical(cc, "__none__") && cc %in% names(df)) {
      df$Confidence_rank <- df[[cc]]
    } else if ("Confidence_rank" %in% names(df)) {
      df$Confidence_rank <- NULL
    }
    df
  })

  output$preview_tbl <- DT::renderDT({
    DT::datatable(head(raw_data(), 50), rownames = FALSE,
                  options = list(scrollX = TRUE, pageLength = 10))
  })

  # Technical summary (only after a run) and input preview (only once data is
  # chosen) · keeps the welcome screen clean until the user engages.
  output$overview_tail <- renderUI({
    res <- safe_result()
    df  <- tryCatch(raw_data(), error = function(e) NULL)
    tagList(
      if (!is.null(res)) tags$details(
        class = "mt-3",
        tags$summary(class = "text-muted", tr("Technical summary (raw print)")),
        verbatimTextOutput("summary_txt")),
      if (!is.null(df) && nrow(df)) tagList(
        h5(class = "mt-3", tr("Input preview")),
        DT::DTOutput("preview_tbl", fill = FALSE))
    )
  })

  # --- Volcano column mapping --------------------------------------------
  guess_col <- function(cands, pool) {
    hit <- pool[tolower(pool) %in% tolower(cands)]
    if (length(hit)) hit[1] else pool[1]
  }
  observeEvent(raw_data(), {
    cols <- names(raw_data())
    updateSelectInput(session, "v_fc", choices = cols,
                      selected = guess_col(c("logFC", "log2FC", "FC"), cols))
    sel <- if (identical(input$v_metric, "raw"))
      guess_col(c("P.Value", "pvalue", "p"), cols)
    else guess_col(c("adj.P.Val", "FDR", "padj", "adj.pval"), cols)
    updateSelectInput(session, "v_sigcol", choices = cols, selected = sel)
  }, ignoreInit = FALSE)

  # Annotate lipids (class + LIPID MAPS + functional categories) for colouring.
  annotated <- reactive({
    df <- prepared_data(); req(input$lipid_col %in% names(df))
    tryCatch(
      easyLSEA::annotate_lipids(df, lipid_col = input$lipid_col,
                                verbose = FALSE),
      error = function(e) {
        showNotification(paste(tr("Annotation:"), conditionMessage(e)),
                         type = "warning")
        df
      }
    )
  })

  # Populate the group filter from the chosen annotation level.
  observeEvent(list(annotated(), input$v_annlevel), {
    lvl <- input$v_annlevel %||% "LipidClass"
    ann <- annotated()
    grp <- if (lvl %in% names(ann)) sort(unique(as.character(ann[[lvl]]))) else character(0)
    updateSelectizeInput(session, "v_keep", choices = grp,
                         selected = intersect(input$v_keep, grp), server = FALSE)
  }, ignoreInit = FALSE)

  observeEvent(input$v_metric, {
    cols <- names(raw_data())
    sel <- if (identical(input$v_metric, "raw"))
      guess_col(c("P.Value", "pvalue", "p"), cols)
    else guess_col(c("adj.P.Val", "FDR", "padj", "adj.pval"), cols)
    updateSelectInput(session, "v_sigcol", selected = sel)
  }, ignoreInit = TRUE)

  volcano_gg <- reactive({
    by_ann <- identical(input$v_colour_by, "annotation")
    df <- if (by_ann) annotated() else raw_data()
    req(df)
    req(input$v_fc %in% names(df), input$v_sigcol %in% names(df))
    y_lab <- if (identical(input$v_metric, "raw"))
      "-log10(p-value)" else "-log10(FDR)"
    lab_col <- if (!is.null(input$lipid_col) &&
                   input$lipid_col %in% names(df))
      input$lipid_col else names(df)[1]
    lvl <- input$v_annlevel %||% "LipidClass"
    lvl_name <- switch(lvl,
                       LipidClass = "Lipid class",
                       LipidCategory_LMAPS = "LIPID MAPS category",
                       LipidCategory = "Functional category", "Group")
    # User enters a linear fold-change (e.g. 2); threshold is log2(FC).
    fc_lin <- input$v_fc_cut %||% 2
    log2fc_cut <- log2(max(fc_lin, 1))
    st <- style_of("v")
    tryCatch(
      apply_theme(build_volcano(
        df, fc_col = input$v_fc, p_col = input$v_sigcol, label_col = lab_col,
        fc_cut = log2fc_cut, sig_cut = input$v_sig_cut %||% 0.05,
        col_up = input$v_up %||% BRAND$primary,
        col_down = input$v_down %||% BRAND$secondary,
        col_ns = input$v_ns %||% "#B0B0B0",
        point_size = input$v_psize %||% 3,
        point_alpha = input$v_alpha %||% 0.85,
        show_lines = isTRUE(input$v_lines),
        n_labels = input$v_nlab %||% 10,
        y_lab = y_lab,
        title = sprintf("Volcano: %s vs %s",
                        input$case_lbl %||% "Case", input$ref_lbl %||% "Reference"),
        primary = input$primary %||% BRAND$primary,
        mode = input$mode %||% "light",
        base_size = st$font, bold = st$bold,
        title_size = st$title, subtitle_size = st$subtitle,
        title_pos = st$titlepos, title_col = st$titlecol,
        label_size = st$label_size, label_bold = st$label_bold,
        show_labels = st$show_labels,
        dash_lwd = input$dash_lwd %||% 1,
        dash_col = input$dash_col %||% "grey55",
        colour_by = input$v_colour_by %||% "sig",
        class_col = if (by_ann) lvl else NULL,
        keep_groups = if (by_ann) input$v_keep else NULL,
        class_name = lvl_name
      )),
      error = function(e) {
        showNotification(conditionMessage(e), type = "warning")
        NULL
      }
    )
  })

  output$v_fc_note <- renderText({
    fc <- input$v_fc_cut %||% 2
    sprintf("→ dashed line at ±%.2f log2FC", log2(max(fc, 1)))
  })

  output$volcano_plot_ui <- plot_box("volcano_plot", "v")
  output$volcano_plot <- preview(volcano_gg,"v")

  output$dl_volcano <- downloadHandler(
    filename = function()
      sprintf("volcano_%s.%s", format(Sys.time(), "%Y%m%d_%H%M"), ext()),
    content = function(file) {
      g <- volcano_gg()
      validate(need(!is.null(g), "Nothing to save yet."))
      save_plot(file, g, style_of("v"))
    }
  )

  # --- Composition (diversity / abundance) --------------------------------
  observeEvent(raw_data(), {
    cols <- names(raw_data())
    updateSelectInput(
      session, "abund_col", choices = c("(none)", cols),
      selected = guess_col(c("AveExpr", "AvgExpr", "AverageExpr",
                             "AverageExpression", "meanExpr", "abundance",
                             "intensity", "mean_intensity"),
                           c("(none)", cols)))
  }, ignoreInit = FALSE)

  comp_gg <- reactive({
    df <- annotated(); req(df)
    lvl <- input$comp_level %||% "LipidClass"
    req(lvl %in% names(df))
    lvl_name <- switch(lvl,
                       LipidClass = "Lipid class",
                       LipidCategory_LMAPS = "LIPID MAPS category",
                       LipidCategory = "Functional category", "Group")
    ab <- if (identical(input$comp_metric, "abundance") &&
              !identical(input$abund_col, "(none)")) input$abund_col else NULL
    tryCatch(
      build_composition(
        df, level_col = lvl, lipid_col = input$lipid_col %||% "LipidName",
        metric = input$comp_metric %||% "count", abund_col = ab,
        is_log = isTRUE(input$abund_log),
        view = input$abund_view %||% "per_group",
        top_n = as.integer(input$comp_topn %||% 20),
        primary = input$comp_bar_col %||% BRAND$primary, level_name = lvl_name,
        hide_unknown = !isTRUE(input$comp_show_unknown),
        label_gap = input$comp_label_gap %||% 0.3),
      error = function(e) {
        showNotification(paste(tr("Composition:"), conditionMessage(e)),
                         type = "warning")
        NULL
      }
    )
  })
  comp_current <- reactive({
    g <- comp_gg(); req(!is.null(g)); themed(g, style_of("comp"))
  })
  output$comp_plot_ui <- plot_box("comp_plot", "comp")
  output$comp_plot <- preview(comp_current,"comp")
  output$dl_comp <- downloadHandler(
    filename = function()
      sprintf("composition_%s.%s", input$comp_metric %||% "count", ext()),
    content = function(file) {
      validate(need(!is.null(comp_gg()), "Nothing to save yet."))
      save_plot(file, comp_current(), style_of("comp"))
    }
  )

  # --- Annotation tables --------------------------------------------------
  chains_parsed <- reactive({
    ann <- annotated(); req(input$lipid_col %in% names(ann))
    validate(need("LipidClass" %in% names(ann),
                  "Annotation did not produce a LipidClass column."))
    tryCatch(
      easyLSEA::parse_lipid_chains(
        ann, lipid_col = input$lipid_col, class_col = "LipidClass",
        rank_col = if ("Confidence_rank" %in% names(ann))
          "Confidence_rank" else NULL),
      error = function(e) {
        showNotification(paste(tr("Chain parsing:"), conditionMessage(e)),
                         type = "warning")
        NULL
      }
    )
  })

  # Unified table = annotation + acyl-chain fields (one row per chain).
  # Falls back to the per-lipid annotation if chain parsing is unavailable.
  unified_tbl <- reactive({
    ch <- chains_parsed()
    if (!is.null(ch) && !is.null(ch$parsed) && nrow(ch$parsed))
      ch$parsed else annotated()
  })

  output$annot_tbl <- DT::renderDT({
    df <- unified_tbl()
    lc <- input$lipid_col %||% "LipidName"
    # Type coercion so column filters behave sensibly:
    #  numeric-looking text -> numeric (range slider + SearchBuilder operators)
    #  low-cardinality text -> factor  (dropdown filter)
    #  identifiers stay free text.
    for (col in names(df)) {
      v <- df[[col]]
      if (is.character(v)) {
        num <- suppressWarnings(as.numeric(v))
        fully_num <- any(!is.na(num)) && !any(is.na(num) & !is.na(v))
        if (fully_num) df[[col]] <- num
        else if (!identical(col, lc) && length(unique(v)) <= 60)
          df[[col]] <- as.factor(v)
      }
    }
    num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
    # Integer-valued columns (carbon counts, double bonds, sn positions, counts)
    # get no decimals; genuinely continuous columns keep 4 significant digits.
    is_int_col <- function(v) {
      v <- v[!is.na(v)]
      length(v) > 0 && all(v == round(v))
    }
    int_cols <- num_cols[vapply(df[num_cols], is_int_col, logical(1))]
    flt_cols <- setdiff(num_cols, int_cols)
    num_idx <- match(num_cols, names(df)) - 1L   # 0-based, rownames = FALSE
    # Hide the low-value per-column filter box on numeric columns (they only do
    # text matching); numeric filtering is done with SearchBuilder instead.
    hide_num_js <- DT::JS(paste0(
      "function(settings, json) {",
      "  var num = [", paste(num_idx, collapse = ","), "];",
      "  var w = $(settings.nTableWrapper);",
      "  var sh = w.find('.dataTables_scrollHead');",
      "  var scope = sh.length ? sh : w;",
      "  var frow = scope.find('thead tr').filter(function(){",
      "    return $(this).find('input,select').length > 0; }).last();",
      "  num.forEach(function(i){",
      "    frow.children().eq(i).find('input,select').css('visibility','hidden');",
      "  });",
      "}"))
    dt <- DT::datatable(
      df, rownames = FALSE,
      filter = list(position = "top", plain = TRUE),
      extensions = c("Buttons", "SearchBuilder"),
      options = list(
        scrollX = TRUE, scrollY = "55vh", scrollCollapse = TRUE,
        pageLength = 25,
        dom = "QBlfrtip",
        buttons = list(list(extend = "colvis", text = "Show/hide columns")),
        searchBuilder = TRUE,
        columnDefs = list(list(className = "dt-center", targets = num_idx)),
        initComplete = hide_num_js
      )
    )
    if (length(int_cols)) dt <- DT::formatRound(dt, columns = int_cols, digits = 0)
    if (length(flt_cols)) dt <- DT::formatSignif(dt, columns = flt_cols, digits = 4)
    dt
  })

  output$dl_unified <- downloadHandler(
    filename = function() "easyLSEA_unified_annotation_chains.csv",
    content = function(file)
      utils::write.csv(unified_tbl(), file, row.names = FALSE)
  )

  output$dl_annot <- downloadHandler(
    filename = function() "easyLSEA_lipid_annotation.csv",
    content = function(file)
      utils::write.csv(annotated(), file, row.names = FALSE)
  )

  # --- Run ----------------------------------------------------------------
  matrix_mode <- reactive((input$data_source %||% "") %in% c("demo","matrix"))
  observe({
    es <- identical(input$lang,"es")
    lbl <- if(matrix_mode()){
      if(es) "Pruebas adicionales de enriquecimiento" else "Additional enrichment tests"
    } else if(es) "Pruebas de enriquecimiento" else "Enrichment tests"
    updateRadioButtons(session,"engine",label=lbl)
  })
  metadata <- reactive({
    req(matrix_mode())
    if (input$data_source=="demo") return(read.csv("www/groups.csv"))
    req(input$groups)
    read.csv(input$groups$datapath,check.names=FALSE, colClasses="character")
  })
  observeEvent(metadata(),{
    updateSelectInput(session,"covars",choices=setdiff(names(metadata()),c("Sample","Group")),selected=character())
  })
  check <- function(ok,msg) if (!isTRUE(ok)) stop(msg,call.=FALSE)
  settings <- reactive({
    req(input$data_source,input$case_lbl,input$ref_lbl,input$engine)
    sm <- matrix_mode()
    check(input$case_lbl != input$ref_lbl,tr("Choose different groups."))
    integer_field <- function(v,min=0,max=2147483646){
      check(length(v)==1 && is.finite(v) && v==floor(v) && v>=min && v<=max,tr("Check seeds, set size and permutation counts."))
      as.integer(v)
    }
    check(isTRUE(input$fdr_thresh>0 && input$fdr_thresh<=1),"Invalid FDR")
    check(all(grepl("^[[:alnum:]][[:alnum:] ._-]*$",c(input$case_lbl,input$ref_lbl))),tr("Use simple group names without path separators."))
    a <- list(case_lbl=input$case_lbl,ref_lbl=input$ref_lbl,engine=input$engine,
       primary_engine=if(sm) "camera" else if(input$engine=="both") input$primary_test %||% "fgsea" else input$engine,
       annotator=input$annotator %||% "internal",run_chains=isTRUE(input$run_chains),
       structure_sets=isTRUE(input$sets %||% TRUE),min_rank=input$min_rank %||% "E",
       min_n=integer_field(input$min_n,2),n_perm=integer_field(input$n_perm,100,100000),
       fgsea_nperm=integer_field(input$fgsea_nperm,1000,100000),
       fdr_thresh=input$fdr_thresh,plots=TRUE,bubble_label=if(length(input$bubble_label)) input$bubble_label else "FDR",
       seed=integer_field(input$seed),trend_n_perm=integer_field(input$trend_n %||% 2000,100,100000),
       trend_seed=integer_field(input$trend_seed %||% 42),verbose=FALSE)
    if(sm){
      m <- metadata()
      if(input$data_source=="demo") d <- read.csv("www/abundance.csv",check.names=FALSE)
      else {
        req(input$matrix_csv)
        d <- read.csv(input$matrix_csv$datapath,check.names=FALSE)
      }
      check(all(c("Sample","Group") %in% names(m)) && !anyDuplicated(names(m)) && ncol(d)>1 &&
        !anyDuplicated(names(d)) && !anyDuplicated(m$Sample) && !anyNA(m$Sample) &&
        all(nzchar(m$Sample)) && setequal(names(d)[-1],m$Sample),tr("Sample IDs must be unique and match both files."))
      check(!anyNA(d[[1]]) && all(nzchar(d[[1]])) && all(vapply(d[-1],is.numeric,TRUE)) &&
        all(is.finite(as.matrix(d[-1]))),tr("Use lipid names and finite log2 abundances."))
      check(!anyNA(m$Group) && setequal(m$Group,c(input$case_lbl,input$ref_lbl)) && min(table(m$Group))>=2,
        tr("Match both group labels exactly, with at least two samples each."))
      cv <- input$covars
      check(all(cv %in% names(m)) && all(grepl("^[A-Za-z][A-Za-z0-9_]*$",cv)) && !("group" %in% cv),"Invalid covariates")
      m <- m[c("Sample","Group",cv)]
      for(j in cv) m[[j]] <- type.convert(m[[j]],as.is=TRUE)
      check(!anyNA(m),"Missing covariates")
      design <- model.matrix(~ . ,data=m[c("Group",cv)])
      check(qr(design)$rank==ncol(design) && nrow(design)>ncol(design),"Confounded design or no residual degrees of freedom")
      a$expr <- as.matrix(d[-1]); rownames(a$expr) <- d[[1]]
      a$samples <- m; a$sample_id_col <- "Sample"; a$covariates <- cv
      a$lipid_col <- "Molecule"
    } else {
      d <- prepared_data()
      req(input$lipid_col,input$fc_col)
      check(!anyDuplicated(names(d)) && input$lipid_col %in% names(d) && is.numeric(d[[input$fc_col]]) &&
        input$lipid_col!=input$fc_col,tr("Check lipid names and numeric fold changes."))
      a$data <- d; a$lipid_col <- input$lipid_col; a$fc_col <- input$fc_col
      a["pval_col"] <- list(if(!identical(input$pval_col,"(none)")) input$pval_col)
      if(!is.null(a$pval_col)){
        p <- d[[a$pval_col]]
        check(is.numeric(p) && all(is.na(p) | (p>=0 & p<=1)),"Invalid P values")
      }
    }
    a
  })
  run_record <- eventReactive(input$run,{
    req(!nzchar(source_hint()))
    withProgress(message=tr("Running easyLSEA..."),value=.4,{
      a <- settings()
      list(args=a,fit=do.call(easyLSEA::easyLSEA,a))
    })
  })
  result <- reactive({
    r <- run_record()
    validate(need(identical(r$args,settings()),tr("Settings changed. Run the analysis again.")))
    r$fit
  })
  output$run_note <- renderUI({
    req(input$run)
    tryCatch({x <- result(); tags$small(paste(tr("Primary test"),unname(bubble_engine[x$meta$primary_engine]),"·",x$meta$n_analysed,tr("lipids")))},
      error=function(e) div(class="alert alert-warning",conditionMessage(e)))
  })
  audit <- reactive({
    r <- result()
    switch(input$audit,structure=r$structure$combined,failed=r$structure$failed,
      trends=r$chains$trends,molecular=r$chains$parsed,species=r$chains$species,
      removed=r$qc$removed,duplicates=r$qc$duplicates,identical=r$qc$identical,
      sensitivity=r$lsea$camera_sensitivity,camera=r$lsea$camera,lipids=r$lipid_table,
      counts=data.frame(item=names(r$qc$counts),n=unname(r$qc$counts)))
  })
  output$audit_table <- DT::renderDT({
    d <- audit()
    validate(need(is.data.frame(d) && nrow(d)>0,tr("No rows for this analysis.")))
    DT::datatable(d,rownames=FALSE,filter="top",options=list(scrollX=TRUE,pageLength=12))
  })
  output$audit_csv <- downloadHandler(function()paste0(input$audit,".csv"),function(file){
    d <- audit(); req(is.data.frame(d)); write.csv(d,file,row.names=FALSE)
  })
  output$methods <- renderText(paste(easyLSEA::methods_text(result(),input$lang %||% "en"),collapse="\n"))

  safe_result <- reactive({
    tryCatch(
      result(),
      # Before the Run button is clicked (or during validate()), eventReactive
      # raises a silent stop signal · ignore it, don't show an error toast.
      shiny.silent.error = function(e) NULL,
      error = function(e) {
        showNotification(paste(tr("Analysis error:"), conditionMessage(e)),
                         type = "error", duration = NULL)
        NULL
      }
    )
  })

  # --- Overview -----------------------------------------------------------
  output$status_box <- renderUI({
    if (is.null(safe_result())) {
      # Welcome / what-this-does landing view (shown before the first run).
      div(
        class = "card p-4",
        h4(class = "mb-1", tr("Welcome to easyLSEA")),
        tags$p(class = "text-muted mb-3",
               tr("Biology-aware Lipid Set Enrichment Analysis for lipidomics.")),
        div(class = "alert alert-info mb-3",
            tr("In Data, choose an example, try synthetic samples or upload your own data. Review your settings, then select Run analysis.")),
        tags$p(tr("Use a differential table for exploratory fgsea or KS tests. With normalized sample data, CAMERA is primary and accounts for inter-lipid correlation.")),

        tags$p(class = "mb-2 fw-semibold", tr("What you can do here:")),
        tags$ul(
          class = "mb-3",
          tags$li(tr(paste(
            "LSEA results & plots · enrichment per level, with KS/fgsea",
            "convergence, bubble, running-sum and distribution plots."))),
          tags$li(tr("Explore chain trends and sum compositions separately.")),

          tags$li(tr(paste(
            "Volcano · explore your table, colored by significance or by",
            "lipid annotation."))),
          tags$li(tr(paste(
            "Composition · species diversity and relative abundance per",
            "class."))),
          tags$li(tr(paste(
            "Annotation · per-lipid annotation + acyl-chain breakdown,",
            "filterable and downloadable."))),
          tags$li(tr(paste(
            "Overview, Export & Cite · QC metrics, reproducible bundles,",
            "and how to cite.")))),
        tags$p(
          class = "text-muted small mb-3",
          tr(paste(
            "Example 1 and Example 2 are real data, not simulated: two",
            "contrasts from the murine serum lipidomics dataset bundled with",
            "the lipidr package (mice on a normal or high-fat diet, with or",
            "without the bile acid deoxycholic acid). Cite:")),
          " Mohamed A, Molendijk J, Hill MM (2020). ",
          tags$i("lipidr"),
          ": a software tool for data mining and analysis of lipidomics ",
          "datasets. ", tags$i("J Proteome Res"), " 19(7):2890-2897. ",
          tags$a(href = "https://doi.org/10.1021/acs.jproteome.0c00082",
                 target = "_blank", rel = "noopener",
                 "doi:10.1021/acs.jproteome.0c00082")),
        tags$p(class = "text-muted small mb-0",
               "Package: ",
               tags$a(href = "https://github.com/DavidGO464/easyLSEA",
                      target = "_blank", rel = "noopener",
                      "github.com/DavidGO464/easyLSEA"),
               " · CRAN: install.packages(\"easyLSEA\")")
      )
    } else {
      div(class = "alert alert-success", tr(paste(
        "Analysis complete. Browse the tabs; download from the Export tab.")))
    }
  })

  output$summary_txt <- renderPrint({
    res <- safe_result(); req(res); print(res)
  })

  # --- QC / reproducibility metrics for the Overview ----------------------
  qc_metrics <- reactive({
    res <- safe_result(); req(res)
    lc <- input$lipid_col %||% "LipidName"
    dat <- tryCatch(res$input$data, error = function(e) NULL)
    total <- if (is.data.frame(dat)) nrow(dat) else NA_integer_
    unknown <- if (is.data.frame(dat) && "LipidClass" %in% names(dat))
      sum(as.character(dat$LipidClass) %in% UNKNOWN_GROUPS) else NA_integer_
    annot <- if (!is.na(total) && !is.na(unknown)) total - unknown else NA_integer_
    cov <- if (!is.na(annot) && !is.na(total) && total > 0)
      round(100 * annot / total, 1) else NA_real_
    parsed <- tryCatch(res$chains$parsed, error = function(e) NULL)
    chain_obs <- if (is.data.frame(parsed)) nrow(parsed) else NA_integer_
    lip_with <- if (is.data.frame(parsed) && lc %in% names(parsed))
      length(unique(parsed[[lc]])) else NA_integer_
    lip_without <- if (!is.na(total) && !is.na(lip_with)) total - lip_with else NA_integer_
    n_class <- if (is.data.frame(parsed) && "LipidClass" %in% names(parsed))
      length(unique(as.character(parsed$LipidClass))) else NA_integer_
    list(total = total, unknown = unknown, annot = annot, cov = cov,
         chain_obs = chain_obs, lip_with = lip_with, lip_without = lip_without,
         n_class = n_class)
  })

  output$overview_report <- renderUI({
    res <- safe_result()
    if (is.null(res)) return(NULL)
    m <- qc_metrics()
    fmt <- function(x) if (is.na(x)) "NA" else format(x, big.mark = ",")
    stat <- function(label, value, sub = NULL, warn = FALSE) {
      div(class = "card p-3 h-100",
          div(class = "text-muted small fw-semibold", label),
          div(style = sprintf("font-size:1.7rem;font-weight:800;color:%s",
                              if (warn) "#B54708" else "var(--bs-primary)"),
              value),
          if (!is.null(sub)) div(class = "text-muted small", sub))
    }
    ver <- tryCatch(as.character(utils::packageVersion("easyLSEA")),
                    error = function(e) "?")
    params <- tags$ul(
      class = "mb-0 small",
      tags$li(tags$b(tr("Comparison:")), " ",
              sprintf("%s vs %s", input$case_lbl %||% "Case",
                      input$ref_lbl %||% "Reference")),
      tags$li(tags$b(tr("Primary test")), " · ", unname(bubble_engine[res$meta$primary_engine]),
              " | ", tr("Annotator:"), " ", input$annotator %||% "internal"),
      tags$li(tags$b(tr("KS permutations:")), " ", input$n_perm %||% 2000,
              " | ", tr("fgsea permutations:"), " ", input$fgsea_nperm %||% 10000),
      tags$li(tags$b(tr("FDR threshold:")), " ", input$fdr_thresh %||% 0.05,
              " | ", tr("Min set size:"), " ", input$min_n %||% 3,
              " | ", tr("Seed:"), " ", input$seed %||% 42),
      tags$li(tags$b("easyLSEA "), ver, " · R ",
              paste(R.version$major, R.version$minor, sep = "."),
              " · ", format(Sys.Date()))
    )
    tagList(
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        stat(tr("Lipids analyzed"), fmt(m$total)),
        stat(tr("Annotation coverage"),
             if (is.na(m$cov)) "NA" else paste0(m$cov, "%"),
             sprintf(tr("%s annotated"), fmt(m$annot))),
        stat(tr("Unknown / Unclassified"), fmt(m$unknown),
             tr("excluded from set interpretation"), warn = TRUE),
        stat(tr("Lipids in chain analysis"), fmt(m$lip_with),
             sprintf(tr("%s classes · %s acyl chains parsed"),
                     fmt(m$n_class), fmt(m$chain_obs)),
             warn = FALSE)
      ),
      div(class = "card p-3 mt-3",
          h6(class = "mb-2", tr("Analysis parameters & reproducibility")),
          params),
      div(class = "mt-3",
          downloadButton("dl_unannot", tr("Unannotated lipids (CSV)"),
                         class = "btn-outline-primary btn-sm"),
          downloadButton("dl_unparsed",
                         sprintf(tr("Not chain-analyzed (%s) (CSV)"),
                                 fmt(m$lip_without)),
                         class = "btn-outline-primary btn-sm ms-2"),
          downloadButton("dl_parse_log", tr("Full parsing log (CSV)"),
                         class = "btn-outline-primary btn-sm ms-2"),
          div(class = "text-muted small mt-1",
              tr("“Not chain-analyzed” = lipids with no parsed acyl chain (excluded class or low confidence). The full parsing log adds the status/reason per lipid · useful QC for reviewers."))),
      {
        sm <- tryCatch(res$chains$summary, error = function(e) NULL)
        status_ui <- if (is.data.frame(sm) && "status" %in% names(sm)) {
          cnt <- sort(table(as.character(sm$status)), decreasing = TRUE)
          tags$ul(class = "small mb-2",
            lapply(names(cnt), function(s)
              tags$li(tags$b(s), ": ", as.integer(cnt[[s]]), " ", tr("lipids"))))
        } else {
          tags$p(class = "text-muted small",
                 tr("Run with chain analysis on to see the status breakdown."))
        }
        tags$details(
          class = "mt-3",
          tags$summary(class = "text-muted",
                       tr("Why aren't all lipids chain-analyzed?")),
          div(class = "card p-3 mt-2",
            div(class = "alert alert-info small py-2",
                tags$b(tr("These exclusions apply only to the chain analysis.")),
                " ",
                tr("The LSEA enrichment was run on all annotated lipids · chain length/unsaturation is a class-specific sub-analysis that, by design, only applies to lipids with resolved acyl chains. Nothing is dropped from the enrichment.")),
            h6(class = "mb-2", tr("Package status (per lipid)")),
            status_ui,
            h6(class = "mb-2 mt-2", tr("Common reasons")),
            tags$ul(
              class = "small mb-0",
              tags$li(tags$b(tr("Sum-composition notation")),
                      tr(" (e.g. “SM 33:1;3O”) · the individual acyl chains aren't resolved, so none can be extracted.")),
              tags$li(tags$b(tr("Class not routed for chain analysis")),
                      tr(" · e.g. PE-Cer, FAHFA, LNAPE, MGDG/DGDG, SHexCer, MG, and ether PC/PS/PG (O-).")),
              tags$li(tags$b(tr("Trivial / common names")),
                      tr(" · e.g. “16-Hydroxyhexadecanoic acid”, prostaglandins · no XX:Y shorthand to parse (a Shorthand column can recover some).")),
              tags$li(tags$b(tr("Non-acyl species")),
                      tr(" · bile acids, sterol sulfates, sugars · no acyl chains to analyse."))))
        )
      }
    )
  })

  output$dl_unannot <- downloadHandler(
    filename = function() "easyLSEA_unannotated_lipids.csv",
    content = function(file) {
      res <- safe_result(); validate(need(!is.null(res), "Run first."))
      dat <- res$input$data
      un <- if (is.data.frame(dat) && "LipidClass" %in% names(dat))
        dat[as.character(dat$LipidClass) %in% UNKNOWN_GROUPS, , drop = FALSE]
      else dat[0, , drop = FALSE]
      utils::write.csv(un, file, row.names = FALSE)
    }
  )

  output$dl_unparsed <- downloadHandler(
    filename = function() "easyLSEA_lipids_not_chain_analyzed.csv",
    content = function(file) {
      res <- safe_result(); validate(need(!is.null(res), "Run first."))
      dat <- res$input$data
      parsed <- tryCatch(res$chains$parsed, error = function(e) NULL)
      lc <- input$lipid_col %||% "LipidName"
      not <- if (is.data.frame(dat) && is.data.frame(parsed) &&
                 lc %in% names(dat) && lc %in% names(parsed))
        dat[!(as.character(dat[[lc]]) %in%
                unique(as.character(parsed[[lc]]))), , drop = FALSE]
      else if (is.data.frame(dat)) dat[0, , drop = FALSE] else data.frame()
      utils::write.csv(not, file, row.names = FALSE)
    }
  )

  output$dl_parse_log <- downloadHandler(
    filename = function() "easyLSEA_chain_parsing_log.csv",
    content = function(file) {
      res <- safe_result(); validate(need(!is.null(res), "Run first."))
      sm <- tryCatch(res$chains$summary, error = function(e) NULL)
      validate(need(is.data.frame(sm), "No chain parsing log available."))
      utils::write.csv(sm, file, row.names = FALSE)
    }
  )

  # List only tables returned by this run, with the primary test first.
  result_tests <- reactive({
    res <- safe_result()
    if (is.null(res)) return(character())
    keys <- unique(c(res$meta$primary_engine,names(bubble_engine)))
    keys[vapply(keys,function(k){
      d <- res$lsea[[k]]
      is.data.frame(d) && nrow(d)>0L
    },logical(1))]
  })
  observeEvent(result_tests(),{
    keys <- result_tests()
    updateRadioButtons(session,"res_engine",
      choices=setNames(keys,unname(bubble_engine[keys])),selected=head(keys,1L))
  },ignoreNULL=FALSE)
  output$test_context <- renderUI({
    res <- safe_result()
    if(is.null(res)) return(NULL)
    es <- identical(input$lang,"es")
    txt <- function(en,sp) if(es) sp else en
    primary <- res$meta$primary_engine
    is_camera <- identical(primary,"camera")
    primary_label <- unname(bubble_engine[primary])
    secondary <- setdiff(result_tests(),primary)
    note <- if(is_camera)
      txt("CAMERA compares each class with the other analyzed lipids. Check its FDR before interpreting Up or Down.",
          "CAMERA compara cada clase con los demás lípidos analizados. Revisa su FDR antes de interpretar Up o Down.")
    else txt("Use the primary test’s FDR to interpret enrichment.",
             "Usa el FDR de la prueba principal para interpretar el enriquecimiento.")
    div(class="test-info small mb-3",role="status",
      tags$strong(paste(txt("Primary test","Prueba principal"),"·",primary_label)),
      if(length(secondary)) tags$span(class="ms-3",paste(
        txt("Sensitivity","Sensibilidad"),"·",paste(bubble_engine[secondary],collapse=" + "))),
      div(class="mt-1",note))
  })

  # --- Results ------------------------------------------------------------
  output$results_tbl <- DT::renderDT({
    res <- safe_result(); req(res)
    if (identical(input$res_which, "combined")) {
      tbl <- res$lsea$combined
      if (is.null(tbl) || !nrow(tbl)) tbl <- res$lsea$results
    } else {
      keys <- result_tests()
      req(length(keys)>0)
      key <- if(isTRUE(input$res_engine %in% keys)) input$res_engine else keys[1]
      tbl <- res$lsea[[key]]
    }

    validate(need(!is.null(tbl) && nrow(tbl) > 0, tr("No rows for this analysis.")))
    if (!isTRUE(input$res_show_unknown) && "Group" %in% names(tbl))
      tbl <- tbl[!(as.character(tbl$Group) %in% UNKNOWN_GROUPS), , drop = FALSE]
    validate(need(nrow(tbl) > 0, "All groups were Unknown/Unclassified."))
    num <- names(tbl)[vapply(tbl, is.numeric, logical(1))]
    dt <- DT::datatable(tbl, rownames = FALSE, filter = "top",
                        options = list(scrollX = TRUE, pageLength = 15))
    if (length(num)) dt <- DT::formatRound(dt, columns = num, digits = 4)
    dt
  })

  # --- Plots --------------------------------------------------------------
  all_plots <- reactive({
    res <- safe_result(); req(res)
    collect_ggplots(res$plots)
  })

  lsea_plots <- reactive({
    p <- all_plots()
    # LSEA tab = every enrichment plot (anything that isn't a chain plot)
    p[!grepl("^(tile|trend)", names(p))]
  })

  # Parse plot names like "bubble_ks_01_Class" into (type, level) so the tab
  # offers a two-step choice: annotation level, then plot type.
  lsea_parsed <- reactive({
    nm <- names(lsea_plots())
    nm <- nm[!grepl("^bubble_",nm)]
    full <- grep("^dist_0",nm,value=TRUE)
    nm <- unique(c(nm,sub("^dist_","dist_sig_",full)))
    d <- result()$lsea$combined
    available <- names(bubble_levels)[bubble_levels %in% d$Level]
    bt <- bubble_types(d)
    if (length(bt) && length(available))
      nm <- c(nm,as.vector(outer(bt,available,paste,sep="_")))
    m <- regmatches(nm, regexec("^(.*)_(0[0-9]_[A-Za-z]+)$", nm))
    ty <- vapply(m, function(x) if (length(x) == 3) x[2] else NA_character_, "")
    lv <- vapply(m, function(x) if (length(x) == 3) x[3] else NA_character_, "")
    lv[is.na(lv)] <- "Structure / Other"
    data.frame(name = nm,
               type = ifelse(is.na(ty), nm, ty),
               level = lv, stringsAsFactors = FALSE)
  })
  labelled <- function(vals, map) {
    stats::setNames(vals, ifelse(vals %in% names(map), map[vals], vals))
  }
  observeEvent(lsea_parsed(), {
    lv <- unique(stats::na.omit(lsea_parsed()$level))
    updateSelectInput(
      session, "lsea_level", choices = labelled(lv, LSEA_LEVELS),
      selected = if (isTRUE(input$lsea_level %in% lv)) input$lsea_level
                 else if (length(lv)) lv[1] else NULL)
  })
  observeEvent(list(lsea_parsed(), input$lsea_level), {
    pp <- lsea_parsed()
    ty <- unique(pp$type[pp$level %in% (input$lsea_level %||% "")])
    ty <- unique(c(intersect(c("dist","dist_sig","bubble_camera","bubble_ks","bubble_fgsea","bubble_combined"),ty),ty))
    es <- identical(input$lang,"es")
    map <- if(es) LSEA_TYPES_ES else LSEA_TYPES
    key <- paste0("bubble_",result()$meta$primary_engine)
    if(key %in% names(map)) map[key] <- paste0(map[key],if(es) " · Principal" else " · Primary")
    updateSelectInput(
      session, "lsea_type", choices = labelled(ty, map),
      selected = if (isTRUE(input$lsea_type %in% ty)) input$lsea_type
                 else if (length(ty)) ty[1] else NULL)
  })

  lsea_name <- reactive({
    nm <- paste0(input$lsea_type %||% "", "_", input$lsea_level %||% "")
    if (!nm %in% names(lsea_plots()) &&
        (input$lsea_type %||% "") %in% names(lsea_plots()))
      nm <- input$lsea_type      # plot without a level suffix
    nm
  })
  has_dual <- reactive("Concordance" %in% names(safe_result()$lsea$combined))
  camera_dual <- reactive(has_dual() && identical(safe_result()$meta$primary_engine,"camera"))
  output$has_dual <- reactive(has_dual())
  output$has_camera_dual <- reactive(camera_dual())
  outputOptions(output,"has_dual",suspendWhenHidden=FALSE)
  outputOptions(output,"has_camera_dual",suspendWhenHidden=FALSE)
  selected_boxes <- reactive({
    if(!has_dual() || (camera_dual() && !identical(input$box_mode,"comparison"))) return("primary")
    if(isTRUE(input$box_rule %in% c("ks","fgsea"))) input$box_rule else "both"
  })
  dist_tab <- reactive({
    lv <- input$lsea_level
    req(lv,lv %in% names(bubble_levels))
    z <- result()$lsea$combined
    z[z$Level==bubble_levels[[lv]],,drop=FALSE]
  })
  dist_source <- reactive({
    g <- lsea_plots()[[paste0("dist_",input$lsea_level)]]
    req(g)
    g
  })
  resize_points <- function(g,sz){
    for(i in seq_along(g$layers)){
      if(inherits(g$layers[[i]]$geom,"GeomPoint")){
        ly <- unserialize(serialize(g$layers[[i]],NULL))
        ly$aes_params$size <- sz
        g$layers[[i]] <- ly
      }
    }
    g
  }
  output$bubble_help <- renderUI({
    k <- input$lsea_type %||% ""
    req(startsWith(k,"bubble_"))
    meta <- result()$meta
    pr <- unname(bubble_engine[meta$primary_engine])
    txt <- function(en,es) if(identical(input$lang,"es")) es else en
    comparison <- k=="bubble_combined"
    is_pair <- comparison && !identical(input$combined_layout,"primary")
    show_ks <- k=="bubble_ks" || is_pair || (comparison && pr=="KS")
    msg <- c(if(k=="bubble_camera")
      txt("The sign shows direction. Distance from zero represents statistical evidence. The FDR determines significance.",
          "El signo indica la dirección. La distancia a cero representa evidencia estadística. El FDR determina la significación."),
      if(comparison)
      txt("Color and shape describe KS and fgsea significance. Size shows lipid count.",
          "El color y la forma indican la significación en KS y fgsea. El tamaño indica cuántos lípidos hay."),
      if(is_pair) txt("The panels use separate scales.","Los paneles tienen escalas independientes."),
      if(show_ks) if((k=="bubble_ks" || is_pair) && identical(input$ks_metric,"D"))
        txt("D measures the largest gap between cumulative distributions, from 0 to 1.",
            "D mide la distancia máxima entre distribuciones acumuladas, de 0 a 1.")
      else txt("Hedges' g is a standardized mean difference in log2FC. KS tests the distributions.",
               "La g de Hedges mide la diferencia estandarizada de medias del log2FC. KS compara distribuciones."),
      if(comparison) paste0(txt("Primary test: ","Prueba principal: "),pr,"."),
      if(comparison && identical(input$bubble_scope,"sig") && !identical(input$combined_rule,"primary"))
        txt("Exploratory selection. This is not a joint FDR.",
            "Filtro exploratorio. No estima un FDR conjunto."))
    div(class="small text-muted mb-2",paste(msg,collapse=" "))
  })
  lsea_current <- reactive({
    type <- input$lsea_type %||% ""
    if(startsWith(type,"bubble_")){
      r <- result()
      d <- r$lsea$combined
      lv <- input$lsea_level
      req(lv, lv %in% names(bubble_levels),type %in% bubble_types(d))
      d <- d[d$Level==bubble_levels[[lv]],,drop=FALSE]
      req(nrow(d)>0)
      st <- style_of("l")
      es <- identical(input$lang,"es")
      desc <- if(es) c("01_Class"="Clase lipídica","02_LMAPS"="Categoría LIPID MAPS",
                          "03_Functional"="Categoría funcional") else LSEA_LEVELS
      g <- bubble_chart(d,type,r$meta$fdr_thresh,r$meta$case_lbl,r$meta$ref_lbl,desc[[lv]],st,es,
        show_unknown=isTRUE(input$lsea_show_unknown),significant=identical(input$bubble_scope,"sig"),
        rule=input$combined_rule %||% "primary",layout=input$combined_layout %||% "pair",
        ks_metric=input$ks_metric %||% "g",key_size=input$combined_size %||% 4.5,
        labels=input$bubble_label %||% c("FDR","DS","NES","n"),gap=input$l_label_gap %||% .15,
        dark=identical(input$mode,"dark") && isTRUE(input$style_plots))
      return(themed(g,st))
    }
    if(type %in% c("dist","dist_sig")){
      r <- result()
      st <- style_of("l")
      st$label_size <- input$dist_size %||% 2.5
      g <- distribution_view(dist_source(),dist_tab(),r$meta$primary_engine,r$meta$fdr_thresh,
        selected_boxes(), type=="dist_sig",isTRUE(input$lsea_show_unknown),
        r$lsea$params$fc_col %||% "logFC",st,identical(input$lang,"es"),
        input$sig_border %||% "#000000",input$sig_fill %||% "#FFF0CF",
        input$dot_size %||% 1.3,input$key_size %||% 3.3,input$l_label_gap %||% .15,
        isTRUE(input$style_plots) && identical(input$mode,"dark"))
      return(themed(g,st,recenter=TRUE))
    }
    p <- lsea_plots(); req(lsea_name() %in% names(p))
    g <- themed(p[[lsea_name()]],style_of("l"))
    if (!isTRUE(input$lsea_show_unknown)) g <- drop_groups(g, UNKNOWN_GROUPS)
    g
  })
  output$lsea_reading <- renderUI({
    kind <- input$lsea_type %||% ""
    if(!kind %in% c("dist","dist_sig","bubble_combined")) return(NULL)
    r <- safe_result()
    if(is.null(r) || !isTRUE(input$lsea_level %in% names(bubble_levels))) return(NULL)
    tab <- r$lsea$combined
    tab <- tab[tab$Level==bubble_levels[[input$lsea_level]],,drop=FALSE]
    g <- tryCatch(lsea_current(),shiny.silent.error=function(e) NULL)
    if(is.null(g)) return(NULL)
    guide <- reading_guide(g,kind,tab,r$meta$fdr_thresh,r$meta$primary_engine,
                           !identical(input$combined_layout,"primary"),identical(input$lang,"es"))
    if(is.null(guide)) return(NULL)
    div(class="small rounded-2 mb-2 py-2 px-3",
        style="background:rgba(52,153,205,.09);border-left:3px solid #3499CD;line-height:1.45",
        guide$main, if(!is.null(guide$example)) div(class="fw-semibold mt-1",guide$example))
  })
  output$lsea_plot_ui <- plot_box("lsea_plot", "l")
  output$lsea_plot <- preview(lsea_current,"l")
  output$dl_lsea <- downloadHandler(
    filename = function(){
      k <- input$lsea_type %||% ""
      suffix <- if(k %in% c("dist","dist_sig")) paste0("_",selected_boxes()) else ""
      if (startsWith(k,"bubble_")) {
        combined <- k=="bubble_combined"
        pair <- combined && identical(input$combined_layout,"pair")
        suffix <- paste0(if(combined) paste0("_",input$combined_layout) else "",
          if(k=="bubble_ks" || pair) paste0("_",input$ks_metric) else "",
          if(identical(input$bubble_scope,"sig")) paste0("_sig",if(combined) paste0("_",input$combined_rule) else "") else "_all")
      }
      paste0(lsea_name(),suffix,".",ext())
    },
    content = function(file) save_plot(file, lsea_current(), style_of("l"))
  )

  # Regenerate chain plots live from the parsed chains, so smoothing / ribbon /
  # points / trend-test choices apply without re-running the whole pipeline.
  chain_plots <- reactive({
    res <- safe_result(); req(res)
    ch <- res$chains
    validate(need(!is.null(ch),
                  "Chain analysis is off · enable it in the sidebar and re-run."))
    tryCatch(
      collect_ggplots(easyLSEA::plot_chains(
        ch,
        case_lbl      = input$case_lbl %||% "Case",
        ref_lbl       = input$ref_lbl %||% "Reference",
        fdr_thresh    = input$fdr_thresh %||% 0.05,
        level=input$chain_level %||% "molecular",tile_weight=input$weight %||% "none",
        smooth_weighted=input$weighted_curve %||% TRUE,
        smooth_method = input$c_smooth %||% "loess",
        smooth_span   = input$c_span %||% 0.75,
        smooth_se     = if (is.null(input$c_se)) TRUE else isTRUE(input$c_se),
        show_points   = if (is.null(input$c_points)) TRUE else isTRUE(input$c_points),
        tile_label    = input$c_tilelabel %||% "both",
        trend_test    = input$c_trend %||% "spearman"
      )),
      error = function(e) {
        showNotification(paste(tr("Chain plots:"), conditionMessage(e)),
                         type = "warning")
        list()
      }
    )
  })

  # Populate the class dropdown for the chosen analysis type.
  observeEvent(list(chain_plots(), input$chain_type), {
    nm <- names(chain_plots())
    pref <- paste0(input$chain_type %||% "tile", "_")
    cls <- sub(paste0("^", pref), "", nm[startsWith(nm, pref)])
    updateSelectInput(
      session, "chain_class", choices = cls,
      selected = if (!is.null(input$chain_class) && input$chain_class %in% cls)
        input$chain_class else if (length(cls)) cls[1] else NULL)
  }, ignoreInit = FALSE)

  observeEvent(list(chain_plots(),input$chain_type,input$chain_class),{
    prefix <- paste0(input$chain_type,"_")
    nm <- names(chain_plots())
    opts <- setdiff(substring(nm[startsWith(nm,prefix)],nchar(prefix)+1),input$chain_class)
    updateSelectInput(session,"second_class",choices=opts,
      selected=if(isTRUE(input$second_class %in% opts)) input$second_class else head(opts,1))
  })

  molecular_tiles <- reactive(identical(input$chain_type,"tile") &&
    identical(input$chain_level %||% "molecular","molecular"))
  coverage_tables <- reactive({
    req(molecular_tiles())
    p <- chain_plots()
    cls <- req(input$chain_class)
    if(isTRUE(input$compare)) cls <- c(cls,req(input$second_class))
    keys <- paste0("tile_",cls)
    req(!anyDuplicated(keys),all(keys %in% names(p)))
    target <- input$coverage_target %||% "100"
    target <- if(target=="custom") input$coverage_custom else as.numeric(target)
    parsed <- result()$chains$parsed
    setNames(lapply(seq_along(keys),function(i) coverage_table(
      p[[keys[i]]]$data,parsed,cls[i],target,input$coverage_basis %||% "frequency",
      identical(input$lang,"es"))),keys)
  })
  output$coverage_status <- renderUI({
    req(molecular_tiles())
    es <- identical(input$lang,"es")
    tab <- coverage_tables()
    div(class="rounded-2 mb-2 px-2 py-2 small",role="status",
        style="background:rgba(52,153,205,.09);border-left:3px solid #3499CD;",
        lapply(tab,function(t){
          pct <- t$displayed_pct[1]
          displayed <- if(pct<100 && round(pct,2)==100) "<100" else
            format(round(pct,2),decimal.mark=if(es) "," else ".",trim=TRUE)
          div(class="d-flex justify-content-between gap-1",
              tags$b(paste0(t$LipidClass[1]," · ",displayed,"%")),
              span(sprintf(if(es) "%d de %d celdas" else "%d of %d cells",sum(t$displayed),nrow(t))))
        }))
  })
  chain_panels <- reactive({
    p <- chain_plots()
    validate(need(length(p) > 0,
                  "No chain plots for these settings (too few chains?)."))
    nm <- paste0(input$chain_type %||% "tile", "_", input$chain_class %||% "")
    req(nm %in% names(p))
    tiles_mode <- if (identical(input$chain_type, "tile"))
      input$c_tile_col %||% "auto" else NULL
    selected <- nm
    pair <- isTRUE(input$compare)
    if(pair){
      other <- paste0(input$chain_type,"_",input$second_class)
      validate(need(length(other)==1 && other %in% names(p) && other!=nm,
        if(identical(input$lang,"es")) "Selecciona otra clase disponible." else "Select another available class."))
      selected <- c(nm,other)
    }
    panels <- p[selected]
    shared <- NULL
    filter_tiles <- molecular_tiles()
    if(filter_tiles){
      cov <- coverage_tables()
      # Keep the original color domain even when a rare extreme is hidden.
      if (!pair && !all(cov[[1]]$displayed)) {
        r <- range(panels[[1]]$data$mean_logFC,finite=TRUE)
        if(all(is.finite(r)) && diff(r)>0) shared <- r
      }
      panels <- setNames(lapply(selected,function(k) trim_tiles(p[[k]],cov[[k]])),selected)
    }
    if(pair && !is.null(tiles_mode)){
      axis_levels <- function(col) as.character(sort(unique(as.numeric(unlist(lapply(panels,function(z) as.character(z$data[[col]])))))))
      xs <- axis_levels("cs_f"); ys <- axis_levels("cl_f")
      v <- unlist(lapply(p[selected],function(z) z$data$mean_logFC))
      upper <- max(abs(v[is.finite(v)]),0)
      if(upper==0) upper <- 1
      shared <- c(-upper,upper)
    }
    if(pair && is.null(tiles_mode)){
      builds <- lapply(panels,ggplot2::ggplot_build)
      span <- function(axis) range(unlist(lapply(builds,function(b) b$layout$panel_params[[1]][[axis]])),finite=TRUE)
      xr <- span("x.range"); yr <- span("y.range")
    }
    setNames(lapply(selected,function(k){
    g <- panels[[k]]
    if(!pair && !is.null(shared) && identical(input$palette %||% "easyLSEA","easyLSEA")){
      fs <- g$scales$get_scales("fill")$clone()
      fs$limits <- shared
      g <- suppressMessages(g+fs)
    }
    if(pair){
      g <- g + ggplot2::theme()
      if(!is.null(tiles_mode)){
        g <- suppressMessages(g + ggplot2::scale_x_discrete(limits=xs) + ggplot2::scale_y_discrete(limits=ys))
        fs <- g$scales$get_scales("fill")$clone()
        g <- suppressMessages(g+fs)
        fs$limits <- shared
      } else {
        g <- suppressMessages(g + ggplot2::coord_cartesian(xlim=xr,ylim=yr,expand=FALSE))
      }
    }
    if(!is.null(tiles_mode) && !identical(input$palette %||% "easyLSEA","easyLSEA")){
      lim <- input$limit %||% 0
      bounds <- if(is.finite(lim) && lim>0) c(-lim,lim) else shared
      label <- g$scales$get_scales("fill")$name
      pal <- input$palette %||% "Classic"
      scale <- if(pal=="Viridis") ggplot2::scale_fill_viridis_c(name=label,limits=bounds,oob=scales::squish) else
        ggplot2::scale_fill_gradient2(name=label,low=if(pal=="Custom")input$lo else "#2166AC",
          mid=if(pal=="Custom")input$mid else "white",high=if(pal=="Custom")input$hi else "#B2182B",midpoint=0,limits=bounds,oob=scales::squish)
      g <- suppressMessages(g+scale)
    }
    if(is.null(tiles_mode) && isTRUE(input$c_points %||% TRUE)){
      g <- resize_points(g,input$trend_dot %||% 1.8)
      g <- g + ggplot2::guides(colour=ggplot2::guide_legend(
        override.aes=list(size=input$trend_key %||% 3.3,alpha=1)))
    }
    if(pair || filter_tiles){
      sub <- g$labels$subtitle
      width <- style_of("c")$width / length(selected)
      if(is.character(sub)) g <- g+ggplot2::labs(subtitle=paste(strwrap(sub,width=max(25,floor(width*1.12/style_of("c")$subtitle))),collapse="\n"))
    }
    out <- themed(g,style_of("c"),tiles_mode=tiles_mode)
    if(filter_tiles){
      # Append after styling so a title moved to the bottom never hides coverage.
      note <- coverage_text(cov[[k]],identical(input$lang,"es"))
      note <- paste(strwrap(note,width=max(28,floor(width*.108))),collapse="\n")
      old <- out$labels$caption
      if(length(old) && is.character(old)) {
        out <- out + ggplot2::labs(subtitle=paste(out$labels$subtitle,note,sep="\n"))
      } else {
        out <- out + ggplot2::labs(caption=note) +
          ggplot2::theme(plot.caption.position="plot",plot.caption=ggplot2::element_text(
            size=10,hjust=0,margin=ggplot2::margin(t=7),
            colour=if(isTRUE(input$style_plots) && identical(input$mode,"dark")) "#E5E7EB" else "#374151"))
      }
    }
    out
    }),selected)
  })
  chain_current <- reactive({
    panels <- chain_panels()
    if(length(panels)==1L) return(panels[[1]])
    grobs <- lapply(panels,ggplot2::ggplotGrob)
    a <- grobs[[1]]; b <- grobs[[2]]
    if(length(a$widths)==length(b$widths)) a$widths <- b$widths <- grid::unit.pmax(a$widths,b$widths)
    if(length(a$heights)==length(b$heights)) a$heights <- b$heights <- grid::unit.pmax(a$heights,b$heights)
    a <- grid::grobTree(a,name="left_class",vp=grid::viewport(x=.249,width=.49))
    b <- grid::grobTree(b,name="right_class",vp=grid::viewport(x=.751,width=.49))
    grid::grobTree(a,b)
  })
  output$curve_note <- renderUI({
    req(input$chain_type!="tile")
    tagList(lapply(chain_panels(),function(g){
    smooth <- Filter(function(z) inherits(z$geom,"GeomSmooth"),g$layers)
    req(length(smooth))
    n <- nrow(smooth[[1]]$data)
    fallback <- grepl("too few positions for loess",gsub("[[:space:]]+", " ", g$labels$subtitle),fixed=TRUE)
    es <- identical(input$lang,"es")
    if(fallback) div(class="alert alert-warning small",tags$b(g$labels$title),tags$br(),
      sprintf(if(es) "Se usa LM. Hay %d posiciones distintas y easyLSEA requiere 8 para LOESS. El span no afecta esta recta."
              else "Using LM. There are %d distinct positions and easyLSEA requires 8 for LOESS. Span has no effect here.",n))
    else div(class="text-muted small",tags$b(g$labels$title),tags$br(),sprintf(if(es) "Ajuste aplicado: %s (%d posiciones)" else "Fitted curve: %s (%d positions)",
      toupper(input$c_smooth %||% "loess"),n))
    }))
  })
  output$chain_plot_ui <- plot_box("chain_plot", "c")
  output$chain_plot <- preview(chain_current,"c")
  output$dl_chain <- downloadHandler(
    filename = function()
      paste0(input$chain_type %||% "chain", "_",
             input$chain_class %||% "plot", if(isTRUE(input$compare)) paste0("_vs_",input$second_class),
             if(molecular_tiles()) paste0("_",coverage_tables()[[1]]$basis[1],"_",coverage_tables()[[1]]$target_pct[1],"pct"),
             ".", ext()),
    content = function(file) save_plot(file, chain_current(), style_of("c"))
  )

  # --- Export -------------------------------------------------------------
  output$replay_ready <- reactive(!is.null(safe_result()))
  outputOptions(output,"replay_ready",suspendWhenHidden=FALSE)
  replay_code <- reactive({
    req(!is.null(safe_result()))
    replay_lines(run_record()$args,identical(input$lang,"es"))
  })
  output$replay_code <- renderText(paste(replay_code(),collapse="\n"))
  output$replay_script <- downloadHandler("reproduce.R",function(file){
    writeLines(enc2utf8(replay_code()),file,useBytes=TRUE)
  },contentType="text/plain")
  output$replay_zip <- downloadHandler("easyLSEA-code.zip",function(file){
    req(!is.null(safe_result()))
    folder <- tempfile("replay_")
    dir.create(folder)
    on.exit(unlink(folder,recursive=TRUE))
    write_replay(folder,run_record()$args,identical(input$lang,"es"))
    writeLines(capture.output(sessionInfo()),file.path(folder,"sessionInfo.txt"))
    zip::zipr(file,list.files(folder),root=folder)
  },contentType="application/zip")

  output$export_notes <- renderUI({
    msgs <- character(0)
    if ("excel" %in% input$export_fmt && !has_pkg("openxlsx"))
      msgs <- c(msgs, "Excel export needs the 'openxlsx' package.")
    if ("html" %in% input$export_fmt &&
        !(has_pkg("rmarkdown") && has_pkg("knitr")))
      msgs <- c(msgs, "HTML report needs 'rmarkdown' and 'knitr'.")
    if (!length(msgs)) return(NULL)
    div(class = "alert alert-warning small", lapply(msgs, function(m) div(m)))
  })

  bundle <- function(file){
    res <- result()
    fmts <- input$export_fmt
    req(length(fmts))
    folder <- tempfile("easyLSEA_")
    dir.create(folder)
    on.exit(unlink(folder,recursive=TRUE))
    formats <- intersect(fmts,c("csv","excel","html"))
    if(length(formats)) export_lsea(res,dir=folder,format=formats,overwrite=TRUE,verbose=FALSE)
    unlink(list.files(folder,pattern="^reproduce[.]R$",recursive=TRUE,full.names=TRUE))
    write_replay(folder,run_record()$args,identical(input$lang,"es"))
    writeLines(capture.output(sessionInfo()),file.path(folder,"sessionInfo.txt"))
    writeLines(easyLSEA::methods_text(res,input$lang %||% "en"),file.path(folder,"analysis_methods.txt"))
    opts <- reactiveValuesToList(input)
    opts <- opts[!names(opts) %in% c("file","matrix_csv","groups","run") & vapply(opts,is.atomic,TRUE)]
    jsonlite::write_json(opts,file.path(folder,"display_settings.json"),auto_unbox=TRUE,pretty=TRUE)
    notes <- character()
    if(molecular_tiles() && !is.null(res$chains) && isTruthy(input$chain_class)){
      tryCatch({
        details <- do.call(rbind,coverage_tables())
        utils::write.csv(details,file.path(folder,"chain_coverage.csv"),row.names=FALSE)
      },error=function(e) notes <<- c(notes,paste("chain_coverage.csv unavailable",conditionMessage(e))))
    }
    for(fmt in intersect(fmts,c("png","pdf"))){
      for(id in c("l","c","v","comp")){
        path <- file.path(folder,paste0(switch(id,l="Enrichment",c="Chains",v="Volcano",comp="Composition"),".",fmt))
        tryCatch({
          g <- switch(id,l=lsea_current(),c=chain_current(),v=volcano_gg(),comp=comp_current())
          req(!is.null(g))
          save_plot(path,g,style_of(id),fmt)
        },error=function(e){
          unlink(path)
          notes <<- c(notes,paste(basename(path),"unavailable",conditionMessage(e)))
        })
      }
    }
    if(length(notes)){
      writeLines(notes,file.path(folder,"omitted_plots.txt"))
      showNotification(paste(notes,collapse=" / "),type="warning")
    }
    zip::zipr(file,list.files(folder),root=folder)
  }
  output$download_bundle <- downloadHandler(
    filename=function()format(Sys.time(),"easyLSEA_%Y%m%d_%H%M.zip"),
    content=bundle,contentType="application/zip")

}

shinyApp(ui, server)
