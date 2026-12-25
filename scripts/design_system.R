# Design system for the YouWiN! replication figures.
# Tokens, theme and export only: no data and no estimation in this file.
#
# Not allowed in any figure that uses it:
#   grey panel boxes; vertical or minor gridlines; rotated facet titles;
#   lines joining estimates from unequally spaced waves; 3D or shadow effects;
#   unlabelled reference lines; legend boxes where a direct label fits.

library(ggplot2)
library(patchwork)

pal <- list(
  treat   = "#C85A32",  # winners / key estimate
  control = "#243A5E",  # control group / headers
  second  = "#6C82A0",  # secondary series (Lee bounds)
  ink     = "#2B2B2B",
  muted   = "#5F6368",  # captions, axis text
  grid    = "#E2E0DB",
  canvas  = "#FFFFFF"
)

# First installed family wins, so the figures still render off macOS.
pick_font <- function(candidates, fallback) {
  hit <- intersect(candidates, systemfonts::system_fonts()$family)
  if (length(hit)) hit[1] else fallback
}
font_title <- pick_font(c("Georgia", "Source Serif 4", "DejaVu Serif"), "serif")
font_body  <- pick_font(c("Helvetica Neue", "Arial", "Liberation Sans"), "sans")

# geom_text() sizes are in mm; write them in points instead.
pt <- function(x) x / .pt

theme_editorial <- function(base_size = 10) {
  theme_minimal(base_size = base_size, base_family = font_body) +
    theme(
      text = element_text(colour = pal$ink),
      plot.background = element_rect(fill = pal$canvas, colour = NA),
      panel.background = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = pal$grid, linewidth = 0.25),
      axis.text = element_text(colour = pal$muted, size = base_size - 1),
      axis.title = element_text(colour = pal$muted, size = base_size - 1),
      axis.ticks = element_blank(),
      plot.title = element_text(family = font_body, face = "bold", colour = pal$control,
                                size = base_size + 0.5, margin = margin(b = 2)),
      plot.subtitle = element_text(colour = pal$muted, size = base_size - 1,
                                   lineheight = 1.1, margin = margin(b = 6)),
      plot.title.position = "plot",
      strip.text = element_text(hjust = 0, face = "bold", colour = pal$ink, size = base_size - 0.5),
      legend.position = "none",
      plot.margin = margin(4, 8, 4, 4)
    )
}

# Figure-level title, estimand line and footer.
annotate_figure <- function(p, title, subtitle, caption, wrap = 200) {
  p + plot_annotation(
    title = title, subtitle = subtitle,
    caption = paste(strwrap(caption, wrap), collapse = "\n"),
    theme = theme(
      plot.background = element_rect(fill = pal$canvas, colour = NA),
      plot.title = element_text(family = font_title, face = "bold", size = 16,
                                colour = pal$ink, margin = margin(b = 4)),
      plot.subtitle = element_text(family = font_body, size = 10.5, colour = pal$muted,
                                   margin = margin(b = 10)),
      plot.caption = element_text(family = font_body, size = 8, colour = pal$muted,
                                  hjust = 0, lineheight = 1.25, margin = margin(t = 10)),
      plot.caption.position = "plot",
      plot.margin = margin(14, 16, 12, 14)
    )
  )
}

# Writes <name>.png (300 DPI) and <name>.svg; returns the PNG path.
save_figure <- function(p, name, width, height, dir = here::here("output", "figures")) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  png_path <- file.path(dir, paste0(name, ".png"))
  ggsave(png_path, p, width = width, height = height, dpi = 300,
         device = ragg::agg_png, bg = pal$canvas)
  ggsave(file.path(dir, paste0(name, ".svg")), p, width = width, height = height,
         device = svglite::svglite, bg = pal$canvas)
  png_path
}
