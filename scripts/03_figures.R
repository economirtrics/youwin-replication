# Renders the three publication figures. No estimation happens here.
#
# analysis.Rmd computes every number, saves them to output/estimates/figure_inputs.rds,
# and calls render_figure() below. To restyle figures without re-estimating:
#   Rscript scripts/03_figures.R
# After changing data or estimation code, knit analysis.Rmd first to refresh the inputs.

suppressPackageStartupMessages(library(dplyr))
source(here::here("scripts", "design_system.R"))

source_note <- "Source: replication data for McKenzie (2017, AER)."
waves <- c(1, 2, 3, 5)

pp   <- function(x, d = 0) paste0(ifelse(x < 0, "\u2212", "+"), formatC(abs(100 * x), format = "f", digits = d))
pct  <- function(x) paste0(round(100 * x), "%")
big  <- function(x) format(x, big.mark = ",", trim = TRUE)
minus <- function(x) sub("-", "\u2212", as.character(x))

# Text on a canvas-coloured patch, so hairlines never strike through it.
geom_note <- function(..., family = font_body) {
  geom_label(..., family = family, fill = pal$canvas, border.colour = NA,
             label.padding = unit(1.5, "pt"), label.r = unit(0, "pt"))
}

type_label <- function(existing) ifelse(existing == 1, "Existing firms", "New firms")

# ---- 1. Levels, ITT and Lee bounds ------------------------------------------

fig_itt_levels_bounds <- function(inp) {
  # Row positions: existing-firm block on top, one spare row for each block header.
  row_y <- function(existing, wave) (match(wave, rev(waves))) + ifelse(existing == 1, 5.2, 0)
  heads <- tibble(existing = c(1, 0), y = c(10.05, 4.85), label = type_label(existing))

  d <- inp$results |>
    filter(outcome == "ten") |>
    left_join(select(inp$lee, existing, wave, lee_lo = lower, lee_hi = upper), by = c("existing", "wave")) |>
    left_join(select(inp$resp_by_type, existing, wave, gap_pp), by = c("existing", "wave")) |>
    mutate(y = row_y(existing, wave), winner = control_mean + beta)

  rows <- list(
    geom_hline(data = d, aes(yintercept = y), colour = pal$grid, linewidth = 0.25),
    geom_hline(yintercept = 5.45, colour = pal$control, linewidth = 0.3)
  )
  ylim <- c(0.4, 10.4)
  base <- theme_editorial() + theme(panel.grid.major.y = element_blank(), axis.title.y = element_blank())
  key <- filter(d, existing == 1, wave == 1)

  levels_panel <- ggplot(d) + rows +
    geom_segment(aes(control_mean, y, xend = winner, yend = y), colour = pal$second, linewidth = 0.9) +
    geom_point(aes(control_mean, y), colour = pal$control, size = 2.9) +
    geom_point(aes(winner, y), colour = pal$treat, size = 2.9) +
    geom_note(aes(control_mean, y, label = pct(control_mean)), hjust = 1, nudge_x = -0.011, size = pt(9), colour = pal$ink) +
    geom_note(aes(winner, y, label = pct(winner)), hjust = 0, nudge_x = 0.011, size = pt(9), colour = pal$ink) +
    geom_text(data = heads, aes(-0.01, y, label = label), hjust = 0, fontface = "bold", size = pt(10), colour = pal$control, family = font_body) +
    annotate("text", x = key$control_mean, y = key$y + 0.45, label = "Control", hjust = 1, size = pt(8.5), colour = pal$control, fontface = "bold", family = font_body) +
    annotate("text", x = key$winner, y = key$y + 0.45, label = "Winners", hjust = 0, size = pt(8.5), colour = pal$treat, fontface = "bold", family = font_body) +
    scale_x_continuous(limits = c(-0.01, 0.52), breaks = seq(0, 0.5, 0.1), labels = pct, expand = c(0, 0)) +
    scale_y_continuous(limits = ylim, breaks = d$y, labels = paste("Year", d$wave), expand = c(0, 0)) +
    labs(title = "Share of applicants with 10+ workers", x = NULL,
         subtitle = "Winners = control mean + ITT") +
    base + theme(axis.text.y = element_text(colour = pal$ink))

  effect_panel <- ggplot(d) + rows +
    geom_vline(xintercept = 0, colour = pal$ink, linewidth = 0.35) +
    annotate("text", x = -0.006, y = 5.0, label = "No effect", hjust = 1, size = pt(8), colour = pal$muted, family = font_body) +
    geom_segment(aes(lee_lo, y, xend = lee_hi, yend = y), colour = pal$second, alpha = 0.45, linewidth = 4.2) +
    geom_segment(aes(lo, y, xend = hi, yend = y), colour = pal$treat, linewidth = 0.6) +
    geom_point(aes(beta, y), colour = pal$treat, size = 2.7) +
    annotate("text", x = -0.006, y = key$y + 0.45, label = "Lee bounds", hjust = 1, size = pt(8.5), fontface = "bold", colour = pal$second, family = font_body) +
    annotate("text", x = key$hi, y = key$y + 0.45, label = "ITT, 95% CI", hjust = 0.35, size = pt(8.5), fontface = "bold", colour = pal$treat, family = font_body) +
    scale_x_continuous(limits = c(-0.09, 0.36), breaks = seq(0, 0.3, 0.1), labels = \(x) ifelse(x == 0, "0", pp(x)), expand = c(0, 0)) +
    scale_y_continuous(limits = ylim, expand = c(0, 0)) +
    labs(title = "Effect of winning (percentage points)", x = NULL,
         subtitle = "Thick band = Lee (2009) attrition bounds") +
    base + theme(axis.text.y = element_blank())

  cells <- bind_rows(
    transmute(d, y, x = 1, label = sprintf("%s (%.1f)", pp(beta, 1), 100 * se)),
    transmute(d, y, x = 2, label = minus(sprintf("%+.1f", gap_pp))),
    transmute(d, y, x = 3, label = big(n))
  )
  table_panel <- ggplot(cells) + rows[[2]] +
    geom_text(aes(x, y, label = label), size = pt(9), colour = pal$ink, family = font_body) +
    annotate("text", x = 1:3, y = 10.05, label = c("ITT (SE)", "Response gap", "N"),
             size = pt(8.5), fontface = "bold", colour = pal$control, family = font_body) +
    scale_x_continuous(limits = c(0.4, 3.4), expand = c(0, 0)) +
    scale_y_continuous(limits = ylim, expand = c(0, 0)) +
    labs(title = "Precision and attrition", subtitle = "Gap = winners \u2212 control response, pp", x = NULL) +
    base + theme(axis.text = element_blank())

  annotate_figure(
    levels_panel + effect_panel + table_panel + plot_layout(widths = c(1.15, 1.15, 0.9)),
    title = "Winners were far likelier to reach 10+ workers by year 2; the gap narrowed by year 5",
    subtitle = "Intent-to-treat effect of winning a YouWiN! grant, by applicant type and years since application",
    caption = paste(
      "Outcome: applicant operates a firm with 10 or more workers (owner + wage + casual workers); applicants with no firm count as zero.",
      "ITT: OLS on random assignment with strata fixed effects (region \u00d7 existing \u00d7 female), one row per applicant,",
      "heteroskedasticity-robust SEs (no clustering). Lee bounds trim within strata and are not confidence intervals.",
      "In year 1 both the 95% CI and the Lee bounds include zero for both groups. The decline from year 3 to 5 is significant at 5% for new firms only.",
      sprintf("Experimental sample: %s existing-firm and %s new-firm applicants; N is the estimation sample.",
              big(inp$n$existing), big(inp$n$new)),
      source_note)
  )
}

# ---- 2. Credibility ----------------------------------------------------------

fig_credibility_waves <- function(inp) {
  bal <- inp$balance |> mutate(y = c(2, 1), label = c("Total workers", "10+ workers"))
  balance_panel <- ggplot(bal) +
    geom_vline(xintercept = 0, colour = pal$ink, linewidth = 0.35) +
    annotate("text", x = 0.012, y = 2.62, label = "No difference", hjust = 0, size = pt(8), colour = pal$muted, family = font_body) +
    geom_segment(aes(lo_sd, y, xend = hi_sd, yend = y), colour = pal$control, linewidth = 0.6) +
    geom_point(aes(beta_sd, y), colour = pal$control, size = 2.7) +
    geom_text(aes(beta_sd, y, label = minus(sprintf("%.2f SD", beta_sd))), hjust = 1.05, vjust = -0.9, size = pt(9), colour = pal$ink, family = font_body) +
    scale_x_continuous(limits = c(-0.4, 0.4), breaks = c(-0.4, -0.2, 0, 0.2, 0.4), labels = minus) +
    scale_y_continuous(limits = c(0.5, 2.75), breaks = bal$y, labels = bal$label) +
    labs(title = "A. Baseline balance, existing firms",
         subtitle = "Winner \u2212 control difference in control-group SDs, 95% CI", x = NULL, y = NULL) +
    theme_editorial() + theme(axis.text.y = element_text(colour = pal$ink))

  r <- inp$resp_by_type |> mutate(type = type_label(existing))
  lab <- filter(r, wave == 1)
  response_panel <- ggplot(r) +
    geom_segment(aes(wave, arm_0, xend = wave, yend = arm_1), colour = pal$second, linewidth = 0.9) +
    geom_point(aes(wave, arm_0), colour = pal$control, size = 2.5) +
    geom_point(aes(wave, arm_1), colour = pal$treat, size = 2.5) +
    geom_note(aes(wave, arm_1, label = minus(sprintf("%+.1f pp", gap_pp))), vjust = -0.5, size = pt(8.5), colour = pal$ink) +
    geom_note(data = lab, aes(wave, arm_0, label = "Control"), vjust = 1.5, size = pt(8.5), fontface = "bold", colour = pal$control) +
    geom_text(data = lab, aes(wave, arm_1, label = "Winners"), hjust = -0.2, vjust = 0.9, size = pt(8.5), fontface = "bold", colour = pal$treat, family = font_body) +
    facet_wrap(~type) +
    scale_x_continuous(limits = c(0.4, 5.6), breaks = waves) +
    scale_y_continuous(limits = c(0.65, 1), breaks = seq(0.7, 1, 0.1), labels = pct) +
    labs(title = "B. Share with an employment measure, by arm",
         subtitle = "Axis starts at 65%; labels show the response gap", x = "Years since application", y = NULL) +
    theme_editorial()

  annotate_figure(
    balance_panel + response_panel + plot_layout(widths = c(1, 1.35)),
    title = "Firms looked alike at baseline, but winners answered more follow-up surveys",
    subtitle = "Checks on the lottery (A) and on who answered the follow-up surveys (B)",
    caption = paste(
      sprintf("A: headcount reported at application; strata fixed effects, heteroskedasticity-robust SEs (no clustering), N = %s of %s existing-firm applicants with a baseline headcount (truncated at 100); new firms have none.",
              big(inp$balance$n[1]), big(inp$n$existing)),
      sprintf("B: share of all %s experimental applicants with a total-employment measure at each wave (owner + wage + casual workers; no firm = 0).",
              big(inp$n$existing + inp$n$new)),
      source_note)
  )
}

# ---- 3. Employment CDFs -----------------------------------------------------

fig_cdf_employment <- function(inp) {
  year_lab <- function(w) factor(paste("Year", w), levels = paste("Year", waves))
  cdf <- inp$cdf |> mutate(year = year_lab(wave))
  ks  <- inp$ks  |> mutate(year = year_lab(wave),
                           p_lab = ifelse(p_perm < 0.001, "p < 0.001", sprintf("p = %.3f", p_perm)))
  # P(10+) is one minus the CDF just below 10, i.e. at 9 workers.
  at10 <- cdf |> filter(workers == 9) |>
    transmute(existing, year, arm = ifelse(assigntreat == 1, "t", "c"), below = share) |>
    tidyr::pivot_wider(names_from = arm, values_from = below)

  type_row <- function(e, last) {
    k <- filter(ks, existing == e)
    p <- ggplot(filter(cdf, existing == e)) +
      geom_vline(xintercept = 9.5, colour = pal$ink, linewidth = 0.35) +
      geom_step(aes(workers, share, group = assigntreat, colour = factor(assigntreat)), linewidth = 0.8) +
      geom_segment(data = filter(at10, existing == e), aes(x = 9.5, xend = 9.5, y = t, yend = c), colour = pal$treat, linewidth = 1.6) +
      geom_note(data = filter(at10, existing == e),
                aes(10.6, 0.44, label = sprintf("10+ workers:\n%s of winners\n%s of control", pct(1 - t), pct(1 - c))),
                hjust = 0, vjust = 1, lineheight = 1.05, size = pt(8.5), colour = pal$ink) +
      geom_text(data = k, aes(11, 0.1, label = sprintf("KS D = %.2f, %s", D, p_lab)),
                hjust = 0, size = pt(8), colour = pal$muted, family = font_body) +
      facet_wrap(~year, nrow = 1) +
      scale_colour_manual(values = c("0" = pal$control, "1" = pal$treat)) +
      scale_x_continuous(limits = c(0, 30), breaks = c(0, 10, 20, 30), expand = c(0.01, 0)) +
      scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25), labels = pct, expand = c(0, 0.01)) +
      labs(title = sprintf("%s (N = %s to %s per wave)", type_label(e), big(min(k$n)), big(max(k$n))),
           x = if (last) "Total workers (owner + employees; no firm = 0)", y = NULL) +
      theme_editorial() + theme(panel.spacing.x = unit(14, "pt"))
    # Name the curves once per row, in the year-2 panel where they are furthest apart.
    tag <- tibble(year = year_lab(2), x = c(0.2, 14), y = if (e == 1) c(0.72, 0.69) else c(0.88, 0.71),
                  label = c("Control", "Winners"), col = c("0", "1"))
    p <- p + geom_note(data = tag, aes(x, y, label = label, colour = col), hjust = 0,
                       fontface = "bold", size = pt(8.5))
    p
  }

  annotate_figure(
    type_row(1, FALSE) / type_row(0, TRUE),
    title = "Winners ran larger firms across most of the size distribution, not just at the top",
    subtitle = "Share of applicants at or below each firm size. A lower curve means larger firms; the vertical line separates 9 from 10 workers",
    caption = paste(
      "Empirical CDFs among survey respondents in the experimental sample, without strata adjustment, so the 10+ gaps differ slightly from the ITTs.",
      "Existing-firm curves overlap above about 12 workers in year 1. The axis stops at 30 workers; the few larger firms stay in every denominator.",
      sprintf("KS D is the largest vertical gap; p-values come from %s reassignments of winner status within strata (one row per applicant, no clustering)",
              big(inp$n$perms)),
      "and do not correct for differential survey response.",
      source_note)
  )
}

# ---- Rendering --------------------------------------------------------------

figure_specs <- list(
  "fig-itt-levels-bounds" = list(build = fig_itt_levels_bounds, width = 11.5, height = 7),
  "fig-credibility-waves" = list(build = fig_credibility_waves, width = 11.5, height = 5),
  "fig-cdf-employment"    = list(build = fig_cdf_employment,    width = 11.5, height = 7.4)
)

render_figure <- function(name, inp) {
  s <- figure_specs[[name]]
  save_figure(s$build(inp), name, s$width, s$height)
}

# Runs only when called with Rscript, not when sourced from analysis.Rmd.
if (sys.nframe() == 0) {
  path <- here::here("output", "estimates", "figure_inputs.rds")
  if (!file.exists(path)) stop("Missing ", path, ". Knit analysis.Rmd first.")
  inp <- readRDS(path)
  for (f in names(figure_specs)) message("Wrote ", render_figure(f, inp))
}
