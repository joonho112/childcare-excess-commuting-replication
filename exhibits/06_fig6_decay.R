# =============================================================================
# exhibits/06_fig6_decay.R -- Figure 6: opportunity-adjusted travel-time decay
# =============================================================================
#
# Purpose : Panel (a) binned utilization rates (observed dyads per demand-
#           weighted eligible opportunity) with fitted exponential curves,
#           overall and by age (log-10 rate scale); panel (b) the fitted
#           relative weight versus three imposed accessibility conventions
#           (Luo-Qi step, hard 15-min cutoff, Davis beta=4). Fitted half-life
#           6.53 min; weight 0.20 at 15 min.
#
# Reads   : data/analytic/04_decay_fits.rds, 04_decay_comparison.rds;
#           outputs/key_numbers.csv
# Writes  : outputs/figures/fig6_decay.{pdf,png}
# Run     : Rscript exhibits/06_fig6_decay.R   (from the repository root)
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

source(file.path(
  normalizePath(Sys.getenv("P03_REPO_ROOT", unset = getwd()), mustWork = FALSE),
  "exhibits", "00_common.R"
))

fits <- readRDS(p03_data("analytic", "04_decay_fits.rds"))
comp <- readRDS(p03_data("analytic", "04_decay_comparison.rds"))

fs <- fits$fit_summary
fs_exp <- fs[fs$model == "exponential", ]
lambda_overall <- fs_exp$decay_parameter[fs_exp$stratum == "Overall"]
assert_equal("half-life", log(2) / lambda_overall,
             key_value("decay_half_life_overall"))

age_order <- c("Overall", "Infant (<1)", "Toddler (1-<3)", "Preschool (3-<6)",
               "School-age (6+)")
stopifnot(all(fs_exp$stratum %in% age_order))

# Panel (a): binned rates + fitted curves --------------------------------------
# Bins with zero observed trips cannot appear on the log-rate scale; they are
# omitted from the display (noted in the caption) but were part of the fit.
bins <- fits$bins[fits$bins$observed_n > 0, ]
bins$stratum <- factor(bins$stratum, levels = age_order)

curve_grid <- do.call(rbind, lapply(seq_len(nrow(fs_exp)), function(i) {
  data.frame(
    stratum = fs_exp$stratum[i],
    t = seq(0, 87.5, by = 0.5),
    rate = fs_exp$amplitude[i] * exp(-fs_exp$decay_parameter[i] *
                                       seq(0, 87.5, by = 0.5))
  )
}))
curve_grid$stratum <- factor(curve_grid$stratum, levels = age_order)

stratum_cols <- c(
  "Overall" = unname(PAL[["charcoal"]]),
  "Infant (<1)" = unname(PAL[["vermillion"]]),
  "Toddler (1-<3)" = unname(PAL[["orange"]]),
  "Preschool (3-<6)" = unname(PAL[["sky"]]),
  "School-age (6+)" = unname(PAL[["blue"]])
)
hl <- setNames(fs_exp$half_life_min, fs_exp$stratum)
stratum_labs <- sprintf("%s  (half-life %.1f min)", age_order,
                        hl[age_order])
names(stratum_labs) <- age_order

p_a <- ggplot() +
  geom_point(
    data = bins[bins$stratum == "Overall", ],
    aes(time_mid, utilization_rate, colour = stratum),
    size = 1.5, alpha = 0.9
  ) +
  geom_point(
    data = bins[bins$stratum != "Overall", ],
    aes(time_mid, utilization_rate, colour = stratum),
    size = 0.9, alpha = 0.55
  ) +
  geom_line(
    data = curve_grid[curve_grid$stratum == "Overall", ],
    aes(t, rate, colour = stratum), linewidth = 0.8
  ) +
  geom_line(
    data = curve_grid[curve_grid$stratum != "Overall", ],
    aes(t, rate, colour = stratum), linewidth = 0.4, alpha = 0.85
  ) +
  scale_colour_manual(values = stratum_cols, labels = stratum_labs,
                      name = NULL) +
  scale_y_log10(
    breaks = c(1e-5, 1e-4, 1e-3, 1e-2, 1e-1),
    labels = scales::label_log()
  ) +
  scale_x_continuous(breaks = seq(0, 90, 15),
                     expand = expansion(mult = 0.015)) +
  labs(x = "Routed travel time (min)",
       y = "Utilization per eligible opportunity") +
  theme_pub() +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.03, 0.06),
    legend.justification = c(0, 0),
    legend.key.height = unit(9, "pt"),
    legend.background = element_rect(fill = scales::alpha("white", 0.75),
                                     colour = NA)
  )

# Panel (b): relative weights vs imposed conventions ---------------------------
curves <- comp$curves[comp$curves$time_min <= 40, ]
spec_levels <- c("Empirical exponential", "Luo-Qi-style step (P01 15-min)",
                 "Davis beta=4 (20-min)", "Hard cutoff (15-min)")
spec_labels <- c("Empirical exponential",
                 "Three-zone step (5/10/15 min)",
                 expression("Davis" ~ beta == 4 ~ "(20-min cap)"),
                 "Hard 15-min cutoff")
curves$specification <- factor(curves$specification, levels = spec_levels)

half_life <- key_value("decay_half_life_overall")
reach5 <- key_value("decay_empirical_effective_5pct_min")

p_b <- ggplot(curves,
              aes(time_min, weight, colour = specification,
                  linetype = specification)) +
  geom_line(linewidth = 0.65) +
  annotate("segment", x = half_life, xend = half_life, y = 0, yend = 0.5,
           colour = PAL[["grey"]], linewidth = 0.3, linetype = "dotted") +
  annotate("segment", x = 0, xend = half_life, y = 0.5, yend = 0.5,
           colour = PAL[["grey"]], linewidth = 0.3, linetype = "dotted") +
  annotate("text", x = half_life + 0.7, y = 0.53, hjust = 0,
           label = sprintf("half-life %.1f min", half_life),
           family = BASE_FAMILY, size = 2.4, colour = PAL[["charcoal"]]) +
  annotate("segment", x = reach5, xend = reach5, y = 0, yend = 0.05,
           colour = PAL[["grey"]], linewidth = 0.3, linetype = "dotted") +
  annotate("text", x = reach5, y = 0.085, hjust = 0.62,
           label = sprintf("5%% weight at %.1f min", reach5),
           family = BASE_FAMILY, size = 2.4, colour = PAL[["charcoal"]]) +
  scale_colour_manual(
    values = c(unname(PAL[["blue"]]), unname(PAL[["orange"]]),
               unname(PAL[["green"]]), unname(PAL[["vermillion"]])),
    labels = spec_labels, name = NULL
  ) +
  scale_linetype_manual(
    values = c("solid", "longdash", "dotdash", "dotted"),
    labels = spec_labels, name = NULL
  ) +
  scale_x_continuous(breaks = seq(0, 40, 10),
                     expand = expansion(mult = 0.015)) +
  scale_y_continuous(labels = fmt_pct0, breaks = seq(0, 1, 0.25),
                     expand = expansion(mult = c(0.01, 0.03))) +
  labs(x = "Travel time (min)", y = "Relative accessibility weight") +
  theme_pub() +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.97, 0.97),
    legend.justification = c(1, 1),
    legend.key.height = unit(9, "pt"),
    legend.key.width = unit(20, "pt"),
    legend.background = element_rect(fill = scales::alpha("white", 0.75),
                                     colour = NA),
    legend.text = element_text(hjust = 0)
  )

fig6 <- (p_a + p_b) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") &
  theme(plot.tag = element_text(size = 9, face = "bold", family = BASE_FAMILY))

save_pub(fig6, "fig6_decay", MM_FULL, 68)
