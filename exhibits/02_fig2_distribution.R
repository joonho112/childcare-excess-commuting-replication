# =============================================================================
# exhibits/02_fig2_distribution.R -- Figure 2: observed travel-time distribution
# =============================================================================
#
# Purpose : Panel (a) a histogram of observed one-way home-to-provider travel
#           time in 2-minute public bins (cells with n < 10 suppressed); panel
#           (b) the complementary cumulative share of trips exceeding each
#           travel time, with the 15/20/30-minute policy thresholds marked.
#           N = 38,069 dyads; mean 13.43 min, median 10.04, p95 33.47.
#
# Reads   : data/analytic/01_observed_commute.rds; outputs/key_numbers.csv
# Writes  : outputs/figures/fig2_distribution.{pdf,png}
# Run     : Rscript exhibits/02_fig2_distribution.R   (from the repository root)
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

source(file.path(
  normalizePath(Sys.getenv("P03_REPO_ROOT", unset = getwd()), mustWork = FALSE),
  "exhibits", "00_common.R"
))

observed <- readRDS(p03_data("analytic", "01_observed_commute.rds"))
obs_sum <- readRDS(p03_data("analytic", "02_observed_summary.rds"))

tt <- observed$travel_time_min
stopifnot(length(tt) == key_value("n_dyads"))
assert_equal("observed mean", mean(tt), key_value("commute_min_mean"))

# Panel (a) -------------------------------------------------------------------
hist_bin <- as.data.table(observed)[, .(n = .N),
  by = .(bin_start = pmin(floor(travel_time_min / 2) * 2, 90))
]
hist_bin <- hist_bin[n >= MIN_PUBLIC_CELL]
hist_main <- hist_bin[bin_start < 60]

mean_min <- key_value("commute_min_mean")
median_min <- key_value("commute_min_median")

p_a <- ggplot(hist_main, aes(bin_start + 1, n / 1000)) +
  geom_col(width = 1.9, fill = PAL[["blue"]], colour = NA) +
  geom_vline(xintercept = median_min, colour = PAL[["charcoal"]],
             linetype = "dashed", linewidth = 0.35) +
  geom_vline(xintercept = mean_min, colour = PAL[["vermillion"]],
             linetype = "solid", linewidth = 0.35) +
  annotate("text", x = median_min + 0.8, y = 5.28, hjust = 0,
           label = sprintf("median %.1f", median_min),
           family = BASE_FAMILY, size = 2.5, colour = PAL[["charcoal"]]) +
  annotate("text", x = mean_min + 0.8, y = 4.62, hjust = 0,
           label = sprintf("mean %.1f", mean_min),
           family = BASE_FAMILY, size = 2.5, colour = PAL[["vermillion"]]) +
  scale_x_continuous(breaks = seq(0, 60, 10), expand = expansion(mult = 0.01)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  coord_cartesian(xlim = c(0, 60)) +
  labs(x = "Observed one-way travel time (min)",
       y = "Dyads (thousands)") +
  theme_pub()

# Panel (b) -------------------------------------------------------------------
grid_t <- seq(0, 60, by = 0.5)
ccdf <- data.frame(
  t = grid_t,
  share = vapply(grid_t, function(v) mean(tt > v), numeric(1))
)
marks <- data.frame(t = c(15, 20, 30))
marks$share <- vapply(marks$t, function(v) mean(tt > v), numeric(1))
assert_equal("share >15", 100 * marks$share[1],
             key_value("pct_observed_commutes_over_15"), tol = 1e-6)

p_b <- ggplot(ccdf, aes(t, share)) +
  geom_line(colour = PAL[["blue"]], linewidth = 0.6) +
  geom_segment(
    data = marks, aes(x = t, xend = t, y = 0, yend = share),
    colour = PAL[["grey"]], linetype = "dotted", linewidth = 0.3
  ) +
  geom_point(data = marks, aes(t, share), colour = PAL[["vermillion"]],
             size = 1.6) +
  geom_text(
    data = marks,
    aes(t, share, label = sprintf("%.1f%% > %d min", 100 * share, t)),
    family = BASE_FAMILY, size = 2.5, hjust = -0.08, vjust = -0.45,
    colour = PAL[["charcoal"]]
  ) +
  scale_x_continuous(breaks = seq(0, 60, 10), expand = expansion(mult = 0.01)) +
  scale_y_continuous(labels = fmt_pct0, breaks = seq(0, 1, 0.25),
                     expand = expansion(mult = c(0, 0.03))) +
  coord_cartesian(xlim = c(0, 60), ylim = c(0, 1)) +
  labs(x = "Travel-time threshold t (min)",
       y = "Share of trips exceeding t") +
  theme_pub()

fig2 <- (p_a + p_b) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") &
  theme(plot.tag = element_text(size = 9, face = "bold", family = BASE_FAMILY))

save_pub(fig2, "fig2_distribution", MM_FULL, 62)
