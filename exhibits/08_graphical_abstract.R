# =============================================================================
# exhibits/08_graphical_abstract.R -- graphical abstract
# =============================================================================
#
# Purpose : The manuscript's graphical abstract (531 x 1328 px minimum,
#           readable at 5 x 13 cm). A three-beat storyline: observed vs minimum
#           travel -> who bears the excess -> revealed distance decay.
#
# Reads   : data/analytic/03_Tex.rds and related analytic objects;
#           outputs/key_numbers.csv
# Writes  : outputs/figures/graphical_abstract.{pdf,png}
# Run     : Rscript exhibits/08_graphical_abstract.R   (from the repository root)
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

source(file.path(
  normalizePath(Sys.getenv("P03_REPO_ROOT", unset = getwd()), mustWork = FALSE),
  "exhibits", "00_common.R"
))

tex <- readRDS(p03_data("analytic", "03_Tex.rds"))
boot <- readRDS(p03_data("analytic", "03_Tex_bootstrap.rds"))
comp <- readRDS(p03_data("analytic", "04_decay_comparison.rds"))

GA_BASE <- 11.5

# Beat 1: statewide dumbbell -----------------------------------------------
ov <- tex$overall
d1 <- data.frame(y = 1, tmin = ov$T_min_home, tobs = ov$T_obs)
p1 <- ggplot(d1) +
  geom_segment(aes(x = tmin, xend = tobs, y = y, yend = y),
               colour = PAL[["light_grey"]], linewidth = 5) +
  geom_point(aes(x = tmin, y = y), size = 7, shape = 21, stroke = 2.4,
             colour = PAL[["green"]], fill = "white") +
  geom_point(aes(x = tobs, y = y), size = 7, colour = PAL[["blue"]]) +
  annotate("text", x = ov$T_min_home, y = 1.30, label = "feasible\nminimum\n5.4 min",
           family = BASE_FAMILY, size = 4.1, lineheight = 0.92,
           colour = PAL[["green"]], fontface = "bold") +
  annotate("text", x = ov$T_obs, y = 1.30, label = "observed\nmean\n13.4 min",
           family = BASE_FAMILY, size = 4.1, lineheight = 0.92,
           colour = PAL[["blue"]], fontface = "bold") +
  annotate("text", x = (ov$T_min_home + ov$T_obs) / 2, y = 0.72,
           label = "59.8% excess commuting\n(95% CI 59.2–60.1%)",
           family = BASE_FAMILY, size = 4.3, lineheight = 0.95,
           colour = PAL[["charcoal"]]) +
  scale_x_continuous(limits = c(2, 17)) +
  scale_y_continuous(limits = c(0.45, 1.62)) +
  labs(title = "38,069 routed subsidy trips, Alabama") +
  theme_void(base_family = BASE_FAMILY) +
  theme(plot.title = element_text(size = GA_BASE + 1.5, face = "bold",
                                  hjust = 0.5, colour = PAL[["charcoal"]]))

# Beat 2: age forest ----------------------------------------------------------
ci <- boot$ci[boot$ci$dimension == "age_band", ]
age_order <- c("Infant (<1)", "Toddler (1-<3)", "Preschool (3-<6)",
               "School-age (6+)")
ci$level <- factor(ci$level, levels = rev(age_order))
p2 <- ggplot(ci, aes(point_estimate, level)) +
  geom_vline(xintercept = ov$T_ex, linetype = "dashed",
             colour = PAL[["grey"]], linewidth = 0.5) +
  geom_errorbar(aes(xmin = conf_low, xmax = conf_high), width = 0,
                orientation = "y", colour = PAL[["charcoal"]],
                linewidth = 0.9) +
  geom_point(size = 4.6, colour = PAL[["blue"]]) +
  geom_point(data = ci[ci$level == "Infant (<1)", ], size = 4.6,
             colour = PAL[["vermillion"]]) +
  scale_x_continuous(labels = fmt_pct0, breaks = c(0.60, 0.64, 0.68),
                     limits = c(0.585, 0.688)) +
  labs(title = "Infants bear the largest burden",
       x = NULL, y = NULL) +
  theme_pub(base_size = GA_BASE) +
  theme(plot.title = element_text(size = GA_BASE + 1.5, face = "bold",
                                  hjust = 0.5, colour = PAL[["charcoal"]]),
        axis.text = element_text(size = GA_BASE - 0.5),
        panel.grid.major.y = element_blank())

# Beat 3: decay ---------------------------------------------------------------
cv <- comp$curves[comp$curves$time_min <= 40 &
                    comp$curves$specification %in%
                    c("Empirical exponential", "Hard cutoff (15-min)"), ]
cv$specification <- factor(cv$specification,
                           levels = c("Empirical exponential",
                                      "Hard cutoff (15-min)"))
p3 <- ggplot(cv, aes(time_min, weight, colour = specification,
                     linetype = specification)) +
  geom_line(linewidth = 1.2) +
  annotate("text", x = 26.5, y = 0.40, label = "revealed use:\n6.5-min half-life",
           family = BASE_FAMILY, size = 3.9, lineheight = 0.95,
           colour = PAL[["blue"]], hjust = 0) +
  annotate("text", x = 16.2, y = 0.87, label = "imposed\n15-min cutoff",
           family = BASE_FAMILY, size = 3.9, lineheight = 0.95,
           colour = PAL[["vermillion"]], hjust = 0) +
  scale_colour_manual(values = c(unname(PAL[["blue"]]),
                                 unname(PAL[["vermillion"]])),
                      guide = "none") +
  scale_linetype_manual(values = c("solid", "dotted"), guide = "none") +
  scale_y_continuous(labels = fmt_pct0, breaks = c(0, 0.5, 1)) +
  scale_x_continuous(breaks = c(0, 15, 30)) +
  labs(title = "Hard catchments miss 29.7% of trips",
       x = "travel time (min)", y = NULL) +
  theme_pub(base_size = GA_BASE) +
  theme(plot.title = element_text(size = GA_BASE + 1.5, face = "bold",
                                  hjust = 0.5, colour = PAL[["charcoal"]]),
        axis.text = element_text(size = GA_BASE - 0.5),
        axis.title.x = element_text(size = GA_BASE - 0.5))

ga <- (p1 | p2 | p3) +
  plot_layout(widths = c(1.25, 1, 1)) &
  theme(plot.margin = margin(6, 10, 6, 10))

out <- file.path(FIG_DIR, "graphical_abstract.png")
ggsave(out, ga, width = 1328 / 100, height = 531 / 100, units = "in",
       dpi = 100, device = ragg::agg_png, bg = "white")
ggsave(sub("png$", "pdf", out), ga, width = 13.28, height = 5.31,
       units = "in", device = grDevices::pdf, useDingbats = FALSE)
message("Saved graphical abstract (1328 x 531 px)")
