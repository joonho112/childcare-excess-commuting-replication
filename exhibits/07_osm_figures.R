# =============================================================================
# exhibits/07_osm_figures.R -- OSM appendix figures E.1 and G.1
# =============================================================================
#
# Purpose : F-osm-bootstrap (OSM Fig. E.1) -- the sampling distribution of the
#           statewide excess index across the 1,000 dyad-bootstrap replicates,
#           with the point estimate and 2.5/97.5 percentile lines; F-osm-bypass
#           (OSM Fig. G.1) -- bypass burden by age group (mean minutes and the
#           share bypassing by more than 5 minutes).
#
# Reads   : data/analytic/02_bypass.rds, 03_Tex_bootstrap.rds;
#           outputs/key_numbers.csv (loaded via 00_common.R)
# Writes  : outputs/figures/F-osm-bypass.pdf, F-osm-bootstrap.pdf
# Run     : Rscript exhibits/07_osm_figures.R   (from the repository root)
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

source(file.path(
  normalizePath(Sys.getenv("P03_REPO_ROOT", unset = getwd()), mustWork = FALSE),
  "exhibits", "00_common.R"
))

# The OSM figures are written into the shared outputs/figures/ directory that
# 00_common.R resolves as FIG_DIR.
OSM_FIG_DIR <- FIG_DIR
dir.create(OSM_FIG_DIR, showWarnings = FALSE, recursive = TRUE)

save_osm <- function(plot, name, width_mm, height_mm) {
  ggsave(file.path(OSM_FIG_DIR, paste0(name, ".pdf")), plot,
         width = width_mm, height = height_mm, units = "mm",
         device = grDevices::pdf, useDingbats = FALSE)
  message("Saved ", name)
}

bypass <- readRDS(p03_data("analytic", "02_bypass.rds"))
boot <- readRDS(p03_data("analytic", "03_Tex_bootstrap.rds"))

# F-osm-bypass ------------------------------------------------------------------
age_order <- c("Infant (<1)", "Toddler (1-<3)", "Preschool (3-<6)",
               "School-age (6+)")
ba <- bypass$summary$age
ba$level <- factor(ba$level, levels = rev(age_order))
ov <- bypass$summary$overall
assert_equal("bypass mean", ov$mean_bypass_min, key_value("bypass_mean_min"))

p_a <- ggplot(ba, aes(mean_bypass_min, level)) +
  geom_vline(xintercept = ov$mean_bypass_min, colour = PAL[["grey"]],
             linetype = "dashed", linewidth = 0.35) +
  geom_segment(aes(x = 0, xend = mean_bypass_min, yend = level),
               colour = PAL[["light_grey"]], linewidth = 0.7) +
  geom_point(size = 2.3, colour = PAL[["blue"]]) +
  geom_text(aes(label = sprintf("%.1f", mean_bypass_min)), vjust = -0.9,
            family = BASE_FAMILY, size = 2.5, colour = PAL[["charcoal"]]) +
  scale_x_continuous(limits = c(0, 11), breaks = seq(0, 10, 2),
                     expand = expansion(mult = 0.01)) +
  labs(x = "Mean bypass (min)", y = NULL) +
  theme_pub() + theme(panel.grid.major.y = element_blank())

p_b <- ggplot(ba, aes(pct_bypass_gt_5 / 100, level)) +
  geom_vline(xintercept = ov$pct_bypass_gt_5 / 100, colour = PAL[["grey"]],
             linetype = "dashed", linewidth = 0.35) +
  geom_segment(aes(x = 0, xend = pct_bypass_gt_5 / 100, yend = level),
               colour = PAL[["light_grey"]], linewidth = 0.7) +
  geom_point(size = 2.3, colour = PAL[["orange"]]) +
  geom_text(aes(label = sprintf("%.1f%%", pct_bypass_gt_5)), vjust = -0.9,
            family = BASE_FAMILY, size = 2.5, colour = PAL[["charcoal"]]) +
  scale_x_continuous(labels = fmt_pct0, limits = c(0, 0.7),
                     breaks = seq(0, 0.6, 0.2),
                     expand = expansion(mult = 0.01)) +
  labs(x = "Share bypassing by more than 5 min", y = NULL) +
  theme_pub() +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())

fig_bypass <- (p_a + p_b) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") &
  theme(plot.tag = element_text(size = 9, face = "bold", family = BASE_FAMILY))
save_osm(fig_bypass, "F-osm-bypass", 160, 52)

# F-osm-bootstrap ---------------------------------------------------------------
rep_overall <- boot$replicates[boot$replicates$dimension == "overall", ]
stopifnot(nrow(rep_overall) == 1000L)
ci <- boot$ci[boot$ci$dimension == "overall", ]
pt <- ci$point_estimate
assert_equal("boot ci low", ci$conf_low, key_value("Tex_overall_ci_low"))

p_boot <- ggplot(rep_overall, aes(T_ex)) +
  geom_histogram(bins = 40, fill = PAL[["blue"]], colour = "white",
                 linewidth = 0.2) +
  geom_vline(xintercept = pt, colour = PAL[["vermillion"]], linewidth = 0.5) +
  geom_vline(xintercept = c(ci$conf_low, ci$conf_high),
             colour = PAL[["charcoal"]], linetype = "dashed",
             linewidth = 0.4) +
  annotate("text", x = pt, y = Inf, vjust = 1.6, hjust = -0.05,
           label = sprintf("point estimate %.2f%%", 100 * pt),
           family = BASE_FAMILY, size = 2.6, colour = PAL[["vermillion"]]) +
  scale_x_continuous(labels = fmt_pct) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = expression("Statewide" ~ italic(T)[ex] ~ "per bootstrap replicate"),
       y = "Replicates") +
  theme_pub()
save_osm(p_boot, "F-osm-bootstrap", 130, 62)
