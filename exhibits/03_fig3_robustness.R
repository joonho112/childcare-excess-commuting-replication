# =============================================================================
# exhibits/03_fig3_robustness.R -- Figure 3: robustness of the excess estimate
# =============================================================================
#
# Purpose : Panel (a) dual-anchor sensitivity -- redefined observed and minimum
#           costs (dumbbells) under the home-only anchor and the LODES
#           work-corridor tolerances (tau = 5/10/15 min); panel (b) the
#           normalized index under each cost definition (NOT rank-comparable
#           across definitions); panel (c) the MAUP check, tract vs block-group
#           origins. Absolute excess stays 7.4-8.2 min across definitions.
#
# Reads   : data/analytic/03_lp_workplace.rds, 03_maup.rds;
#           outputs/key_numbers.csv
# Writes  : outputs/figures/fig3_robustness.{pdf,png}
# Run     : Rscript exhibits/03_fig3_robustness.R   (from the repository root)
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

source(file.path(
  normalizePath(Sys.getenv("P03_REPO_ROOT", unset = getwd()), mustWork = FALSE),
  "exhibits", "00_common.R"
))

dual <- readRDS(p03_data("analytic", "03_lp_workplace.rds"))
maup <- readRDS(p03_data("analytic", "03_maup.rds"))

# Base pdf device cannot encode Greek glyphs in text layers; spell out tau.
d <- dual$comparison
d$scenario <- ifelse(is.na(d$tau_min), "Home only",
                     sprintf("Corridor: %d min", d$tau_min))
d$scenario <- factor(d$scenario, levels = rev(c(
  "Home only", "Corridor: 5 min", "Corridor: 10 min", "Corridor: 15 min"
)))
assert_equal("dual tau10 Tmin", d$T_min[which(d$tau_min == 10)],
             key_value("T_min_dual_anchor_tau10"))
assert_equal("dual tau10 excess", d$excess_minutes[which(d$tau_min == 10)],
             key_value("excess_minutes_dual_anchor_tau10"))

# Panel (a): cost dumbbells ----------------------------------------------------
p_a <- ggplot(d, aes(y = scenario)) +
  geom_segment(aes(x = T_min, xend = T_obs, yend = scenario),
               colour = PAL[["light_grey"]], linewidth = 1.6) +
  geom_point(aes(x = T_min, shape = "Minimum"), size = 2.2,
             colour = PAL[["green"]], fill = "white", stroke = 0.9) +
  geom_point(aes(x = T_obs, shape = "Observed"), size = 2.2,
             colour = PAL[["blue"]]) +
  geom_text(aes(x = (T_min + T_obs) / 2,
                label = sprintf("+%.1f", excess_minutes)),
            vjust = -0.9, family = BASE_FAMILY, size = 2.4,
            colour = PAL[["charcoal"]]) +
  scale_shape_manual(
    name = NULL, values = c(Minimum = 21, Observed = 16),
    guide = guide_legend(override.aes = list(
      colour = c(PAL[["green"]], PAL[["blue"]]), size = 2.2
    ))
  ) +
  scale_x_continuous(limits = c(0, 14.4), breaks = seq(0, 14, 2),
                     expand = expansion(mult = 0.01)) +
  labs(x = "Mean generalized travel cost (min)", y = NULL) +
  theme_pub() +
  theme(legend.position = "bottom", legend.margin = margin(t = -6),
        panel.grid.major.y = element_blank())

# Panel (b): normalized index --------------------------------------------------
p_b <- ggplot(d, aes(T_ex, scenario)) +
  geom_segment(aes(x = 0, xend = T_ex, yend = scenario),
               colour = PAL[["light_grey"]], linewidth = 0.7) +
  geom_point(size = 2.2, colour = PAL[["vermillion"]]) +
  geom_text(aes(label = fmt_pct(T_ex)), vjust = -0.85,
            family = BASE_FAMILY, size = 2.4, colour = PAL[["charcoal"]]) +
  scale_x_continuous(labels = fmt_pct0, limits = c(0, 1),
                     breaks = seq(0, 1, 0.25),
                     expand = expansion(mult = 0.01)) +
  labs(x = expression(italic(T)[ex] ~ "(definition-specific)"), y = NULL) +
  theme_pub() +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank())

# Panel (c): MAUP --------------------------------------------------------------
m <- maup$comparison
m$geography <- factor(m$geography,
                      levels = rev(c("Census tract", "Census block group")))
assert_equal("BG Tex", m$T_ex[m$geography == "Census block group"],
             key_value("Tex_block_group"))

p_c <- ggplot(m, aes(T_ex, geography)) +
  geom_segment(aes(x = 0.55, xend = T_ex, yend = geography),
               colour = PAL[["light_grey"]], linewidth = 0.7) +
  geom_point(size = 2.4, colour = PAL[["purple"]]) +
  geom_text(aes(label = sprintf("%.2f%%  (min %.2f min)",
                                100 * T_ex, T_min)),
            vjust = -0.95, hjust = 0.75, family = BASE_FAMILY, size = 2.35,
            colour = PAL[["charcoal"]]) +
  scale_x_continuous(labels = fmt_pct0, limits = c(0.55, 0.63),
                     breaks = seq(0.56, 0.62, 0.02),
                     expand = expansion(mult = 0.01)) +
  labs(x = expression(italic(T)[ex] ~ "by origin geography"), y = NULL) +
  theme_pub() +
  theme(panel.grid.major.y = element_blank())

fig5 <- (p_a + p_b + p_c) +
  plot_layout(widths = c(1.35, 0.85, 0.95)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") &
  theme(plot.tag = element_text(size = 9, face = "bold", family = BASE_FAMILY))

save_pub(fig5, "fig3_robustness", MM_FULL, 58)
