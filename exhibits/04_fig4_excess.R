# =============================================================================
# exhibits/04_fig4_excess.R -- Figure 4: excess commuting by stratum
# =============================================================================
#
# Purpose : Panel (a) observed vs capacity-constrained minimum mean travel time
#           (dumbbells) for the statewide sample, age groups, and Black Belt
#           areas; panel (b) the normalized excess index T_ex with 95 percent
#           percentile bootstrap intervals for age, area, and funding strata.
#           Strata are INDEPENDENT marginal LPs (each stratum's demand against
#           the full fixed provider capacity), not a joint decomposition.
#
# Reads   : data/analytic/03_Tex.rds, 03_Tex_bootstrap.rds;
#           outputs/key_numbers.csv
# Writes  : outputs/figures/fig4_excess.{pdf,png}
# Run     : Rscript exhibits/04_fig4_excess.R   (from the repository root)
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

source(file.path(
  normalizePath(Sys.getenv("P03_REPO_ROOT", unset = getwd()), mustWork = FALSE),
  "exhibits", "00_common.R"
))

tex <- readRDS(p03_data("analytic", "03_Tex.rds"))
boot <- readRDS(p03_data("analytic", "03_Tex_bootstrap.rds"))

assert_equal("overall Tex", tex$overall$T_ex, key_value("Tex_overall"))
assert_equal("overall Tmin", tex$overall$T_min_home, key_value("T_min_home"))

age_order <- c("Infant (<1)", "Toddler (1-<3)", "Preschool (3-<6)",
               "School-age (6+)")
area_order <- c("Black Belt (23 counties)", "Rest of Alabama")
fund_order <- c("JOBS", "Other", "Early Head Start", "At Risk",
                "Protective Services", "Foster Care")

# Panel (a): dumbbells ---------------------------------------------------------
dumb <- rbind(tex$overall, tex$age, tex$black_belt)
dumb$group <- c("All", rep("Age group", 4), rep("Home area", 2))
dumb$level[dumb$level == "All dyads"] <- "Statewide"
dumb$level[dumb$level == "Black Belt (23 counties)"] <- "Black Belt"
row_order <- c("Statewide", age_order, "Black Belt", "Rest of Alabama")
dumb$level <- factor(dumb$level, levels = rev(row_order))
dumb$group <- factor(dumb$group, levels = c("All", "Age group", "Home area"))

p_a <- ggplot(dumb, aes(y = level)) +
  geom_segment(aes(x = T_min_home, xend = T_obs, yend = level),
               colour = PAL[["light_grey"]], linewidth = 1.6) +
  geom_point(aes(x = T_min_home, shape = "Minimum"), size = 2.2,
             colour = PAL[["green"]], fill = "white", stroke = 0.9) +
  geom_point(aes(x = T_obs, shape = "Observed"), size = 2.2,
             colour = PAL[["blue"]]) +
  geom_text(
    aes(x = (T_min_home + T_obs) / 2,
        label = sprintf("+%.1f", excess_minutes)),
    vjust = -0.9, family = BASE_FAMILY, size = 2.4,
    colour = PAL[["charcoal"]]
  ) +
  scale_shape_manual(
    name = NULL,
    values = c(Minimum = 21, Observed = 16),
    guide = guide_legend(
      override.aes = list(
        colour = c(PAL[["green"]], PAL[["blue"]]), size = 2.2
      )
    )
  ) +
  scale_x_continuous(limits = c(0, 16.4), breaks = seq(0, 16, 4),
                     expand = expansion(mult = 0.01)) +
  labs(x = "Mean one-way travel time (min)", y = NULL) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  theme_pub() +
  theme(
    legend.position = "bottom",
    legend.margin = margin(t = -6),
    strip.text.y = element_text(angle = 0, hjust = 0),
    panel.grid.major.y = element_blank(),
    panel.spacing.y = unit(3, "pt")
  )

# Panel (b): T_ex forest with bootstrap CIs ------------------------------------
ci <- boot$ci
ci$group <- c(
  age_band = "Age group", black_belt = "Home area",
  funding_group = "Funding group", overall = "All",
  home_DHR_region = "Region"
)[ci$dimension]
forest <- ci[ci$dimension %in% c("age_band", "black_belt", "funding_group"), ]
forest$level[forest$level == "Black Belt (23 counties)"] <- "Black Belt"
f_order <- c(age_order, "Black Belt", "Rest of Alabama", fund_order)
forest$level <- factor(forest$level, levels = rev(f_order))
forest$group <- factor(forest$group,
                       levels = c("Age group", "Home area", "Funding group"))

overall_tex <- tex$overall$T_ex
overall_ci <- ci[ci$dimension == "overall", ]

p_b <- ggplot(forest, aes(point_estimate, level)) +
  annotate(
    "rect", xmin = overall_ci$conf_low, xmax = overall_ci$conf_high,
    ymin = -Inf, ymax = Inf, fill = PAL[["light_grey"]], alpha = 0.35
  ) +
  geom_vline(xintercept = overall_tex, linetype = "dashed",
             colour = PAL[["grey"]], linewidth = 0.35) +
  geom_errorbar(aes(xmin = conf_low, xmax = conf_high), width = 0,
                orientation = "y", colour = PAL[["charcoal"]],
                linewidth = 0.5) +
  geom_point(size = 1.9, colour = PAL[["blue"]]) +
  geom_text(
    aes(x = conf_high, label = fmt_pct(point_estimate)),
    hjust = -0.15, family = BASE_FAMILY, size = 2.4,
    colour = PAL[["charcoal"]]
  ) +
  scale_x_continuous(
    labels = fmt_pct0, limits = c(0.45, 0.745),
    breaks = seq(0.45, 0.70, 0.05), expand = expansion(mult = 0.01)
  ) +
  labs(
    x = expression("Excess-commuting index" ~ italic(T)[ex]),
    y = NULL
  ) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  theme_pub() +
  theme(
    strip.text.y = element_text(angle = 0, hjust = 0),
    panel.grid.major.y = element_blank(),
    panel.spacing.y = unit(3, "pt")
  )

fig3 <- (p_a + p_b) +
  plot_layout(widths = c(1, 1.15)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") &
  theme(plot.tag = element_text(size = 9, face = "bold", family = BASE_FAMILY))

save_pub(fig3, "fig4_excess", MM_FULL, 92)
