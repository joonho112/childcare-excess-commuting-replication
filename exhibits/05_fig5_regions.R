# =============================================================================
# exhibits/05_fig5_regions.R -- Figure 5: regional geography of excess
# =============================================================================
#
# Purpose : Panel (a) a binned choropleth of the home-region excess index
#           (aggregate only; no child locations); panel (b) ranked region
#           estimates with 95 percent percentile bootstrap intervals against
#           the statewide reference. Realized excess is highest in Birmingham
#           (70.4%) and lowest in Opelika (49.4%) -- not the rural Black Belt.
#
# Reads   : data/analytic/03_Tex.rds, 03_Tex_bootstrap.rds; TIGER 2020
#           geographies; outputs/key_numbers.csv
# Writes  : outputs/figures/fig5_regions.{pdf,png}
# Run     : Rscript exhibits/05_fig5_regions.R   (from the repository root)
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

source(file.path(
  normalizePath(Sys.getenv("P03_REPO_ROOT", unset = getwd()), mustWork = FALSE),
  "exhibits", "00_common.R"
))

CRS_MAP <- 26916

tex <- readRDS(p03_data("analytic", "03_Tex.rds"))
boot <- readRDS(p03_data("analytic", "03_Tex_bootstrap.rds"))
tiger <- readRDS(p03_data("interim", "01_tiger2020_geographies.rds"))
dyads_meta <- sf::st_drop_geometry(readRDS(p03_data("analytic", "01_dyads.rds")))
geography <- readRDS(p03_data("analytic", "01_dyad_geography.rds"))

assert_equal("Birmingham Tex",
             tex$home_region$T_ex[tex$home_region$level == "Birmingham"],
             key_value("Tex_region_birmingham"))
assert_equal("Opelika Tex",
             tex$home_region$T_ex[tex$home_region$level == "Opelika"],
             key_value("Tex_region_opelika"))

# County -> DHR region crosswalk (audited codebase step 5.1 logic) ------------
county_region <- unique(dyads_meta[
  !is.na(dyads_meta$provider_county) & !is.na(dyads_meta$region),
  c("provider_county", "region")
])
names(county_region)[1] <- "county_name"
dyad_geo <- merge(dyads_meta[, c("dyad_id", "home_county")], geography,
                  by = "dyad_id", all.x = TRUE)
tract_home <- as.data.table(dyad_geo)[
  , .N, by = .(tract_geoid, home_county)
][order(tract_geoid, -N, home_county), .SD[1L], by = tract_geoid]
tract_home[, county_fips := substr(tract_geoid, 3, 5)]
county_name_fips <- tract_home[!is.na(home_county), .(n = sum(N)),
                               by = .(county_fips, home_county)]
county_name_fips <- county_name_fips[
  order(county_fips, -n, home_county), .SD[1L], by = county_fips
]
county_map <- merge(as.data.frame(county_name_fips), county_region,
                    by.x = "home_county", by.y = "county_name", all.x = TRUE)
county_map$region[county_map$home_county == "Choctaw" &
                    is.na(county_map$region)] <- "Mobile"
county_map$region[county_map$home_county == "St. Clair" &
                    is.na(county_map$region)] <- "Birmingham"
stopifnot(nrow(county_map) == 67L, !anyNA(county_map$region))

tracts <- merge(tiger$tracts, county_map[, c("county_fips", "region")],
                by.x = "COUNTYFP", by.y = "county_fips", all.x = TRUE)
stopifnot(!anyNA(tracts$region))
regions_geo <- tracts |>
  group_by(region) |>
  summarise(.groups = "drop") |>
  sf::st_transform(CRS_MAP)
regions_geo <- merge(regions_geo, tex$home_region[, c("level", "n", "T_ex")],
                     by.x = "region", by.y = "level", all.x = TRUE)

# Shared binned scale ----------------------------------------------------------
bin_breaks <- c(0.45, 0.50, 0.55, 0.60, 0.65, 0.75)
bin_labels <- c("45–50%", "50–55%", "55–60%", "60–65%",
                "65% +")
bin_cols <- c("#FFFFCC", "#A1DAB4", "#41B6C4", "#2C7FB8", "#253494")
regions_geo$tex_bin <- cut(regions_geo$T_ex, breaks = bin_breaks,
                           labels = bin_labels, right = FALSE)

lab_pts <- sf::st_point_on_surface(regions_geo)
lab_xy <- as.data.frame(sf::st_coordinates(lab_pts))
lab_xy$region <- lab_pts$region
lab_xy$T_ex <- lab_pts$T_ex
nudge <- data.frame(
  region = c("Birmingham", "Huntsville", "Ft. Payne", "Tuscaloosa", "Talladega",
             "Mobile", "Montgomery", "Dothan", "Opelika"),
  dx = c(0, 0, 8000, -10000, 8000, -26000, -12000, 8000, 16000),
  dy = c(4000, 0, 8000, 0, -8000, -16000, -12000, -8000, 12000)
)
lab_xy <- merge(lab_xy, nudge, by = "region")
lab_xy$X <- lab_xy$X + lab_xy$dx
lab_xy$Y <- lab_xy$Y + lab_xy$dy
lab_xy$col <- ifelse(lab_xy$T_ex >= 0.60, "white", PAL[["charcoal"]])

p_map <- ggplot(regions_geo) +
  geom_sf(aes(fill = tex_bin), colour = "white", linewidth = 0.4) +
  geom_text(
    data = lab_xy,
    aes(X, Y, label = sprintf("%s\n%.1f%%", region, 100 * T_ex), colour = col),
    family = BASE_FAMILY, size = 2.3, lineheight = 0.95, fontface = "bold"
  ) +
  scale_fill_manual(values = bin_cols, drop = FALSE,
                    name = expression(italic(T)[ex])) +
  scale_colour_identity() +
  coord_sf(datum = NA, expand = FALSE) +
  theme_pub() +
  theme(
    axis.title = element_blank(), axis.text = element_blank(),
    axis.ticks = element_blank(), panel.grid = element_blank(),
    legend.position = "bottom",
    legend.key.height = unit(8.5, "pt"),
    legend.key.width = unit(11, "pt"),
    legend.margin = margin(t = -2)
  ) +
  guides(fill = guide_legend(nrow = 2, title.position = "left"))

# Panel (b): ranked estimates with CIs -----------------------------------------
ci <- boot$ci[boot$ci$dimension == "home_DHR_region", ]
ci <- merge(ci, tex$home_region[, c("level", "n")], by = "level")
ci$level <- factor(ci$level, levels = ci$level[order(ci$point_estimate)])
ci$tex_bin <- cut(ci$point_estimate, breaks = bin_breaks, labels = bin_labels,
                  right = FALSE)
overall_tex <- tex$overall$T_ex

p_rank <- ggplot(ci, aes(point_estimate, level)) +
  geom_vline(xintercept = overall_tex, linetype = "dashed",
             colour = PAL[["grey"]], linewidth = 0.35) +
  annotate("text", x = overall_tex, y = Inf, hjust = -0.06, vjust = 1.6,
           label = sprintf("statewide %.1f%%", 100 * overall_tex),
           family = BASE_FAMILY, size = 2.3, colour = PAL[["grey"]]) +
  geom_errorbar(aes(xmin = conf_low, xmax = conf_high), width = 0,
                orientation = "y", colour = PAL[["charcoal"]],
                linewidth = 0.5) +
  geom_point(aes(fill = tex_bin), size = 2.4, shape = 21,
             colour = PAL[["charcoal"]], stroke = 0.3) +
  scale_fill_manual(values = bin_cols, drop = FALSE, guide = "none") +
  scale_x_continuous(labels = fmt_pct0, breaks = seq(0.45, 0.75, 0.05),
                     limits = c(0.45, 0.745)) +
  labs(x = expression("Excess-commuting index" ~ italic(T)[ex]), y = NULL) +
  theme_pub() +
  theme(panel.grid.major.y = element_blank())

fig4 <- (p_map + p_rank) +
  plot_layout(widths = c(1.15, 1)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") &
  theme(plot.tag = element_text(size = 9, face = "bold", family = BASE_FAMILY))

save_pub(fig4, "fig5_regions", MM_FULL, 96)
