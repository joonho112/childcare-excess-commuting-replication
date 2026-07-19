# =============================================================================
# exhibits/01_fig1_setting.R -- Figure 1: study setting
# =============================================================================
#
# Purpose : Panel (a) maps the subsidy-participating licensed providers (public
#           business locations; no child data), the nine DHR service regions,
#           and the 23-county Black Belt (the enumeration in HJR139), at
#           statewide extent. Panel (b) shows retained subsidy children and
#           participating licensed day capacity by DHR region (aggregate).
#
# Reads   : data/analytic/01_supply.rds, 01_dyad_geography.rds; TIGER 2020
#           geographies; outputs/key_numbers.csv (loaded via 00_common.R)
# Writes  : outputs/figures/fig1_setting.{pdf,png}
# Run     : Rscript exhibits/01_fig1_setting.R   (from the repository root)
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

source(file.path(
  normalizePath(Sys.getenv("P03_REPO_ROOT", unset = getwd()), mustWork = FALSE),
  "exhibits", "00_common.R"
))

CRS_MAP <- 26916 # NAD83 / UTM 16N (Alabama spans -88.5 to -84.9)

tiger <- readRDS(p03_data("interim", "01_tiger2020_geographies.rds"))
supply <- readRDS(p03_data("analytic", "01_supply.rds"))
dyads_meta <- sf::st_drop_geometry(
  readRDS(p03_data("analytic", "01_dyads.rds"))
)
geography <- readRDS(p03_data("analytic", "01_dyad_geography.rds"))
black_belt <- utils::read.csv(
  file.path(P03_CODEBASE, "provenance", "02_black_belt_definition.csv"),
  stringsAsFactors = FALSE
)

# County geometry from official tracts ---------------------------------------
counties <- tiger$tracts |>
  group_by(COUNTYFP) |>
  summarise(.groups = "drop")

# County -> DHR region crosswalk, replicated from audited codebase step 5.1 --
county_region <- unique(
  dyads_meta[
    !is.na(dyads_meta$provider_county) & !is.na(dyads_meta$region),
    c("provider_county", "region")
  ]
)
names(county_region)[1] <- "county_name"
stopifnot(!anyDuplicated(county_region$county_name))

dyad_geo <- merge(
  dyads_meta[, c("dyad_id", "home_county")], geography,
  by = "dyad_id", all.x = TRUE
)
tract_home <- as.data.table(dyad_geo)[
  , .N, by = .(tract_geoid, home_county)
][order(tract_geoid, -N, home_county), .SD[1L], by = tract_geoid]
tract_home[, county_fips := substr(tract_geoid, 3, 5)]
county_name_fips <- tract_home[!is.na(home_county), .(n = sum(N)),
                               by = .(county_fips, home_county)]
county_name_fips <- county_name_fips[
  order(county_fips, -n, home_county), .SD[1L], by = county_fips
]
county_map <- merge(
  as.data.frame(county_name_fips),
  county_region, by.x = "home_county", by.y = "county_name", all.x = TRUE
)
county_map$region[county_map$home_county == "Choctaw" &
                    is.na(county_map$region)] <- "Mobile"
county_map$region[county_map$home_county == "St. Clair" &
                    is.na(county_map$region)] <- "Birmingham"
stopifnot(nrow(county_map) == 67L, !anyNA(county_map$region))

counties <- merge(counties, county_map,
                  by.x = "COUNTYFP", by.y = "county_fips", all.x = TRUE)

# Black Belt flag from the official FIPS register (offline tigris table),
# independent of the restricted dyad extract.
fips_al <- tigris::fips_codes[tigris::fips_codes$state == "AL", ]
fips_al$county_name <- sub(" County$", "", fips_al$county)
bb_fips <- fips_al$county_code[fips_al$county_name %in% black_belt$county]
stopifnot(length(bb_fips) == 23L)
counties$black_belt <- counties$COUNTYFP %in% bb_fips
stopifnot(sum(counties$black_belt) == 23L)

counties_m <- sf::st_transform(counties, CRS_MAP)
regions_m <- counties_m |>
  group_by(region) |>
  summarise(.groups = "drop")
bb_m <- counties_m |>
  filter(black_belt) |>
  summarise()
state_m <- summarise(counties_m)
supply_m <- sf::st_transform(supply, CRS_MAP)

supply_m$type3 <- factor(
  as.character(supply_m$facility_type),
  levels = c("Center", "Family Home", "Group Home")
)
stopifnot(!anyNA(supply_m$type3), nrow(supply_m) == 1237L)
stopifnot(sum(supply_m$capacity_licensed_day) == key_value("capacity_effective_primary"))

region_labels <- sf::st_point_on_surface(regions_m)
lab_xy <- as.data.frame(sf::st_coordinates(region_labels))
lab_xy$region <- region_labels$region
# Nudge labels away from dense provider clusters for legibility.
nudge <- data.frame(
  region = c("Birmingham", "Huntsville", "Ft. Payne", "Tuscaloosa", "Talladega",
             "Mobile", "Montgomery", "Dothan", "Opelika"),
  dx = c(-8000, -12000, 14000, -22000, 22000, -34000, -34000, 12000, 26000) ,
  dy = c(16000, 8000, 12000, -6000, -14000, -16000, -26000, -12000, 20000)
)
lab_xy <- merge(lab_xy, nudge, by = "region", all.x = TRUE)
lab_xy$X <- lab_xy$X + lab_xy$dx
lab_xy$Y <- lab_xy$Y + lab_xy$dy

# On-map cue for the Black Belt shading (west-central contiguous block).
bb_pt <- sf::st_coordinates(sf::st_point_on_surface(bb_m))
bb_anno <- data.frame(
  X = bb_pt[1, 1] - 42000, Y = bb_pt[1, 2] - 34000, label = "Black Belt"
)

# Panel (a): setting map ------------------------------------------------------
p_map <- ggplot() +
  geom_sf(data = bb_m, fill = "#F3E5D0", colour = NA) +
  geom_sf(data = counties_m, fill = NA, colour = "#D8D8D8", linewidth = 0.12) +
  geom_sf(data = regions_m, fill = NA, colour = PAL[["grey"]], linewidth = 0.38) +
  geom_sf(data = state_m, fill = NA, colour = PAL[["charcoal"]], linewidth = 0.45) +
  geom_sf(
    data = supply_m,
    aes(size = capacity_licensed_day, fill = type3),
    shape = 21, colour = "white", stroke = 0.12, alpha = 0.75
  ) +
  geom_text(
    data = lab_xy, aes(X, Y, label = region),
    family = BASE_FAMILY, size = 2.35, colour = PAL[["charcoal"]],
    fontface = "bold"
  ) +
  geom_text(
    data = bb_anno, aes(X, Y, label = label),
    family = BASE_FAMILY, size = 2.3, colour = "#8A6D3B", fontface = "italic"
  ) +
  scale_fill_manual(
    values = c(
      Center = unname(PAL[["blue"]]),
      `Family Home` = unname(PAL[["orange"]]),
      `Group Home` = unname(PAL[["green"]])
    ),
    name = "Provider type",
    guide = guide_legend(override.aes = list(size = 2.6, alpha = 1), order = 1,
                         title.position = "left", nrow = 1)
  ) +
  scale_size_area(
    max_size = 3.4, breaks = c(50, 150, 300),
    name = "Licensed day capacity",
    guide = guide_legend(
      override.aes = list(fill = "grey55", colour = "white"), order = 2,
      title.position = "left", nrow = 1
    )
  ) +
  ggspatial::annotation_scale(
    location = "br", width_hint = 0.28, height = unit(0.14, "cm"),
    text_cex = 0.55, bar_cols = c(PAL[["charcoal"]], "white"),
    pad_x = unit(0.55, "cm"), pad_y = unit(0.25, "cm")
  ) +
  ggspatial::annotation_north_arrow(
    location = "tr", which_north = "true",
    height = unit(0.75, "cm"), width = unit(0.55, "cm"),
    style = ggspatial::north_arrow_orienteering(
      line_col = PAL[["charcoal"]], fill = c("white", PAL[["charcoal"]]),
      text_size = 5
    )
  ) +
  coord_sf(datum = NA, expand = FALSE) +
  theme_pub() +
  theme(
    axis.title = element_blank(), axis.text = element_blank(),
    axis.ticks = element_blank(), panel.grid = element_blank(),
    legend.position = "bottom",
    legend.box = "vertical",
    legend.direction = "horizontal",
    legend.spacing.y = unit(0, "pt"),
    legend.box.spacing = unit(2, "pt"),
    legend.margin = margin(0, 0, 0, 0)
  )

# Map policy: show only the study area (no wider locator inset).
# Black Belt shading is identified in the caption and by an on-map annotation.

# Panel (b): demand and participating capacity by region ----------------------
t2 <- utils::read.csv(
  file.path(P03_CODEBASE, "outputs", "tables", "T2_data.csv"),
  stringsAsFactors = FALSE
)
demand_region <- t2[t2$section == "Home DHR region", c("level", "n")]
names(demand_region) <- c("region", "children")

supply_region <- sf::st_drop_geometry(supply_m) |>
  group_by(region) |>
  summarise(
    providers = n(),
    capacity = sum(capacity_licensed_day),
    .groups = "drop"
  )
ctx <- merge(demand_region, supply_region, by = "region", all = TRUE)
stopifnot(nrow(ctx) == 9L, !anyNA(ctx))
stopifnot(sum(ctx$children) == key_value("n_dyads"))
ctx$region <- factor(ctx$region, levels = ctx$region[order(ctx$children)])

ctx_long <- rbind(
  data.frame(region = ctx$region, what = "Retained subsidy children",
             value = ctx$children),
  data.frame(region = ctx$region, what = "Licensed day slots (participating)",
             value = ctx$capacity)
)
ctx_long$what <- factor(
  ctx_long$what,
  levels = c("Retained subsidy children", "Licensed day slots (participating)")
)

p_ctx <- ggplot(ctx_long, aes(value / 1000, region, fill = what)) +
  geom_col(position = position_dodge2(reverse = TRUE, padding = 0.12),
           width = 0.72) +
  scale_fill_manual(
    values = c(
      `Retained subsidy children` = unname(PAL[["charcoal"]]),
      `Licensed day slots (participating)` = unname(PAL[["light_grey"]])
    ),
    name = NULL
  ) +
  scale_x_continuous(
    expand = expansion(mult = c(0, 0.05)),
    breaks = seq(0, 20, 5)
  ) +
  labs(x = "Thousands", y = NULL) +
  theme_pub() +
  theme(
    legend.position = "bottom",
    legend.direction = "vertical",
    legend.key.height = unit(8, "pt"),
    legend.margin = margin(t = -4),
    panel.grid.major.y = element_blank()
  )

# Assemble --------------------------------------------------------------------
fig1 <- (p_map + p_ctx) +
  plot_layout(widths = c(1.35, 1)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") &
  theme(plot.tag = element_text(size = 9, face = "bold", family = BASE_FAMILY))

save_pub(fig1, "fig1_setting", MM_FULL, 118)
