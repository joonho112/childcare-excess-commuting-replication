#!/usr/bin/env Rscript

# =============================================================================
# 05-1_make_figures.R -- analysis figures F1-F7 and privacy-safe web map
# =============================================================================
#
# Purpose : Build the in-repo, analysis-grade figures F1-F7 and a privacy-safe
#           interactive leaflet map from the analytic objects, reconciling
#           every plotted value to outputs/key_numbers.csv within 1e-10.
#           Note: the manuscript's final publication artwork
#           (Figures 1-6 plus the graphical abstract) is built separately by
#           the exhibits/ scripts; this step backs the analysis figures only.
#
# Phase   : 5 -- Outputs
# Reads   : data/analytic/03_Tex.rds, 03_Tex_bootstrap.rds, 03_lp_workplace.rds,
#           03_maup.rds, 04_decay_comparison.rds, 01_observed_commute.rds,
#           02_observed_summary.rds, 02_bypass.rds, 01_supply.rds, 01_dyads.rds,
#           01_dyad_geography.rds; data/interim/01_tiger2020_geographies.rds;
#           outputs/key_numbers.csv
# Writes  : outputs/figures/F1-F7.{png,pdf}; outputs/maps/leaflet_Tex.html;
#           provenance/05_chart_contracts.csv, 05_figure_data_checks.csv,
#           05_visual_privacy_audit.csv
# Gate    : visual privacy audit -- figures and map show no child locations,
#           only public licensed-provider points and administrative aggregates;
#           no plotted public cell below 10 dyads
# Run     : Rscript scripts/05-1_make_figures.R
# Author  : JoonHo Lee (jlee296@ua.edu)
# License : MIT
# =============================================================================

options(stringsAsFactors = FALSE, warn = 1)
source(file.path("R", "fct_io.R"))
source(file.path("R", "fct_commute.R"))
source(file.path("R", "fct_viz.R"))

required_packages <- c(
  "data.table", "dplyr", "ggplot2", "sf", "scales", "patchwork",
  "leaflet", "htmlwidgets", "ragg"
)
missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing)) {
  stop("Missing packages: ", paste(missing, collapse = ", "), call. = FALSE)
}

script_id <- "scripts/05-1_make_figures.R"
tex <- readRDS(p03_path("data", "analytic", "03_Tex.rds"))
bootstrap <- readRDS(p03_path("data", "analytic", "03_Tex_bootstrap.rds"))
dual <- readRDS(p03_path("data", "analytic", "03_lp_workplace.rds"))
maup <- readRDS(p03_path("data", "analytic", "03_maup.rds"))
decay <- readRDS(p03_path("data", "analytic", "04_decay_comparison.rds"))
observed <- readRDS(p03_path("data", "analytic", "01_observed_commute.rds"))
observed_summary <- readRDS(
  p03_path("data", "analytic", "02_observed_summary.rds")
)
bypass <- readRDS(p03_path("data", "analytic", "02_bypass.rds"))
supply <- readRDS(p03_path("data", "analytic", "01_supply.rds"))
dyads_path <- p03_path("data", "analytic", "01_dyads.rds")
dyads_provider <- sf::st_drop_geometry(readRDS(dyads_path))[
  , c("provider_county", "region")
]
geography <- readRDS(p03_path("data", "analytic", "01_dyad_geography.rds"))
tiger <- readRDS(p03_path("data", "interim", "01_tiger2020_geographies.rds"))
key_numbers <- utils::read.csv(
  p03_path("outputs", "key_numbers.csv"), stringsAsFactors = FALSE
)

key_value <- function(key) {
  hit <- key_numbers$value[key_numbers$key == key]
  if (length(hit) != 1L) stop("Missing/nonunique key: ", key, call. = FALSE)
  suppressWarnings(as.numeric(hit))
}

# Chart contracts persist the intended question, takeaway, non-colour
# encodings, and public-output constraints for review.
contracts <- data.frame(
  figure = paste0("F", 1:7),
  question = c(
    "Where is normalized excess commuting highest?",
    "What is the shape and policy-relevant tail of observed travel time?",
    "How does normalized excess commuting differ by child age?",
    "How do home and LODES-corridor anchors change absolute and normalized excess?",
    "How does the empirical decay compare with commonly imposed functions?",
    "How much farther do families travel than the nearest eligible provider?",
    "Is the excess index sensitive to tract versus block-group origins?"
  ),
  takeaway = c(
    "Birmingham has the largest DHR-region T_ex and Opelika the smallest.",
    "The distribution is right-skewed and 29.7% of commutes exceed 15 minutes.",
    "Infants have both the longest observed mean and highest age-stratum T_ex.",
    "A 10-minute corridor lowers absolute excess but raises normalized T_ex because T_min falls faster.",
    "The empirical curve retains nonzero weight well beyond 15 minutes.",
    "Mean bypass is 8.6 minutes and is largest for infants among age groups.",
    "T_ex changes by only 0.54 percentage points at block-group resolution."
  ),
  chart_family = c(
    "binned choropleth", "histogram plus threshold bars", "dot and interval",
    "paired dot plots", "multi-line curve", "paired dot plots", "dot comparison"
  ),
  non_color_encoding = c(
    "region labels and legend bins", "panel structure and data labels",
    "confidence intervals and direct labels", "panel and direct labels",
    "line type and direct legend", "panel and direct labels", "direct labels"
  ),
  output = "static PNG/PDF at 300 dpi; aggregated public data only",
  stringsAsFactors = FALSE
)

# F1 region geometry. DHR regions are sourced as a unique county service
# crosswalk; official tract FIPS supplies the geographic join.
county_region <- unique(dyads_provider[
  !is.na(dyads_provider$provider_county) & !is.na(dyads_provider$region),
])
names(county_region)[1] <- "home_county"
if (anyDuplicated(county_region$home_county)) {
  stop("County-to-region crosswalk is not unique.", call. = FALSE)
}
dyads_home <- sf::st_drop_geometry(readRDS(dyads_path))[
  , c("dyad_id", "home_county")
]
dyad_geo <- merge(dyads_home, geography, by = "dyad_id", all.x = TRUE)
tract_home <- data.table::as.data.table(dyad_geo)[
  , .N, by = .(tract_geoid, home_county)
][order(tract_geoid, -N, home_county), .SD[1L], by = tract_geoid]
tract_home[, county_fips := substr(tract_geoid, 3, 5)]
county_name_fips <- tract_home[!is.na(home_county), .(
  n = sum(N)
), by = .(county_fips, home_county)]
county_name_fips <- county_name_fips[
  order(county_fips, -n, home_county), .SD[1L], by = county_fips
]
county_map <- merge(
  as.data.frame(county_name_fips), county_region,
  by = "home_county", all.x = TRUE
)
county_map$region[county_map$home_county == "Choctaw" &
                    is.na(county_map$region)] <- "Mobile"
county_map$region[county_map$home_county == "St. Clair" &
                    is.na(county_map$region)] <- "Birmingham"
if (nrow(county_map) != 67L || anyNA(county_map$region)) {
  stop("Official county-to-region geometry crosswalk is incomplete.", call. = FALSE)
}

tracts <- merge(
  tiger$tracts, county_map[, c("county_fips", "region")],
  by.x = "COUNTYFP", by.y = "county_fips", all.x = TRUE
)
if (anyNA(tracts$region)) stop("At least one Alabama tract lacks a region.")
region_geometry <- tracts |>
  dplyr::group_by(region) |>
  dplyr::summarise(.groups = "drop")
region_geometry <- merge(
  region_geometry, tex$home_region[, c("level", "n", "T_ex")],
  by.x = "region", by.y = "level", all.x = TRUE
)
region_labels <- sf::st_point_on_surface(sf::st_transform(region_geometry, 26930))
region_labels <- sf::st_transform(region_labels, sf::st_crs(region_geometry))
region_labels$label_colour <- ifelse(
  region_labels$T_ex >= 0.64, "white", P03_COLORS[["charcoal"]]
)

p1 <- ggplot2::ggplot(region_geometry) +
  ggplot2::geom_sf(
    ggplot2::aes(fill = T_ex), colour = "white", linewidth = 0.35
  ) +
  ggplot2::geom_sf_text(
    data = region_labels,
    ggplot2::aes(
      label = paste0(region, "\n", scales::percent(T_ex, 0.1)),
      colour = label_colour
    ),
    size = 2.4, lineheight = 0.9
  ) +
  ggplot2::scale_fill_stepsn(
    colours = c("#FFF7BC", "#A1DAB4", "#41B6C4", "#2C7FB8", "#253494"),
    breaks = c(0.50, 0.55, 0.60, 0.65, 0.70),
    limits = c(0.48, 0.71), labels = scales::label_percent(accuracy = 1),
    name = expression(T[ex])
  ) +
  ggplot2::scale_colour_identity() +
  ggplot2::coord_sf(datum = NA) +
  ggplot2::labs(
    title = "Excess commuting varies across Alabama DHR regions",
    subtitle = "Home-anchored excess share above the capacity-constrained minimum",
    caption = paste0(
      "Independent region LPs use the full fixed eligible-provider capacity.\n",
      "No child locations are shown."
    )
  ) +
  p03_theme() +
  ggplot2::theme(
    axis.title = ggplot2::element_blank(), axis.text = ggplot2::element_blank(),
    panel.grid = ggplot2::element_blank()
  )
save_publication_plot(p1, "F1", 7.2, 6.4)

# Interactive map: aggregate region polygons plus public licensed-provider
# locations. Popups exclude provider IDs, names, addresses, and child data.
region_web <- sf::st_transform(region_geometry, 4326)
supply_web <- sf::st_transform(supply, 4326)
pal <- leaflet::colorBin(
  palette = c("#FFF7BC", "#A1DAB4", "#41B6C4", "#2C7FB8", "#253494"),
  domain = region_web$T_ex, bins = c(0.48, 0.52, 0.56, 0.60, 0.64, 0.71),
  na.color = "transparent"
)
map <- leaflet::leaflet(region_web, options = leaflet::leafletOptions(
  minZoom = 6, preferCanvas = TRUE
)) |>
  leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
  leaflet::addPolygons(
    fillColor = ~pal(T_ex), fillOpacity = 0.70, color = "#FFFFFF",
    weight = 1, smoothFactor = 0.5,
    label = ~sprintf("%s: T_ex %.1f%% (n=%s)", region, 100 * T_ex,
                     format(n, big.mark = ",")),
    group = "DHR-region excess commuting"
  ) |>
  leaflet::addCircleMarkers(
    data = supply_web, radius = 2.5, stroke = FALSE, fillOpacity = 0.65,
    fillColor = P03_COLORS[["vermillion"]],
    label = ~sprintf("Licensed subsidy provider; type: %s; day capacity: %s",
                     as.character(facility_type), capacity_licensed_day),
    clusterOptions = leaflet::markerClusterOptions(), group = "Licensed providers"
  ) |>
  leaflet::addLegend(
    pal = pal, values = ~T_ex, title = "Excess commuting share",
    position = "bottomright",
    labFormat = leaflet::labelFormat(
      transform = function(x) 100 * x, suffix = "%"
    )
  ) |>
  leaflet::addLayersControl(
    overlayGroups = c("DHR-region excess commuting", "Licensed providers"),
    options = leaflet::layersControlOptions(collapsed = FALSE)
  )
htmlwidgets::saveWidget(
  map, p03_path("outputs", "maps", "leaflet_Tex.html"),
  selfcontained = TRUE, title = "P03 Alabama excess commuting"
)

# F2 aggregate histogram and policy-threshold tail shares.
hist_bin <- data.table::as.data.table(observed)[, .(
  n = .N
), by = .(bin_start = pmin(floor(travel_time_min / 2) * 2, 90))]
hist_bin <- hist_bin[n >= P03_MIN_PUBLIC_CELL]
hist_main <- hist_bin[bin_start < 60]
tail_points <- data.frame(
  threshold = c(15, 20, 30, 60, 90),
  label = c(">15", ">20", ">30", ">60", ">90")
)
tail_points$pct <- vapply(
  tail_points$threshold,
  function(value) 100 * mean(observed$travel_time_min > value), numeric(1)
)
p2a <- ggplot2::ggplot(hist_main, ggplot2::aes(bin_start, n)) +
  ggplot2::geom_col(width = 1.85, fill = P03_COLORS[["blue"]]) +
  ggplot2::geom_vline(
    xintercept = c(15, 30), linetype = c("dashed", "dotted"),
    colour = P03_COLORS[["vermillion"]], linewidth = 0.5
  ) +
  ggplot2::scale_x_continuous(breaks = seq(0, 60, 10)) +
  ggplot2::coord_cartesian(xlim = c(0, 60), expand = FALSE) +
  ggplot2::scale_y_continuous(labels = scales::label_comma()) +
  ggplot2::labs(
    x = "Observed one-way travel time (minutes)", y = "Dyads",
    title = "Most trips are short, but the distribution has a long right tail"
  ) + p03_theme()
p2b <- ggplot2::ggplot(
  tail_points, ggplot2::aes(pct, stats::reorder(label, -threshold))
) +
  ggplot2::geom_col(fill = P03_COLORS[["orange"]], width = 0.65) +
  ggplot2::geom_text(
    ggplot2::aes(label = sprintf("%.1f%%", pct)), hjust = -0.12, size = 3.2
  ) +
  ggplot2::scale_x_continuous(
    limits = c(0, 38), breaks = c(0, 10, 20, 30),
    labels = function(x) paste0(x, "%"), expand = c(0, 0)
  ) +
  ggplot2::labs(
    x = "Share of dyads", y = "Travel-time threshold",
    title = "Share beyond selected thresholds"
  ) + p03_theme()
p2 <- p2a + p2b + patchwork::plot_layout(widths = c(1.55, 1)) +
  patchwork::plot_annotation(
    subtitle = sprintf(
      "N=%s; mean %.1f min, median %.1f min, p95 %.1f min",
      format(nrow(observed), big.mark = ","), observed_summary$overall$mean_min,
      observed_summary$overall$median_min, observed_summary$overall$p95_min
    ),
    caption = "Histogram suppresses public bins with fewer than 10 dyads; threshold shares are statewide aggregates.",
    theme = p03_theme()
  )
save_publication_plot(p2, "F2", 9.2, 5.3)

# F3 age-specific independent LP estimates and percentile bootstrap CIs.
age_ci <- bootstrap$ci[bootstrap$ci$dimension == "age_band",
                       c("level", "point_estimate", "conf_low", "conf_high")]
age_ci <- merge(
  age_ci, tex$age[, c("level", "n", "T_obs")], by = "level", all.x = TRUE
)
age_order <- c(
  "Infant (<1)", "Toddler (1-<3)", "Preschool (3-<6)", "School-age (6+)"
)
age_ci$display <- sprintf(
  "%s  (observed %.1f min)", age_ci$level, age_ci$T_obs
)
age_ci$display <- factor(
  age_ci$display,
  levels = age_ci$display[match(rev(age_order), age_ci$level)]
)
p3 <- ggplot2::ggplot(age_ci, ggplot2::aes(point_estimate, display)) +
  ggplot2::geom_vline(
    xintercept = tex$overall$T_ex, linetype = "dashed",
    colour = P03_COLORS[["grey"]]
  ) +
  ggplot2::geom_errorbar(
    ggplot2::aes(xmin = conf_low, xmax = conf_high), width = 0,
    orientation = "y",
    colour = P03_COLORS[["charcoal"]], linewidth = 0.65
  ) +
  ggplot2::geom_point(size = 3.1, colour = P03_COLORS[["blue"]]) +
  ggplot2::geom_text(
    ggplot2::aes(label = scales::percent(point_estimate, 0.1)),
    nudge_y = 0.18, size = 3.2, colour = P03_COLORS[["blue"]]
  ) +
  ggplot2::scale_x_continuous(
    labels = scales::label_percent(accuracy = 1), limits = c(0.59, 0.68),
    breaks = c(0.60, 0.62, 0.64, 0.66, 0.68)
  ) +
  ggplot2::labs(
    x = expression(T[ex]), y = NULL,
    title = "Infants face the longest observed travel and highest excess share",
    subtitle = "Dots are independent age-stratum LP estimates; bars are 1,000-replicate percentile bootstrap CIs",
    caption = "Dashed line: overall excess index (59.8%). Focused horizontal scale begins at 59%."
  ) + p03_theme()
save_publication_plot(p3, "F3", 7.7, 4.8)

# F4 dual-anchor sensitivity. Absolute and normalized outcomes answer distinct
# questions, so they are displayed together rather than conflated.
dual_plot <- dual$comparison
dual_plot$scenario <- ifelse(
  dual_plot$anchor == "Home only", "Home only",
  paste0("Corridor: ", dual_plot$tau_min, " min")
)
dual_plot$scenario <- factor(
  dual_plot$scenario,
  levels = rev(c(
    "Home only", "Corridor: 5 min", "Corridor: 10 min", "Corridor: 15 min"
  ))
)
p4a <- ggplot2::ggplot(dual_plot, ggplot2::aes(excess_minutes, scenario)) +
  ggplot2::geom_segment(
    ggplot2::aes(x = 0, xend = excess_minutes, yend = scenario),
    linewidth = 0.7, colour = P03_COLORS[["light_grey"]]
  ) +
  ggplot2::geom_point(size = 3, colour = P03_COLORS[["blue"]]) +
  ggplot2::geom_text(
    ggplot2::aes(label = sprintf("%.2f", excess_minutes)),
    nudge_y = 0.18, size = 3.1
  ) +
  ggplot2::scale_x_continuous(limits = c(0, 9), breaks = c(0, 2, 4, 6, 8)) +
  ggplot2::labs(
    x = "Absolute excess (minutes)", y = NULL,
    title = "Absolute excess falls for 10- and 15-minute corridors"
  ) + p03_theme()
p4b <- ggplot2::ggplot(dual_plot, ggplot2::aes(T_ex, scenario)) +
  ggplot2::geom_segment(
    ggplot2::aes(x = 0, xend = T_ex, yend = scenario),
    linewidth = 0.7, colour = P03_COLORS[["light_grey"]]
  ) +
  ggplot2::geom_point(size = 3, colour = P03_COLORS[["vermillion"]]) +
  ggplot2::geom_text(
    ggplot2::aes(label = scales::percent(T_ex, 0.1)),
    nudge_y = 0.18, size = 3.1
  ) +
  ggplot2::scale_x_continuous(
    labels = scales::label_percent(accuracy = 1), limits = c(0, 0.92),
    breaks = c(0, 0.25, 0.50, 0.75)
  ) +
  ggplot2::labs(
    x = expression(T[ex]), y = NULL,
    title = "The normalized share rises as minimum travel falls"
  ) + p03_theme()
p4 <- p4a + p4b + patchwork::plot_annotation(
  title = "Dual-anchor sensitivity changes the denominator as well as observed cost",
  subtitle = "LODES worker-weighted workplace corridor proxy; detour valued at 50 km/h",
  caption = "Workplaces are not observed for subsidy families. The corridor specification is a tract-level sensitivity analysis, not an individual commute estimate.",
  theme = p03_theme()
)
save_publication_plot(p4, "F4", 9.3, 5.1)

# F5 empirical versus imposed decay, with line type as redundant encoding.
curve_plot <- decay$curves[decay$curves$time_min <= 40, ]
curve_levels <- c(
  "Empirical exponential", "Luo-Qi-style step (P01 15-min)",
  "Davis beta=4 (20-min)", "Hard cutoff (15-min)"
)
curve_plot$specification <- factor(curve_plot$specification, levels = curve_levels)
p5 <- ggplot2::ggplot(
  curve_plot,
  ggplot2::aes(time_min, weight, colour = specification, linetype = specification)
) +
  ggplot2::geom_line(linewidth = 0.9) +
  ggplot2::geom_vline(
    xintercept = c(15, 20), colour = P03_COLORS[["grey"]],
    linetype = c("dashed", "dotted"), linewidth = 0.4
  ) +
  ggplot2::scale_colour_manual(
    values = c(
      P03_COLORS[["blue"]], P03_COLORS[["orange"]],
      P03_COLORS[["green"]], P03_COLORS[["vermillion"]]
    ), name = NULL
  ) +
  ggplot2::scale_linetype_manual(
    values = c("solid", "longdash", "dotdash", "dotted"), name = NULL
  ) +
  ggplot2::scale_x_continuous(breaks = seq(0, 40, 5)) +
  ggplot2::scale_y_continuous(
    labels = scales::label_percent(accuracy = 1), limits = c(0, 1.01)
  ) +
  ggplot2::labs(
    x = "Travel time (minutes)", y = "Relative accessibility weight",
    title = "The empirical decay retains meaningful weight beyond 15 minutes",
    subtitle = "Opportunity-adjusted revealed-use fit versus imposed accessibility functions",
    caption = "Empirical half-life: 6.53 min; 5% threshold: 28.21 min. Davis formula: exp(-t^4/1000) within 20 minutes."
  ) + p03_theme()
save_publication_plot(p5, "F5", 8.4, 5.5)

# F6 age-specific bypass burden in both minutes and threshold prevalence.
bypass_age <- bypass$summary$age
bypass_age$level <- factor(bypass_age$level, levels = rev(age_order))
p6a <- ggplot2::ggplot(bypass_age, ggplot2::aes(mean_bypass_min, level)) +
  ggplot2::geom_vline(
    xintercept = bypass$summary$overall$mean_bypass_min,
    colour = P03_COLORS[["grey"]], linetype = "dashed"
  ) +
  ggplot2::geom_point(size = 3, colour = P03_COLORS[["blue"]]) +
  ggplot2::geom_text(
    ggplot2::aes(label = sprintf("%.1f", mean_bypass_min)),
    nudge_y = 0.17, size = 3.1
  ) +
  ggplot2::scale_x_continuous(limits = c(0, 11), breaks = seq(0, 10, 2)) +
  ggplot2::labs(
    x = "Mean bypass (minutes)", y = NULL,
    title = "Additional time beyond nearest eligible provider"
  ) + p03_theme()
p6b <- ggplot2::ggplot(bypass_age, ggplot2::aes(pct_bypass_gt_5, level)) +
  ggplot2::geom_vline(
    xintercept = bypass$summary$overall$pct_bypass_gt_5,
    colour = P03_COLORS[["grey"]], linetype = "dashed"
  ) +
  ggplot2::geom_point(size = 3, colour = P03_COLORS[["orange"]]) +
  ggplot2::geom_text(
    ggplot2::aes(label = sprintf("%.1f%%", pct_bypass_gt_5)),
    nudge_y = 0.17, size = 3.1
  ) +
  ggplot2::scale_x_continuous(
    limits = c(0, 68), breaks = c(0, 20, 40, 60),
    labels = function(x) paste0(x, "%")
  ) +
  ggplot2::labs(
    x = "Share bypassing by >5 minutes", y = NULL,
    title = "Prevalence of meaningful bypass"
  ) + p03_theme()
p6 <- p6a + p6b + patchwork::plot_annotation(
  title = "Infant families bear the largest bypass burden among age groups",
  subtitle = "Attended travel time minus the nearest routed age-eligible participating provider",
  caption = "Dashed lines show statewide means (8.63 minutes; 55.0% above five minutes).",
  theme = p03_theme()
)
save_publication_plot(p6, "F6", 9.2, 5.0)

# F7 MAUP comparison.
maup_plot <- maup$comparison
maup_plot$geography <- factor(
  maup_plot$geography,
  levels = rev(c("Census tract", "Census block group"))
)
p7 <- ggplot2::ggplot(maup_plot, ggplot2::aes(T_ex, geography)) +
  ggplot2::geom_segment(
    ggplot2::aes(x = 0.57, xend = T_ex, yend = geography),
    linewidth = 0.8, colour = P03_COLORS[["light_grey"]]
  ) +
  ggplot2::geom_point(size = 3.4, colour = P03_COLORS[["green"]]) +
  ggplot2::geom_text(
    ggplot2::aes(label = scales::percent(T_ex, 0.01)),
    nudge_y = 0.15, size = 3.3
  ) +
  ggplot2::scale_x_continuous(
    limits = c(0.57, 0.615), breaks = seq(0.57, 0.61, 0.01),
    labels = scales::label_percent(accuracy = 1)
  ) +
  ggplot2::labs(
    x = expression(T[ex]), y = NULL,
    title = "The excess index is stable across origin geography",
    subtitle = "The block-group index is 0.54 percentage points below the tract estimate",
    caption = "Focused horizontal scale begins at 57%. Both LPs retain routed centroid-to-provider times for intrazonal assignments."
  ) + p03_theme()
save_publication_plot(p7, "F7", 7.5, 3.8)

# Reconcile plotted values against the single-source-of-truth registry.
checks <- data.frame(
  check = c(
    "overall_Tex", "overall_Tex_ci_low", "overall_Tex_ci_high",
    "observed_mean", "bypass_mean", "bypass_gt5",
    "dual_tau10_Tex", "dual_tau10_Tmin", "block_group_Tex",
    "decay_half_life", "region_Birmingham_Tex", "region_Opelika_Tex"
  ),
  figure_value = c(
    tex$overall$T_ex,
    bootstrap$ci$conf_low[bootstrap$ci$dimension == "overall"],
    bootstrap$ci$conf_high[bootstrap$ci$dimension == "overall"],
    observed_summary$overall$mean_min,
    bypass$summary$overall$mean_bypass_min,
    bypass$summary$overall$pct_bypass_gt_5,
    dual$comparison$T_ex[which(dual$comparison$tau_min == 10)],
    dual$comparison$T_min[which(dual$comparison$tau_min == 10)],
    maup$comparison$T_ex[maup$comparison$geography == "Census block group"],
    log(2) / decay$recommended$lambda_per_min,
    tex$home_region$T_ex[tex$home_region$level == "Birmingham"],
    tex$home_region$T_ex[tex$home_region$level == "Opelika"]
  ),
  key = c(
    "Tex_overall", "Tex_overall_ci_low", "Tex_overall_ci_high",
    "commute_min_mean", "bypass_mean_min", "pct_bypass_gt_5",
    "Tex_dual_anchor_tau10", "T_min_dual_anchor_tau10", "Tex_block_group",
    "decay_half_life_overall", "Tex_region_birmingham", "Tex_region_opelika"
  ), stringsAsFactors = FALSE
)
checks$key_value <- vapply(checks$key, key_value, numeric(1))
checks$absolute_difference <- abs(checks$figure_value - checks$key_value)
checks$passed <- checks$absolute_difference < 1e-10
if (!all(checks$passed)) stop("Figure data failed key-number reconciliation.")

figure_files <- unlist(lapply(paste0("F", 1:7), function(id) {
  c(
    p03_path("outputs", "figures", paste0(id, ".png")),
    p03_path("outputs", "figures", paste0(id, ".pdf"))
  )
}))
if (!all(file.exists(figure_files)) || any(file.info(figure_files)$size <= 0)) {
  stop("At least one figure file is missing or empty.", call. = FALSE)
}
map_path <- p03_path("outputs", "maps", "leaflet_Tex.html")
if (!file.exists(map_path) || file.info(map_path)$size <= 0) {
  stop("Leaflet export is missing or empty.", call. = FALSE)
}

utils::write.csv(
  contracts, p03_path("provenance", "05_chart_contracts.csv"),
  row.names = FALSE, quote = TRUE
)
utils::write.csv(
  checks, p03_path("provenance", "05_figure_data_checks.csv"),
  row.names = FALSE, quote = TRUE
)
utils::write.csv(
  data.frame(
    public_output = c(
      paste0("outputs/figures/F", 1:7, ".{png,pdf}"),
      "outputs/maps/leaflet_Tex.html"
    ),
    contains_child_points = FALSE,
    minimum_cell_rule = "No plotted public subgroup cell below 10; licensed provider points contain no child data",
    stringsAsFactors = FALSE
  ),
  p03_path("provenance", "05_visual_privacy_audit.csv"),
  row.names = FALSE, quote = TRUE
)

cat("P03 Step 5.1 passed. Figures and map:\n")
print(file.info(c(figure_files, map_path))[, "size", drop = FALSE])
cat("\nNumeric checks:\n")
print(checks)
