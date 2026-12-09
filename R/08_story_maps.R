# =============================================================================
# 08_story_maps.R
# Static maps and one chart for the scroll story on the home page (index.qmd).
#
# Each scene of the story has its own image, so the page stays light and works
# on phones. Maps use the same colours and class breaks as the interactive Map
# page: displacement at 90 days per 1,000 people, in fifths of neighbourhoods
# (as built), on a paper-to-cyan-to-ink ramp in the project colours. The
# municipality each scene is about is outlined in the project orange.
#
# Boundaries are the full 2021 DA cartographic boundary file (not the
# simplified web file), so coastlines hold up when zoomed in. Water and areas
# outside BC are left as paper; BC areas outside the study area are grey.
#
# Input:  data/da_results.csv, data/results_rate_ratios.csv, and the DA
#         boundary zip named in R/00_config.R
# Output: images/story/*.png
# =============================================================================

library(sf)
library(dplyr)
library(readr)
library(ggplot2)

source("R/00_config.R")
source("R/theme_eb.R")
eb_use("bc-cascadia-scenario")

out_dir <- "images/story"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

main <- "#00737D"; pop <- "#FF7A1A"; light <- "#00E5FF"; ink <- eb_col$ink

# -----------------------------------------------------------------------------
# 1. Boundaries and results
# -----------------------------------------------------------------------------
da_res <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character()))

bc <- st_read(file.path("/vsizip", da_boundary_zip, "lda_000b21a_e.shp"),
              query = "SELECT DAUID FROM lda_000b21a_e WHERE PRUID = '59'", quiet = TRUE) |>
  rename(dauid2021 = DAUID)

study <- bc |> inner_join(da_res, by = "dauid2021")
other <- bc |> filter(!dauid2021 %in% da_res$dauid2021) |> summarise()  # rest of BC, one shape

# Same classes as the Map page: fifths of neighbourhoods on baseline displacement
brks <- quantile(da_res$displ, c(0.2, 0.4, 0.6, 0.8), na.rm = TRUE, names = FALSE)
cls  <- function(x) factor(findInterval(x, brks) + 1, levels = 1:5)
# The lowest class is a pale tint rather than paper, so it does not read as water
ramp <- c("#DDF5F6", colorRampPalette(c(light, main, "#0B2B2E"))(4))
lab  <- function(b) {
  b <- round(b)
  c(paste("under", b[1]), paste(b[1], "to", b[2]), paste(b[2], "to", b[3]),
    paste(b[3], "to", b[4]), paste(b[4], "or more"))
}

study <- study |> mutate(cl = cls(displ), cl_r = cls(r1_displ))

# Municipality outlines for the story places
outline <- study |> filter(csdname %in% story_places) |> group_by(csdname) |> summarise()

# -----------------------------------------------------------------------------
# 2. Map helper
# -----------------------------------------------------------------------------
# bbox in longitude and latitude; the map itself is drawn in UTM zone 10N
story_map <- function(xlim, ylim, fill_col = "cl", place = NULL, title = NULL,
                      labels = NULL, line_w = 0.05) {
  p <- ggplot() +
    geom_sf(data = other, fill = eb_col$context, colour = NA) +
    geom_sf(data = study, aes(fill = .data[[fill_col]]), colour = "#FFFFFF", linewidth = line_w) +
    scale_fill_manual(values = ramp, labels = lab(brks), drop = FALSE, na.value = eb_col$context, na.translate = FALSE,
                      name = "Displaced at 90 days, per 1,000 people") +
    # (grey: no scenario results or outside the study area)
    guides(fill = guide_legend(nrow = 1, title.position = "top", label.position = "bottom",
                               keywidth = unit(1.6, "cm"), keyheight = unit(0.35, "cm")))
  if (!is.null(place)) {
    p <- p + geom_sf(data = filter(outline, csdname == place), fill = NA, colour = pop, linewidth = 1.1)
  }
  if (!is.null(labels)) {
    p <- p + geom_label(data = labels, aes(x = x, y = y, label = label), family = .eb$sans_heavy,
                        size = 4.2, fill = eb_col$white, colour = ink, linewidth = 0.5,
                        label.r = unit(0, "pt"), label.padding = unit(3, "pt"))
  }
  p +
    # UTM zone 10N (central meridian 123 W) keeps north straight up in southwest
    # BC; BC Albers (126 W) tilted Vancouver and Richmond by about 2 degrees
    coord_sf(crs = 26910, default_crs = 4326, xlim = xlim, ylim = ylim, expand = FALSE) +
    labs(title = title, x = NULL, y = NULL) +
    theme_eb(base_size = 13, grid = "none") +
    theme(axis.text = element_blank(), axis.ticks = element_blank(), axis.ticks.x = element_blank(),
          axis.ticks.y = element_blank(), axis.line = element_blank(), axis.line.x = element_blank(),
          axis.ticks.length = unit(0, "pt"), panel.grid = element_blank(),
          panel.background = element_rect(fill = eb_col$paper, colour = NA),
          panel.border = element_rect(fill = NA, colour = ink, linewidth = 0.8),
          legend.position = "bottom", legend.justification = "left",
          legend.title = element_text(size = 11), legend.text = element_text(size = 9.5),
          plot.title = element_text(family = .eb$sans_heavy, size = 17))
}

save_map <- function(p, name, w = 7, h = 7.6) {
  ggsave(file.path(out_dir, name), p, width = w, height = h, dpi = 200,
         device = ragg::agg_png, bg = eb_col$paper)
}

# -----------------------------------------------------------------------------
# 3. Scenes
# -----------------------------------------------------------------------------
# Scene 1 (and 7): the south of the study area, where nearly everyone lives
sw_x <- c(-126.4, -121.4); sw_y <- c(48.25, 50.25)
sw_labels <- tibble(label = c("Victoria", "Port Alberni", "Vancouver", "Richmond"),
                    x = c(-123.36, -124.81, -123.12, -123.14),
                    y = c(48.36, 49.32, 49.36, 49.10))

save_map(story_map(sw_x, sw_y, title = "Southwest BC, as built", labels = sw_labels),
         "s1_overview.png", h = 5.9)
save_map(story_map(sw_x, sw_y, fill_col = "cl_r", title = "Southwest BC, with retrofits",
                   labels = sw_labels), "s7_retrofit.png", h = 5.9)

# Scenes 2 to 5: one municipality each
save_map(story_map(c(-123.43, -123.30), c(48.40, 48.475), place = "Victoria",
                   title = "Victoria", line_w = 0.2), "s2_victoria.png")
save_map(story_map(c(-124.90, -124.72), c(49.20, 49.30), place = "Port Alberni",
                   title = "Port Alberni", line_w = 0.2), "s3_port_alberni.png")
save_map(story_map(c(-123.27, -123.02), c(49.195, 49.32), place = "Vancouver",
                   title = "Vancouver", line_w = 0.12), "s4_vancouver.png", h = 6.8)
save_map(story_map(c(-123.25, -122.95), c(49.09, 49.21), place = "Richmond",
                   title = "Richmond", line_w = 0.15), "s5_richmond.png", h = 5.9)

# -----------------------------------------------------------------------------
# 4. Scene 6: who lives in the most displaced neighbourhoods
# -----------------------------------------------------------------------------
# Main groups (R/03), plus Indigenous identity and homes in low-rise
# apartments from R/17 (run R/16 and R/17 before redrawing this chart).
# The apartment row compares dwellings with all other dwellings, not people.
rr <- read_csv("data/results_rate_ratios.csv", show_col_types = FALSE) |>
  filter(scope == "Study area", measure == "displ") |>
  bind_rows(read_csv("data/results_indigenous_housing.csv", show_col_types = FALSE) |>
              filter(scope == "Study area", measure == "displ", group %in% c("indig", "dw_apt_low"))) |>
  mutate(short = recode(group, renter = "Renters", alone = "Living alone",
                        lowinc = "Low income", age65 = "Age 65+", age014 = "Age 0 to 14",
                        nolang = "No English\nor French", indig = "Indigenous\nidentity",
                        dw_apt_low = "Homes in low-rise\napartments", .default = group_label),
         short = reorder(short, rr))

p_rr <- ggplot(rr, aes(x = rr, y = short)) +
  geom_vline(xintercept = 1, colour = ink, linewidth = 0.8) +
  geom_errorbar(aes(xmin = rr_lo, xmax = rr_hi), width = 0, orientation = "y", colour = main, linewidth = 2.2) +
  geom_point(shape = 21, size = 5, fill = pop, colour = ink, stroke = 1) +
  geom_text(aes(label = formatC(rr, format = "f", digits = 1)), nudge_y = 0.36,
            family = .eb$mono, size = 3.8, colour = ink) +
  scale_x_log10(breaks = c(0.75, 1, 1.5, 2, 3), labels = c("0.75", "1", "1.5", "2", "3"), limits = c(0.6, 3.6)) +
  labs(title = "How likely to live in the most\ndisplaced fifth of neighbourhoods",
       x = "Rate ratio vs comparison group (log scale)", y = NULL) +
  theme_eb(base_size = 14, grid = "x") +
  theme(plot.title = element_text(family = .eb$sans_heavy, size = 17))

save_map(p_rr, "s6_who.png", h = 7.4)

list.files(out_dir)
