# =============================================================================
# 12_liquefaction_map.R
# Static map for the "Shaking and liquefaction" section of the Findings page.
#
# Shows this project's own result, not the MVSMMP map itself: for each mapped
# neighbourhood (2021 DA), the share of its area in the "very high" or
# "severe" liquefaction hazard bands of MVSMMP Map 13 (2,475-year return
# period). The original hazard polygons are not redrawn, in keeping with the
# map authors' terms (results shared, original layers not redistributed).
#
# Neighbourhoods also in the most shaken fifth (heavy building damage, NRCan
# scenario) and at least half high hazard are outlined in the project orange.
#
# Input:  data/da_liquefaction.csv (from R/11), DA boundary zip (R/00_config.R),
#         and the MVSMMP study area outline in data-raw/mvsmmp/
# Output: images/liquefaction_map.png
# =============================================================================

library(sf)
library(dplyr)
library(readr)
library(ggplot2)

source("R/00_config.R")
source("R/theme_eb.R")
eb_use("bc-cascadia-scenario")

sf_use_s2(FALSE)
# Drawn in UTM zone 10N (the MVSMMP maps' own CRS): its central meridian, 123 W,
# runs through Vancouver, so north is straight up. BC Albers (central meridian
# 126 W) tilts this area by about 2 degrees.
main <- "#00737D"; pop <- "#FF7A1A"; light <- "#00E5FF"; ink <- eb_col$ink

# -----------------------------------------------------------------------------
# 1. Data
# -----------------------------------------------------------------------------
liq <- read_csv("data/da_liquefaction.csv", col_types = cols(dauid2021 = col_character()))

bc <- st_read(file.path("/vsizip", da_boundary_zip, "lda_000b21a_e.shp"),
              query = "SELECT DAUID FROM lda_000b21a_e WHERE PRUID = '59'", quiet = TRUE) |>
  rename(dauid2021 = DAUID)

mapped <- bc |> inner_join(liq, by = "dauid2021")
other  <- bc |> filter(!dauid2021 %in% liq$dauid2021) |> summarise()  # not mapped, one shape

# Share of area in very high or severe, in five classes. The lowest class is
# a pale tint rather than paper, so it does not read as water.
mapped <- mapped |>
  mutate(cl = cut(100 * liq_share, c(-Inf, 0.5, 25, 50, 75, Inf),
                  labels = c("none", "under 25%", "25 to 49%", "50 to 74%", "75% or more"),
                  right = FALSE))
ramp <- c("#DDF5F6", colorRampPalette(c(light, main, "#0B2B2E"))(4))

both_outline <- mapped |> filter(both) |> summarise()

# -----------------------------------------------------------------------------
# 2. Map
# -----------------------------------------------------------------------------
p <- ggplot() +
  geom_sf(data = other, fill = eb_col$context, colour = NA) +
  geom_sf(data = mapped, aes(fill = cl), colour = "#FFFFFF", linewidth = 0.08) +
  geom_sf(data = both_outline, fill = NA, colour = pop, linewidth = 0.9) +
  scale_fill_manual(values = ramp, drop = FALSE,
                    name = "Share of area in very high or severe hazard") +
  guides(fill = guide_legend(nrow = 1, title.position = "top", label.position = "bottom",
                             keywidth = unit(1.6, "cm"), keyheight = unit(0.35, "cm"))) +
  coord_sf(crs = 26910, default_crs = 4326, xlim = c(-123.315, -122.595), ylim = c(48.975, 49.425),  # all mapped DAs, small margin
           expand = FALSE) +
  labs(title = "Liquefaction hazard, western Metro Vancouver",
       subtitle = "Orange outline: also in the most shaken fifth of neighbourhoods. Grey: not mapped.",
       caption = "Liquefaction: MVSMMP Map 13 (2,475-year return period). Shaking: NRCan Cascadia M9.0 scenario.",
       x = NULL, y = NULL) +
  theme_eb(base_size = 13, grid = "none") +
  theme(axis.text = element_blank(), axis.ticks = element_blank(), axis.ticks.x = element_blank(),
        axis.ticks.y = element_blank(), axis.line = element_blank(), axis.line.x = element_blank(),
        axis.ticks.length = unit(0, "pt"), panel.grid = element_blank(),
        panel.background = element_rect(fill = eb_col$paper, colour = NA),
        panel.border = element_rect(fill = NA, colour = ink, linewidth = 0.8),
        legend.position = "bottom", legend.justification = "left",
        legend.title = element_text(size = 11), legend.text = element_text(size = 9.5),
        plot.title = element_text(family = .eb$sans_heavy, size = 17),
        plot.subtitle = element_text(size = 11),
        plot.caption = element_text(size = 8.5, hjust = 0))

ggsave("images/liquefaction_map.png", p, width = 8, height = 7.6, dpi = 200,
       device = ragg::agg_png, bg = eb_col$paper)

# -----------------------------------------------------------------------------
# 3. Story scene: Richmond (home page scroll story, after the shaking map)
# -----------------------------------------------------------------------------
# Same extent and size as images/story/s5_richmond.png, so the scroll story
# can swap one for the other. As in the other story scenes, the orange outline
# is the municipality, not the "also most shaken" flag.
da_res <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character()),
                   show_col_types = FALSE)
richmond <- bc |>
  inner_join(select(da_res, dauid2021, csdname), by = "dauid2021") |>
  filter(csdname == "Richmond") |>
  summarise()

p_ric <- p +
  geom_sf(data = richmond, fill = NA, colour = pop, linewidth = 1.1) +
  coord_sf(crs = 26910, default_crs = 4326, xlim = c(-123.25, -122.95), ylim = c(49.09, 49.21),
           expand = FALSE) +
  labs(title = "Richmond: liquefaction hazard", subtitle = NULL, caption = NULL) +
  theme(legend.title = element_text(size = 11))

# Drop the "also most shaken" outline layer (third layer) for the story scene
p_ric$layers[[3]] <- NULL

ggsave("images/story/s5b_richmond_liquefaction.png", p_ric, width = 7, height = 5.9, dpi = 200,
       device = ragg::agg_png, bg = eb_col$paper)
