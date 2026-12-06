# =============================================================================
# 10_banner.R
# Make the home page hero background: data stripes running west to east across
# southwest BC. Neighbourhoods (2021 DAs) are sorted by the longitude of their
# centre and grouped into 120 bins with equal numbers of DAs. Each stripe is
# coloured by its bin's displacement at 90 days per 1,000 night-time occupants,
# in fifths of the bins: pale cyan (least), bright cyan, mid cyan, deep cyan,
# and orange (the most displaced fifth). Flat classes, not a blend, so the
# colours stay bright. Displacement is highest near the outer coast, nearest
# the fault, and falls off to the east.
#
# Input:  data/da_map.geojson (made by R/05_map_data.R), data/da_results.csv
# Output: images/banner_stripes.png (a picture of the data, not a table)
#
# Run from the project folder, in Terminal:  Rscript R/10_banner.R
# =============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(readr)
  library(ggplot2)
})
sf_use_s2(FALSE)

# DA centres (longitude) and the counts behind the rate
geo <- st_read("data/da_map.geojson", quiet = TRUE)
lon <- tibble(dauid2021 = as.character(geo$id),
              lon = suppressWarnings(st_coordinates(st_point_on_surface(geo))[, 1]))

da <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character())) |>
  inner_join(lon, by = "dauid2021") |>
  filter(occ_night > 0)

n_bins <- 120
stripes <- da |>
  arrange(lon) |>
  mutate(bin = ceiling(row_number() / n() * n_bins)) |>
  group_by(bin) |>
  summarise(rate = 1000 * sum(res_displ_90d) / sum(occ_night), .groups = "drop") |>
  mutate(cls = factor(ntile(rate, 5)))

# Project colours, light to dark cyan, then the orange pop
banner <- ggplot(stripes, aes(x = bin, y = 1, fill = cls)) +
  geom_tile(width = 1) +
  scale_fill_manual(values = c("#DDF5F6", "#00E5FF", "#00B8C6", "#00737D", "#FF7A1A"), guide = "none") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_void()

ggsave("images/banner_stripes.png", banner, width = 16, height = 6, dpi = 150)
message("Saved images/banner_stripes.png (", nrow(stripes), " stripes, ", nrow(da), " DAs)")
print(head(arrange(stripes, desc(rate)), 5))
