# =============================================================================
# 18_hotspots.R
# Hot spots: where do neighbourhoods with high displacement cluster together?
#
# Local Moran's I (Anselin 1995) for displacement at 90 days per 1,000
# night-time occupants, for each 2021 DA in the study area.
#   Neighbours:  queen contiguity (DAs sharing a boundary or a corner),
#                row-standardized weights. DAs with no neighbours (small
#                islands) are left out.
#   Inference:   conditional permutation, 999 permutations per DA, two-sided
#                pseudo p-value. Main result p < 0.05; sensitivity analysis with
#                the false discovery rate (Benjamini-Hochberg) at 5%.
#   Classes:     High-High (hot spot), Low-Low (cold spot), High-Low and
#                Low-High (outliers), Not significant.
# Heavy building damage is run the same way, as a sensitivity analysis.
#
# Written out by hand (no spdep), so the method is easy to check.
#
# Input:  data/da_results.csv, DA boundary zip (R/00_config.R)
# Output: data/results_hotspots.csv    DAs and residents in each class
#         data/hotspots_by_csd.csv     residents in hot spots, by municipality
#         data/da_hotspots.csv         class for every DA
#         images/hotspots_southwest.png, hotspots_victoria.png, hotspots_vancouver.png
#         images/story/s2b_victoria_hotspots.png (scroll story)
# =============================================================================

library(sf)
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)

source("R/00_config.R")
source("R/theme_eb.R")
eb_use("bc-cascadia-scenario")
sf_use_s2(FALSE)
set.seed(20261209)

# -----------------------------------------------------------------------------
# 1. Boundaries, results, and neighbours
# -----------------------------------------------------------------------------
da_res <- read_csv("data/da_results.csv", col_types = cols(dauid2021 = col_character()))
bc <- st_read(file.path("/vsizip", da_boundary_zip, "lda_000b21a_e.shp"),
              query = "SELECT DAUID FROM lda_000b21a_e WHERE PRUID = '59'", quiet = TRUE) |>
  rename(dauid2021 = DAUID)
study <- bc |> inner_join(da_res, by = "dauid2021") |> st_transform(26910)

# Queen contiguity: any shared boundary point. Each DA is not its own neighbour.
nb <- st_relate(study, study, pattern = "F***T****")
n_nb <- lengths(nb)
table(n_nb == 0)  # DAs with no neighbours (islands), left out

# -----------------------------------------------------------------------------
# 2. Local Moran's I with conditional permutation
# -----------------------------------------------------------------------------
local_moran <- function(x, nb, nsim = 999) {
  ok <- !is.na(x) & lengths(nb) > 0
  # Keep only neighbours that are also usable
  idx <- which(ok)
  pos <- rep(NA_integer_, length(x)); pos[idx] <- seq_along(idx)
  nbs <- lapply(nb[idx], \(j) pos[j[ok[j]]])
  keep <- lengths(nbs) > 0
  idx <- idx[keep]; nbs <- nbs[keep]
  pos <- rep(NA_integer_, length(x)); pos[idx] <- seq_along(idx)
  nbs <- lapply(nb[idx], \(j) pos[j[ok[j] & !is.na(pos[j])]])

  z <- x[idx] - mean(x[idx]); z <- z / sd(z)
  n <- length(z)
  lag <- vapply(nbs, \(j) mean(z[j]), numeric(1))   # row-standardized spatial lag
  I <- z * lag

  # Conditional permutation: hold DA i fixed and draw its neighbours' values at
  # random from all other DAs (same number of neighbours)
  p <- numeric(n)
  for (i in seq_len(n)) {
    k <- length(nbs[[i]])
    others <- z[-i]
    sims <- z[i] * colMeans(matrix(others[sample.int(n - 1, k * nsim, replace = TRUE)], nrow = k))
    # Two-sided pseudo p-value: the more extreme tail, doubled
    p[i] <- min(1, 2 * (min(sum(sims >= I[i]), sum(sims <= I[i])) + 1) / (nsim + 1))
  }
  out <- tibble(row = idx, z = z, lag = lag, I = I, p = p, p_fdr = p.adjust(p, "BH"))
  out
}

classify <- function(z, lag, p, alpha = 0.05) {
  case_when(p >= alpha ~ "Not significant",
            z > 0 & lag > 0 ~ "High-High",
            z < 0 & lag < 0 ~ "Low-Low",
            z > 0 & lag < 0 ~ "High-Low",
            TRUE            ~ "Low-High")
}

lm_displ <- local_moran(study$displ, nb)
lm_heavy <- local_moran(study$heavy, nb)

cls_levels <- c("High-High", "High-Low", "Low-High", "Low-Low", "Not significant")
study$cl_displ <- NA_character_; study$cl_displ_fdr <- NA_character_; study$cl_heavy <- NA_character_
study$cl_displ[lm_displ$row]     <- classify(lm_displ$z, lm_displ$lag, lm_displ$p)
study$cl_displ_fdr[lm_displ$row] <- classify(lm_displ$z, lm_displ$lag, lm_displ$p_fdr)
study$cl_heavy[lm_heavy$row]     <- classify(lm_heavy$z, lm_heavy$lag, lm_heavy$p)
study <- study |> mutate(across(starts_with("cl_"), \(x) factor(x, levels = cls_levels)))

# Global Moran's I for context (mean of local I with row-standardized weights)
global_I <- c(displ = mean(lm_displ$I), heavy = mean(lm_heavy$I))
global_I

# -----------------------------------------------------------------------------
# 3. Summaries
# -----------------------------------------------------------------------------
d <- st_drop_geometry(study)
summ_cls <- function(col, label) {
  d |> filter(!is.na(.data[[col]])) |>
    group_by(class = .data[[col]]) |>
    summarise(das = n(), residents = sum(pop_total), .groups = "drop") |>
    mutate(pct_residents = 100 * residents / sum(residents), analysis = label, .before = 1)
}
results <- bind_rows(
  summ_cls("cl_displ", "Displacement, p < 0.05 (main)"),
  summ_cls("cl_displ_fdr", "Displacement, false discovery rate 5% (sensitivity)"),
  summ_cls("cl_heavy", "Heavy building damage, p < 0.05 (sensitivity)")
) |> mutate(global_morans_i = if_else(grepl("^Heavy", analysis), global_I[["heavy"]], global_I[["displ"]]))
print(as.data.frame(results))

# Hot-spot residents by municipality, and the share of the municipality
by_csd <- d |>
  group_by(csdname) |>
  summarise(residents = sum(pop_total),
            hot_residents = sum(pop_total[cl_displ %in% "High-High"]),
            hot_das = sum(cl_displ %in% "High-High"), .groups = "drop") |>
  mutate(pct_hot = 100 * hot_residents / residents) |>
  filter(hot_residents > 0) |>
  arrange(desc(hot_residents))
print(as.data.frame(head(by_csd, 20)))

# Agreement with the top fifth (R/03): share of hot-spot residents also in top_displ
d |> filter(cl_displ %in% "High-High") |>
  summarise(pct_in_top_fifth = 100 * sum(pop_total[top_displ]) / sum(pop_total))

# -----------------------------------------------------------------------------
# 4. Map: overview plus Greater Victoria and Metro Vancouver
# -----------------------------------------------------------------------------
ink <- eb_col$ink
other <- bc |> filter(!dauid2021 %in% da_res$dauid2021) |> summarise()
# Hot spots in the pop orange; cold spots in a mid cyan tint, kept lighter so
# that large rural DAs do not dominate the map; outliers in pale tints of
# each; not significant in a light warm grey, so land stands apart from the
# paper (water) background. Orange vs cyan is safe for the common
# colour-vision deficiencies.
cls_cols <- c("High-High" = "#FF7A1A", "High-Low" = "#FFD2B0", "Low-High" = "#DDF5F6",
              "Low-Low" = "#7FC9CE", "Not significant" = "#E6DFD2")
cls_labs <- c("High-High" = "Hot spot", "High-Low" = "High, among low", "Low-High" = "Low, among high",
              "Low-Low" = "Cold spot", "Not significant" = "Not significant")

hot_map <- function(xlim, ylim, title, line_w = 0.05, legend = FALSE) {
  ggplot() +
    geom_sf(data = other, fill = eb_col$context, colour = NA) +
    geom_sf(data = study, aes(fill = cl_displ), colour = "#FFFFFF", linewidth = line_w) +
    scale_fill_manual(values = cls_cols, labels = cls_labs, drop = FALSE, na.value = eb_col$context,
                      na.translate = FALSE, name = "Displacement at 90 days, Local Moran's I (p < 0.05)") +
    guides(fill = guide_legend(nrow = 1, title.position = "top", label.position = "bottom",
                               keywidth = unit(1.7, "cm"), keyheight = unit(0.35, "cm"),
                               override.aes = list(colour = ink, linewidth = 0.3))) +
    coord_sf(crs = 26910, default_crs = 4326, xlim = xlim, ylim = ylim, expand = FALSE) +
    labs(title = title, x = NULL, y = NULL) +
    theme_eb(base_size = 13, grid = "none") +
    theme(axis.text = element_blank(), axis.ticks = element_blank(), axis.ticks.x = element_blank(),
          axis.ticks.y = element_blank(), axis.ticks.length = unit(0, "pt"),
          axis.line = element_blank(), axis.line.x = element_blank(), panel.grid = element_blank(),
          panel.background = element_rect(fill = eb_col$paper, colour = NA),
          panel.border = element_rect(fill = NA, colour = ink, linewidth = 0.8),
          plot.background = element_rect(fill = eb_col$paper, colour = NA),
          legend.background = element_rect(fill = eb_col$paper, colour = NA),
          legend.position = if (legend) "bottom" else "none", legend.justification = "left",
          legend.title = element_text(size = 11), legend.text = element_text(size = 9.5),
          plot.title = element_text(family = .eb$sans_heavy, size = 15))
}

# One image per area, each with its own legend, shown as tabs on Findings
save_hot <- function(p, name, h) {
  ggsave(file.path("images", name), p, width = 8, height = h, dpi = 200,
         device = ragg::agg_png, bg = eb_col$paper)
}
save_hot(hot_map(c(-126.4, -121.4), c(48.25, 50.25), "Southwest BC", legend = TRUE),
         "hotspots_southwest.png", 6.4)
save_hot(hot_map(c(-123.62, -123.28), c(48.38, 48.56), "Greater Victoria", line_w = 0.15, legend = TRUE),
         "hotspots_victoria.png", 6.4)
save_hot(hot_map(c(-123.27, -122.75), c(49.08, 49.33), "Metro Vancouver (west)", line_w = 0.1, legend = TRUE),
         "hotspots_vancouver.png", 6.4)

# Scroll story (index.qmd): central Victoria and Esquimalt, a little wider than
# the story's Victoria scene so the whole hot spot shows
ggsave("images/story/s2b_victoria_hotspots.png",
       hot_map(c(-123.48, -123.30), c(48.40, 48.48), "Victoria: hot spots", line_w = 0.2, legend = TRUE),
       width = 7, height = 5.6, dpi = 200, device = ragg::agg_png, bg = eb_col$paper)

# -----------------------------------------------------------------------------
# 5. Save
# -----------------------------------------------------------------------------
write_csv(results, "data/results_hotspots.csv")
write_csv(by_csd, "data/hotspots_by_csd.csv")
d |> transmute(dauid2021, csdname, displ, heavy,
               class_displ = cl_displ, class_displ_fdr = cl_displ_fdr, class_heavy = cl_heavy) |>
  write_csv("data/da_hotspots.csv")
