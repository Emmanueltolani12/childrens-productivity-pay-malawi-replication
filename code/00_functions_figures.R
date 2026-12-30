# 00_functions_figures.R -- Common look of the figures (cool colours, card panels, PDF and 400 dpi PNG) and district
#   maps. Sourced by 17_figures.R.
# Input:  districts.gpkg, neighbours.gpkg, lakes.gpkg (through layers())
# Output: PDF and PNG figures under output/figures (through save())

# ------------------------------------------------------------------------------
# 1. Packages, colours and theme
# ------------------------------------------------------------------------------
suppressMessages({
  library(ggplot2)
  library(patchwork)
  library(sf)
})
source("code/00_functions_tables.R")
NAVY <- "#1F4E79"
TEAL <- "#1B8A7A"
PURP <- "#5B4A9C"
GREY <- "#6B7785"
SKY <- "#7FA8CC"
card <- theme_minimal(base_size = 10, base_family = "sans") +
  theme(
    panel.background = element_rect(fill = "#F5F7FA", colour = NA),
    panel.border = element_rect(fill = NA, colour = "#AEB8C2", linewidth = .45),
    panel.grid.major = element_line(colour = "white", linewidth = .5),
    panel.grid.minor = element_blank(),
    axis.ticks = element_line(colour = "#AEB8C2", linewidth = .3),
    strip.background = element_rect(fill = "#E2E9F1", colour = "#AEB8C2", linewidth = .45),
    strip.text = element_text(face = "bold", hjust = .5, size = 9.5, margin = margin(4, 4, 4, 4)),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.key.width = unit(1.5, "lines"),
    legend.key.height = unit(.95, "lines"),
    legend.margin = margin(0, 0, 0, 0),
    legend.box.spacing = unit(6, "pt"),
    axis.title = element_text(size = 9.5),
    plot.margin = margin(4, 8, 4, 4)
  )

# ------------------------------------------------------------------------------
# 2. Save a figure
# ------------------------------------------------------------------------------
# In: plot, subfolder, file name, width and height in inches. Out: PDF and PNG
save <- function(p, n, w, h) {
  d <- FIG
  dir.create(d, FALSE, TRUE)
  ggsave(file.path(d, paste0(n, ".pdf")), p, width = w, height = h, device = cairo_pdf)
  ggsave(file.path(d, paste0(n, ".png")), p, width = w, height = h, dpi = 400, bg = "white")
}

# ------------------------------------------------------------------------------
# 3. District names and map layers
# ------------------------------------------------------------------------------
# District code -> name (city codes map to the surrounding district)
DN <- c(
  "101" = "Chitipa",
  "102" = "Karonga",
  "103" = "Nkhata Bay",
  "104" = "Rumphi",
  "105" = "Mzimba",
  "106" = "Likoma",
  "107" = "Mzimba",
  "201" = "Kasungu",
  "202" = "Nkhotakota",
  "203" = "Ntchisi",
  "204" = "Dowa",
  "205" = "Salima",
  "206" = "Lilongwe",
  "207" = "Mchinji",
  "208" = "Dedza",
  "209" = "Ntcheu",
  "210" = "Lilongwe",
  "301" = "Mangochi",
  "302" = "Machinga",
  "303" = "Zomba",
  "304" = "Chiradzulu",
  "305" = "Blantyre",
  "306" = "Mwanza",
  "307" = "Thyolo",
  "308" = "Mulanje",
  "309" = "Phalombe",
  "310" = "Chikwawa",
  "311" = "Nsanje",
  "312" = "Balaka",
  "313" = "Neno",
  "314" = "Zomba",
  "315" = "Blantyre"
)
MAPD <- Sys.getenv("MW_MAPS", file.path(ROOT, "data/spatial"))
# Out: list of districts on land (D), neighbouring countries (W) and lakes (K), UTM 36S
layers <- function() {
  sf_use_s2(FALSE)
  D <- st_transform(st_make_valid(st_read(file.path(MAPD, "districts.gpkg"), quiet = TRUE)), 32736)
  W <- st_transform(st_read(file.path(MAPD, "neighbours.gpkg"), quiet = TRUE), 32736)
  K <- st_transform(st_read(file.path(MAPD, "lakes.gpkg"), quiet = TRUE), 32736)
  D <- suppressWarnings(st_cast(
    st_cast(st_difference(D, st_union(st_make_valid(K))), "MULTIPOLYGON"),
    "POLYGON"
  ))
  D$a <- as.numeric(st_area(D))
  D <- D[D$a > .02 * ave(D$a, D$NAME_1, FUN = max) | D$NAME_1 == "Likoma", ]
  D <- aggregate(D["a"], list(NAME_1 = D$NAME_1), sum) # land only
  list(D = D, W = W, K = K)
}

# ------------------------------------------------------------------------------
# 4. District maps
# ------------------------------------------------------------------------------
# one map per panel, one colour scale; scale bar and north arrow once, below the frames
maps <- function(L, v, pan, brk, lab, legend, ncol) {
  v <- merge(v, CJ(NAME_1 = unique(L$D$NAME_1), pan = pan), by = c("NAME_1", "pan"), all.y = TRUE)
  v[, pan := factor(pan, pan_lev <- unique(pan))]
  X <- merge(L$D, v, by = "NAME_1")
  X$b <- cut(X$value, brk, labels = lab, right = FALSE)
  X$pan <- factor(X$pan, levels = pan)
  bb <- st_bbox(L$D)
  W <- as.numeric(bb[3] - bb[1]) + 8e4
  H <- as.numeric(bb[4] - bb[2]) + 4e4
  x0 <- as.numeric(bb[1]) - 4e4
  y0 <- as.numeric(bb[2]) - 2e4
  one <- function(d, i) {
    d$pan <- factor(pan[i], pan)
    d
  }
  tx <- data.frame(
    x = x0 + W * c(.13, .8, .82),
    y = y0 + H * c(.62, .87, .55),
    t = c("Zambia", "Tanzania", "Mozambique")
  )
  y1 <- y0 - .035 * H
  h <- .008 * H
  ar <- x0 + .95 * W
  box <- st_as_sfc(st_bbox(
    c(xmin = x0, ymin = y0, xmax = x0 + W, ymax = y0 + H),
    crs = st_crs(L$D)
  ))
  L$W <- st_intersection(st_make_valid(L$W), box)
  L$K <- st_intersection(st_make_valid(L$K), box) # layers end at the frame
  ggplot(X) +
    geom_sf(data = L$W, fill = "#F0F2F5", colour = "#C3CBD3", linewidth = .3) +
    geom_sf(aes(fill = b), colour = "white", linewidth = .25, show.legend = TRUE) +
    geom_sf(data = L$K, fill = "#D6E6F2", colour = NA) +
    geom_sf(data = L$D, fill = NA, colour = "#8894A0", linewidth = .15) +
    geom_text(
      data = tx,
      aes(x, y, label = t),
      colour = "#9AA5B1",
      size = 2.6,
      fontface = "italic"
    ) +
    geom_rect(
      data = one(data.frame(x = x0 + c(0, 5e4), xe = x0 + c(5e4, 1e5)), 1),
      aes(xmin = x, xmax = xe, ymin = y1 - h, ymax = y1),
      fill = c("grey15", "white"),
      colour = "grey15",
      linewidth = .3
    ) +
    geom_text(
      data = one(data.frame(x = x0 + c(0, 5e4, 1e5), l = c("0", "50", "100 km")), 1),
      aes(x, y1 - 3.6 * h, label = l),
      hjust = c(0, .5, .3),
      size = 2.6,
      colour = "grey15"
    ) +
    geom_polygon(
      data = one(data.frame(x = ar + c(0, -.028, 0) * W, y = y1 + c(1, -5, -3.4) * h), length(pan)),
      aes(x, y),
      fill = "grey15",
      colour = "grey15",
      linewidth = .3
    ) +
    geom_polygon(
      data = one(data.frame(x = ar + c(0, .028, 0) * W, y = y1 + c(1, -5, -3.4) * h), length(pan)),
      aes(x, y),
      fill = "white",
      colour = "grey15",
      linewidth = .3
    ) +
    geom_text(
      data = one(data.frame(x = ar - .055 * W, y = y1 - 2 * h), length(pan)),
      aes(x, y, label = "N"),
      size = 3.1,
      fontface = "bold",
      colour = "grey15"
    ) +
    facet_wrap(~pan, ncol = ncol) +
    scale_fill_manual(
      values = setNames(
        colorRampPalette(c("#E3EEF4", "#8FBBD0", "#3F87A6", "#1F4E79", "#0F2A47"))(length(lab)),
        lab
      ),
      drop = FALSE,
      na.value = "grey85",
      na.translate = FALSE,
      name = legend
    ) +
    coord_sf(xlim = c(x0, x0 + W), ylim = c(y0, y0 + H), expand = FALSE, datum = NA, clip = "off") +
    card +
    theme(
      axis.title = element_blank(),
      legend.title = element_text(size = 9),
      panel.grid = element_blank(),
      legend.box.spacing = unit(30, "pt"),
      panel.background = element_rect(fill = "#F0F2F5", colour = NA)
    )
}
