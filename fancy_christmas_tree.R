#!/usr/bin/env Rscript

args <- commandArgs(trailingOnly = TRUE)

parse_arg <- function(flag, default = NULL) {
  hit <- grep(paste0("^", flag, "="), args, value = TRUE)
  if (length(hit) == 0) return(default)
  sub(paste0("^", flag, "="), "", hit[[1]])
}

has_flag <- function(flag) any(args == flag)

out <- parse_arg("--out", "christmas_tree.gif")
frames <- as.integer(parse_arg("--frames", "140"))
fps <- as.integer(parse_arg("--fps", "30"))
seed <- as.integer(parse_arg("--seed", "25"))
width <- as.integer(parse_arg("--width", "800"))
height <- as.integer(parse_arg("--height", "800"))
dpi <- as.integer(parse_arg("--dpi", "120"))
install_pkgs <- !has_flag("--no-install")

required_pkgs <- c("ggplot2", "dplyr", "tibble", "scales", "gganimate", "gifski")

installed <- as.data.frame(installed.packages(), stringsAsFactors = FALSE)
installed_versions <- setNames(installed$Version, installed$Package)

min_versions <- c(
  scales = "1.4.0"
)

pkg_missing <- setdiff(required_pkgs, names(installed_versions))
pkg_outdated <- names(min_versions)[
  names(min_versions) %in% names(installed_versions) &
    package_version(installed_versions[names(min_versions)]) < package_version(min_versions)
]

to_install <- unique(c(pkg_missing, pkg_outdated))

if (length(to_install) > 0) {
  if (!install_pkgs) {
    stop(
      "Missing/outdated packages: ", paste(to_install, collapse = ", "),
      "\nInstall with:\n  install.packages(c(",
      paste0("\"", to_install, "\"", collapse = ", "),
      "), repos = \"https://cloud.r-project.org\")\n",
      call. = FALSE
    )
  }
  install.packages(to_install, repos = "https://cloud.r-project.org")
}

if ("package:scales" %in% search()) {
  try(detach("package:scales", unload = TRUE, character.only = TRUE), silent = TRUE)
}

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tibble)
  library(scales)
  library(gganimate)
  library(gifski)
})

set.seed(seed)

tree_height <- as.numeric(parse_arg("--tree-height", "1.85"))
tree_radius <- as.numeric(parse_arg("--tree-radius", "1.08"))
trunk_height <- as.numeric(parse_arg("--trunk-height", "0.34"))
star_offset <- as.numeric(parse_arg("--star-offset", "0.11"))

rot_z <- function(x, y, a) {
  ca <- cos(a)
  sa <- sin(a)
  list(x = x * ca - y * sa, y = x * sa + y * ca)
}

project_cone <- function(df, angles, tilt = 0.62, camera_dist = 3.2, depth_offset = 1.35) {
  n <- nrow(df)
  f <- length(angles)

  frame <- rep(seq_len(f), each = n)
  angle <- rep(angles, each = n)

  x <- rep.int(df$x, times = f)
  y <- rep.int(df$y, times = f)
  z <- rep.int(df$z, times = f)

  rz <- rot_z(x, y, angle)
  x1 <- rz$x
  y1 <- rz$y
  z1 <- z

  ct <- cos(tilt)
  st <- sin(tilt)
  depth <- (y1 * ct - z1 * st) + depth_offset
  z2 <- y1 * st + z1 * ct

  scale <- camera_dist / (camera_dist + depth)

  out <- df[rep.int(seq_len(n), times = f), , drop = FALSE]
  out$frame <- frame
  out$angle <- angle
  out$x2 <- x1 * scale
  out$y2 <- z2 * scale
  out$depth <- depth
  out$scale <- scale
  out
}

cone_foliage <- function(n = 3200, base_r = 1.08, height = 1.85) {
  z01 <- rbeta(n, 1.15, 2.65)
  r_max <- base_r * (1 - z01)
  r <- r_max * sqrt(runif(n))
  theta <- runif(n, 0, 2 * pi)
  x <- r * cos(theta) + rnorm(n, sd = 0.012)
  y <- r * sin(theta) + rnorm(n, sd = 0.012)

  col <- scales::col_numeric(
    palette = c("#071d12", "#0f5a2d", "#1fa34a", "#0b3d22"),
    domain = c(0, 1)
  )(z01)

  tibble(
    type = "needle",
    layer = "base",
    x = x,
    y = y,
    z = z01 * height,
    col = col,
    fill = NA_character_,
    size0 = 0.55,
    alpha0 = 0.42,
    draw_order = 20L
  )
}

cone_trunk <- function(n = 520, height = 0.34) {
  z <- runif(n, 0, height)
  theta <- runif(n, 0, 2 * pi)
  r <- sqrt(runif(n)) * 0.14
  x <- r * cos(theta)
  y <- r * sin(theta)

  tibble(
    type = "trunk",
    layer = "base",
    x = x,
    y = y,
    z = z,
    col = "#6b3f1f",
    fill = NA_character_,
    size0 = 1.05,
    alpha0 = 0.9,
    draw_order = 10L
  )
}

cone_garland <- function(n = 1180, turns = 7.8, base_r = 1.02, height = 1.85) {
  t <- seq(0, 2 * pi * turns, length.out = n)
  z01 <- seq(0.05, 0.985, length.out = n)
  r <- base_r * (1 - z01) * 0.98 + 0.02 * sin(t * 0.75)
  x <- r * cos(t)
  y <- r * sin(t)

  tibble(
    type = "garland",
    layer = "base",
    x = x,
    y = y,
    z = z01 * height,
    col = "#1c8a6b",
    fill = NA_character_,
    size0 = 0.65,
    alpha0 = 0.50,
    draw_order = 25L
  )
}

cone_ornaments <- function(n = 92, base_r = 1.08, height = 1.85) {
  z01 <- runif(n, 0.10, 0.92)
  theta <- runif(n, 0, 2 * pi)
  r <- (base_r * (1 - z01)) * (0.92 + runif(n, 0.02, 0.18))
  x <- r * cos(theta)
  y <- r * sin(theta)

  pal <- c("#d72638", "#ffd166", "#3a86ff", "#8338ec", "#06d6a0", "#ff6b6b")
  col <- sample(pal, n, replace = TRUE)

  tibble(
    type = "ornament",
    layer = "base",
    x = x,
    y = y,
    z = z01 * height,
    col = col,
    fill = NA_character_,
    size0 = runif(n, 2.0, 3.4),
    alpha0 = 0.95,
    draw_order = 40L
  )
}

cone_lights <- function(n = 320, turns = 9.2, base_r = 1.05, height = 1.85) {
  t <- seq(0, 2 * pi * turns, length.out = n)
  z01 <- seq(0.06, 0.99, length.out = n) + rnorm(n, sd = 0.012)
  z01 <- pmin(0.99, pmax(0.03, z01))
  r <- base_r * (1 - z01) * (0.93 + runif(n, 0.02, 0.12))
  x <- r * cos(t) + rnorm(n, sd = 0.006)
  y <- r * sin(t) + rnorm(n, sd = 0.006)

  pal <- c("#ffd166", "#ff4d6d", "#3a86ff", "#06d6a0", "#fca311", "#f8f9fa")

  tibble(
    type = "light",
    layer = "core",
    x = x,
    y = y,
    z = z01 * height,
    col = sample(pal, n, replace = TRUE),
    fill = NA_character_,
    size0 = runif(n, 1.2, 1.9),
    alpha0 = 1.0,
    phase = runif(n, 0, 2 * pi),
    speed = sample(c(2.6, 3.2, 4.1, 5.0), n, replace = TRUE),
    draw_order = 60L
  )
}

cone_branch_tips <- function(n = 1600, base_r = 1.08, height = 1.85) {
  levels <- seq(0.08, 0.98, by = 0.055)
  z01 <- sample(levels, n, replace = TRUE) + rnorm(n, sd = 0.012)
  z01 <- pmin(0.995, pmax(0.04, z01))

  r_max <- base_r * (1 - z01)
  r <- r_max * (0.86 + 0.16 * runif(n))
  theta <- runif(n, 0, 2 * pi)

  x <- r * cos(theta) + rnorm(n, sd = 0.010)
  y <- r * sin(theta) + rnorm(n, sd = 0.010)

  col <- scales::col_numeric(
    palette = c("#0b2b1a", "#0f5a2d", "#29c36a"),
    domain = c(0, 1)
  )(z01)

  tibble(
    type = "tip",
    layer = "base",
    x = x,
    y = y,
    z = z01 * height,
    col = col,
    fill = NA_character_,
    size0 = 0.75,
    alpha0 = 0.55,
    draw_order = 30L
  )
}

cone_branch_rings <- function(rings = 10, points_per_ring = 90, base_r = 1.08, height = 1.85) {
  z01_levels <- seq(0.10, 0.94, length.out = rings)
  df <- lapply(z01_levels, function(z01) {
    t <- seq(0, 2 * pi, length.out = points_per_ring + 1)[- (points_per_ring + 1)]
    r <- base_r * (1 - z01) * (0.98 + 0.06 * sin(t * 3.2 + z01 * 8))
    tibble(
      x = r * cos(t),
      y = r * sin(t),
      z = rep(z01 * height, length(t))
    )
  }) %>% bind_rows()

  tibble(
    type = "ring",
    layer = "base",
    x = df$x,
    y = df$y,
    z = df$z,
    col = "#072113",
    fill = NA_character_,
    size0 = 0.65,
    alpha0 = 0.18,
    draw_order = 18L
  )
}

star_poly <- function(n_points = 10, inner = 0.06, outer = 0.14, z = 1.96) {
  a <- seq(0, 2 * pi, length.out = n_points + 1)[- (n_points + 1)]
  r <- rep(c(outer, inner), length.out = n_points)
  x <- r * sin(a)
  y <- r * cos(a)
  tibble(
    type = "star",
    layer = "core",
    x = x,
    y = y,
    z = rep(z, n_points),
    col = "#ffd166",
    fill = "#ffd166",
    size0 = NA_real_,
    alpha0 = 0.95,
    order = seq_len(n_points),
    draw_order = 100L
  )
}

star_glow_poly <- function(n_points = 10, inner = 0.09, outer = 0.24, z = 1.96) {
  df <- star_poly(n_points = n_points, inner = inner, outer = outer, z = z)
  df$layer <- "glow"
  df$col <- NA_character_
  df$fill <- "#ffd166"
  df$alpha0 <- 0.28
  df$draw_order <- 90L
  df
}

foliage <- cone_foliage(base_r = tree_radius, height = tree_height)
branch_tips <- cone_branch_tips(base_r = tree_radius, height = tree_height)
branch_rings <- cone_branch_rings(base_r = tree_radius, height = tree_height)
trunk <- cone_trunk(height = trunk_height)
garland <- cone_garland(base_r = tree_radius * 0.98, height = tree_height)
ornaments <- cone_ornaments(base_r = tree_radius, height = tree_height)
lights <- cone_lights(base_r = tree_radius * 0.98, height = tree_height)
star_z <- tree_height + star_offset
star_core <- star_poly(z = star_z)
star_glow <- star_glow_poly(z = star_z)

angles <- seq(0, 2 * pi, length.out = frames)

lights_proj <- project_cone(lights, angles = angles) %>%
  mutate(
    twinkle = pmax(0, (sin(speed * angle + phase) + 1) / 2),
    twinkle = twinkle^2.1
  )

lights_glow <- lights_proj %>%
  mutate(
    layer = "glow",
    size = (size0 * 5.4) * (0.35 + 0.9 * twinkle) * (0.72 + 0.55 * scale),
    alpha = (0.05 + 0.65 * twinkle) * (0.35 + 0.65 * scale),
    fill = col,
    col = NA_character_,
    draw_order = draw_order - 2L
  )

lights_core <- lights_proj %>%
  mutate(
    layer = "core",
    size = (size0 * 2.2) * (0.35 + 0.95 * twinkle) * (0.72 + 0.55 * scale),
    alpha = (0.25 + 0.75 * twinkle) * (0.45 + 0.55 * scale),
    draw_order = draw_order + 2L
  )

ornament_glints <- ornaments %>%
  transmute(
    type = "glint",
    layer = "glow",
    x = x + 0.02,
    y = y - 0.02,
    z = z + 0.03,
    col = "#ffffff",
    fill = NA_character_,
    size0 = size0 * 0.55,
    alpha0 = 0.28,
    draw_order = draw_order + 6L
  )

cone_snow <- function(n = 260, base_r = 1.08, height = 1.85) {
  z01 <- runif(n, 0.55, 0.99)
  r_max <- base_r * (1 - z01)
  r <- r_max * (0.90 + 0.10 * runif(n))
  theta <- runif(n, 0, 2 * pi)
  x <- r * cos(theta) + rnorm(n, sd = 0.006)
  y <- r * sin(theta) + rnorm(n, sd = 0.006)
  tibble(
    type = "snow",
    layer = "glow",
    x = x,
    y = y,
    z = z01 * height,
    col = "#eaf4ff",
    fill = NA_character_,
    size0 = runif(n, 0.9, 1.4),
    alpha0 = runif(n, 0.10, 0.22),
    draw_order = 55L
  )
}

snow <- cone_snow(base_r = tree_radius, height = tree_height)

star_all <- bind_rows(star_glow, star_core)
star_proj <- project_cone(star_all, angles = angles) %>%
  mutate(
    star_twinkle = 0.55 + 0.45 * ((sin(angle * 5.2) + 1) / 2),
    alpha = pmin(1, alpha0 * star_twinkle)
  )

static <- bind_rows(foliage, branch_rings, branch_tips, trunk, garland, ornaments, ornament_glints, snow)
static_proj <- project_cone(static, angles = angles)

static_proj <- static_proj %>%
  mutate(
    near = rescale(depth, to = c(1, 0)),
    alpha = pmin(1, alpha0 * (0.32 + 0.68 * near)),
    size = size0 * (0.55 + 0.85 * near) * (0.70 + 0.60 * scale)
  )

df_points <- bind_rows(
  static_proj %>% filter(type %in% c("trunk", "needle", "garland", "ring", "snow")) %>% mutate(shape = 16L),
  static_proj %>% filter(type %in% c("ornament", "glint")) %>% mutate(shape = 16L),
  static_proj %>% filter(type == "tip") %>% mutate(shape = 17L),
  lights_glow %>% mutate(shape = 16L),
  lights_core %>% mutate(shape = 16L)
) %>%
  mutate(
    col_plot = ifelse(is.na(col), fill, col),
    fill_plot = fill
  ) %>%
  arrange(frame, depth, draw_order)

df_star <- star_proj %>%
  arrange(frame, draw_order, depth, order)

plot_bg <- "#04050f"

p <- ggplot() +
  geom_point(
    data = df_points,
    aes(x = x2, y = y2, colour = col_plot, alpha = alpha, size = size, shape = shape),
    show.legend = FALSE
  ) +
  geom_polygon(
    data = df_star %>% filter(layer == "glow"),
    aes(x = x2, y = y2, group = interaction(frame, layer), fill = fill, alpha = alpha),
    colour = NA,
    show.legend = FALSE
  ) +
  geom_polygon(
    data = df_star %>% filter(layer == "core"),
    aes(x = x2, y = y2, group = interaction(frame, layer), fill = fill, alpha = alpha),
    colour = "#ffea8a",
    linewidth = 0.35,
    show.legend = FALSE
  ) +
  coord_equal(xlim = c(-1.3, 1.3), ylim = c(-0.16, 2.15), expand = FALSE) +
  scale_colour_identity() +
  scale_fill_identity() +
  scale_alpha_identity() +
  scale_size_identity() +
  scale_shape_identity() +
  theme_void(base_size = 14) +
  theme(
    plot.background = element_rect(fill = plot_bg, colour = NA),
    panel.background = element_rect(fill = plot_bg, colour = NA),
    plot.margin = margin(0, 0, 0, 0)
  ) +
  transition_manual(frame)

message("Rendering: ", out)
animate(
  p,
  nframes = frames,
  fps = fps,
  width = width,
  height = height,
  res = dpi,
  renderer = gifski_renderer(out),
  end_pause = fps
)
