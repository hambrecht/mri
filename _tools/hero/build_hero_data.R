# Builds the data for the animated 3D hero on the home page (hero3d/).
#
# Terrain: CanElevation MRDEM 30 m (Natural Resources Canada, open licence),
#          read directly from the public cloud-optimised GeoTIFF.
# Colour:  winter: snow with hillshade, and tree crowns drawn as dense as the lidar
#          canopy cover above 5 m (pabove5, from the R workflow example data).
# Flight:  20 equally spaced north-south transects across the park, kept 2 km from its
#          east and west and 0.5 km from its north and south boundaries, with moose
#          placed where the moose density surface of the RMNP analysis is high
#          (data/RMNP/density_moose_best.tif, local only): 6 candidate spots per
#          line; the page picks 2 per line on each visit and sets them off the line.
#
# Outputs (hero3d/): height.bin (Uint16, decimetres), terrain.jpg, terrain_thermal.jpg
#                    (dark mode), scene.json
# Run from the project root:  Rscript _tools/hero/build_hero_data.R

suppressMessages({
  library(sf)
  library(terra)
  library(jsonlite)
})

OUT <- "hero3d"
dir.create(OUT, showWarnings = FALSE)
CRS_LOCAL <- "EPSG:2957" # NAD83(CSRS) / UTM zone 14N: transects run north-south
MESH_RES <- 200          # m, terrain mesh
TEX_RES <- 50            # m, colour texture
BUFFER <- 4000           # m around the park

# --- Study area --------------------------------------------------------------
area <- st_read("data/RMNP/RMNPArea.shp", quiet = TRUE) |> st_transform(CRS_LOCAL)
bb <- st_bbox(st_buffer(st_union(area), BUFFER))
e <- ext(bb["xmin"], bb["xmax"], bb["ymin"], bb["ymax"])

# --- Terrain -----------------------------------------------------------------
dem_url <- "/vsicurl/https://canelevation-dem.s3.ca-central-1.amazonaws.com/mrdem-30/mrdem-30-dtm.tif"
dem_src <- rast(dem_url)
e_src <- ext(project(vect(st_as_sfc(bb)), crs(dem_src)))
dem30 <- crop(dem_src, e_src)
tmpl_tex <- rast(e, resolution = TEX_RES, crs = CRS_LOCAL)
dem_tex <- project(dem30, tmpl_tex, method = "bilinear")
tmpl_mesh <- rast(e, resolution = MESH_RES, crs = CRS_LOCAL)
dem_mesh <- project(dem30, tmpl_mesh, method = "average")
dem_mesh <- focal(dem_mesh, 3, "mean", na.policy = "only", na.rm = TRUE) # fill gaps
dem_mesh[is.na(dem_mesh)] <- global(dem_mesh, "min", na.rm = TRUE)[[1]]

# Heights, row by row from north to south, decimetres as unsigned 16 bit
h <- values(dem_mesh, mat = FALSE)
con <- file(file.path(OUT, "height.bin"), "wb")
writeBin(as.integer(round(h * 10)), con, size = 2, endian = "little")
close(con)

# --- Colour texture: hillshade with lidar canopy cover ------------------------
slope <- terrain(dem_tex * 4, "slope", unit = "radians") # 4x: relief exaggeration
aspect <- terrain(dem_tex * 4, "aspect", unit = "radians")
hs <- shade(slope, aspect, angle = 40, direction = 315)
hs <- (hs - global(hs, "min", na.rm = TRUE)[[1]]) /
  diff(unlist(global(hs, "range", na.rm = TRUE)))
hs[is.na(hs)] <- 0.8

inside <- rasterize(vect(area), tmpl_tex, field = 1, background = 0)
# canopy cover above 5 m (%), 10 m lidar averaged to 50 m, then smoothed
cov10 <- rast("data/RMNP/lidar/lidar_pabove5_zmax_10m.tif")[["pabove5"]]
cov <- project(aggregate(cov10, 5, "mean", na.rm = TRUE), tmpl_tex, method = "bilinear")
cov <- focal(cov, focalMat(cov, 120, "Gauss"), sum, na.rm = TRUE)
c01 <- clamp(cov / 90, 0, 1)
c01[is.na(c01)] <- 0

# Winter look: snow everywhere; inside the park each 50 m cell shows a tree crown
# with probability equal to the canopy cover, so dense forest reads dark and open
# ground, meadows and frozen lakes read as snow. Crowns are dark conifers or bare
# grey-brown deciduous trees, each with a short shadow on the snow (sun in the north-west).
set.seed(7)
rnd_cell <- function() { r <- rast(tmpl_tex); values(r) <- runif(ncell(r)); r }
tree <- (rnd_cell() < c01) * inside
conifer <- rnd_cell() < 0.6
bright <- 0.85 + 0.3 * rnd_cell()
sh <- resample(shift(tree, dx = TEX_RES, dy = -TEX_RES), tmpl_tex, method = "near") # one cell to the south-east
sh[is.na(sh)] <- 0
sh <- sh * (1 - tree)

snow <- c(246, 248, 251)
snow_shadow <- c(0.80, 0.84, 0.92)   # crown shadows on snow: cool blue-grey
conifer_col <- c(38, 62, 48)
decid_col <- c(124, 114, 104)
shade_lo <- c(0.58, 0.64, 0.76)      # hillshade: shadows tinted blue

mix <- function(b) {
  ground <- snow[b] * (1 - sh * (1 - snow_shadow[b]))
  crown <- (conifer * conifer_col[b] + (1 - conifer) * decid_col[b]) * bright
  col <- tree * crown + (1 - tree) * ground
  col * (shade_lo[b] + (1 - shade_lo[b]) * hs)
}
rgb_r <- c(mix(1), mix(2), mix(3))
rgb_r <- clamp(round(rgb_r), 0, 255)
writeRaster(rgb_r, file.path(OUT, "terrain.jpg"), filetype = "JPEG",
            datatype = "INT1U", gdal = c("QUALITY=88"), overwrite = TRUE)
unlink(file.path(OUT, "terrain.jpg.aux.xml"))

# Thermal version, shown in dark mode: cold snow is dark, tree crowns are warmer
# and bright, slightly soft as in the drone's thermal footage
th_ground <- 26 + 34 * hs
th_tree <- 150 + 300 * (bright - 0.85)          # 150-240
th <- tree * th_tree + (1 - tree) * th_ground
th <- focal(th, 3, "mean", na.rm = TRUE)
th <- clamp(round(c(th, th, th)), 0, 255)
writeRaster(th, file.path(OUT, "terrain_thermal.jpg"), filetype = "JPEG",
            datatype = "INT1U", gdal = c("QUALITY=85"), overwrite = TRUE)
unlink(file.path(OUT, "terrain_thermal.jpg.aux.xml"))

# --- Flight: 20 equally spaced north-south transects across the study area ----
N_TRANSECTS <- 20
N_SPOTS <- 6             # candidate moose spots per line (the page picks 2 per visit)
park_u <- st_union(area)
# transects stay inside the park: BUFFER_EW from its east and west boundaries (the
# camera sweeps up to about 1.2 km to the side) and BUFFER_NS from its north and
# south boundaries, where the lines end (the page shortens the camera's look-ahead
# there). Erosion by a BUFFER_EW x BUFFER_NS rectangle, as the intersection of the
# park shifted over a 500 m grid of offsets within it.
BUFFER_EW <- 2000
BUFFER_NS <- 500
offs <- expand.grid(dx = seq(-BUFFER_EW, BUFFER_EW, by = 500), dy = seq(-BUFFER_NS, BUFFER_NS, by = 500))
park_lines <- park_u
for (i in seq_len(nrow(offs))) {
  shifted <- st_set_crs(st_geometry(park_u) + c(offs$dx[i], offs$dy[i]), CRS_LOCAL)
  park_lines <- st_intersection(park_lines, shifted)
}
pb <- st_bbox(park_u)
spacing <- (pb["xmax"] - pb["xmin"]) / N_TRANSECTS
xs <- pb["xmin"] + spacing * (seq_len(N_TRANSECTS) - 0.5)
dens_line <- project(rast("data/RMNP/density_moose_best.tif"), CRS_LOCAL)
# TRUE where a point (projected metres) is at least EDGE_BUFFER inside the park and
# has lidar canopy data: no moose close to the park edge
EDGE_BUFFER <- 1500
park_core <- st_buffer(park_u, -EDGE_BUFFER)
inside_ok <- function(pts) {
  v <- vect(pts, crs = CRS_LOCAL)
  in_park <- lengths(st_intersects(st_as_sf(v), park_core)) > 0
  has_cov <- !is.na(extract(cov10, project(v, crs(cov10)))[[2]])
  in_park & has_cov
}
set.seed(4)
pieces_all <- list()
flight <- list()
for (k in seq_along(xs)) {
  full <- st_sfc(st_linestring(rbind(c(xs[k], pb["ymin"] - 10), c(xs[k], pb["ymax"] + 10))), crs = CRS_LOCAL)
  inter <- suppressWarnings(st_cast(st_intersection(full, park_lines), "LINESTRING"))
  inter <- inter[as.numeric(st_length(inter)) > 500]
  if (length(inter) == 0) next
  pcs <- lapply(inter, function(l) st_coordinates(l)[, 1:2])
  pieces_all <- c(pieces_all, pcs)
  ys <- range(unlist(lapply(pcs, function(m) m[, 2])))
  north_first <- (length(flight) %% 2 == 0)
  ends <- if (north_first) rbind(c(xs[k], ys[2]), c(xs[k], ys[1])) else rbind(c(xs[k], ys[1]), c(xs[k], ys[2]))
  # candidate moose spots on the line, drawn where the density surface is high;
  # the page picks MOOSE_PER_LINE of them on each visit and sets them off the line
  smp <- st_coordinates(st_line_sample(inter, density = 1 / 200))[, 1:2]
  dv <- extract(dens_line, smp)[[1]]
  ok <- which(!is.na(dv) & smp[, 2] > ys[1] + 3000 & smp[, 2] < ys[2] - 3000 & inside_ok(smp))
  pick <- integer(0)
  for (j in seq_len(N_SPOTS)) {
    cand <- ok[!sapply(ok, function(i) any(abs(smp[i, 2] - smp[pick, 2]) < 2500))]
    if (length(cand) == 0) break
    pick <- c(pick, cand[sample.int(length(cand), 1, prob = dv[cand]^2)])
  }
  sp <- smp[pick, , drop = FALSE]
  # how far each spot may move west and east (0.1-0.7 km) and stay inside the
  # park and on the lidar canopy layer
  steps <- seq(0, 0.7, by = 0.1)
  room <- function(sgn) sapply(seq_len(nrow(sp)), function(i) {
    pts <- cbind(sp[i, 1] + sgn * steps * 1000, sp[i, 2])
    ok <- inside_ok(pts)
    if (!ok[1]) return(-1)                       # the spot itself is off the layer
    steps[max(which(cumprod(ok) == 1))]
  })
  w <- room(-1); e <- room(1)
  keep <- w >= 0 & e >= 0
  flight[[length(flight) + 1]] <- list(line = unname(ends),
                                       spots = unname(sp[keep, , drop = FALSE]),
                                       room = unname(cbind(w[keep], e[keep])))
}

# --- Scene description (coordinates in km, origin at the north-west corner) --
x0 <- xmin(dem_mesh); y0 <- ymax(dem_mesh)
to_km <- function(m) cbind(round((m[, 1] - x0) / 1000, 3), round((y0 - m[, 2]) / 1000, 3))
all_lines <- lapply(pieces_all, function(m) to_km(m[, 1:2, drop = FALSE]))
park <- st_coordinates(st_cast(st_union(area), "MULTILINESTRING"))
park <- park[seq(1, nrow(park), by = 4), 1:2]

scene <- list(
  grid = list(ncol = ncol(dem_mesh), nrow = nrow(dem_mesh), res_km = MESH_RES / 1000,
              width_km = (xmax(dem_mesh) - x0) / 1000, height_km = (y0 - ymin(dem_mesh)) / 1000),
  heights = list(file = "height.bin", scale_m = 0.1,
                 min_m = round(global(dem_mesh, "min")[[1]]), max_m = round(global(dem_mesh, "max")[[1]])),
  texture = "terrain.jpg",
  transects = all_lines,
  flight = lapply(flight, function(f) list(line = to_km(f$line), spots = to_km(f$spots), room = f$room)),
  park = to_km(park),
  credits = "Elevation: CanElevation MRDEM, Natural Resources Canada. Moose density and survey: Riding Mountain National Park drone survey, 2025."
)
write_json(scene, file.path(OUT, "scene.json"), auto_unbox = TRUE, digits = NA)

cat("mesh", ncol(dem_mesh), "x", nrow(dem_mesh), "| texture", ncol(rgb_r), "x", nrow(rgb_r),
    "| transects", length(flight), "| moose spots", sum(sapply(flight, function(f) nrow(f$spots))), "\n")
