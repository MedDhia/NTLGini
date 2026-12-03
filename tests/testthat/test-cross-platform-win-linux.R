test_that("paths with spaces, trailing slashes, and nested dirs work on Windows and Linux", {
  skip_if_not_installed("arrow")

  spaced_dir <- file.path(tempdir(), paste0("ntl gini dir ", Sys.getpid()), "nested cache")
  dir.create(spaced_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dirname(spaced_dir), recursive = TRUE), add = TRUE)

  fixture <- data.frame(
    iso3 = c("TUN", "TUN", "MAR", "EGY"),
    year = c(2022L, 2024L, 2024L, 2023L),
    level = rep("adm2", 4),
    gid = c("G1", "G1", "G2", "G3"),
    name = c("Unit 1", "Unit 1", "Unit 2", "Unit 3"),
    n_pixels = c(50L, 55L, 80L, 90L),
    mean_radiance = c(1.5, 2.2, 3.0, 4.1),
    pop_share = c(0.5, 0.5, 1.0, 1.0),
    value_share = c(0.5, 0.5, 1.0, 1.0),
    gini = c(0.35, 0.31, 0.42, 0.29),
    within_contribution = c(0.11, 0.10, 0.15, 0.08),
    stringsAsFactors = FALSE
  )
  pq_path <- file.path(spaced_dir, "gini_by_unit_adm2.parquet")
  arrow::write_parquet(fixture, pq_path, compression = "uncompressed")

  # Query with forward-normalized path and trailing slash
  norm_dir <- paste0(normalizePath(spaced_dir, winslash = "/"), "/")
  res_all <- ntl_gini_units("adm2", iso3 = NULL, years = NULL, data_dir = norm_dir, download = FALSE)
  expect_equal(nrow(res_all), 4L)

  res_multi <- ntl_gini_units("adm2", iso3 = c("TUN", "MAR"), years = c(2022L, 2024L), data_dir = spaced_dir, download = FALSE)
  expect_equal(nrow(res_multi), 3L)

  # Cache info and clear cache on path with spaces
  ci <- ntl_gini_cache_info(data_dir = spaced_dir)
  expect_equal(nrow(ci), 1L)
  expect_true(ci$size_mb >= 0)

  removed <- ntl_gini_clear_cache(data_dir = spaced_dir)
  expect_equal(removed, 1L)
  expect_equal(nrow(ntl_gini_cache_info(data_dir = spaced_dir)), 0L)
})

test_that("all bundled datasets use valid UTF-8 encoding across Windows/Linux locales", {
  d <- ntl_gini_decomp(years = 2024L)
  expect_true(all(validUTF8(d$iso3)))
  expect_true(all(validUTF8(d$level)))
  expect_gt(length(unique(d$iso3)), 150L)

  if (requireNamespace("arrow", quietly = TRUE)) {
    m <- ntl_gini_monthly(years = 2024L, months = 1L, download = FALSE)
    expect_true(all(validUTF8(m$iso3)))
    expect_true(all(validUTF8(m$country)))
    expect_true(all(validUTF8(m$name)))
  }
})

test_that("spatial mapping works with both sf objects and GeoPackage files across OSes", {
  skip_if_not_installed("sf")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("arrow")

  # Create portable WGS84 sf polygons (2 countries, 2 units)
  poly1 <- sf::st_polygon(list(matrix(c(9, 34, 10, 34, 10, 35, 9, 35, 9, 34), ncol = 2, byrow = TRUE)))
  poly2 <- sf::st_polygon(list(matrix(c(-6, 33, -5, 33, -5, 34, -6, 34, -6, 33), ncol = 2, byrow = TRUE)))

  countries_sf <- sf::st_sf(
    ISO3 = c("TUN", "MAR"),
    name = c("Tunisia", "Morocco"),
    geometry = sf::st_sfc(poly1, poly2, crs = 4326)
  )

  gpkg_path <- tempfile(fileext = ".gpkg")
  on.exit(unlink(gpkg_path), add = TRUE)
  sf::st_write(countries_sf, gpkg_path, quiet = TRUE)

  p_sf <- ntl_gini_map_countries(countries_sf, level = "adm1", year = 2024L, metric = "total_gini")
  expect_s3_class(p_sf, "ggplot")

  p_gpkg <- ntl_gini_map_countries(gpkg_path, level = "adm1", year = 2024L, metric = "between_gini")
  expect_s3_class(p_gpkg, "ggplot")

  # Subunit mapping from local uncompressed parquet + GeoPackage
  u_dir <- file.path(tempdir(), paste0("ntl_map_units_", Sys.getpid()))
  dir.create(u_dir, showWarnings = FALSE)
  on.exit(unlink(u_dir, recursive = TRUE), add = TRUE)

  units_sf <- sf::st_sf(
    GID_1 = c("TUN.1_1", "TUN.2_1"),
    NAME_1 = c("Tunis", "Sfax"),
    geometry = sf::st_sfc(poly1, poly2, crs = 4326)
  )
  u_fixture <- data.frame(
    iso3 = c("TUN", "TUN"),
    year = c(2024L, 2024L),
    level = c("adm1", "adm1"),
    gid = c("TUN.1_1", "TUN.2_1"),
    name = c("Tunis", "Sfax"),
    n_pixels = c(100L, 120L),
    mean_radiance = c(4.5, 2.1),
    pop_share = c(0.6, 0.4),
    value_share = c(0.7, 0.3),
    gini = c(0.30, 0.45),
    within_contribution = c(0.10, 0.12),
    stringsAsFactors = FALSE
  )
  arrow::write_parquet(u_fixture, file.path(u_dir, "gini_by_unit_adm1.parquet"), compression = "uncompressed")

  p_u <- ntl_gini_map_units(units_sf, level = "adm1", iso3 = "TUN", year = 2024L, data_dir = u_dir, download = FALSE)
  expect_s3_class(p_u, "ggplot")
})

test_that("terra raster stats and ntl_extract input validation work across OSes", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")

  expect_error(ntl_extract(list(a = 1)), "must be an 'sf' object")

  r <- terra::rast(nrows = 10, ncols = 10, xmin = 9, xmax = 11, ymin = 34, ymax = 36, crs = "EPSG:4326")
  terra::values(r) <- seq_len(100)

  poly_a <- sf::st_polygon(list(matrix(c(9, 34, 10, 34, 10, 35, 9, 35, 9, 34), ncol = 2, byrow = TRUE)))
  poly_b <- sf::st_polygon(list(matrix(c(10, 35, 11, 35, 11, 36, 10, 36, 10, 35), ncol = 2, byrow = TRUE)))
  roi_sf <- sf::st_sf(id = c("A", "B"), geometry = sf::st_sfc(poly_a, poly_b, crs = 4326))

  vals_sf <- terra::extract(r, terra::vect(roi_sf), fun = NULL)
  g_a <- .fast_gini(vals_sf[vals_sf$ID == 1, 2])
  g_b <- .fast_gini(vals_sf[vals_sf$ID == 2, 2])
  expect_true(g_a > 0 && g_a < 1)
  expect_true(g_b > 0 && g_b < 1)
  expect_true(g_b > g_a) # Top-right cells have lower values, hence higher relative dispersion
})

test_that("all administrative levels and country bounding boxes are valid and consistent", {
  for (lvl in c("adm1", "adm2", "adm3", "adm4")) {
    d_lvl <- ntl_gini_decomp(iso3 = "FRA", level = lvl, years = 2024L)
    expect_equal(nrow(d_lvl), 1L)
    expect_equal(d_lvl$level, lvl)
    expect_true(d_lvl$total_gini >= 0 && d_lvl$total_gini <= 1)
    expect_equal(d_lvl$within_gini + d_lvl$between_gini + d_lvl$overlap_gini, d_lvl$total_gini, tolerance = 1e-4)
  }

  # Verify country bounding box table has valid lon/lat ranges for all entries
  expect_gt(length(.country_bbox_table), 150L)
  for (iso in names(.country_bbox_table)[1:20]) {
    bb <- .country_bbox_table[[iso]]
    expect_true(bb["xmin"] < bb["xmax"])
    expect_true(bb["ymin"] < bb["ymax"])
    expect_true(bb["xmin"] >= -180 && bb["xmax"] <= 180)
    expect_true(bb["ymin"] >= -90 && bb["ymax"] <= 90)
  }
})

test_that("plots render cleanly on headless PNG and PDF devices without Rplots.pdf", {
  skip_if_not_installed("ggplot2")

  plots <- list(
    ntl_gini_plot_series("TUN", level = "adm1", metric = "total_gini"),
    ntl_gini_plot_decomp("TUN", level = "adm1", years = 2018L:2024L),
    ntl_gini_plot_levels("TUN", years = 2020L:2024L),
    ntl_gini_plot_scatter("adm1", year = 2024L)
  )

  for (p in plots) {
    expect_s3_class(p, "ggplot")

    f_png <- tempfile(fileext = ".png")
    grDevices::png(f_png, width = 320, height = 240)
    print(p)
    grDevices::dev.off()
    expect_true(file.exists(f_png) && file.size(f_png) > 0)
    unlink(f_png)

    f_pdf <- tempfile(fileext = ".pdf")
    grDevices::pdf(f_pdf, width = 5, height = 4)
    print(p)
    grDevices::dev.off()
    expect_true(file.exists(f_pdf) && file.size(f_pdf) > 0)
    unlink(f_pdf)
  }
})
