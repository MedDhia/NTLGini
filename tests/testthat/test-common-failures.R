test_that("all 228 countries in 2024 adm1 have finite, bounded, and consistent decompositions", {
  d_all <- ntl_gini_decomp(level = "adm1", years = 2024L)
  expect_equal(nrow(d_all), 228L)

  for (i in seq_len(nrow(d_all))) {
    expect_true(is.finite(d_all$total_gini[i]))
    expect_true(d_all$total_gini[i] >= 0 && d_all$total_gini[i] <= 1)
    expect_equal(
      d_all$within_gini[i] + d_all$between_gini[i] + d_all$overlap_gini[i],
      d_all$total_gini[i],
      tolerance = 1e-4
    )
  }
})

test_that("empty and out-of-range queries return clean 0-row tibbles without crashing", {
  # Out-of-range years
  d_empty <- ntl_gini_decomp(iso3 = "TUN", level = "adm1", years = c(1900L, 2099L))
  expect_s3_class(d_empty, "tbl_df")
  expect_equal(nrow(d_empty), 0L)

  # Non-existent ISO3
  d_xyz <- ntl_gini_decomp(iso3 = "XYZ_NOPE", level = "adm1", years = 2024L)
  expect_equal(nrow(d_xyz), 0L)

  if (requireNamespace("arrow", quietly = TRUE)) {
    m_empty_yr <- ntl_gini_monthly("TUN", level = "national", years = 1900L, download = FALSE)
    expect_s3_class(m_empty_yr, "tbl_df")
    expect_equal(nrow(m_empty_yr), 0L)

    m_empty_mo <- ntl_gini_monthly("TUN", level = "national", years = 2024L, months = 13L, download = FALSE)
    expect_equal(nrow(m_empty_mo), 0L)

    m_xyz <- ntl_gini_monthly("XYZ_NOPE", level = "national", years = 2024L, download = FALSE)
    expect_equal(nrow(m_xyz), 0L)
  }
})

test_that("duplicate, unsorted, and lowercase inputs are handled gracefully", {
  # Duplicate and lowercase ISO3 + unsorted years
  d_dup <- ntl_gini_decomp(iso3 = c("tun", "TUN"), level = "adm1", years = c(2024L, 2020L, 2024L))
  expect_equal(nrow(d_dup), 2L)
  expect_setequal(d_dup$year, c(2020L, 2024L))

  # Mixed case country names
  d_case <- ntl_gini_decomp(iso3 = c("tUnIsIa", "MOROCCO"), level = "adm1", years = 2024L)
  expect_setequal(d_case$iso3, c("TUN", "MAR"))

  if (requireNamespace("arrow", quietly = TRUE)) {
    m_dup <- ntl_gini_monthly(iso3 = c("tun", "TUN"), years = c(2024L, 2024L), months = c(3L, 1L, 3L), download = FALSE)
    expect_equal(nrow(m_dup), 2L)
    expect_setequal(m_dup$month, c(1L, 3L))
  }
})

test_that(".fast_gini handles all-NA, NaN, Inf, tiny/huge floats, and zero-heavy vectors", {
  expect_equal(.fast_gini(c(NA_real_, NA_real_), na.rm = TRUE), 0)
  expect_true(is.na(.fast_gini(c(1, NA_real_, 3), na.rm = FALSE)))
  expect_true(is.na(.fast_gini(c(1, NaN, 3), na.rm = FALSE)))
  expect_equal(.fast_gini(c(1, NaN, 3), na.rm = TRUE), .fast_gini(c(1, 3)), tolerance = 1e-10)

  # Tiny and huge floats should remain scale-invariant without overflow/underflow
  x <- c(1, 2, 4, 8, 16)
  expect_equal(.fast_gini(x * 1e-12), .fast_gini(x), tolerance = 1e-10)
  expect_equal(.fast_gini(x * 1e12), .fast_gini(x), tolerance = 1e-10)

  # Zero-heavy vectors
  z <- c(rep(0, 99), 1)
  expect_equal(.fast_gini(z), 0.99, tolerance = 1e-10)
})

test_that("missing or corrupted cache files fail cleanly with informative errors", {
  skip_if_not_installed("arrow")

  bad_dir <- file.path(tempdir(), paste0("ntlgini_corrupt_", Sys.getpid()))
  dir.create(bad_dir, showWarnings = FALSE)
  on.exit(unlink(bad_dir, recursive = TRUE), add = TRUE)

  # Missing files across all 4 adm levels with download = FALSE
  for (lvl in c("adm1", "adm2", "adm3", "adm4")) {
    expect_error(
      ntl_gini_units(level = lvl, iso3 = "TUN", years = 2024L, data_dir = bad_dir, download = FALSE),
      "not found"
    )
  }

  # Corrupted 0-byte parquet file should error cleanly (not crash)
  corrupt_pq <- file.path(bad_dir, "gini_by_unit_adm1.parquet")
  writeBin(raw(0), corrupt_pq)
  expect_error(
    ntl_gini_units(level = "adm1", iso3 = "TUN", years = 2024L, data_dir = bad_dir, download = FALSE)
  )

  # Clearing non-existent directory returns 0L cleanly
  expect_equal(ntl_gini_clear_cache(file.path(bad_dir, "does_not_exist")), 0L)
})

test_that("spatial mapping and raster functions fail clearly on malformed spatial inputs", {
  skip_if_not_installed("sf")
  skip_if_not_installed("ggplot2")

  poly <- sf::st_polygon(list(matrix(c(9, 34, 10, 34, 10, 35, 9, 35, 9, 34), ncol = 2, byrow = TRUE)))

  # sf object missing ISO3/id join column
  bad_countries <- sf::st_sf(wrong_col = "TUN", geometry = sf::st_sfc(poly, crs = 4326))
  expect_error(ntl_gini_map_countries(bad_countries, level = "adm1", year = 2024L))

  # sf object with non-matching ISO3
  unmatched_countries <- sf::st_sf(ISO3 = "ZZZ_NONE", geometry = sf::st_sfc(poly, crs = 4326))
  expect_silent(p <- ntl_gini_map_countries(unmatched_countries, level = "adm1", year = 2024L))
  expect_s3_class(p, "ggplot")

  # Invalid ntl_raster parameters
  if (requireNamespace("terra", quietly = TRUE)) {
    expect_error(ntl_raster(country = "TUN", year = 1980L))
    expect_error(ntl_raster(country = "TUN", year = 2024L, month = 13L))
    expect_error(ntl_raster(roi = c(1, 2))) # 2-element vector instead of 4-element bbox
  }
})
