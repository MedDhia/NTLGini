test_that("global sample of 30 countries satisfies decomposition identities in 2024", {
  countries <- c(
    "USA", "CHN", "IND", "BRA", "NGA", "ZAF", "DEU", "FRA", "GBR", "JPN",
    "KOR", "IDN", "MEX", "ARG", "COL", "TUR", "EGY", "MAR", "TUN", "KEN",
    "ETH", "AUS", "CAN", "ESP", "ITA", "POL", "THA", "VNM", "PAK", "BGD"
  )
  d <- ntl_gini_decomp(iso3 = countries, level = "adm1", years = 2024L)
  expect_equal(nrow(d), length(countries))

  for (i in seq_len(nrow(d))) {
    row <- d[i, ]
    expect_true(row$total_gini >= 0 && row$total_gini <= 1)
    expect_equal(row$within_gini + row$between_gini + row$overlap_gini, row$total_gini, tolerance = 1e-4)
    expect_equal(row$within_share + row$between_share + row$overlap_share, 1, tolerance = 1e-4)
    expect_equal(row$year, 2024L)
  }
})

test_that("full 33-year series (1992-2024) satisfies identities for every year", {
  d_ts <- ntl_gini_decomp(iso3 = "TUN", level = "adm1", years = 1992L:2024L)
  expect_equal(nrow(d_ts), 33L)
  expect_equal(d_ts$year, 1992L:2024L)

  for (i in seq_len(nrow(d_ts))) {
    expect_equal(
      d_ts$within_gini[i] + d_ts$between_gini[i] + d_ts$overlap_gini[i],
      d_ts$total_gini[i],
      tolerance = 1e-4
    )
    expect_equal(
      d_ts$within_share[i] + d_ts$between_share[i] + d_ts$overlap_share[i],
      1,
      tolerance = 1e-4
    )
  }
})

test_that("every country in .country_bbox_table has valid WGS84 bounding box coordinates", {
  all_isos <- names(.country_bbox_table)
  expect_gt(length(all_isos), 180L)

  for (iso in all_isos) {
    bb <- .country_bbox_table[[iso]]
    expect_equal(length(bb), 4L)
    expect_true(bb["xmin"] < bb["xmax"])
    expect_true(bb["ymin"] < bb["ymax"])
    expect_true(bb["xmin"] >= -180 && bb["xmax"] <= 180)
    expect_true(bb["ymin"] >= -90 && bb["ymax"] <= 90)
  }
})

test_that(".fast_gini behaves accurately across diverse distributions", {
  # Binary concentration: one unit has all radiance
  for (n in c(5L, 10L, 50L, 100L)) {
    v <- c(rep(0, n - 1L), 100)
    expected <- (n - 1) / n
    expect_equal(.fast_gini(v), expected, tolerance = 1e-10)
  }

  # Uniform continuous sequence has Gini approaching 1/3
  g_unif <- .fast_gini(seq(1, 1000))
  expect_true(g_unif > 0.32 && g_unif < 0.34)

  # Exponential-like skewed sequence has higher Gini than uniform
  g_skew <- .fast_gini(2^(0:12))
  expect_true(g_skew > g_unif && g_skew < 1)

  # Scale and replication invariance
  base_vec <- c(2, 4, 8, 16, 32)
  expect_equal(.fast_gini(rep(base_vec, 3)), .fast_gini(base_vec), tolerance = 1e-10)
  expect_equal(.fast_gini(base_vec * 0.001), .fast_gini(base_vec), tolerance = 1e-10)
})

test_that("ntl_gini_monthly covers all 12 months with consistent metrics", {
  skip_if_not_installed("arrow")

  for (z_mode in c("zeros_included", "lit_only")) {
    m_all <- ntl_gini_monthly("TUN", level = "national", years = 2024L, zeros = z_mode, download = FALSE)
    expect_equal(nrow(m_all), 12L)
    expect_equal(sort(m_all$month), 1L:12L)
    expect_true(all(m_all$gini >= 0 & m_all$gini <= 1))
    expect_true(all(m_all$lit_share > 0 & m_all$lit_share <= 1))
    expect_true(all(m_all$mean_radiance > 0))
  }
})

test_that("ntl_gini_trends returns consistent output across 10 countries and 3 windows", {
  countries <- c("TUN", "MAR", "EGY", "FRA", "DEU", "BRA", "IND", "CHN", "USA", "ZAF")
  for (w in c("full", "dmsp", "viirs")) {
    tr <- ntl_gini_trends(iso3 = countries, level = "adm1", window = w, metric = "total_gini")
    expect_equal(nrow(tr), length(countries))
    expect_true(all(tr$window == w))
    expect_true(all(tr$r_squared >= 0 & tr$r_squared <= 1))
    expect_true(all(is.finite(tr$percent_per_year)))
  }
})

test_that("input validation rejects invalid arguments consistently across functions", {
  expect_equal(nrow(ntl_gini_decomp(level = "adm99")), 0L)
  expect_error(ntl_gini_trends(window = "invalid_window"))
  expect_error(ntl_gini_trends(metric = "invalid_metric"))
  expect_error(ntl_gini_units(level = "adm5"))
  expect_error(ntl_gini_top_units(level = "adm5", iso3 = "TUN"))
  expect_error(ntl_gini_monthly(level = "adm5"))
  expect_error(ntl_gini_monthly(zeros = "invalid_zeros"))
  expect_error(ntl_gini_plot_series("TUN", level = "adm9"))
  expect_error(ntl_gini_plot_decomp("TUN", level = "adm9"))
  expect_error(ntl_gini_plot_scatter(level = "adm9"))
  expect_error(ntl_gini_plot_top_units(level = "adm9", iso3 = "TUN"))
})
