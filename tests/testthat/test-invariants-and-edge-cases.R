test_that("Pyatt/Dagum decomposition mathematical identities hold across countries and levels", {
  d <- ntl_gini_decomp(iso3 = c("TUN", "MAR", "EGY", "FRA"), level = c("adm1", "adm2"), years = 2015L:2024L)
  expect_s3_class(d, "tbl_df")
  expect_gt(nrow(d), 40L)

  # Additive identity: total_gini = within + between + overlap
  reconstructed <- d$within_gini + d$between_gini + d$overlap_gini
  expect_equal(reconstructed, d$total_gini, tolerance = 1e-4)

  # Share identity: within_share + between_share + overlap_share = 1
  share_sum <- d$within_share + d$between_share + d$overlap_share
  expect_equal(share_sum, rep(1, nrow(d)), tolerance = 1e-4)

  # Bounds checks
  expect_true(all(d$total_gini >= 0 & d$total_gini <= 1))
  expect_true(all(d$within_gini >= 0 & d$within_gini <= 1))
  expect_true(all(d$between_gini >= 0 & d$between_gini <= 1))
  expect_true(all(d$overlap_gini >= 0 & d$overlap_gini <= 1))
  expect_true(all(d$within_share >= 0 & d$within_share <= 1))
  expect_true(all(d$between_share >= 0 & d$between_share <= 1))
  expect_true(all(d$overlap_share >= 0 & d$overlap_share <= 1))
})

test_that("country name resolution works for full names, mixed case, and mixed vectors", {
  d_name <- ntl_gini_decomp(iso3 = c("Tunisia", "morocco"), level = "adm1", years = 2024L)
  expect_setequal(unique(d_name$iso3), c("TUN", "MAR"))

  d_mixed <- ntl_gini_decomp(iso3 = c("TUN", "Egypt"), level = "adm1", years = 2024L)
  expect_setequal(unique(d_mixed$iso3), c("TUN", "EGY"))

  expect_equal(.to_iso3(c("TUN", "Tunisia")), c("TUN", "TUN"))
  expect_equal(.get_country_name("TUN"), "Tunisia")
  expect_equal(.get_country_name("ZZZ"), "ZZZ")
})

test_that("ntl_gini_trends supports all windows and metrics and returns valid statistics", {
  metrics <- c("between_gini", "total_gini", "within_gini")
  windows <- c("full", "dmsp", "viirs")
  for (w in windows) {
    for (m in metrics) {
      tr <- ntl_gini_trends(iso3 = c("TUN", "MAR"), level = "adm1", window = w, metric = m)
      expect_s3_class(tr, "tbl_df")
      expect_equal(nrow(tr), 2L)
      expect_true(all(tr$window == w & tr$metric == m))
      expect_true(all(tr$r_squared >= 0 & tr$r_squared <= 1))
      expect_true(all(tr$n_years > 0L))
    }
  }

  tr_empty <- ntl_gini_trends(iso3 = "NONEXISTENT", level = "adm1")
  expect_equal(nrow(tr_empty), 0L)
})

test_that(".fast_gini satisfies mathematical axioms and handles edge cases", {
  # Perfect equality
  expect_equal(.fast_gini(c(5, 5, 5, 5)), 0)
  expect_equal(.fast_gini(c(0, 0, 0)), 0)

  # Scale invariance
  x <- c(1, 2, 5, 10, 50)
  expect_equal(.fast_gini(x * 100), .fast_gini(x), tolerance = 1e-10)

  # Permutation invariance
  expect_equal(.fast_gini(rev(x)), .fast_gini(x), tolerance = 1e-10)
  expect_equal(.fast_gini(sample(x)), .fast_gini(x), tolerance = 1e-10)

  # Bounds
  g <- .fast_gini(x)
  expect_true(g > 0 && g < 1)

  # NA handling
  x_na <- c(1, 2, NA, 10)
  expect_true(is.finite(.fast_gini(x_na, na.rm = TRUE)))
  expect_true(is.na(.fast_gini(x_na, na.rm = FALSE)))

  # Degenerate lengths
  expect_equal(.fast_gini(numeric(0)), 0)
  expect_equal(.fast_gini(42), 0)
})

test_that("ntl_gini_monthly filtering and metric bounds hold across months and zero modes", {
  skip_if_not_installed("arrow")

  m_q1 <- ntl_gini_monthly("TUN", level = "national", years = 2024L, months = 1:3, download = FALSE)
  expect_equal(nrow(m_q1), 3L)
  expect_setequal(m_q1$month, 1:3)

  m_ex <- ntl_gini_monthly("TUN", level = "national", years = 2024L, zeros = "lit_only", download = FALSE)
  expect_equal(nrow(m_ex), 12L)
  expect_true(all(m_ex$zeros == "lit_only"))

  m_adm1 <- ntl_gini_monthly("TUN", level = "adm1", years = 2024L, months = 6L, download = FALSE)
  expect_gt(nrow(m_adm1), 1L)
  expect_true(all(m_adm1$gini >= 0 & m_adm1$gini <= 1))
  expect_true(all(m_adm1$theil_t >= 0, na.rm = TRUE))
  expect_true(all(m_adm1$theil_l >= 0, na.rm = TRUE))
  expect_true(all(m_adm1$lit_share >= 0 & m_adm1$lit_share <= 1))
})

test_that("ntl_gini_plot_top_units and multi-country plots work cleanly offline", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("ggplot2")

  iso_dir <- file.path(tempdir(), paste0("ntlgini_top_plot_", Sys.getpid()))
  dir.create(iso_dir, showWarnings = FALSE)
  on.exit(unlink(iso_dir, recursive = TRUE), add = TRUE)

  fixture <- data.frame(
    iso3 = rep("TUN", 4),
    year = rep(2024L, 4),
    level = rep("adm1", 4),
    gid = c("G1", "G2", "G3", "G4"),
    name = c("Tunis", "Sfax", "Sousse", "Tataouine"),
    n_pixels = c(100L, 120L, 90L, 200L),
    mean_radiance = c(5.2, 3.1, 2.8, 0.4),
    pop_share = c(0.4, 0.3, 0.2, 0.1),
    value_share = c(0.5, 0.25, 0.2, 0.05),
    gini = c(0.32, 0.41, 0.35, 0.62),
    within_contribution = c(0.10, 0.12, 0.08, 0.15),
    stringsAsFactors = FALSE
  )
  arrow::write_parquet(fixture, file.path(iso_dir, "gini_by_unit_adm1.parquet"), compression = "uncompressed")

  p_top_gini <- ntl_gini_plot_top_units("adm1", iso3 = "TUN", year = 2024L, n = 2L, by = "gini", data_dir = iso_dir, download = FALSE)
  expect_s3_class(p_top_gini, "ggplot")

  p_bot_rad <- ntl_gini_plot_top_units("adm1", iso3 = "TUN", year = 2024L, n = 2L, by = "mean_radiance", decreasing = FALSE, data_dir = iso_dir, download = FALSE)
  expect_s3_class(p_bot_rad, "ggplot")

  # Multi-country series and decomp plots
  p_ser_multi <- ntl_gini_plot_series(c("TUN", "MAR"), level = "adm1", metric = "total_gini")
  expect_s3_class(p_ser_multi, "ggplot")

  p_dec <- ntl_gini_plot_decomp("TUN", level = "adm1", years = 2015L:2024L)
  expect_s3_class(p_dec, "ggplot")

  p_lev_multi <- ntl_gini_plot_levels(c("TUN", "MAR"), years = 2020L:2024L)
  expect_s3_class(p_lev_multi, "ggplot")

  p_scat_adm2 <- ntl_gini_plot_scatter(level = "adm2", year = 2024L)
  expect_s3_class(p_scat_adm2, "ggplot")
})

test_that("internal spatial and formatting helpers behave predictably", {
  expect_equal(.detect_id_col(c("NAME", "GID_1", "geom"), c("gid", "GID_1")), "GID_1")
  expect_equal(.detect_id_col(c("iso3", "name"), c("ISO3", "iso3")), "iso3")
  expect_null(.detect_id_col(c("foo", "bar"), c("gid", "GID_1")))

  expect_equal(.singularize_unit("Delegations"), "Delegation")
  expect_equal(.singularize_unit("Provinces"), "Province")
  expect_equal(.singularize_unit("Communes"), "Commune")

  scope <- .format_unit_scope(c("TUN", "MAR"), "adm1")
  expect_true(is.character(scope) && nzchar(scope))

  cap <- .format_unit_caption(c("TUN", "MAR"), "adm1")
  expect_true(is.character(cap) && nzchar(cap))
})
