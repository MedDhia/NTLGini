test_that("bundled Parquet files are uncompressed for minimal arrow portability", {
  skip_if_not_installed("arrow")
  ext_dir <- system.file("extdata", package = "ntlgini")
  skip_if_not(nzchar(ext_dir), "extdata directory not found")

  parquet_files <- list.files(ext_dir, pattern = "\\.parquet$", recursive = TRUE, full.names = TRUE)
  expect_gt(length(parquet_files), 0L)

  for (f in parquet_files) {
    df <- arrow::read_parquet(f)
    tf <- tempfile(fileext = ".parquet")
    on.exit(unlink(tf), add = TRUE)
    arrow::write_parquet(df, tf, compression = "uncompressed")
    expect_equal(
      file.size(f),
      file.size(tf),
      info = paste("Bundled Parquet file must be uncompressed (no zstd/optional codecs):", basename(f))
    )
  }
})

test_that("ntl_gini_monthly works with cold cache and no network access", {
  skip_if_not_installed("arrow")

  # Default cache dir should use bundled extdata without downloading
  m <- ntl_gini_monthly("TUN", level = "national", years = 2024L, download = FALSE)
  expect_s3_class(m, "tbl_df")
  expect_equal(nrow(m), 12L)

  # Empty custom data_dir with download = FALSE must fail cleanly instead of hitting network
  cold_dir <- file.path(tempdir(), paste0("ntlgini_cold_", Sys.getpid()))
  dir.create(cold_dir, showWarnings = FALSE)
  on.exit(unlink(cold_dir, recursive = TRUE), add = TRUE)

  expect_error(
    ntl_gini_monthly("TUN", level = "national", years = 2024L, data_dir = cold_dir, download = FALSE),
    "not found"
  )
})

test_that("subunit queries and plots run completely offline with local uncompressed fixtures", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("ggplot2")

  iso_dir <- file.path(tempdir(), paste0("ntlgini_offline_", Sys.getpid()))
  dir.create(iso_dir, showWarnings = FALSE)
  on.exit(unlink(iso_dir, recursive = TRUE), add = TRUE)

  fixture <- data.frame(
    iso3 = c("TUN", "TUN", "MAR"),
    year = c(2024L, 2024L, 2024L),
    level = c("adm1", "adm1", "adm1"),
    gid = c("G1", "G2", "G3"),
    name = c("Tunis", "Sfax", "Rabat"),
    n_pixels = c(100L, 120L, 150L),
    mean_radiance = c(2.5, 1.8, 3.1),
    pop_share = c(0.6, 0.4, 1.0),
    value_share = c(0.65, 0.35, 1.0),
    gini = c(0.32, 0.41, 0.28),
    within_contribution = c(0.10, 0.12, 0.09),
    stringsAsFactors = FALSE
  )
  arrow::write_parquet(
    fixture,
    file.path(iso_dir, "gini_by_unit_adm1.parquet"),
    compression = "uncompressed"
  )

  # Cache info sees only the isolated directory
  ci <- ntl_gini_cache_info(data_dir = iso_dir)
  expect_equal(nrow(ci), 1L)
  expect_equal(ci$file, "gini_by_unit_adm1.parquet")

  # Unit query, top units, and scatter plot work offline
  u <- ntl_gini_units("adm1", iso3 = "TUN", years = 2024L, data_dir = iso_dir, download = FALSE)
  expect_equal(nrow(u), 2L)

  top_u <- ntl_gini_top_units("adm1", iso3 = "TUN", year = 2024L, n = 1L, data_dir = iso_dir, download = FALSE)
  expect_equal(nrow(top_u), 1L)

  p <- ntl_gini_plot_unit_scatter("adm1", iso3 = "TUN", year = 2024L, data_dir = iso_dir, download = FALSE)
  expect_s3_class(p, "ggplot")

  # Headless PNG rendering must succeed without creating Rplots.pdf
  png_out <- tempfile(fileext = ".png")
  on.exit(unlink(png_out), add = TRUE)
  grDevices::png(png_out, width = 400, height = 300)
  print(p)
  grDevices::dev.off()
  expect_true(file.exists(png_out) && file.size(png_out) > 0)
})

test_that("DESCRIPTION has no unquoted CRAN-flagged jargon or 'et al.'", {
  desc_path <- system.file("DESCRIPTION", package = "ntlgini")
  skip_if_not(nzchar(desc_path) && file.exists(desc_path), "DESCRIPTION not found in installed package")

  desc <- read.dcf(desc_path)
  desc_text <- paste(desc[, "Title"], desc[, "Description"])

  # Ensure previously flagged words remain single-quoted and 'et al.' is absent
  unquoted_patterns <- c(
    "(?<!')Cheng(?!')",
    "(?<!')Dagum(?!')",
    "(?<!')Gini(?!')",
    "(?<!')Pyatt(?!')",
    "(?<!')Subnational(?!')",
    "(?<!')Subunit(?!')",
    "\\bet\\b",
    "\\bal\\b"
  )
  for (pat in unquoted_patterns) {
    expect_false(
      grepl(pat, desc_text, perl = TRUE),
      info = paste("Unquoted or CRAN-flagged pattern found in DESCRIPTION:", pat)
    )
  }
})
