# gps_viewer(): synthetic tables only (made-up ids and coordinates), never the real GPS data.

gps_fixtures <- function() {
  t0 <- as.POSIXct('2020-01-01 00:00:00', tz = 'UTC')
  fixes <- data.frame(
    deployment_id = rep(c('aa_1001', 'bb_2002'), each = 3),
    id = rep(c('aa', 'bb'), each = 3),
    collar_id = rep(c('1001', '2002'), each = 3),
    timestamp_utc = t0 + c(0, 3600, 7200, 0, 3600, 7200),
    lat = c(-2.000, -2.001, -2.002, -2.100, NA, -2.102),
    lon = c(30.000, 30.001, 30.002, 30.100, NA, 30.102),
    utm_e = 1:6, utm_n = 1:6, altitude_m = NA_real_, dop = NA_real_, n_sats = NA_real_,
    qc_ok = c(TRUE, TRUE, FALSE, TRUE, FALSE, TRUE),
    qc_flags = c('', '', 'speed', '', 'missing_coords', NA),
    stringsAsFactors = FALSE)
  deployments <- data.frame(
    deployment_id = c('aa_1001', 'bb_2002', 'cc_3003'), id = c('aa', 'bb', 'cc'), tag_id = c('1001', '2002', '3003'),
    tag_manufacturer_name = 'Test', deploy_on_date = t0, deploy_off_date = t0 + 86400,
    clan = c('talek', NA, 'talek'), dataset = 'test', n_ok = c(2, 2, NA),
    first_ok_local = c('2020-01-01 03:00:00', '2020-01-01 03:00:00', NA),
    last_ok_local = c('2020-01-01 04:00:00', '2020-01-01 05:00:00', NA),
    stringsAsFactors = FALSE)
  list(fixes = fixes, deployments = deployments)
}

test_that('gps_viewer_data prepares supplied tables', {
  skip_if_not_installed('data.table')
  f <- gps_fixtures()
  D <- gps_viewer_data(f$fixes, f$deployments)
  expect_equal(D$source, 'supplied tables')
  expect_equal(nrow(D$fx), 6)
  expect_equal(data.table::key(D$fx), c('deployment_id', 'timestamp_utc'))
  expect_false(anyNA(D$fx$qc_flags))
  expect_equal(D$fx$timestamp_local[1] - D$fx$timestamp_utc[1], as.difftime(3, units = 'hours'))
  expect_equal(unique(D$fx[deployment_id == 'bb_2002', clan]), 'unknown')   # missing clan shown as 'unknown'
  expect_equal(unique(D$fx[deployment_id == 'aa_1001', dataset]), 'test')
})

test_that('a subset of deployments limits the fixes', {
  skip_if_not_installed('data.table')
  f <- gps_fixtures()
  D <- gps_viewer_data(f$fixes, f$deployments[f$deployments$deployment_id == 'aa_1001', ])
  expect_equal(unique(D$fx$deployment_id), 'aa_1001')
})

test_that('missing columns give a clear error', {
  skip_if_not_installed('data.table')
  f <- gps_fixtures()
  expect_error(gps_viewer_data(f$fixes[, setdiff(names(f$fixes), 'qc_flags')], f$deployments), 'qc_flags')
})

test_that('gps_viewer_app builds an app whose server runs', {
  for (p in c('shiny', 'bslib', 'leaflet', 'data.table', 'ggplot2')) skip_if_not_installed(p)
  f <- gps_fixtures()
  app <- gps_viewer_app(f$fixes, f$deployments)
  expect_s3_class(app, 'shiny.appobj')
  shiny::testServer(app, {
    session$setInputs(clan = NULL, dataset = NULL, deps = NULL, flagged = FALSE, flag_types = character(0),
                      dates = as.Date(c('2020-01-01', '2020-01-02')), max_pts = 5000, tracks = TRUE)
    expect_match(output$n_shown, '^4 of 4 fixes shown \\(2 deployments\\)')   # valid fixes with coordinates
    session$setInputs(flagged = TRUE, flag_types = 'speed')
    expect_match(output$n_shown, '^5 of 5 fixes')                             # + the speed-flagged fix
    session$setInputs(deps = 'aa_1001')
    expect_match(output$n_shown, '^3 of 3 fixes shown \\(1 deployments\\)')
  })
})
