
tiles_of = function(...) CopernicusDEM:::dem_tiles_of_aoi(...)

test_that("the tables of the tiles are consistent", {

  dem30 = readRDS(system.file("dem30mGrid_csv.rds", package = "CopernicusDEM"))
  dem90 = readRDS(system.file("dem90mGrid_csv.rds", package = "CopernicusDEM"))

  for (x in list(list(dem30, 10), list(dem90, 30))) {
    tbl = x[[1]]
    expect_true(nrow(tbl) > 26000)
    expect_identical(names(tbl), c("dem_dirs", "dem_tifs"))
    expect_false(anyDuplicated(tbl$dem_dirs) > 0)
    expect_true(all(grepl(paste0("^Copernicus_DSM_COG_", x[[2]], "_[NS][0-9]{2}_00_[EW][0-9]{3}_00_DEM$"), tbl$dem_dirs)))
    expect_identical(tbl$dem_tifs, paste0(tbl$dem_dirs, ".tif"))
  }

  # every 30 meter tile exists also in 90 meter resolution
  expect_true(all(sub("_COG_10_", "_COG_30_", dem30$dem_dirs, fixed = TRUE) %in% dem90$dem_dirs))
})


test_that("the cell of a tile is 1 x 1 degree, shifted by half a pixel", {

  cell = CopernicusDEM:::dem_tile_cells(c("Copernicus_DSM_COG_10_N27_00_E061_00_DEM", "Copernicus_DSM_COG_10_N85_00_W180_00_DEM",
                                          "Copernicus_DSM_COG_10_S01_00_W001_00_DEM"), resolution = 30)
  expect_s3_class(cell, "sfc")
  expect_equal(sf::st_crs(cell)$epsg, 4326)
  expect_equal(as.numeric(sf::st_bbox(cell[1])), c(61 - 1/7200, 27 + 1/7200, 62 - 1/7200, 28 + 1/7200))
  expect_equal(as.numeric(sf::st_bbox(cell[2])), c(-180 - 10/7200, 85 + 1/7200, -179 - 10/7200, 86 + 1/7200))     # the pixels are 10 times wider above 85 degrees
  expect_equal(as.numeric(sf::st_bbox(cell[3])), c(-1 - 1/7200, -1 + 1/7200, 0 - 1/7200, 0 + 1/7200))

  cell90 = CopernicusDEM:::dem_tile_cells("Copernicus_DSM_COG_30_N27_00_E061_00_DEM", resolution = 90)
  expect_equal(as.numeric(sf::st_bbox(cell90)), c(61 - 3/7200, 27 + 3/7200, 62 - 3/7200, 28 + 3/7200))
})


test_that("the Area of Interest of the examples gives the same 6 tiles with and without s2, and the s2 setting is restored", {

  before = sf::sf_use_s2()
  on.exit(suppressMessages(sf::sf_use_s2(before)))

  suppressMessages(sf::sf_use_s2(TRUE))                       # the default of the 'sf' package
  res_on = tiles_of(example_aoi(), resolution = 30)
  expect_true(sf::sf_use_s2())
  expect_identical(res_on$dem_dirs, example_tiles(30))
  expect_identical(res_on$dem_tifs, paste0(example_tiles(30), ".tif"))

  suppressMessages(sf::sf_use_s2(FALSE))
  res_off = tiles_of(example_aoi(), resolution = 30)
  expect_false(sf::sf_use_s2())
  expect_identical(res_off$dem_dirs, res_on$dem_dirs)

  expect_identical(tiles_of(example_aoi(), resolution = 90)$dem_dirs, example_tiles(90))
})


test_that("the s2 setting is restored also when the function stops with an error", {

  before = sf::sf_use_s2()
  on.exit(suppressMessages(sf::sf_use_s2(before)))
  suppressMessages(sf::sf_use_s2(TRUE))

  sea = sf::st_as_sfc("POLYGON((-30 30, -29.5 30, -29.5 30.5, -30 30.5, -30 30))", crs = 4326)
  expect_error(tiles_of(sea, resolution = 30), "does not intersect")
  expect_true(sf::sf_use_s2())
})


test_that("an Area of Interest close to the pole works with s2 (the previous grid files had invalid cells there)", {

  before = sf::sf_use_s2()
  on.exit(suppressMessages(sf::sf_use_s2(before)))
  suppressMessages(sf::sf_use_s2(TRUE))

  north = sf::st_as_sfc("POLYGON((-40 82.2, -30 82.2, -30 83.4, -40 83.4, -40 82.2))", crs = 4326)       # north of Greenland
  res = tiles_of(north, resolution = 90)
  expect_true(nrow(res) > 0)
  expect_true(all(grepl("_N8[23]_00_W0[34][0-9]_00_DEM$", res$dem_dirs)))
})


test_that("the input can be an 'sf' object, an 'sfc' object, a file or an object of another Coordinates Reference System", {

  expected = example_tiles(90)

  sf_obj = sf::st_sf(id = 1, geometry = example_aoi())
  expect_identical(tiles_of(sf_obj, resolution = 90)$dem_dirs, expected)

  mercator = sf::st_transform(example_aoi(), 3857)
  expect_identical(tiles_of(mercator, resolution = 90)$dem_dirs, expected)

  no_crs = sf::st_set_crs(example_aoi(), NA)
  expect_identical(tiles_of(no_crs, resolution = 90, crs_value = 4326)$dem_dirs, expected)

  gjs = tempfile(fileext = ".geojson")
  on.exit(unlink(gjs))
  sf::st_write(sf_obj, gjs, quiet = TRUE)
  expect_identical(tiles_of(gjs, resolution = 90)$dem_dirs, expected)

  pnt = sf::st_sfc(sf::st_point(c(61.5, 27.5)), crs = 4326)
  expect_identical(tiles_of(pnt, resolution = 90)$dem_dirs, "Copernicus_DSM_COG_30_N27_00_E061_00_DEM")

  two = tiles_of(small_aoi(), resolution = 30)                              # 2 features
  expect_identical(two$dem_dirs, small_tiles(30))
})


test_that("invalid inputs give an error", {

  expect_error(tiles_of(example_aoi(), resolution = 10), "either 30 or 90")
  expect_error(tiles_of(example_aoi(), resolution = c(30, 90)), "either 30 or 90")
  expect_error(tiles_of("/a/file/that/does/not/exist.geojson", resolution = 90), "neither an 'sf' object")
  expect_error(tiles_of(list(1, 2), resolution = 90), "neither an 'sf' object")
  expect_error(tiles_of(sf::st_sfc(crs = 4326), resolution = 90), "does not include any geometries")
})


test_that("tiles that are not released in 30 meter resolution are reported", {

  inside = sf::st_as_sfc("POLYGON((45.2 40.2, 45.8 40.2, 45.8 40.8, 45.2 40.8, 45.2 40.2))", crs = 4326)        # Armenia
  expect_error(tiles_of(inside, resolution = 30), "resolution = 90")
  expect_identical(tiles_of(inside, resolution = 90)$dem_dirs, "Copernicus_DSM_COG_30_N40_00_E045_00_DEM")

  partly = sf::st_as_sfc("POLYGON((42.5 40.2, 43.8 40.2, 43.8 40.8, 42.5 40.8, 42.5 40.2))", crs = 4326)
  expect_warning(res <- tiles_of(partly, resolution = 30), "not available in 30 meter resolution")
  expect_identical(res$dem_dirs, "Copernicus_DSM_COG_10_N40_00_E042_00_DEM")
  expect_identical(tiles_of(partly, resolution = 90)$dem_dirs, c("Copernicus_DSM_COG_30_N40_00_E042_00_DEM", "Copernicus_DSM_COG_30_N40_00_E043_00_DEM"))
})


test_that("the main function returns the tiles and the s3 addresses, creates the directory and reports failed downloads (without a download)", {

  dir_new = file.path(tempfile("dem"), "sub")
  on.exit(unlink(dirname(dir_new), recursive = TRUE))
  called = NULL

  testthat::local_mocked_bindings(dem_download_https = function(urls, dest, threads, verbose, ...) {
    called <<- list(urls = urls, dest = dest, threads = threads)
    data.frame(url = urls, destfile = dest, ok = TRUE, status_code = 200L, error = NA_character_, stringsAsFactors = FALSE)
  }, .package = "CopernicusDEM")

  res = aoi_geom_save_tif_matches(sf_or_file = example_aoi(), dir_save_tifs = dir_new, resolution = 30, threads = 4)

  expect_true(dir.exists(dir_new))
  expect_identical(names(res), c("csv_aoi", "tif_aoi"))
  expect_identical(res$csv_aoi$dem_dirs, example_tiles(30))
  expect_identical(res$tif_aoi, paste0("s3://copernicus-dem-30m/", example_tiles(30), "/", example_tiles(30), ".tif"))
  expect_identical(called$urls, paste0("https://copernicus-dem-30m.s3.amazonaws.com/", example_tiles(30), "/", example_tiles(30), ".tif"))
  expect_identical(basename(called$dest), paste0(example_tiles(30), ".tif"))
  expect_identical(called$threads, 4L)

  testthat::local_mocked_bindings(dem_download_https = function(urls, dest, threads, verbose, ...) {
    data.frame(url = urls, destfile = dest, ok = c(TRUE, FALSE, TRUE, TRUE, FALSE, TRUE), status_code = 200L,
               error = c(NA, "Timeout was reached", NA, NA, "Timeout was reached", NA), stringsAsFactors = FALSE)
  }, .package = "CopernicusDEM")

  expect_error(aoi_geom_save_tif_matches(sf_or_file = example_aoi(), dir_save_tifs = dir_new, resolution = 30, threads = 1),
               "2 of the 6 .tif files could not be downloaded.*N27_00_E062_00_DEM.tif, Copernicus_DSM_COG_10_N28_00_E062_00_DEM.tif.*Timeout was reached")
})


test_that("the 'aria2c' option gives a clear error if the tool is not installed", {

  skip_if(nzchar(Sys.which("aria2c")), "aria2c is installed")
  expect_error(aoi_geom_save_tif_matches(sf_or_file = example_aoi(), dir_save_tifs = tempfile("dem"), resolution = 90, use_aria2c = TRUE),
               "'aria2c' command line tool was not found")
})
