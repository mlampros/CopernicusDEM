
# Real downloads from the public buckets (two tiles of about 0.1 MB each). Not run on CRAN.

test_that("the 30 meter tiles are downloaded in parallel, a VRT is built and an interrupted download is continued", {

  skip_if_no_bucket(30)

  dir_dem = tempfile("dem30")
  on.exit(unlink(dir_dem, recursive = TRUE))
  s2_before = sf::sf_use_s2()

  res = aoi_geom_save_tif_matches(sf_or_file = small_aoi(), dir_save_tifs = dir_dem, resolution = 30, threads = 2)

  fls = file.path(dir_dem, paste0(small_tiles(30), ".tif"))
  expect_identical(sf::sf_use_s2(), s2_before)
  expect_identical(res$csv_aoi$dem_dirs, small_tiles(30))
  expect_identical(res$tif_aoi, paste0("s3://copernicus-dem-30m/", small_tiles(30), "/", small_tiles(30), ".tif"))
  expect_true(all(file.exists(fls)))
  expect_true(all(file.size(fls) > 20000))
  expect_identical(sort(list.files(dir_dem)), sort(basename(fls)))                 # no '.part' files are left
  md5_first = unname(tools::md5sum(fls))

  # the files are valid GeoTIFF files of 3600 x 3600 pixels
  info = sf::gdal_utils(util = "info", source = fls[1], quiet = TRUE)
  expect_match(info, "Size is 3600, 3600", fixed = TRUE)

  vrt = file.path(tempdir(), "dem30_test.vrt")
  on.exit(unlink(vrt), add = TRUE)
  create_VRT_from_dir(dir_tifs = dir_dem, output_path_VRT = vrt)
  expect_match(sf::gdal_utils(util = "info", source = vrt, quiet = TRUE), "Driver: VRT", fixed = TRUE)

  # an interrupted download: the first half of a file is on the disk as '.part', the second call continues it
  con = file(fls[1], "rb"); half = readBin(con, "raw", n = floor(file.size(fls[1]) / 2)); close(con)
  unlink(fls[1])
  writeBin(half, paste0(fls[1], ".part"))

  res2 = aoi_geom_save_tif_matches(sf_or_file = small_aoi(), dir_save_tifs = dir_dem, resolution = 30, threads = 1)
  expect_identical(unname(tools::md5sum(fls)), md5_first)
  expect_identical(sort(list.files(dir_dem)), sort(basename(fls)))

  # a '.part' file that can not be continued (bigger than the file of the bucket) is downloaded again
  writeBin(as.raw(rep(1, file.size(fls[2]) + 1000)), paste0(fls[2], ".part"))
  res3 = aoi_geom_save_tif_matches(sf_or_file = small_aoi(), dir_save_tifs = dir_dem, resolution = 30, threads = 2)
  expect_identical(unname(tools::md5sum(fls)), md5_first)
  expect_identical(sort(list.files(dir_dem)), sort(basename(fls)))
})


test_that("the 90 meter tiles are downloaded", {

  skip_if_no_bucket(90)

  dir_dem = tempfile("dem90")
  on.exit(unlink(dir_dem, recursive = TRUE))

  res = aoi_geom_save_tif_matches(sf_or_file = small_aoi(), dir_save_tifs = dir_dem, resolution = 90, threads = 1)

  fls = file.path(dir_dem, paste0(small_tiles(90), ".tif"))
  expect_identical(res$csv_aoi$dem_dirs, small_tiles(90))
  expect_true(all(file.exists(fls)))
  expect_match(sf::gdal_utils(util = "info", source = fls[1], quiet = TRUE), "Size is 1200, 1200", fixed = TRUE)
})


test_that("the 6 tiles of the Area of Interest of the examples are downloaded in 90 meter resolution (about 29 MB)", {

  skip_if_no_bucket(90)

  dir_dem = tempfile("dem90_example")
  on.exit(unlink(dir_dem, recursive = TRUE))

  res = aoi_geom_save_tif_matches(sf_or_file = example_aoi(), dir_save_tifs = dir_dem, resolution = 90, threads = 3)

  fls = file.path(dir_dem, paste0(example_tiles(90), ".tif"))
  expect_true(all(file.exists(fls)))
  expect_true(all(file.size(fls) > 1e6))

  vrt = file.path(dir_dem, "example.vrt")
  create_VRT_from_dir(dir_tifs = dir_dem, output_path_VRT = vrt)
  expect_match(sf::gdal_utils(util = "info", source = vrt, quiet = TRUE), "Size is 3600, 2400", fixed = TRUE)        # 3 x 2 tiles of 1200 pixels
})


test_that("a file that does not exist in the bucket is reported and not tried again", {

  skip_if_no_bucket(30)

  dir_dem = tempfile("dem_missing")
  dir.create(dir_dem)
  on.exit(unlink(dir_dem, recursive = TRUE))

  good = small_tiles(30)[1]
  bad = "Copernicus_DSM_COG_10_N99_00_E061_00_DEM"
  urls = paste0("https://copernicus-dem-30m.s3.amazonaws.com/", c(good, bad), "/", c(good, bad), ".tif")
  dest = file.path(dir_dem, basename(urls))

  res = CopernicusDEM:::dem_download_https(urls = urls, dest = dest, threads = 2, verbose = FALSE)

  expect_identical(res$ok, c(TRUE, FALSE))
  expect_true(res$status_code[2] %in% c(403L, 404L))
  expect_match(res$error[2], "does not exist in the bucket")
  expect_identical(list.files(dir_dem), basename(dest)[1])
})


test_that("the tiles are downloaded with the 'aria2c' command line tool", {

  skip_if_no_bucket(30)
  skip_if_not(nzchar(Sys.which("aria2c")), "aria2c is not installed")

  dir_dem = file.path(tempfile("dem aria"), "with space")                     # a path with a space
  on.exit(unlink(dirname(dir_dem), recursive = TRUE))

  res = aoi_geom_save_tif_matches(sf_or_file = small_aoi(), dir_save_tifs = dir_dem, resolution = 30, threads = 2, use_aria2c = TRUE)

  fls = file.path(dir_dem, paste0(small_tiles(30), ".tif"))
  expect_true(all(file.exists(fls)))
  expect_identical(sort(list.files(dir_dem)), sort(basename(fls)))
  expect_match(sf::gdal_utils(util = "info", source = fls[2], quiet = TRUE), "Size is 3600, 3600", fixed = TRUE)
})
