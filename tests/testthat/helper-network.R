
# The download tests need the public buckets. They never run on CRAN. Elsewhere they are skipped if a bucket can not be
# reached, unless the environment variable COPERNICUSDEM_REQUIRE_NETWORK is "true" (the Github Actions set it, so that
# a download problem on Linux, Windows or macOS fails the check and is not skipped).

bucket_reached = new.env()           # a bucket that was reached once is not asked again in the same run of the tests

skip_if_no_bucket = function(resolution = 30) {
  testthat::skip_on_cran()
  url_tiles = paste0("https://copernicus-dem-", resolution, "m.s3.amazonaws.com/tileList.txt")
  key = as.character(resolution)
  problem = NULL

  if (!isTRUE(bucket_reached[[key]])) {
    for (try_n in 1:3) {                # a single request can fail for a moment: the bucket is asked up to 3 times
      problem = tryCatch({
        h = curl::new_handle(nobody = TRUE, connecttimeout = 20, timeout = 40)
        status = curl::curl_fetch_memory(url_tiles, handle = h)$status_code
        if (status == 200) NULL else paste("http status", status)
      }, error = function(e) conditionMessage(e))
      if (is.null(problem)) {
        bucket_reached[[key]] = TRUE
        break
      }
      if (try_n < 3) Sys.sleep(5)
    }
  }
  reached = isTRUE(bucket_reached[[key]])

  if (!reached && identical(Sys.getenv("COPERNICUSDEM_REQUIRE_NETWORK"), "true")) {
    stop("The bucket of the ", resolution, " meter tiles can not be reached after 3 tries (", url_tiles, "): ", problem)
  }
  testthat::skip_if_not(reached, paste0("the bucket of the ", resolution, " meter tiles can not be reached"))
}


# Two areas over two very small tiles (about 0.1 MB each in 30 meter resolution): Kingman Reef and the north of New Caledonia

small_aoi = function() {
  sf::st_as_sfc(c("POLYGON((-162.5 6.3, -162.3 6.3, -162.3 6.5, -162.5 6.5, -162.5 6.3))",
                  "POLYGON((164.4 -19.6, 164.6 -19.6, 164.6 -19.4, 164.4 -19.4, 164.4 -19.6))"), crs = 4326)
}

small_tiles = function(resolution = 30) {
  sprintf("Copernicus_DSM_COG_%d_%s_00_DEM", resolution / 3, c("N06_00_W163", "S20_00_E164"))
}


# the Area of Interest of the examples of the package (6 tiles)

example_aoi = function() {
  sf::st_as_sfc("POLYGON((61.5234 27.0591, 63.6328 27.0591, 63.6328 28.1495, 61.5234 28.1495, 61.5234 27.0591))", crs = 4326)
}

example_tiles = function(resolution = 30) {
  sprintf("Copernicus_DSM_COG_%d_N%d_00_E0%d_00_DEM", resolution / 3, rep(27:28, each = 3), rep(61:63, 2))
}


# a small GeoTIFF without any additional R package (an ascii grid converted with GDAL)

write_small_tif = function(path, xll = 0, yll = 0) {
  asc = tempfile(fileext = ".asc")
  on.exit(unlink(asc))
  writeLines(c("ncols 4", "nrows 3", paste("xllcorner", xll), paste("yllcorner", yll), "cellsize 0.25", "NODATA_value -9999",
               "1 2 3 4", "5 6 7 8", "9 10 11 12"), asc)
  sf::gdal_utils(util = "translate", source = asc, destination = path, quiet = TRUE)
  invisible(path)
}
