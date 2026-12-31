
#' inner function of 'compute_elapsed_time'
#'
#' @param secs a numeric value specifying the seconds
#' @param estimated a boolean. If TRUE then the output label becomes the 'Estimated time'
#' @return a character string showing the estimated or elapsed time
#'
#' @keywords internal

inner_elapsed_time = function(secs, estimated = FALSE) {
  tmp_hours = as.integer((secs / 60) / 60)
  tmp_hours_minutes = (secs / 60) %% 60
  tmp_seconds = secs %% 60
  est_verb = ifelse(estimated, "Estimated time: ", "Elapsed time: ")
  res_out = paste(c(est_verb, tmp_hours, " hours and ", as.integer(tmp_hours_minutes), " minutes and ", as.integer(tmp_seconds), " seconds."), collapse = "")
  return(res_out)
}


#' elapsed time in hours & minutes & seconds
#'
#' @param time_start a numeric value specifying the start time
#' @return It does not return a value but only prints the time in form of a character string in the R session
#'
#' @keywords internal

compute_elapsed_time = function(time_start) {
  t_end = proc.time()
  time_total = as.numeric((t_end - time_start)['elapsed'])
  time_ = inner_elapsed_time(time_total)
  cat(time_, "\n")
}


#' The address of the public bucket of the Copernicus Digital Elevation Models
#'
#' @param resolution an integer value, either 30 or 90
#' @return a character string (the https address of the bucket, which requires neither the 'awscli' nor credentials)
#'
#' @keywords internal

dem_bucket_url = function(resolution) {
  paste0("https://copernicus-dem-", resolution, "m.s3.amazonaws.com")
}


#' The 1 x 1 degree cells of the Digital Elevation Model tiles
#'
#' @param dem_dirs a character vector of tile names, for instance 'Copernicus_DSM_COG_10_N27_00_E061_00_DEM'
#' @param resolution an integer value, either 30 or 90
#' @return an 'sfc' object (polygons, EPSG:4326) with one cell for each tile name
#'
#' @details
#'
#' A tile is named after its lower left corner and it covers 1 x 1 degrees, shifted by half a pixel (the pixel width depends on
#' the latitude of the tile). The cells are the same as the ones of the grid files that were included in the previous versions of the package.
#'
#' @importFrom sf st_polygon st_sfc
#'
#' @keywords internal

dem_tile_cells = function(dem_dirs, resolution) {

  lat = as.numeric(substr(dem_dirs, 24, 25)) * ifelse(substr(dem_dirs, 23, 23) == "S", -1, 1)
  lon = as.numeric(substr(dem_dirs, 31, 33)) * ifelse(substr(dem_dirs, 30, 30) == "W", -1, 1)

  dy = (if (resolution == 30) 1 else 3) / 3600                 # pixel height in degrees
  band = ifelse(lat >= 0, lat, -lat - 1)                         # the pixel width increases towards the poles
  mult = ifelse(band < 50, 1, ifelse(band < 60, 1.5, ifelse(band < 70, 2, ifelse(band < 80, 3, ifelse(band < 85, 5, 10)))))
  dx = dy * mult

  xmin = lon - dx / 2
  xmax = lon + 1 - dx / 2
  ymin = lat + dy / 2
  ymax = lat + 1 + dy / 2

  cells = lapply(seq_along(dem_dirs), function(k) {
    sf::st_polygon(list(matrix(c(xmin[k], ymin[k],
                                 xmin[k], ymax[k],
                                 xmax[k], ymax[k],
                                 xmax[k], ymin[k],
                                 xmin[k], ymin[k]), ncol = 2, byrow = TRUE)))
  })

  sf::st_sfc(cells, crs = 4326)
}


#' The tiles of the Digital Elevation Model that intersect with an Area of Interest (no data is downloaded)
#'
#' @param sf_or_file either an 'sf' (simple features) object or a file (for instance .geojson or .shp)
#' @param resolution an integer value, either 30 or 90
#' @param crs_value an integer value specifying the Coordinates Reference System (CRS) of the input
#' @param verbose a boolean
#' @return a subset (data.table or data.frame) of the tiles table with the columns 'dem_dirs' and 'dem_tifs'
#'
#' @importFrom sf st_read st_crs st_set_crs st_transform st_geometry st_bbox st_intersects sf_use_s2
#'
#' @keywords internal

dem_tiles_of_aoi = function(sf_or_file, resolution = 90, crs_value = 4326, verbose = FALSE) {

  if (length(resolution) != 1 || is.na(resolution) || !resolution %in% c(30, 90)) {
    stop("The 'resolution' parameter must be either 30 or 90 (meters)!", call. = F)
  }

  dtbl_csv = readRDS(system.file(paste0("dem", resolution, "mGrid_csv.rds"), package = 'CopernicusDEM'))

  if (!inherits(sf_or_file, c('sf', 'sfc'))) {
    if (is.character(sf_or_file) && length(sf_or_file) == 1 && file.exists(sf_or_file)) {
      sf_or_file = sf::st_read(sf_or_file, crs = crs_value, quiet = !verbose)
    }
    else {
      stop("The input parameter 'sf_or_file' is neither an 'sf' object nor an '.shp' or '.geojson' file!", call. = F)
    }
  }

  aoi = sf::st_geometry(sf_or_file)
  if (length(aoi) == 0) stop("The input parameter 'sf_or_file' does not include any geometries!", call. = F)
  if (is.na(sf::st_crs(aoi))) aoi = sf::st_set_crs(aoi, crs_value)
  if (sf::st_crs(aoi) != sf::st_crs(4326)) aoi = sf::st_transform(aoi, 4326)           # the tiles are defined in longitude and latitude

  # the tiles are cells in plane longitude and latitude degrees, therefore the 's2' spherical geometry is switched off for the intersection (and restored afterwards)
  if (sf::sf_use_s2()) {
    suppressMessages(sf::sf_use_s2(FALSE))
    on.exit(suppressMessages(sf::sf_use_s2(TRUE)), add = TRUE)
  }

  # candidate tiles: all 1 x 1 degree cells that the bounding box of the Area of Interest can touch
  bbx = as.numeric(sf::st_bbox(aoi))
  if (any(!is.finite(bbx))) stop("The input parameter 'sf_or_file' does not have valid coordinates!", call. = F)
  lons = seq(max(-180, floor(bbx[1]) - 1), min(179, floor(bbx[3]) + 1))
  lats = seq(max(-90, floor(bbx[2]) - 1), min(89, floor(bbx[4]) + 1))
  cand = expand.grid(lon = lons, lat = lats)
  cand_ids = sprintf("Copernicus_DSM_COG_%d_%s%02d_00_%s%03d_00_DEM",
                     as.integer(resolution / 3),
                     ifelse(cand$lat >= 0, "N", "S"), as.integer(abs(cand$lat)),
                     ifelse(cand$lon >= 0, "E", "W"), as.integer(abs(cand$lon)))

  cells = dem_tile_cells(cand_ids, resolution)
  inters_geom = suppressMessages(sf::st_intersects(aoi, cells))
  keep_dems = cand_ids[sort(unique(unlist(inters_geom)))]

  idx_dtbl = which(dtbl_csv$dem_dirs %in% keep_dems)

  if (resolution == 30 && length(keep_dems) > 0) {                                      # tiles that are not released in 30 meter resolution (for instance in Armenia and Azerbaijan)
    dtbl_90 = readRDS(system.file("dem90mGrid_csv.rds", package = 'CopernicusDEM'))
    not_released = setdiff(keep_dems[sub("_COG_10_", "_COG_30_", keep_dems, fixed = TRUE) %in% dtbl_90$dem_dirs], dtbl_csv$dem_dirs)
    if (length(not_released) > 0 && length(idx_dtbl) > 0) {
      warning(length(not_released), " of the tiles of the Area of Interest are not available in 30 meter resolution and are skipped (they are available with 'resolution = 90'): ", paste(not_released, collapse = ', '), call. = F)
    }
    if (length(not_released) > 0 && length(idx_dtbl) == 0) {
      stop("The tiles of the Area of Interest are not available in 30 meter resolution, use 'resolution = 90' ( ", paste(not_released, collapse = ', '), " )!", call. = F)
    }
  }

  if (length(idx_dtbl) == 0) stop("The input 'sf_or_file' parameter does not intersect with any of the Digital Elevation Model tiles of ", resolution, " meter resolution (the tiles cover the land areas)!", call. = F)

  dtbl_csv[idx_dtbl, ]
}


#' Download files from the public bucket using https (the 'curl' R package)
#'
#' @param urls a character vector of https addresses
#' @param dest a character vector of the same length with the paths of the files to save
#' @param threads an integer, the number of files that are downloaded at the same time
#' @param verbose a boolean
#' @param max_tries an integer, how many times a failed download is tried
#' @return a data.frame with one row for each file and the columns 'url', 'destfile', 'ok', 'status_code' and 'error'
#'
#' @details
#'
#' Each file is first saved as '<name>.part' and renamed once its size equals the size that the server reports, therefore an interrupted
#' download never leaves an incomplete file with the final name. A '.part' file of a previous call is continued and not downloaded again.
#'
#' @importFrom curl multi_download
#'
#' @keywords internal

dem_download_https = function(urls, dest, threads = 1, verbose = FALSE, max_tries = 3) {

  LEN = length(urls)
  part = paste0(dest, ".part")
  ok = rep(FALSE, LEN)
  status = rep(NA_integer_, LEN)
  errors = rep(NA_character_, LEN)
  threads = suppressWarnings(as.integer(threads))
  if (length(threads) != 1 || is.na(threads) || threads < 1) threads = 1L

  # the size of the whole file as the server reports it ('Content-Range' for a continued download, 'Content-Length' otherwise)
  size_of_response = function(hdrs, status_code) {
    hdrs = unlist(hdrs)
    rng = grep("^content-range:", hdrs, ignore.case = TRUE, value = TRUE)
    if (length(rng) > 0) return(suppressWarnings(as.numeric(sub("^.*/", "", trimws(rng[length(rng)])))))
    if (identical(as.integer(status_code), 200L)) {
      len = grep("^content-length:", hdrs, ignore.case = TRUE, value = TRUE)
      if (length(len) > 0) return(suppressWarnings(as.numeric(trimws(sub("^[^:]*:", "", len[length(len)])))))
    }
    NA_real_
  }

  todo = seq_len(LEN)

  for (try_n in seq_len(max_tries)) {
    if (length(todo) == 0) break
    if (verbose && try_n > 1) cat(length(todo), "file(s) will be tried once more ...\n")
    groups = split(todo, ceiling(seq_along(todo) / threads))
    still = integer(0)

    for (grp in groups) {
      if (verbose && threads == 1) {
        message("File: ", grp, "/", LEN, " will be downloaded ...\r", appendLF = FALSE)
        utils::flush.console()
      }
      res = tryCatch(curl::multi_download(urls = urls[grp],
                                          destfiles = part[grp],
                                          resume = TRUE,
                                          progress = verbose && threads > 1,
                                          multiplex = FALSE,
                                          connecttimeout = 30,
                                          low_speed_limit = 1,
                                          low_speed_time = 60), error = function(e) e)

      for (k in seq_along(grp)) {
        i = grp[k]
        if (inherits(res, "error")) {
          errors[i] = conditionMessage(res)
          still = c(still, i)
          next
        }
        status[i] = as.integer(res$status_code[k])
        errors[i] = res$error[k]
        size_now = if (file.exists(part[i])) file.size(part[i]) else NA_real_
        size_all = size_of_response(res$headers[[k]], status[i])
        finished = isTRUE(res$success[k]) && status[i] %in% c(200L, 206L, 416L) && !is.na(size_all) && isTRUE(size_now == size_all)

        if (finished) {
          if (file.exists(dest[i])) unlink(dest[i])
          ok[i] = file.rename(part[i], dest[i])
          if (!ok[i]) errors[i] = paste0("the file '", part[i], "' can not be renamed")
          else errors[i] = NA_character_
        }
        else {
          if (isTRUE(res$success[k]) && status[i] %in% c(403L, 404L)) {              # the file does not exist in the bucket: it is not tried again
            unlink(part[i])
            errors[i] = paste0("the file does not exist in the bucket (http status ", status[i], ")")
          }
          else {
            # a file that is bigger than (or of the same size but different to) the file of the server can not be continued: it is downloaded again
            if (isTRUE(res$success[k]) && (status[i] == 416L || (!is.na(size_all) && isTRUE(size_now >= size_all)))) unlink(part[i])
            if (is.na(errors[i])) errors[i] = paste0("incomplete download (http status ", status[i], ")")
            still = c(still, i)
          }
        }
      }
    }
    todo = still
  }

  data.frame(url = urls, destfile = dest, ok = ok, status_code = status, error = errors, stringsAsFactors = F)
}


#' Download files from the public bucket using the 'aria2c' command line tool
#'
#' @param urls a character vector of https addresses
#' @param dir_save a character string specifying the directory to save the downloaded files
#' @param threads an integer specifying the number of files that 'aria2c' downloads at the same time
#' @param verbose a boolean. If TRUE then the output of 'aria2c' is printed
#' @return a data.frame with one row for each file and the columns 'url', 'destfile', 'ok', 'status_code' and 'error'
#'
#' @keywords internal

dem_download_aria2c = function(urls, dir_save, threads = 1, verbose = FALSE) {

  exe = Sys.which("aria2c")
  if (!nzchar(exe)) stop("The 'aria2c' command line tool was not found! Either install it (see the README.md file of the package) or use 'use_aria2c = FALSE'", call. = F)

  threads = suppressWarnings(as.integer(threads))
  if (length(threads) != 1 || is.na(threads) || threads < 1) threads = 1L

  dest = file.path(dir_save, basename(urls))
  temp_file = tempfile(fileext = '.txt')
  on.exit(unlink(temp_file), add = TRUE)
  writeLines(text = as.vector(rbind(urls, paste0("  out=", basename(urls)))), con = temp_file, sep = '\n')

  quote_arg = function(x) shQuote(x, type = if (.Platform$OS.type == "windows") "cmd" else "sh")

  ARGS = c('-s16',
           '-x16',
           paste0('-j', threads),
           '--allow-overwrite=true',
           '--auto-file-renaming=false',
           '--retry-wait=5',
           '--max-tries=5',
           '--console-log-level=warn',
           paste0('--dir=', quote_arg(normalizePath(dir_save, winslash = "/", mustWork = TRUE))),
           paste0('--input-file=', quote_arg(normalizePath(temp_file, winslash = "/", mustWork = TRUE))))

  exit_status = suppressWarnings(system2(command = exe,
                                         args = ARGS,
                                         stdout = if (verbose) "" else FALSE,
                                         stderr = if (verbose) "" else FALSE))

  ok = file.exists(dest) & !file.exists(paste0(dest, ".aria2")) & file.size(dest) > 0
  ok[is.na(ok)] = FALSE

  data.frame(url = urls,
             destfile = dest,
             ok = ok,
             status_code = NA_integer_,
             error = ifelse(ok, NA_character_, paste0("'aria2c' did not download the file (exit status ", exit_status, ")")),
             stringsAsFactors = F)
}


#' Download the elevation .tif files that intersect either with an input sf (simple features) object or with a .geojson file
#'
#' @param sf_or_file either an 'sf'(simple features) object or a .geojson file specifying the AOI (Area of Interest) for which the Digital Elevation Models (DEM) files should be downloaded. The input can be in any Coordinates Reference System (it is transformed to EPSG:4326 to find the tiles)
#' @param dir_save_tifs a valid path to a directory where the .tif files should be saved (it is created if it does not exist)
#' @param resolution an integer value specifying the elevation resolution. The Copernicus Digital ELevation Models (DEM) currently include 90 and 30 meter resolution data
#' @param crs_value an integer value specifying the Coordinates Reference System (CRS) value of the input 'sf_or_file' in case that it is a file or an 'sf' object without a Coordinates Reference System, which is by default 4326
#' @param threads an integer that specifies the number of .tif files that are downloaded at the same time
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @param use_aria2c a boolean. If TRUE, then the 'aria2c' command line tool (it has to be installed) will be used for the downloading of the DEM files, rather than the 'curl' R package
#' @return a list object of length 2
#'
#' @importFrom glue glue
#' @importFrom utils flush.console
#'
#' @references
#'
#' https://registry.opendata.aws/copernicus-dem/
#'
#' https://copernicus-dem-30m.s3.amazonaws.com/readme.html
#'
#' https://dataspace.copernicus.eu/explore-data/data-collections/copernicus-contributing-missions/collections-description/COP-DEM
#'
#' @export
#'
#' @details
#'
#' The .tif files are downloaded using https from the public 'copernicus-dem-30m' and 'copernicus-dem-90m' buckets of the Registry of Open Data on AWS.
#' Neither the 'awscli' command line tool nor an AWS account or credentials are required. If one or more of the .tif files can not be downloaded
#' then the function gives an error that includes the names of these files (the remaining files are saved). A download that was interrupted is continued
#' the next time that the function is called with the same directory.
#'
#' The s2 spherical geometry of the 'sf' package is switched off inside the function (and restored afterwards) because the tiles are cells in longitude and
#' latitude degrees, therefore the user does not have to use 'sf::sf_use_s2(FALSE)'.
#'
#' A few tiles (for instance in Armenia and Azerbaijan) are not released in 30 meter resolution. If the Area of Interest includes such tiles the function gives a warning.
#'
#' Download Computation time: Based on a sample of 90 meter resolution images that I downloaded each file was approximately 5 MB which means in total I had to download 130 GB of
#' data (in case I intended to download all 20.000 files of the land areas worldwide). Therefore it is wise to download data based on the intersection of the input Area of Interest (AOI)
#' and an existing tile-grid of the Digital Elevation Model (DEM)
#'
#' The 30 meter resolution .tif images are bigger in size but visually better (approximate image size of 1.7 MB compared to 13 MB). The time to download 90 meter resolution data is approximately
#' 20 seconds compared to 1 minute and 10 seconds of the 30 meter resolution data (for a sample use case)
#'
#' @examples
#'
#' \dontrun{
#'
#' #.......................................
#' # create a directory to save the .tif
#' # files based on a Well Known Text (WKT)
#' # of a sample Area of Interest (AOI)
#' #.......................................
#'
#' DIR_SAVE = file.path(Sys.getenv('HOME'), 'DIR_SAVE_DEM')
#' if (!dir.exists(DIR_SAVE)) dir.create(DIR_SAVE)
#'
#' WKT='POLYGON((61.5234 27.0591, 63.6328 27.0591, 63.6328 28.1495, 61.5234 28.1495, 61.5234 27.0591))'
#'
#' sf_obj = sf::st_as_sfc(WKT, crs = 4326)
#' sf_obj = sf::st_make_valid(sf_obj)
#'
#' #.............
#' # 90 meter DEM
#' #.............
#'
#' save_matches = CopernicusDEM::aoi_geom_save_tif_matches(sf_or_file = sf_obj,
#'                                                         dir_save_tifs = DIR_SAVE,
#'                                                         resolution = 90,
#'                                                         crs_value = 4326,
#'                                                         threads = parallel::detectCores(),
#'                                                         verbose = TRUE)
#'
#' #.............
#' # 30 meter DEM
#' #.............
#'
#' save_matches = CopernicusDEM::aoi_geom_save_tif_matches(sf_or_file = sf_obj,
#'                                                         dir_save_tifs = DIR_SAVE,
#'                                                         resolution = 30,
#'                                                         crs_value = 4326,
#'                                                         threads = parallel::detectCores(),
#'                                                         # use_aria2c = TRUE,
#'                                                         verbose = TRUE)
#' }

aoi_geom_save_tif_matches = function(sf_or_file,
                                     dir_save_tifs,
                                     resolution = 90,
                                     crs_value = 4326,
                                     threads = parallel::detectCores(),
                                     verbose = FALSE,
                                     use_aria2c = FALSE) {

  if (verbose) t_start = proc.time()

  subs_aoi = dem_tiles_of_aoi(sf_or_file = sf_or_file, resolution = resolution, crs_value = crs_value, verbose = verbose)

  if (!is.character(dir_save_tifs) || length(dir_save_tifs) != 1 || is.na(dir_save_tifs) || !nzchar(dir_save_tifs)) stop("The 'dir_save_tifs' parameter must be a path to a directory!", call. = F)
  if (!dir.exists(dir_save_tifs)) {
    dir.create(dir_save_tifs, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(dir_save_tifs)) stop(glue::glue("The directory '{dir_save_tifs}' does not exist and can not be created!"), call. = F)
  }

  default_URL = glue::glue('s3://copernicus-dem-{resolution}m')
  tifs_aoi = file.path(default_URL, subs_aoi$dem_dirs, subs_aoi$dem_tifs)
  https_aoi = file.path(dem_bucket_url(resolution), subs_aoi$dem_dirs, subs_aoi$dem_tifs)
  dest_aoi = file.path(dir_save_tifs, subs_aoi$dem_tifs)
  LEN = length(tifs_aoi)

  threads = suppressWarnings(as.integer(threads))
  if (length(threads) != 1 || is.na(threads) || threads < 1) threads = 1L
  threads = min(threads, LEN)

  if (use_aria2c) {
    if (verbose) cat(glue::glue("The  {LEN}  .tif file(s) will be downloaded using 'aria2c' ..."), '\n')
    downl_fls = dem_download_aria2c(urls = https_aoi,
                                    dir_save = dir_save_tifs,
                                    threads = threads,
                                    verbose = verbose)
  } else {
    if (verbose) {
      if (threads > 1) cat(glue::glue("Parallel download of the  {LEN}  .tif files ( {threads}  at the same time ) starts ..."), '\n')
      else cat(glue::glue("The  {LEN}  .tif file(s) will be downloaded ..."), '\n')
    }
    downl_fls = dem_download_https(urls = https_aoi,
                                   dest = dest_aoi,
                                   threads = threads,
                                   verbose = verbose)
  }

  if (!all(downl_fls$ok)) {
    failed = downl_fls[!downl_fls$ok, , drop = F]
    reasons = unique(failed$error[!is.na(failed$error)])
    stop(nrow(failed), " of the ", LEN, " .tif files could not be downloaded to '", dir_save_tifs, "': ",
         paste(basename(failed$destfile), collapse = ', '),
         if (length(reasons) > 0) paste0(" ( ", paste(utils::head(reasons, 3), collapse = ' | '), " )") else "",
         call. = F)
  }

  if (verbose) compute_elapsed_time(t_start)

  return(list(csv_aoi = subs_aoi, tif_aoi = tifs_aoi))
}



#' Create a Virtual Raster (VRT) file from .tif files
#'
#' @param dir_tifs a valid path to a directory where the .tif files are saved
#' @param output_path_VRT a valid path to a file where the Virtual Raster (VRT) will be saved
#' @param file_extension a character string specifying the image file extension from which the .vrt file will be built (the file names must end with this extension, upper and lower case letters are not distinguished)
#' @param verbose a boolean. If TRUE then information will be printed out in the console
#' @return it doesn't return an object but it saves the output to a file
#'
#' @importFrom glue glue
#' @importFrom sf gdal_utils
#'
#' @export
#'
#' @examples
#'
#' \dontrun{
#'
#' #.........................................................
#' # create a directory to save the .tif files and a
#' # Well Known Text (WKT) of a sample Area of Interest (AOI)
#' #.........................................................
#'
#' DIR_SAVE = file.path(Sys.getenv('HOME'), 'DIR_SAVE_DEM')
#' if (!dir.exists(DIR_SAVE)) dir.create(DIR_SAVE)
#'
#' WKT='POLYGON((61.5234 27.0591, 63.6328 27.0591, 63.6328 28.1495, 61.5234 28.1495, 61.5234 27.0591))'
#'
#' sf_obj = sf::st_as_sfc(WKT, crs = 4326)
#' sf_obj = sf::st_make_valid(sf_obj)
#'
#' #......................
#' # download 90 meter DEM
#' #......................
#'
#' save_matches = CopernicusDEM::aoi_geom_save_tif_matches(sf_or_file = sf_obj,
#'                                                         dir_save_tifs = DIR_SAVE,
#'                                                         resolution = 90,
#'                                                         crs_value = 4326,
#'                                                         threads = parallel::detectCores(),
#'                                                         verbose = TRUE)
#'
#' #........................................
#' # create a Virtual Raster (VRT) file from
#' # the 90 meter downloaded .tif files
#' #........................................
#'
#' VRT_out = as.character(glue::glue("{DIR_SAVE}.vrt"))
#'
#' res_vrt = CopernicusDEM::create_VRT_from_dir(dir_tifs = DIR_SAVE,
#'                                              output_path_VRT = VRT_out,
#'                                              verbose = TRUE)
#'
#' #......................................................
#' # load the saved VRT file as raster (which might
#' # consist of multiple files, i.e. a mosaic) and plot it
#' #......................................................
#'
#' rst = terra::rast(VRT_out)
#' terra::plot(rst)
#'
#' }

create_VRT_from_dir = function(dir_tifs,
                               output_path_VRT,
                               file_extension = '.tif',
                               verbose = FALSE) {

  if (verbose) t_start = proc.time()
  if (!dir.exists(dir_tifs)) stop(glue::glue("The directory '{dir_tifs}' does not exist!"), call. = F)
  if (!dir.exists(dirname(output_path_VRT))) stop(glue::glue("The directory '{dirname(output_path_VRT)}' of the 'output_path_VRT' parameter does not exist!"), call. = F)

  lst_vrt = list.files(dir_tifs, full.names = T)
  lst_vrt = lst_vrt[endsWith(tolower(lst_vrt), tolower(file_extension))]            # only files that end with the extension (not for instance '.tif.aux.xml' or '.tif.part')
  if (length(lst_vrt) == 0) stop(glue::glue("The directory '{dir_tifs}' does not include any files of extension '{file_extension}'!"), call. = F)

  if (verbose) cat(glue::glue("The VRT Mosaic will be built from  {length(lst_vrt)}  '{file_extension}' files and will be saved in  '{output_path_VRT}' ..."), '\n')
  vrt_mosaic = sf::gdal_utils(util = 'buildvrt',
                              source = lst_vrt,
                              destination = output_path_VRT,
                              quiet = !verbose)

  if (!file.exists(output_path_VRT)) stop(glue::glue("The VRT file '{output_path_VRT}' was not created!"), call. = F)

  if (verbose) compute_elapsed_time(t_start)

  invisible(NULL)
}
