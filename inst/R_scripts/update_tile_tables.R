
#.....................................................................................................
# Update the two tables of the available Digital Elevation Model tiles
#
#     inst/dem30mGrid_csv.rds      ( tiles of the 'copernicus-dem-30m' bucket )
#     inst/dem90mGrid_csv.rds      ( tiles of the 'copernicus-dem-90m' bucket )
#
# Each bucket includes the 'tileList.txt' file with the names of all tiles. Neither the 'awscli'
# nor credentials are required. Run this script from the root directory of the package using
#
#     Rscript inst/R_scripts/update_tile_tables.R
#
# The 1 x 1 degree cell of each tile is computed from the name of the tile
# (see the internal 'dem_tile_cells()' function), therefore no grid (.shp or .geojson) files are needed.
#
# References:
#
#  - https://registry.opendata.aws/copernicus-dem/
#  - https://copernicus-dem-30m.s3.amazonaws.com/readme.html
#.....................................................................................................


update_tile_table = function(resolution, dir_inst = 'inst') {

  url_tiles = paste0("https://copernicus-dem-", resolution, "m.s3.amazonaws.com/tileList.txt")
  tiles = trimws(readLines(url_tiles, warn = FALSE))
  tiles = sort(unique(tiles[nzchar(tiles)]), method = "radix")

  valid = grepl(paste0("^Copernicus_DSM_COG_", resolution / 3, "_[NS][0-9]{2}_00_[EW][0-9]{3}_00_DEM$"), tiles)
  if (!all(valid)) stop("Unexpected tile names: ", paste(utils::head(tiles[!valid], 5), collapse = ', '))

  file_out = file.path(dir_inst, paste0("dem", resolution, "mGrid_csv.rds"))
  before = if (file.exists(file_out)) readRDS(file_out)$dem_dirs else character(0)

  dtbl_csv = data.table::setDT(list(dem_dirs = tiles, dem_tifs = paste0(tiles, ".tif")))
  saveRDS(dtbl_csv, file = file_out, compress = 'xz')

  cat(resolution, "meter:", length(tiles), "tiles (", length(setdiff(tiles, before)), "new,", length(setdiff(before, tiles)), "removed )\n")
  invisible(dtbl_csv)
}


dem30 = update_tile_table(resolution = 30)
dem90 = update_tile_table(resolution = 90)
