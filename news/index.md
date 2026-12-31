# Changelog

## CopernicusDEM 1.1.0

- The elevation (.tif) files are downloaded using https from the public
  *copernicus-dem-30m* and *copernicus-dem-90m* buckets with the *curl*
  R package. The **awscli** command line tool, an AWS account and the
  *aws configure* step are not required any more (I removed them from
  the *SystemRequirements* of the DESCRIPTION file). I removed the
  *doParallel* and *foreach* dependencies.
- The *aoi_geom_save_tif_matches()* function gives an error that
  includes the names of the .tif files that could not be downloaded
  (previously a failed download, for instance due to missing
  credentials, was not reported if more than 1 thread was used). A
  failed download is tried 3 times, and a download that was interrupted
  is continued the next time that the function is called with the same
  directory.
- The *aoi_geom_save_tif_matches()* function works with the default
  settings of the *sf* package (previously it gave the error *“Loop 0 is
  not valid: Edge 0 crosses edge 2”* unless the user ran
  *sf::sf_use_s2(FALSE)* first). The s2 spherical geometry is switched
  off inside the function and restored afterwards.
- The *sf_or_file* parameter of the *aoi_geom_save_tif_matches()*
  function can be in any Coordinates Reference System (previously
  anything other than EPSG:4326 gave an error).
- I updated the tables of the available tiles: 5 tiles that were added
  to both buckets (N06 W163, N15 W079, N23 E037, N24 E036, S20 E164)
  were missing. The cells of the tiles are now computed from the names
  of the tiles, therefore I removed the two grid files
  (*dem30mGrid_geojson.rds*, *dem90mGrid_geojson.rds*) from the package.
  The *inst/R_scripts/update_tile_tables.R* script updates the tables
  from the *tileList.txt* file of each bucket.
- The *aoi_geom_save_tif_matches()* function gives a warning if tiles of
  the Area of Interest are not released in 30 meter resolution (for
  instance in Armenia and Azerbaijan), an error if the *resolution*
  parameter is not 30 or 90, and it creates the *dir_save_tifs*
  directory if it does not exist.
- I added the *use_aria2c* parameter to the
  *aoi_geom_save_tif_matches()* function (the optional **aria2c**
  command line tool).
- The *create_VRT_from_dir()* function uses only the files that end with
  the *file_extension* (previously for instance a *.tif.aux.xml* file
  was also passed to GDAL), it does not distinguish between upper and
  lower case letters of the extension, and it gives an error if the .vrt
  file can not be created.
- I replaced the *raster* and *sp* R packages in the examples with the
  *terra* R package.
- I added tests.

## CopernicusDEM 1.0.5

CRAN release: 2024-12-09

- I replaced the “tmap”, “leaflet” and “leafgl” in the vignette with the
  “mapview” R package (the user has to install the latest “mapview”
  version from the [Github
  repository](https://github.com/r-spatial/mapview))
- I included the “terra” R package in the Suggests section of the
  DESCRIPTION file.

## CopernicusDEM 1.0.4

CRAN release: 2024-08-17

- I updated the “Copernicus_Digital_Elevation_Models.Rmd” vignette after
  a major revision of the “tmap” R package. The users of the
  CopernicusDEM have to install the latest version of tmap

## CopernicusDEM 1.0.3

CRAN release: 2024-01-09

- I renamed the *inst/COPYRIGHTS* file to *inst/COPYRIGHTS.pdf* (CRAN
  Team message)
- I fixed two broken URL’s in the Vignette

## CopernicusDEM 1.0.2

CRAN release: 2022-02-06

- I’ve modified the *create_VRT_from_dir()* function to create the .vrt
  file only from *.tif* files (modified the *pattern* parameter in the
  *list.files()* function)
- I replaced the *‘gdalUtils’* with the *‘sf’* package (and especially
  the internal *‘gdalbuildvrt’* function) due to the fact that it
  currently gives an error in the *‘r-devel-windows-x86_64-new-UL’* test
  Flavor on CRAN

## CopernicusDEM 1.0.1

CRAN release: 2021-05-19

- I’ve added the Github repository URL to the DESCRIPTION file
- I’ve fixed mistakes in the Documentation of the R functions
- I’ve added a vignette explaining the functionality of the
  *CopernicusDEM* package
- I’ve modified the parallelzed loop in the
  **aoi_geom_save_tif_matches()** function so that it’s compatible with
  both *Unix* and *Windows* Operating Systems
- I’ve fixed invalid URL’s in the Vignette

## CopernicusDEM 1.0.0

CRAN release: 2021-05-15
