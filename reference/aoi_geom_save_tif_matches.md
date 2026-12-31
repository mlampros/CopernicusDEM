# Download the elevation .tif files that intersect either with an input sf (simple features) object or with a .geojson file

Download the elevation .tif files that intersect either with an input sf
(simple features) object or with a .geojson file

## Usage

``` r
aoi_geom_save_tif_matches(
  sf_or_file,
  dir_save_tifs,
  resolution = 90,
  crs_value = 4326,
  threads = parallel::detectCores(),
  verbose = FALSE,
  use_aria2c = FALSE
)
```

## Arguments

- sf_or_file:

  either an 'sf'(simple features) object or a .geojson file specifying
  the AOI (Area of Interest) for which the Digital Elevation Models
  (DEM) files should be downloaded. The input can be in any Coordinates
  Reference System (it is transformed to EPSG:4326 to find the tiles)

- dir_save_tifs:

  a valid path to a directory where the .tif files should be saved (it
  is created if it does not exist)

- resolution:

  an integer value specifying the elevation resolution. The Copernicus
  Digital ELevation Models (DEM) currently include 90 and 30 meter
  resolution data

- crs_value:

  an integer value specifying the Coordinates Reference System (CRS)
  value of the input 'sf_or_file' in case that it is a file or an 'sf'
  object without a Coordinates Reference System, which is by default
  4326

- threads:

  an integer that specifies the number of .tif files that are downloaded
  at the same time

- verbose:

  a boolean. If TRUE then information will be printed out in the console

- use_aria2c:

  a boolean. If TRUE, then the 'aria2c' command line tool (it has to be
  installed) will be used for the downloading of the DEM files, rather
  than the 'curl' R package

## Value

a list object of length 2

## Details

The .tif files are downloaded using https from the public
'copernicus-dem-30m' and 'copernicus-dem-90m' buckets of the Registry of
Open Data on AWS. Neither the 'awscli' command line tool nor an AWS
account or credentials are required. If one or more of the .tif files
can not be downloaded then the function gives an error that includes the
names of these files (the remaining files are saved). A download that
was interrupted is continued the next time that the function is called
with the same directory.

The s2 spherical geometry of the 'sf' package is switched off inside the
function (and restored afterwards) because the tiles are cells in
longitude and latitude degrees, therefore the user does not have to use
'sf::sf_use_s2(FALSE)'.

A few tiles (for instance in Armenia and Azerbaijan) are not released in
30 meter resolution. If the Area of Interest includes such tiles the
function gives a warning.

Download Computation time: Based on a sample of 90 meter resolution
images that I downloaded each file was approximately 5 MB which means in
total I had to download 130 GB of data (in case I intended to download
all 20.000 files of the land areas worldwide). Therefore it is wise to
download data based on the intersection of the input Area of Interest
(AOI) and an existing tile-grid of the Digital Elevation Model (DEM)

The 30 meter resolution .tif images are bigger in size but visually
better (approximate image size of 1.7 MB compared to 13 MB). The time to
download 90 meter resolution data is approximately 20 seconds compared
to 1 minute and 10 seconds of the 30 meter resolution data (for a sample
use case)

## References

https://registry.opendata.aws/copernicus-dem/

https://copernicus-dem-30m.s3.amazonaws.com/readme.html

https://dataspace.copernicus.eu/explore-data/data-collections/copernicus-contributing-missions/collections-description/COP-DEM

## Examples

``` r

if (FALSE) { # \dontrun{

#.......................................
# create a directory to save the .tif
# files based on a Well Known Text (WKT)
# of a sample Area of Interest (AOI)
#.......................................

DIR_SAVE = file.path(Sys.getenv('HOME'), 'DIR_SAVE_DEM')
if (!dir.exists(DIR_SAVE)) dir.create(DIR_SAVE)

WKT='POLYGON((61.5234 27.0591, 63.6328 27.0591, 63.6328 28.1495, 61.5234 28.1495, 61.5234 27.0591))'

sf_obj = sf::st_as_sfc(WKT, crs = 4326)
sf_obj = sf::st_make_valid(sf_obj)

#.............
# 90 meter DEM
#.............

save_matches = CopernicusDEM::aoi_geom_save_tif_matches(sf_or_file = sf_obj,
                                                        dir_save_tifs = DIR_SAVE,
                                                        resolution = 90,
                                                        crs_value = 4326,
                                                        threads = parallel::detectCores(),
                                                        verbose = TRUE)

#.............
# 30 meter DEM
#.............

save_matches = CopernicusDEM::aoi_geom_save_tif_matches(sf_or_file = sf_obj,
                                                        dir_save_tifs = DIR_SAVE,
                                                        resolution = 30,
                                                        crs_value = 4326,
                                                        threads = parallel::detectCores(),
                                                        # use_aria2c = TRUE,
                                                        verbose = TRUE)
} # }
```
