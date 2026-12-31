# The tiles of the Digital Elevation Model that intersect with an Area of Interest (no data is downloaded)

The tiles of the Digital Elevation Model that intersect with an Area of
Interest (no data is downloaded)

## Usage

``` r
dem_tiles_of_aoi(
  sf_or_file,
  resolution = 90,
  crs_value = 4326,
  verbose = FALSE
)
```

## Arguments

- sf_or_file:

  either an 'sf' (simple features) object or a file (for instance
  .geojson or .shp)

- resolution:

  an integer value, either 30 or 90

- crs_value:

  an integer value specifying the Coordinates Reference System (CRS) of
  the input

- verbose:

  a boolean

## Value

a subset (data.table or data.frame) of the tiles table with the columns
'dem_dirs' and 'dem_tifs'
