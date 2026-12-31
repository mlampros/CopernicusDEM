# The 1 x 1 degree cells of the Digital Elevation Model tiles

The 1 x 1 degree cells of the Digital Elevation Model tiles

## Usage

``` r
dem_tile_cells(dem_dirs, resolution)
```

## Arguments

- dem_dirs:

  a character vector of tile names, for instance
  'Copernicus_DSM_COG_10_N27_00_E061_00_DEM'

- resolution:

  an integer value, either 30 or 90

## Value

an 'sfc' object (polygons, EPSG:4326) with one cell for each tile name

## Details

A tile is named after its lower left corner and it covers 1 x 1 degrees,
shifted by half a pixel (the pixel width depends on the latitude of the
tile). The cells are the same as the ones of the grid files that were
included in the previous versions of the package.
