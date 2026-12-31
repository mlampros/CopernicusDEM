# Download files from the public bucket using the 'aria2c' command line tool

Download files from the public bucket using the 'aria2c' command line
tool

## Usage

``` r
dem_download_aria2c(urls, dir_save, threads = 1, verbose = FALSE)
```

## Arguments

- urls:

  a character vector of https addresses

- dir_save:

  a character string specifying the directory to save the downloaded
  files

- threads:

  an integer specifying the number of files that 'aria2c' downloads at
  the same time

- verbose:

  a boolean. If TRUE then the output of 'aria2c' is printed

## Value

a data.frame with one row for each file and the columns 'url',
'destfile', 'ok', 'status_code' and 'error'
