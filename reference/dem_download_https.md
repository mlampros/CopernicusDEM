# Download files from the public bucket using https (the 'curl' R package)

Download files from the public bucket using https (the 'curl' R package)

## Usage

``` r
dem_download_https(urls, dest, threads = 1, verbose = FALSE, max_tries = 3)
```

## Arguments

- urls:

  a character vector of https addresses

- dest:

  a character vector of the same length with the paths of the files to
  save

- threads:

  an integer, the number of files that are downloaded at the same time

- verbose:

  a boolean

- max_tries:

  an integer, how many times a failed download is tried

## Value

a data.frame with one row for each file and the columns 'url',
'destfile', 'ok', 'status_code' and 'error'

## Details

Each file is first saved as '\<name\>.part' and renamed once its size
equals the size that the server reports, therefore an interrupted
download never leaves an incomplete file with the final name. A '.part'
file of a previous call is continued and not downloaded again.
