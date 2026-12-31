[![R-CMD-check](https://github.com/mlampros/CopernicusDEM/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/mlampros/CopernicusDEM/actions/workflows/R-CMD-check.yaml)
[![CRAN_Status_Badge](https://www.r-pkg.org/badges/version/CopernicusDEM)](https://CRAN.R-project.org/package=CopernicusDEM)
[![Downloads](https://cranlogs.r-pkg.org/badges/grand-total/CopernicusDEM?color=blue)](https://www.r-pkg.org/pkg/CopernicusDEM)
<a href="https://www.buymeacoffee.com/VY0x8snyh" target="_blank"><img src="https://www.buymeacoffee.com/assets/img/custom_images/orange_img.png" alt="Buy Me A Coffee" height="21px" ></a>
[![Dependencies](https://tinyverse.netlify.app/badge/CopernicusDEM)](https://CRAN.R-project.org/package=CopernicusDEM)


## CopernicusDEM

<br>

Copernicus Digital Elevation Model datasets (DEM) of 90 and 30 meters resolution for an Area of Interest. The Copernicus (DEM) is included in the [Registry of Open Data on AWS](https://registry.opendata.aws/copernicus-dem/). Details on how to use the R package can be found both in the Vignette and in the [blog post](https://mlampros.github.io/2021/05/21/copernicusDEM_package/).

<br>

**System Requirements**:

Beginning from version **1.1.0** the package downloads the elevation (.tif) files using https from the public *copernicus-dem-30m* and *copernicus-dem-90m* buckets (with the [curl](https://CRAN.R-project.org/package=curl) R package). The **awscli** command line tool, an AWS account and the *aws configure* step **are not required any more**.

<br>

```R

DIR_SAVE = file.path(tempdir(), 'DIR_SAVE_DEM')

WKT = 'POLYGON((61.5234 27.0591, 63.6328 27.0591, 63.6328 28.1495, 61.5234 28.1495, 61.5234 27.0591))'
sf_obj = sf::st_as_sfc(WKT, crs = 4326)

save_matches = CopernicusDEM::aoi_geom_save_tif_matches(sf_or_file = sf_obj,
                                                        dir_save_tifs = DIR_SAVE,
                                                        resolution = 90,
                                                        threads = 3,
                                                        verbose = TRUE)

VRT_out = file.path(tempdir(), 'DEM.vrt')

res_vrt = CopernicusDEM::create_VRT_from_dir(dir_tifs = DIR_SAVE,
                                             output_path_VRT = VRT_out,
                                             verbose = TRUE)
```

<br>

If one or more of the .tif files can not be downloaded the function gives an error that includes the names of these files. A download that was interrupted is continued the next time that the function is called with the same directory.

<br>

**aria2c** (optional):

There is also the option to use the **aria2c** command line tool for the downloading (the *use_aria2c* parameter of the *aoi_geom_save_tif_matches()* function). It has to be installed first. On **Ubuntu** this can be done using:

```R
sudo apt install -y aria2

```

<br>

On **Macintosh** use,

```R
brew install aria2

```

<br>

and on **Windows** (using the [chocolatey](https://chocolatey.org/) package manager),

```R
choco install aria2

```

<br>

To install the package from CRAN use, 

```R
install.packages("CopernicusDEM")

```
<br>

and to download the latest version of the package from Github,

```R
remotes::install_github('mlampros/CopernicusDEM')

```

<br>

### Citation:

<br>

If you use the **CopernicusDEM** R package in your paper or research please cite:

<br>

```R
@Manual{,
  title = {{CopernicusDEM}: Copernicus Digital Elevation Models},
  author = {Lampros Mouselimis},
  year = {2026},
  doi = 10.32614/CRAN.package.CopernicusDEM,
  note = {R package version 1.1.0 produced using Copernicus
    WorldDEMTM-90 DLR e.V. 2010-2014 and Airbus Defence and Space
    GmbH 2014-2018 provided under COPERNICUS by the European Union
    and ESA; all rights reserved},
  url = {https://CRAN.R-project.org/package=CopernicusDEM},
}
```

<br>
