## TOPMODEL in R

# topmodelR <img src="man/figures/logo.png" align="right" height="138" alt="" />
 
An R implementation of TOPMODEL, the rainfall-runoff model originally written in Fortran by [Beven (1995)](https://hess.copernicus.org/articles/25/527/2021/). 
Whilst [others](https://github.com/ICHydro/topmodel/tree/master/topmodel) have converted the original Fortran code to R; I'm writing my own for two reasons:

- **To learn:** I want to understand how R packages are built and how they develop over time.
- **To use it in my work:** I work with TOPMODEL, so an easily accessible version in R is useful.

## Installation:
```r
# install.packages("remotes")
remotes::install_github("ja-hardwick/TopmodelR", build_vignettes = TRUE)
```
See `?topmodelR` for a glossary of every variable and parameter.

## Very quick example of runniung TOPMODEL:

```r
library(topmodelR)

ti     <- compute_ti(dem)          # dem: a SpatRaster
topidx <- make_classes(ti, n = 16)

out <- run_topmodel(rain = rain, ETp = ETp, topidx = topidx,
                    qs0 = 0.0001, Sr0 = 0.01, SrMax = 0.05,
                    m = 0.02, lnTe = 2, td = 20, dt = 1)
```

## Getting started:
The package includes example data for the River Greta, a tributary of the River Tees in north eastern England. To see a full worked example of the classic lumped verison of TOPMODEL:
```r
vignette("greta", package = "topmodelR")
```

For the details of the included example data use '?greta'.

## Licences
**Package code:**

- [GPL-3](LICENSE.md)

**River Greta example data:**

- [Rainfall and discharge](https://environment.data.gov.uk/hydrology/explore) under Environment Agency [Open Government Licence v3.0](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/).
- [Digital elevation model 50 m](https://www.ordnancesurvey.co.uk/products/os-terrain-50) under Ordnance Survey [Open Government Licence v3.0](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/).
- [CORINE Land cover 2018](https://land.copernicus.eu/en/products/corine-land-cover) Generated using European Union's Copernicus Land Monitoring Service information. Modified: reprojected to the DEM grid and clipped to the catchment.

See `?greta` for full citations.

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->
