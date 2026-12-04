# River Greta (County Durham, NE England): example data for topmodelR
# Hourly precipitation and outlet discharge from 15 minute records. 50 m resolution digital elevation model clipped to the catchment.
# Land cover is also included from CORINE 2018 (100 m resolution) reprojected to the DEM grid and clipped to the catchment.

library(tidyverse)
library(lubridate)
library(terra)

in_dir <- "/Users/jah/Documents/work/random/greta_inputs"

rain_15 <- read_csv(file.path(in_dir, "rain.csv"))
q_15    <- read_csv(file.path(in_dir, "Q_obs.csv"))

# Keep only times with both, then hourly: rain summed, flow averaged
greta <- inner_join(rain_15, q_15, by = "dateTime") %>%
  mutate(dateTime = floor_date(dateTime, "hour")) %>%
  group_by(dateTime) %>%
  summarise(rain_mm = sum(rain_mm),            # NA if any 15 minutes are missing
            q_m3s   = mean(Q_obs_cumsecs),
            n       = n(),
            .groups = "drop") %>%
  mutate(rain_mm = if_else(n == 4, rain_mm, NA_real_),   # an hour needs all four readings
         q_m3s   = if_else(n == 4, q_m3s,   NA_real_)) %>%
  select(-n) %>%
  complete(dateTime = seq(min(dateTime), max(dateTime), by = "hour"))   # gaps become NA rows

greta <- as.data.frame(greta)

# Save into the package
usethis::use_data(greta, overwrite = TRUE, compress = "xz")

# Adding dem
dir.create("inst/extdata", recursive = TRUE, showWarnings = FALSE)
file.copy(file.path(in_dir, "RiverGreta.tif"), "inst/extdata/greta_dem.tif", overwrite = TRUE)

dem <- rast("inst/extdata/greta_dem.tif")

# Adding landcover
clc <- rast(file.path(in_dir, "greta_clc2018.tif"))
lc  <- mask(project(clc, dem, method = "near"), dem)
names(lc) <- "clc2018"
writeRaster(lc, "inst/extdata/greta_landcover.tif", overwrite = TRUE,
            datatype = "INT2U")
