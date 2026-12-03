remotes::install_github("mikejohnson51/AOI", upgrade = "never")
remotes::install_github("mikejohnson51/climateR")
install.packages('shiny')


library(climateR)
library(dplyr)
library(tidyverse)
library(ggplot2)
library(terra)
library(tidyterra)
library(rnaturalearth)
library(sf)
library(shiny)

us_states <- ne_states(country = 'united states of america', returnclass = 'sf')
states_sel <- 'North Carolina'
nc_sv <- us_states %>%
  dplyr::filter(name_en %in% states_sel)%>%
  terra::vect()

us_counties <- ne_download(
  scale = 10,
  type = "admin_2_counties",
  category = "cultural",
  returnclass = "sf"
)

nc_counties <- subset(us_counties, REGION == "NC")
counties_vect <- vect(nc_counties)
writeVector(counties_vect, filename = "nc_counties.shp")


tmax <- rast("tmax.tiff")
tmin <- rast("tmin.tiff")
rhmax <- rast("rhmax.tiff")
rhmin <- rast("rhmin.tiff")
ws <- rast("ws.tiff")


### Current Data ----------------------------------------------------------
# Temperature Maximum -----------------------------------------------------
dl <- getGridMET(nc_sv,
           varname = "tmmx",
           startDate = "2025-01-01",
           endDate = "2025-12-31"
           )

dat <- (dl$daily_maximum_temperature)
crs(dat) <- "+proj=longlat +datum=WGS84"
tmax <- mask(crop(dat, nc_sv), nc_sv)
names(tmax) <- sub("^tmmx_", "", names(tmax))
terra::writeRaster(tmax, file = "tmax.tiff", overwrite = TRUE)

tmax_dormant <- (tmax <= 288.706)   # filter at or below 60°F for dormant season burns (Waldrop and Goodrick 2018)
tmax_growing <- (tmax <= 299.817)   # filter at or below 80°F for growing season burns (Waldrop and Goodrick 2018)

terra::writeRaster(tmax, file = "tmax.tiff", overwrite = TRUE)
terra::writeRaster(tmax_growing, file = "tmax_growing.tiff", overwrite = TRUE)

ggplot() +
  geom_spatraster(data = tmax_growing, aes(fill = `2025-04-08`))

# Temperature Minimum -----------------------------------------------------
rm(dl, dat)

dl <- getGridMET(nc_sv,
                 varname = "tmmn",
                 startDate = "2025-01-01",
                 endDate = "2025-12-31"
                 )

dat <- (dl$daily_minimum_temperature)
crs(dat) <- "+proj=longlat +datum=WGS84"
tmin <- mask(crop(dat, nc_sv), nc_sv)
names(tmin) <- sub("^tmmn_", "", names(tmin))
terra::writeRaster(tmin, file = "tmin.tiff", overwrite = TRUE)

tmin_all <- (tmin <= 273.15)   # below freezing turns any moisture to ice which greatly reduces firing capabilities (Waldrop and Goodrick 2018)

terra::writeRaster(tmin_all, file = "tmin.tiff", overwrite = TRUE)



# Relative Humidity Maximum -----------------------------------------------
rm(dl, dat)

dl <- getGridMET(nc_sv,
                   varname = "rmax",
                   startDate = "2025-01-01",
                   endDate = "2025-12-31"
                   )

dat <- (dl$daily_maximum_relative_humidity)
crs(dat) <- "+proj=longlat +datum=WGS84"
rhmax <- mask(crop(dat, nc_sv), nc_sv)
names(rhmax) <- sub("^rmax_", "", names(rhmax))
terra::writeRaster(rhmax, file = "rhmax.tiff", overwrite = TRUE)

rhmax_all <- (rhmax <= 55)

terra::writeRaster(rhmax_all, file = "rh.tiff", overwrite = TRUE)


# Relative Humidity Minimum -----------------------------------------------
rm(dl, dat)

dl <- getGridMET(nc_sv,
                 varname = "rmin",
                 startDate = "2025-01-01",
                 endDate = "2025-12-31"
                 )

dat <- (dl$daily_minimum_relative_humidity)
crs(dat) <- "+proj=longlat +datum=WGS84"
rhmin <- mask(crop(dat, nc_sv), nc_sv)
names(rhmin) <- sub("^rmin_", "", names(rhmin))
terra::writeRaster(rhmin, file = "rhmin.tiff", overwrite = TRUE)

rhmin_all <- (rhmin >= 30)


# Wind Speed --------------------------------------------------------------
rm(dl, dat)

dl <- getGridMET(nc_sv,
                 varname = "vs",
                 startDate = "2025-01-01",
                 endDate = "2025-12-31"
                 )

dat <- (dl$daily_mean_wind_speed)
crs(dat) <- "+proj=longlat +datum=WGS84"
ws <- mask(crop(dat, nc_sv), nc_sv)

ws <- (ws * 2.23694) # convert m/s to mph
ws <- (ws * 0.3) # account for in-stand conditions (avg. burn 1-4 years)
units(ws) <- 'mph'
names(ws) <- sub("^vs_", "", names(ws))
terra::writeRaster(ws, file = "ws.tiff", overwrite = TRUE)

ws_all <- (ws_all >= 1 & ws_all <= 3)

terra::writeRaster(ws_all, file = "ws.tiff", overwrite = TRUE)



### Future Data -----------------------------------------------------------
# model = 
# scenario = rcp45 or rcp85
models = c("BNU-ESM","CanESM2", "CNRM-CM5", "CSIRO-Mk3-6-0", "HadGEM2-CC365","HadGEM2-ES365", "inmcm4", "IPSL-CM5A-LR", "IPSL-CM5B-LR", "MIROC-ESM", "MIROC5")

# Temperature Maximum -----------------------------------------------------
dl =  getMACA(AOI = nc_sv,
              varname = 'tasmax',
              timeRes = "day",
              scenario = "rcp85",
              model = models, 
              startDate = "2099-01-01",
              endDate = "2099-12-31")

dat <- tapp(dl[[1]], index = "days", fun = "mean")
crs(dat) <- "+proj=longlat +datum=WGS84"
tmax <- mask(crop(dat, nc_sv), nc_sv)

names(tmax) <- sub("^d_", "", names(tmax))
names(tmax) <- sub("^2099", "2025", names(tmax))
names(tmax45) <- str_replace_all(names(tmax45), "\\_", "-")

terra::writeRaster(tmax45, file = "tmax_rcp45.tiff", overwrite = TRUE)


# Temperature Minimum -----------------------------------------------------
rm(dl, dat)

dl =  getMACA(AOI = nc_sv,
              varname = 'tasmin',
              timeRes = "day",
              scenario = "rcp85",
              model = models, 
              startDate = "2099-01-01",
              endDate = "2099-12-31")

dat <- tapp(dl[[1]], index = "days", fun = "mean")
crs(dat) <- "+proj=longlat +datum=WGS84"
tmin <- mask(crop(dat, nc_sv), nc_sv)

names(tmin) <- sub("^d_", "", names(tmin))
names(tmin) <- sub("^2099", "2025", names(tmin))
names(tmin45) <- str_replace_all(names(tmin45), "_", "-")

terra::writeRaster(tmin45, file = "tmin_rcp45.tiff", overwrite = TRUE)


# Relative Humidity Maximum -----------------------------------------------
rm(dl, dat)

dl =  getMACA(AOI = nc_sv,
              varname = 'rhsmax',
              timeRes = "day",
              scenario = "rcp85",
              model = models, 
              startDate = "2099-01-01",
              endDate = "2099-12-31")

dat <- tapp(dl[[1]], index = "days", fun = "mean")
crs(dat) <- "+proj=longlat +datum=WGS84"
rhmax <- mask(crop(dat, nc_sv), nc_sv)

names(rhmax) <- sub("^d_", "", names(rhmax))
names(rhmax) <- sub("^2099", "2025", names(rhmax))
names(rhmax45) <- str_replace_all(names(rhmax), "_", "-")

terra::writeRaster(rhmax45, file = "rhmax_rcp45.tiff", overwrite = TRUE)


# Relative Humidity Minimum -----------------------------------------------
rm(dl, dat)

dl =  getMACA(AOI = nc_sv,
              varname = 'rhsmin',
              timeRes = "day",
              scenario = "rcp85",
              model = models, 
              startDate = "2099-01-01",
              endDate = "2099-12-31")

dat <- tapp(dl[[1]], index = "days", fun = "mean")
crs(dat) <- "+proj=longlat +datum=WGS84"
rhmin <- mask(crop(dat, nc_sv), nc_sv)

names(rhmin) <- sub("^d_", "", names(rhmin))
names(rhmin) <- sub("^2099", "2025", names(rhmin))
names(rhmin45) <- str_replace_all(names(rhmin45), "_", "-")

terra::writeRaster(rhmin45, file = "rhmin_rcp45.tiff", overwrite = TRUE)


# Wind Speed --------------------------------------------------------------
rm(dl, dat)

dl =  getMACA(AOI = nc_sv,
              varname = 'uas',
              timeRes = "day",
              scenario = "rcp85",
              model = models, 
              startDate = "2099-01-01",
              endDate = "2099-12-31")

dat <- tapp(dl[[1]], index = "days", fun = "mean")
crs(dat) <- "+proj=longlat +datum=WGS84"
ews <- mask(crop(dat, nc_sv), nc_sv)

names(ews) <- sub("^d_", "", names(ews))
names(ews) <- sub("^2099", "2025", names(ews))
names(ews45) <- str_replace_all(names(ews45), "_", "-")

terra::writeRaster(ews45, file = "ews_rcp45.tiff", overwrite = TRUE)


rm(dl, dat)

dl =  getMACA(AOI = nc_sv,
              varname = 'vas',
              timeRes = "day",
              scenario = "rcp85",
              model = models, 
              startDate = "2099-01-01",
              endDate = "2099-12-31")

dat <- tapp(dl[[1]], index = "days", fun = "mean")
crs(dat) <- "+proj=longlat +datum=WGS84"
nws <- mask(crop(dat, nc_sv), nc_sv)

names(nws) <- sub("^d_", "", names(nws))
names(nws) <- sub("^2099", "2025", names(nws))
names(nws) <- str_replace_all(names(nws), "\\.", "-")

nws <- (nws * 2.237)
nws1 <- (nws * 0.3)


terra::writeRaster(nws45, file = "nws_rcp45.tiff", overwrite = TRUE)


# Dynamic Raster ---------------------------------------------------------

# selected_raster <- reactive({
# 
#   date_name <- as.character(input$date_select)
# 
#   p_tmax <- tmax[[date_name]]
#   p_tmin   <- tmin[[date_name]]
#   p_rhmax <- rhmax[[date_name]]
#   p_rhmin <- rhmin[[date_name]]
#   p_ws <- ws[[date_name]]
#   
#   suitable <-
#     (p_tmax <= 288.706) &
#     (p_tmin >= 273.15) &
#     (p_rhmax <= 55) &
#     (p_rhmin >= 30) &
#     (p_ws >= 1 & p_ws <= 3)
# 
#   suitable
# 
# })

# shows if there was any possible burn window throughout the day
selected_data <- reactive({
  
  date_name <- as.character(input$date_select)
  
  p_tmax <- tmax[[date_name]]
  p_tmin   <- tmin[[date_name]]
  p_rhmax <- rhmax[[date_name]]
  p_rhmin <- rhmin[[date_name]]
  p_ws <- ws[[date_name]]
  
  temp_ok <-
    (p_tmax >= 273.15) &
    (p_tmin <= 288.706)
  
  rh_ok <-
    (p_rhmax >= 30) &
    (p_rhmin <= 55)
  
  wind_ok <-
    (p_ws >= 1) &
    (p_ws <= 3)
  
  suitable <-
    temp_ok &
    rh_ok &
    wind_ok
  
  suitable
  
})

# tmax_dormant <- (tmax <= 288.706)   # filter at or below 60°F for dormant season burns (Waldrop and Goodrick 2018)
# tmax_growing <- (tmax <= 299.817)   # filter at or below 80°F for growing season burns (Waldrop and Goodrick 2018)
# ws_all <- (ws_all >= 1 & ws_all <= 3)
# rhmin_all <- (rhmin >= 30)
# rhmax_all <- (rhmax <= 55)
# tmin_all <- (tmin <= 273.15)   # below freezing turns any moisture to ice which greatly reduces firing capabilities (Waldrop and Goodrick 2018)

value == suitable$`2025-12-12`
t <- t$area[t$value == 1]


comb_ws <- tapp(c(ews, nws), index = "days", fun = "mean")

map_pallet <- c("TRUE" = "green", "FALSE" = "red")
map_pallet <- c("firebrick", "green4")
