library(tidyverse)
library(terra)
library(tidyterra)
library(tigris)
library(dplyr)

setwd('/home/tjsipin/network-storage/leish/')

#Need to project back to EPSG:4326 to be in the same projection as the MapBiomas rasters
brazil_munis = vect("Data/0_Raw/Municipios/Brazil/BR_Municipios_2023_EPSG3857.shp") %>% 
  project("EPSG:4326")
colombia_munis = vect("Data/0_Raw/Municipios/Colombia/MGN_MPIO_POLITICO_2018_EPSG3857.shp") %>% 
  project("EPSG:4326")
peru_munis = vect("Data/0_Raw/Municipios/Peru/per_admbnda_adm3_2018_EPSG3857.shp") %>% 
  project("EPSG:4326")

#We want the following land cover types: 1, 3, 6, 9, 10, 11, 12, 14, 15, 18, 21, 24, 30, 35 

brazil2009 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2009.tif") 
brazil2010 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2010.tif")
brazil2011 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2011.tif")
brazil2019 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2019.tif")
brazil2020 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2020.tif")
brazil2021 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2021.tif")

colombia2009 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2009.tif")
colombia2010 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2010.tif")
colombia2011 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2011.tif")
colombia2019 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2019.tif")
colombia2020 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2020.tif")
colombia2021 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2021.tif")

peru2009 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2009.tif")
peru2010 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2010.tif")
peru2011 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2011.tif")
peru2019 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2019.tif")
peru2020 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2020.tif")
peru2021 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2021.tif")

brazilMuniRast = function(muni, rasterYear, year){
    out.dir = paste0("Data/1_DataProcessing/LandscapeMetrics/Brazil/lcmuni_", year, "/")
    out.filename = paste0(out.dir, muni, ".tif")
    
    # if(file.exists(out.filename)) return(NULL)
    dir.create(out.dir, recursive = T, showWarnings = T)
    
    thisMuni = brazil_munis[brazil_munis$CD_MUN == muni,]
    
    tryCatch({
        rasterYear_crop = rasterYear %>% 
            crop(thisMuni, mask=T)
        rasterYear_crop_filter = ifel(rasterYear_crop %in% c(1, 3, 6, 9, 10, 11, 12, 14, 15, 18, 21, 24, 30, 35), rasterYear_crop, NA)
        
        writeRaster(rasterYear_crop_filter, out.filename, overwrite=T)
    }, error = function(e){
        message(e)
        return(NULL)
    }, finally = {
        return(NULL)
    })
}

colombiaMuniRast = function(muni, rasterYear, year){
    out.dir = paste0("Data/1_DataProcessing/LandscapeMetrics/Colombia/lcmuni_", year, "/")
    out.filename = paste0(out.dir, muni, ".tif")
    # print(out.filename)
    if(file.exists(out.filename)) return(NULL)
    dir.create(out.dir, recursive = T, showWarnings = F)
    
    thisMuni = colombia_munis[colombia_munis$MPIO_CCNCT == muni,]
    
    rasterYear_crop = rasterYear %>% 
        crop(thisMuni, mask=T)
    rasterYear_crop_filter = ifel(rasterYear_crop %in% c(1, 3, 6, 9, 10, 11, 12, 14, 15, 18, 21, 24, 30, 35), rasterYear_crop, NA)
    
    writeRaster(rasterYear_crop_filter, out.filename, overwrite=T)
}

peruMuniRast = function(muni, rasterYear, year){
    
    out.dir = paste0("Data/1_DataProcessing/LandscapeMetrics/Peru/lcmuni_", year, "/")
    out.filename = paste0(out.dir, muni, ".tif")
    # print(out.filename)
    if(file.exists(out.filename)) return(NULL)
    dir.create(out.dir, recursive = T, showWarnings = F)
    
    rasterYear_crop = rasterYear %>% 
        crop(thisMuni, mask=T)
    rasterYear_crop_filter = ifel(rasterYear_crop %in% c(1, 3, 6, 9, 10, 11, 12, 14, 15, 18, 21, 24, 30, 35), rasterYear_crop, NA)
    
    writeRaster(rasterYear_crop_filter, out.filename, overwrite=T)
}



# Run on Brazil -----------------------------------------------------------

t0 = Sys.time()
map(
    .x = unique(brazil_munis$CD_MUN),
    .f = ~ brazilMuniRast(muni = .x, rasterYear = brazil2009, year = '2009'),
    .progress = list(
        type = "iterator",
        format = "Calculating {cli::pb_bar} {cli::pb_percent}",
        clear = TRUE)
)
# Sys.time() - t0
# map(
#     .x = unique(brazil_munis$CD_MUN),
#     .f = ~ brazilMuniRast(muni = .x, rasterYear = brazil2010, year = '2010'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(brazil_munis$CD_MUN),
#     .f = ~ brazilMuniRast(muni = .x, rasterYear = brazil2011, year = '2011'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(brazil_munis$CD_MUN),
#     .f = ~ brazilMuniRast(muni = .x, rasterYear = brazil2019, year = '2019'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(brazil_munis$CD_MUN),
#     .f = ~ brazilMuniRast(muni = .x, rasterYear = brazil2020, year = '2020'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(brazil_munis$CD_MUN),
#     .f = ~ brazilMuniRast(muni = .x, rasterYear = brazil2021, year = '2021'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# 
# # Run on Colombia ---------------------------------------------------------
# 
# 
# t0 = Sys.time()
# map(
#     .x = unique(colombia_munis$MPIO_CCNCT),
#     .f = ~ colombiaMuniRast(muni = .x, rasterYear = colombia2009, year = '2009'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(colombia_munis$MPIO_CCNCT),
#     .f = ~ colombiaMuniRast(muni = .x, rasterYear = colombia2010, year = '2010'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(colombia_munis$MPIO_CCNCT),
#     .f = ~ colombiaMuniRast(muni = .x, rasterYear = colombia2011, year = '2011'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(colombia_munis$MPIO_CCNCT),
#     .f = ~ colombiaMuniRast(muni = .x, rasterYear = colombia2019, year = '2019'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(colombia_munis$MPIO_CCNCT),
#     .f = ~ colombiaMuniRast(muni = .x, rasterYear = colombia2020, year = '2020'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(colombia_munis$MPIO_CCNCT),
#     .f = ~ colombiaMuniRast(muni = .x, rasterYear = colombia2021, year = '2021'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# 
# 
# # Run on Peru -------------------------------------------------------------
# 
# 
# t0 = Sys.time()
# map(
#     .x = unique(peru_munis$ADM3_PCODE),
#     .f = ~ peruMuniRast(muni = .x, rasterYear = peru2009, year = '2009'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(peru_munis$ADM3_PCODE),
#     .f = ~ peruMuniRast(muni = .x, rasterYear = peru2010, year = '2010'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(peru_munis$ADM3_PCODE),
#     .f = ~ peruMuniRast(muni = .x, rasterYear = peru2011, year = '2011'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(peru_munis$ADM3_PCODE),
#     .f = ~ peruMuniRast(muni = .x, rasterYear = peru2019, year = '2019'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(peru_munis$ADM3_PCODE),
#     .f = ~ peruMuniRast(muni = .x, rasterYear = peru2020, year = '2020'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0
# map(
#     .x = unique(peru_munis$ADM3_PCODE),
#     .f = ~ peruMuniRast(muni = .x, rasterYear = peru2021, year = '2021'),
#     .progress = list(
#         type = "iterator",
#         format = "Calculating {cli::pb_bar} {cli::pb_percent}",
#         clear = TRUE)
# )
# Sys.time() - t0