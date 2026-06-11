#Load the necessary packages
library(dplyr)
library(tidyverse) #datatable manipulation
library(raster) #rasters
library(sf)#shapefiles
library(landscapemetrics)#fragstats
# library(rgdal) #shapefiles
library(terra)
library(doParallel) #parallel processing
library(tools) #Filename manipulation
library(foreach)
library(R.utils)
options(scipen=999) #no scientific notation

setwd("/home/tjsipin/network-storage/leish/")
rasterOptions(tmpdir = "Data/RasterTemp") #temporary raster storage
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
brazilMuniRastFix = function(muni, rasterYear, year){
    out.dir = paste0("Data/1_DataProcessing/LandscapeMetrics/Brazil/lcmuni_", year, "/")
    out.filename = paste0(out.dir, muni, "_FIX.tif")
    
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
#Landscape Metrics Function
CalculateLandscapeMetrics<-function(country, year){
    t0=Sys.time()
    
    country<-country
    year<-year
    lc_munis<-list.files(
        paste0(
          "Data/1_DataProcessing/LandscapeMetrics/",
          country, "/lcmuni_", year
        ), full.names=TRUE
    )
    
    cmet.outputdir = paste0(
        "Data/1_DataProcessing/LandscapeMetrics/PanAmaMuni_allclasses_sub/",
        country, "/lcmuni_", year, "/classmetrics/"
    )
    amat.outputdir = paste0(
        "Data/1_DataProcessing/LandscapeMetrics/PanAmaMuni_allclasses_sub/",
        country, "/lcmuni_", year, "/adjacencymatrix/"
    )
    
    #Temporary raster directory
    dir.create(file.path("Data/1_DataProcessing/LandscapeMetrics/RasterTmp"), showWarnings = FALSE, recursive = T)#unique filepath for temps
    rasterOptions(tmpdir=file.path("Data/1_DataProcessing/LandscapeMetrics/RasterTmp")) #sets temp directory
    
    #Create directories for class metrics and adjacency matrices
    dir.create(
        file.path(cmet.outputdir), 
        showWarnings = T, recursive = T
    )
    dir.create(
        file.path(amat.outputdir), 
        showWarnings = T, recursive = T
    )
    
    map(
        .x = 1:length(lc_munis), 
        function(c){
            #Subset and Read in municipio land use raster
            muni<-tools::file_path_sans_ext(basename(lc_munis[c]))
            cmet_outputfile = paste0(
                cmet.outputdir, muni, ".csv"
            )
            lcmuni<-raster::raster(lc_munis[c])
            filesize = file.size(lc_munis[c])
            
            message(paste0(year, "\n", lc_munis[c], "\n", c, '/', length(lc_munis)))
            
            #Fragstat class and landscape metrics
            #Directions/neighborhood=4 is rook's case
            pland = tryCatch({
                landscapemetrics::lsm_c_pland(lcmuni, directions = 4)#percentage of landscape
            }, error = function(e){
                # message(e)
                if(country=='Brazil'){
                    brazilMuniRastFix(muni = muni, rasterYear = eval(as.symbol(paste0('brazil', year))), year = year)
                } else if(country=='Colombia'){
                    colombiaMuniRastFix(muni = muni, rasterYear = eval(as.symbol(paste0('colombia', year))), year = year)
                } else if(country=='Peru'){
                    peruMuniRastFix(muni = muni, rasterYear = eval(as.symbol(paste0('peru', year))), year = year)
                }
                lcmuni = raster(paste0('Data/1_DataProcessing/LandscapeMetrics/', country, '/lcmuni_', year, '/', muni, '_FIX.tif'))
                landscapemetrics::lsm_c_pland(lcmuni, directions = 4) %>% #percentage of landscape
                    filter(class %in% c(1, 3, 6, 9, 10, 11, 12, 14, 15, 18, 21, 24, 30, 35))
            })
            
            ta = tryCatch({
                landscapemetrics::lsm_l_ta(lcmuni, directions=4)#total area of landscape in hectares
            }, error = function(e){
                # message(e)
                lcmuni = raster(paste0('Data/1_DataProcessing/LandscapeMetrics/', country, '/lcmuni_', year, '/', muni, '_FIX.tif'))
                landscapemetrics::lsm_l_ta(lcmuni, directions=4) %>% #total area of landscape in hectares
                    filter(class %in% c(1, 3, 6, 9, 10, 11, 12, 14, 15, 18, 21, 24, 30, 35))
            })
            
            classmetrics <- rbind(as.data.frame(pland), as.data.frame(ta))
            
            
            #Save both dataframes for each municipality
            write_csv(classmetrics, paste0(cmet.outputdir, muni, ".csv"))
            
            print(paste0("Done with muni ", muni, "\n",
                         "Output files: ",
                         paste0(cmet.outputdir, muni, ".csv")))
            #These dataframes will later be joined across all municipios, years, and then countries,
            #and then the metrics will be cleaned-up and brought together
            print(Sys.time() - t0)
        },
        .progress = T
    )
    unlink(file.path("Data/1_DataProcessing/LandscapeMetrics//RasterTmp"), recursive = TRUE) #removes entire temp directory
  

  return(NULL)
}#End Landscape Metrics Function


for(country in c('Brazil', 'Colombia', 'Peru')){
    for(year in c(2009:2011, 2019:2021)){
        message(paste0('Start: ', country, '-', year))
        CalculateLandscapeMetrics(country=country, year=year)
    }
}