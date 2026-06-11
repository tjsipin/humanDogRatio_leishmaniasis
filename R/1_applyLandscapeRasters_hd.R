library(tidyverse)
library(terra)
library(tidyterra)
library(tigris)
library(dplyr)

setwd('/home/tjsipin/network-storage/leish')
dir.create('Data/1_DataProcessing/LandscapeMetrics/hd')

muni_years = read_csv('Data/1_DataProcessing/human_dog/dog survey_7_21_25.csv') %>% 
    mutate(id = paste0(mun_name, "_", code)) %>% 
    select(country, year_sampling, code, mun_name, id) %>% 
    distinct() 

#Need to project back to EPSG:4326 to be in the same projection as the MapBiomas rasters
brazil_munis = vect("Data/0_Raw/Municipios/Brazil/BR_Municipios_2023_EPSG3857.shp") %>% 
    project("EPSG:4326")
colombia_munis = vect("Data/0_Raw/Municipios/Colombia/MGN_MPIO_POLITICO_2018_EPSG3857.shp") %>% 
    project("EPSG:4326")
peru_munis = vect("Data/0_Raw/Municipios/Peru/per_admbnda_adm3_2018_EPSG3857.shp") %>% 
    project("EPSG:4326")

#We want the following land cover types: 1, 3, 6, 9, 10, 11, 12, 14, 15, 18, 21, 24, 30, 35 
brazil2001 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2001.tif")
brazil2002 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2002.tif")
brazil2003 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2003.tif")
brazil2004 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2004.tif")
brazil2005 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2005.tif")
brazil2006 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2006.tif")
brazil2007 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2007.tif")
brazil2008 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2008.tif")
brazil2009 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2009.tif") 
#-74.897665634164, -33.0610567275644, -34.8658619648889, 7.93742401895168 (xmin, xmax, ymin, ymax)
brazil2010 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2010.tif")
brazil2011 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2011.tif")
brazil2012 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2012.tif")
brazil2013 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2013.tif")
brazil2014 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2014.tif")
brazil2015 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2015.tif")
brazil2016 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2016.tif")
brazil2017 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2017.tif")
brazil2018 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2018.tif")
brazil2019 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2019.tif")
brazil2020 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2020.tif")
brazil2021 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2021.tif")
brazil2022 = rast("Data/0_Raw/mapbiomas_081325/brazil_coverage_2022.tif")

colombia2001 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2001.tif")
colombia2002 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2002.tif")
colombia2003 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2003.tif")
colombia2004 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2004.tif")
colombia2005 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2005.tif")
colombia2006 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2006.tif")
colombia2007 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2007.tif")
colombia2008 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2008.tif")
colombia2009 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2009.tif") 
colombia2010 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2010.tif")
colombia2011 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2011.tif")
colombia2012 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2012.tif")
colombia2013 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2013.tif")
colombia2014 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2014.tif")
colombia2015 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2015.tif")
colombia2016 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2016.tif")
colombia2017 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2017.tif")
colombia2018 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2018.tif")
colombia2019 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2019.tif")
colombia2020 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2020.tif")
colombia2021 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2021.tif")
colombia2022 = rast("Data/0_Raw/mapbiomas_081325/mapbiomas_colombia_collection2_integration_v1-classification_2022.tif")

peru2001 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2001.tif")
peru2002 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2002.tif")
peru2003 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2003.tif")
peru2004 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2004.tif")
peru2005 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2005.tif")
peru2006 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2006.tif")
peru2007 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2007.tif")
peru2008 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2008.tif")
peru2009 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2009.tif") 
peru2010 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2010.tif")
peru2011 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2011.tif")
peru2012 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2012.tif")
peru2013 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2013.tif")
peru2014 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2014.tif")
peru2015 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2015.tif")
peru2016 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2016.tif")
peru2017 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2017.tif")
peru2018 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2018.tif")
peru2019 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2019.tif")
peru2020 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2020.tif")
peru2021 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2021.tif")
peru2022 = rast("Data/0_Raw/mapbiomas_081325/peru_collection3_integration_v1-classification_2022.tif")

subsetRasters = function(row_num){
    tryCatch(
        {
            message(paste0(row_num, '/', nrow(muni_years)))
            this_muni_year = muni_years %>% 
                filter(row_number()==row_num)
            country = this_muni_year$country
            country_lower = str_to_lower(country)
            year = this_muni_year$year_sampling
            muni = this_muni_year$code
            
            out.dir = paste0("Data/1_DataProcessing/LandscapeMetrics/hd/", country, "/lcmuni_", year, "/")
            out.filename = paste0(out.dir, muni, ".tif")
            if(file.exists(out.filename)) return(NULL)
            dir.create(out.dir, recursive = T, showWarnings = F)
            
            if(country=="Brazil"){
                thisMuni = brazil_munis[brazil_munis$CD_MUN == muni,]
            } else if(country=='Colombia'){
                thisMuni = colombia_munis[colombia_munis$MPIO_CCNCT == muni,]
            } else if(country=='Peru'){
                muni = paste0('PE', muni)
                thisMuni = peru_munis[peru_munis$ADM3_PCODE == muni,]
            }
            if(length(thisMuni)==0){
                message(country, '-', muni, ' missing.')
                return(NULL)
            }
            rasterYear = paste0(country_lower, year) %>% 
                as.symbol() %>% 
                eval()
            
            r = rasterYear %>% 
                crop(thisMuni, mask=T)
            
            rasterYear_crop_filter = ifel(r %in% c(1, 3, 6, 9, 10, 11, 12, 14, 15, 18, 21, 24, 30, 35), r, NA)
            
            writeRaster(rasterYear_crop_filter, out.filename)
            
        }, error = function(e) {
            message(e)
            return(NULL)
        }, finally = return(NULL)
    )
}

map(
    1:nrow(muni_years),
    subsetRasters,
    .progress=T
)
