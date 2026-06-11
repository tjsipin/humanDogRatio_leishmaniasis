setwd('/home/tjsipin/network-storage/leish/')
library(tidyverse)
library(terra)
library(tidyterra)
library(tigris)
library(dplyr)
library(tidyr)

muni_years = read_csv('Data/1_DataProcessing/human_dog/dog survey_7_21_25.csv') %>% 
    mutate(id = paste0(mun_name, "_", code)) %>% 
    select(country, year_sampling, code, mun_name, id) %>% 
    distinct() 

#Join with classmetrics csv to get a dictionary of classes (land cover number to name)
class_dict = tibble(
    class = c(1, 3, 6, 9, 10, 11, 12, 14, 15, 18, 21, 24, 30, 35),
    description = c(
        'Forest.formation', #1
        'Forest', #3
        'Flooded.forest', #6
        'Forest.plantation', #9
        'Natural.non.forest.formation', #10
        'Wetland', #11
        'Grasslands_herbaceous', #12
        'Agricultural.farming', #14
        'Pasture', #15
        'Agriculture', #18
        'Mosaic.of.agriculture.and.pasture', #21
        'Infrastructure.Urban', #24
        'Mining', #30
        'Palm.oil' #35
    )
)
cm_names<-read_csv("Data/0_Raw/mapbiomas_081325/classmetrics_column_names_101124.csv") %>% 
    filter(metric=='pland') %>% 
    left_join(class_dict) %>% 
    mutate(
        class_name = str_to_sentence(class_name),
        Metric_Name = paste0(metric, '_', description)
    ) %>% 
    filter(!is.na(description)) %>% 
    select(class, metric, Metric_Name, class_name)

calculateProportion = function(row_num){
    
    muni_years_i = muni_years %>% 
        filter(row_number() == row_num) %>% 
        mutate(
            code_col = case_when(
                country == "Brazil" ~ "CD_MUN",
                country == "Colombia" ~ "MPIO_CCNCT",
                country == "Peru" ~ "IDDIST"
            ),
            muni_shps = case_when(
                country == "Brazil" ~ "brazil_munis",
                country == "Colombia" ~ "colombia_munis",
                country == "Peru" ~ "peru_munis"
            )
        )
    country = muni_years_i$country
    muni_code = muni_years_i$code
    this_year = muni_years_i$year_sampling
    
    #Get directory and filename
    in.dir = paste0('Data/1_DataProcessing/LandscapeMetrics/hd/', country, '/lcmuni_', this_year, '/')
    in.filename = paste0(in.dir, muni_code, ".tif")
    #Get input raster
    in.rast = rast(in.filename)
    
    #Calculate proportion of land
    pland<-landscapemetrics::lsm_c_pland(in.rast, directions = 4) %>% #percentage of landscape
        mutate(
            country = country,
            code = muni_code,
            year = this_year
        ) %>%
        select(-id)
    
    return(pland)
}

#Get all proportions on each muni-year in HD set
hd_model_proportion = map(
    1:nrow(muni_years),
    calculateProportion,
    .progress=T
) %>% 
    bind_rows()

#Join proportion estimates with dictionary crosswalk
classmetrics<-left_join(hd_model_proportion, cm_names, by=c("metric", "class")) %>%
    dplyr::select(-c(layer, level, class, metric, class_name), Year=year, Country=country, Muni_ID=code) %>% #Remove unnecessary columns
    filter(Year %in% c(1998:2022)) %>%
    distinct() %>% 
    pivot_wider(names_from='Metric_Name', values_from='value') %>% #long to wide format
    filter(!is.na(Country))
#Remove rows with NA for Muni_ID and then make all NA values 0
#(land cover type is 0 for that Muni_ID if NA)
classmetrics[is.na(classmetrics)] <- 0 #All NA to 0
classmetrics<-classmetrics %>%
    filter(Muni_ID!=0) %>% #remove row with Muni=0 (was NA)
    dplyr::select(Muni_ID, Country, Year, everything()) %>%  #Move ID and total area columns to beginning
    arrange(Country, Muni_ID, Year) %>%
    rename(country=Country, year=Year, code=Muni_ID) %>% 
    mutate(
        pland_Mosaic_v2 = case_when(
            country %in% c('Brazil', 'Peru') ~ pland_Mosaic.of.agriculture.and.pasture + pland_Pasture + pland_Agriculture,
            country == 'Colombia' ~ pland_Mosaic.of.agriculture.and.pasture
        )
    )
#Write classmetrics csv
dir.create('Data/1_DataProcessing/LandscapeMetrics/metrics')
write_csv(classmetrics, "Data/1_DataProcessing/LandscapeMetrics/metrics/hd_model_proportion.csv")