library(data.table)
library(stringr)
library(tidyverse)
library(dplyr)
library(terra)
library(tidyterra)
library(readxl)


setwd('/home/tjsipin/network-storage/leish/')

# Read in individual data -------------------------------------------------

#### HD ####
hd = read_csv('Data/1_DataProcessing/human_dog/dog survey_7_21_25.csv') %>% 
    mutate(
        id = paste0(country, '_', code),
        mun_name = str_to_upper(mun_name)
    ) %>% 
    rename(year = year_sampling)

#### Population ####
##Run code in Google Earth Engine from GEE/population.txt

brazil = read_csv("Data/1_DataProcessing/population/full_brazil_population_native_res.csv") %>% 
    select(muni_code = CD_MUN, muni_name = NM_MUN, date, Population) %>% 
    mutate(
        country = "Brazil",
        year = lubridate::year(date)
    ) 
colombia = read_csv("Data/1_DataProcessing/population/full_colombia_population_native_res.csv") %>% 
    select(muni_code = MPIO_CCNCT, muni_name = MPIO_CNMBR, date, Population) %>% 
    mutate(
        country = "Colombia",
        year = lubridate::year(date)
    ) 
peru = read_csv("Data/1_DataProcessing/population/full_peru_population_native_res.csv") %>% 
    select(muni_code = ADM3_PCODE, muni_name = ADM3_ES, date, Population) %>% 
    mutate(
        country = "Peru",
        year = lubridate::year(date),
        muni_code = str_replace(muni_code, 'PE', '')
    ) 
population_all = brazil %>% 
    rbind(colombia) %>% 
    rbind(peru) %>% 
    mutate(
        muni_name = str_to_upper(muni_name),
        id = paste0(country, '_', muni_code),
    ) %>% 
    select(id, Population, year) %>% 
    group_by(id, year) %>% 
    summarize(Population = sum(Population, na.rm=T)) %>% 
    ungroup()

### Population density: ASSUME CONSTANT AREA PER YEAR FOR EACH MUNICIPALITY
brazil_muni_area = vect('Data/0_Raw/Municipios/Brazil/BR_Municipios_2023_EPSG3857.shp') %>% 
    select(muni_code = CD_MUN, muni_name = NM_MUN, area = AREA_KM2) %>% 
    mutate(
        country = "Brazil"
    ) %>% 
    as.data.frame()
colombia_muni_area = vect('Data/0_Raw/Municipios/Colombia/MGN_MPIO_POLITICO_2018_EPSG3857.shp') %>% 
    select(muni_code = MPIO_CCNCT, muni_name = MPIO_CNMBR, area = MPIO_NAREA) %>% 
    mutate(
        country = "Colombia"
    ) %>% 
    as.data.frame() 
peru_muni_area = read_xlsx('Data/0_Raw/Municipios/Peru/per_adminboundaries_tabulardata.xlsx') %>% 
    select(muni_code = ADM3_PCODE, muni_name = ADM3_ES, area = AREA_SQKM) %>% 
    mutate(
        country = "Peru",
        muni_code = str_replace(muni_code, 'PE', '')
    ) %>% 
    as.data.frame()

population_density_all = brazil_muni_area %>% 
    rbind(colombia_muni_area) %>% 
    rbind(peru_muni_area) %>% 
    group_by(muni_code, muni_name, country) %>% 
    summarize(area = sum(area)) %>% 
    ungroup() %>% 
    mutate(
        muni_name = str_to_upper(muni_name),
        id = paste0(country, '_', muni_code)
    ) %>% 
    select(id, area) %>% 
    right_join(population_all) %>% 
    mutate(pop_density = Population/area) %>% 
    select(id, area, year, pop_density, Population, area) %>% 
    tibble()



#### Landuse landcover ####
lulc = read_csv('Data/1_DataProcessing/LandscapeMetrics/metrics/hd_model_proportion.csv')
names(lulc) = names(lulc) %>% 
    str_replace('pland', 'prop')

#### Ecoregions ####
ecoregions = read_xlsx('Data/0_Raw/Municipios/ecoregions and domains.xlsx') %>% 
    mutate(id = paste0(country, "_", code)) %>% 
    mutate(
        mun_name = ifelse(country=="Peru", str_sub(mun_name, 2, -1), mun_name) %>% 
            str_to_upper(),
        ecoregion = as.character(ecoregion)
    ) %>% 
    select(id, ecodomain, ecoregion)

#### Join ####
out = hd %>% 
    left_join(lulc) %>%
    left_join(population_density_all) %>%
    left_join(ecoregions) %>% 
    group_by(id) %>% 
    arrange(year, .by_group = T) %>% 
    fill(pop_density, .direction = 'down') %>%
    ungroup() %>% 
    filter(!is.na(Author)) 

write_csv(out, 'Data/1_DataProcessing/human_dog_lulc_population.csv')
