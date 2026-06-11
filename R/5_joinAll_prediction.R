library(data.table)
library(stringr)
library(tidyverse)
library(dplyr)
library(terra)
library(tidyterra)
library(readxl)
library(lubridate)
tidymodels_prefer()

setwd('/home/tjsipin/network-storage/leish/')

# Read in individual data -------------------------------------------------

#### Read in sociodemographic data ####
hd_prev = read_csv('Data/1_DataProcessing/human_dog/PE_CO_BR_previous_7_21_25.csv') %>% 
    mutate(
        id = paste0(country, '_', code),
        mun_name = str_to_upper(mun_name),
        census_year = case_when(
            country=='Colombia' ~ 2005,
            country=='Brazil' ~ 2010,
            country=="Peru" ~ 2007
        )
    ) 
hd_rec = read_csv('Data/1_DataProcessing/human_dog/PE_CO_BR_recent_7_21_25.csv') %>% 
    mutate(
        id = paste0(country, '_', code),
        mun_name = str_to_upper(mun_name),
        census_year = case_when(
            country=='Colombia' ~ 2018,
            country=='Brazil' ~ 2022,
            country=="Peru" ~ 2017
        )
    )

#### Population data ####
##Run code in Google Earth Engine from GEE/population.txt

brazil = read_csv("Data/1_DataProcessing/population/full_brazil_population_native_res.csv") %>% 
    select(muni_code = CD_MUN, muni_name = NM_MUN, date, Population) %>% 
    mutate(
        country = "Brazil",
        year = lubridate::year(date)
    ) %>% 
    filter(year %in% c(2010, max(year))) %>% 
    #Coerce year to match census year
    mutate(census_year = ifelse(year==max(year), 2022, year))
colombia = read_csv("Data/1_DataProcessing/population/full_colombia_population_native_res.csv") %>% 
    select(muni_code = MPIO_CCNCT, muni_name = MPIO_CNMBR, date, Population) %>% 
    mutate(
        country = "Colombia",
        year = lubridate::year(date)
    ) %>% 
    filter(year %in% c(2005, 2018)) %>% 
    #Coerce year to match census year
    mutate(census_year = year)
peru = read_csv("Data/1_DataProcessing/population/full_peru_population_native_res.csv") %>% 
    select(muni_code = ADM3_PCODE, muni_name = ADM3_ES, date, Population) %>% 
    mutate(
        country = "Peru",
        year = lubridate::year(date),
        muni_code = str_replace(muni_code, 'PE', '')
    ) %>% 
    filter(year %in% c(2007, 2017)) %>% 
    #Coerce year to match census year
    mutate(census_year = year)
population_all = brazil %>% 
    rbind(colombia) %>% 
    rbind(peru) %>% 
    mutate(
        muni_name = str_to_upper(muni_name),
        id = paste0(country, '_', muni_code),
    ) %>% 
    select(id, Population, census_year) %>% 
    group_by(id, census_year) %>% 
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
    select(id, area, census_year, pop_density, Population, area) %>% 
    tibble()


#### Landuse landcover ####
lulc = read_csv("Data/1_DataProcessing/LandscapeMetrics/metrics/proportion.csv") %>% 
        mutate(
            census_year = case_when(
                (country=="Brazil") & (year==2010) ~ 2010,
                (country=="Brazil") & (year==2021) ~ 2022,
                (country=="Colombia") & (year==2009) ~ 2005,
                (country=="Colombia") & (year==2019) ~ 2018,
                (country=="Peru") & (year==2009) ~ 2007,
                (country=="Peru") & (year==2019) ~ 2017
            ),
            code = ifelse(country=='Peru', str_split_i(code, 'PE', 2), code)
        ) %>% 
    select(-year)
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
out = hd_prev %>% 
    rbind(hd_rec) %>% 
    left_join(lulc) %>%
    left_join(population_density_all) %>%
    left_join(ecoregions) %>% 
    group_by(id) %>% 
    arrange(census_year, .by_group = T) %>% 
    fill(pop_density, .direction = 'down') %>%
    ungroup() %>% 
    mutate(across(contains('prop_'), ~ifelse(is.na(.x), 0, .x)))

out_prev = hd_prev %>% 
    left_join(lulc) %>%
    left_join(population_density_all) %>%
    left_join(ecoregions) %>% 
    group_by(id) %>% 
    arrange(census_year, .by_group = T) %>% 
    fill(pop_density, .direction = 'down') %>%
    ungroup() %>% 
    mutate(across(contains('prop_'), ~ifelse(is.na(.x), 0, .x)))

out_rec = hd_rec %>% 
    left_join(lulc) %>%
    left_join(population_density_all) %>%
    left_join(ecoregions) %>% 
    group_by(id) %>% 
    arrange(census_year, .by_group = T) %>% 
    fill(pop_density, .direction = 'down') %>%
    ungroup() %>% 
    mutate(across(contains('prop_'), ~ifelse(is.na(.x), 0, .x)))

write_csv(out, 'Data/1_DataProcessing/human_dog_lulc_population_projection_set.csv')
write_csv(out_prev, 'Data/1_DataProcessing/human_dog_lulc_population_projection_set_prev.csv')
write_csv(out_rec, 'Data/1_DataProcessing/human_dog_lulc_population_projection_set_rec.csv')