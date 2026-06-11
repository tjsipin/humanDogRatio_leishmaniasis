setwd("/home/tjsipin/network-storage/leish")

#Combine municipality csvs for classmetrics and adjacencymatrix
#Saving as two csv under year folders with municipality ID column added
library(tidyverse)
library(stringr)
library(purrr)



#Loop through country
countries<-c("Brazil", "Peru", "Colombia")

for (c in countries){
    country<-c
    #Loop through year
    years<-c(2009:2011, 2019:2021)
    for (y in years){
        year<-y
        metric<-"classmetrics"
        out.path = paste0("Data/1_DataProcessing/LandscapeMetrics/CombineLandscapeMetrics/PanAmaMuni_allclasses_sub/metric_csv/", metric)
        dir.create(out.path, recursive=T, showWarnings=F)
        print(paste(year, metric, country))
        #List of municipio files
        list_of_files <- list.files(
            path = paste0(
                "Data/1_DataProcessing/LandscapeMetrics/PanAmaMuni_allclasses_sub/",
                country, "/lcmuni_", year, "/", metric
            ),
            pattern = ".csv",
            full.names = TRUE
        )
        
        #Read in files and combine, adding muni_ID column
        df <- list_of_files %>%
            purrr::set_names() %>% 
            purrr::map_dfr(~ read_csv(.x, col_types = cols(), col_names = TRUE),.id = "Muni_ID") %>% 
            mutate(
                muni_short = Muni_ID %>% 
                    str_split_i('/', 8) %>% 
                    str_split_i('.csv', 1),
                muni_short2 = muni_short %>% 
                    str_split_i('_FIX', 1),
                priority = ifelse(str_detect(muni_short, '_FIX'), 1, 2)
            ) %>% 
            group_by(muni_short2) %>% 
            filter(priority==min(priority)) %>% 
            ungroup() %>% 
            dplyr::select(-Muni_ID)
        
        #Ifelse by country for shortening file name
        if(country=="Colombia"){ 
            df<-df %>% dplyr::rename(Muni_ID=muni_short2)
        }else if (country=="Brazil"){
            df<-df %>% dplyr::rename(Muni_ID=muni_short2)
        }else if (country=="Peru"){
            df<-df %>% dplyr::rename(Muni_ID=muni_short2)
        }else NULL
        
        #Add year and country column
        df<-df %>% dplyr::mutate(Year=year, Country=country) %>% dplyr::select(Muni_ID, Country, Year, everything())
        
        #Save csv
        write_csv(df, paste0(out.path, "/", country, "_", year, ".csv"))
    }#End year for loop
}#End country for loop



#Combine all classmetric and adjacency cvs across years and countries
#Clean up both csvs and save (not combine because a lot of information)

#Class metrics
filelist_cm <- list.files(path = "Data/1_DataProcessing/LandscapeMetrics/CombineLandscapeMetrics/PanAmaMuni_allclasses_sub/metric_csv/classmetrics",
                          pattern = ".csv", full.names = TRUE)
cm <- Reduce(rbind, lapply(filelist_cm, read_csv)) %>% #Combine all csvs
    filter(class %in% c(1, 3, 6, 9, 10, 11, 12, 14, 15, 18, 21, 24, 30, 35))
#Join with classmetrics csv for column headers to gather by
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
    dplyr::select(class, metric, Metric_Name, class_name)

classmetrics<-left_join(cm, cm_names, by=c("metric", "class")) %>%
    dplyr::select(-c(layer, level, class, id, metric, class_name)) %>% #Remove unnecessary columns
    # mutate(value = ifelse(is.na(value)))
    filter(Year %in% c(1998:2022)) %>%
    pivot_wider(names_from='Metric_Name', values_from='value') %>% #long to wide format
    filter(!is.na(Country))


#Remove rows with NA for Muni_ID and then make all NA values 0
#(land cover type is 0 for that Muni_ID if NA)
classmetrics[is.na(classmetrics)] <- 0 #All NA to 0
# classmetrics<-classmetrics %>%
#     filter(Muni_ID!=0) %>% #remove row with Muni=0 (was NA)
#     dplyr::select(Muni_ID, Country, Year, Muni_TotalArea, everything()) %>%  #Move ID and total area columns to beginning
#     arrange(Country, Muni_ID, Year)
classmetrics<-classmetrics %>%
    filter(Muni_ID!=0) %>% #remove row with Muni=0 (was NA)
    dplyr::select(Muni_ID, Country, Year, everything()) %>%  #Move ID and total area columns to beginning
    arrange(Country, Muni_ID, Year) %>%
    rename(country=Country, year=Year, code=Muni_ID) %>% 
    mutate(
        pland_Mosaic_v2 = case_when(
            country %in% c('Brazil', 'Peru') ~ pland_Mosaic.of.agriculture.and.pasture + pland_Pasture + pland_Agriculture,
            country == 'Colombia' ~ pland_Mosaic.of.agriculture.and.pasture + pland_Palm.oil
        )
    )
#Write classmetrics csv
write_csv(classmetrics, "Data/1_DataProcessing/LandscapeMetrics/metrics/proportion.csv")