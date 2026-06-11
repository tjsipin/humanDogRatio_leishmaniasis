#' @author TJ Sipin
#' @date 07/28/25
###06/10/26: last script to clean then ready for github
setwd("/home/tjsipin/network-storage/leish/")

library(rsample)
library(stringr)
library(readr)
library(dplyr)
library(tidymodels)
library(vip)
library(DALEXtra)
library(tidyterra)
library(terra)
library(spatialsample)
library(sf)
tidymodels_prefer()

#Read in country-muni shapefiles
brazil_muni_vect = vect('Data/0_Raw/Municipios/Brazil/BR_Municipios_2023_EPSG3857.shp')
colombia_muni_vect = vect('Data/0_Raw/Municipios/Colombia/MGN_MPIO_POLITICO_2018_EPSG3857.shp')
peru_muni_vect = vect('Data/0_Raw/Municipios/Peru/per_admbnda_adm3_2018_EPSG3857.shp')

brazil_xy = brazil_muni_vect %>% 
    centroids() %>% 
    geom(df=T) %>% 
    mutate(
        code = brazil_muni_vect$CD_MUN,
        country = "Brazil",
        id = paste0(country, "_", code)
    ) %>% 
    select(id, x, y)

colombia_xy = colombia_muni_vect %>% 
    centroids() %>% 
    geom(df=T) %>% 
    mutate(
        code = colombia_muni_vect$MPIO_CCNCT,
        country = "Colombia",
        id = paste0(country, "_", code)
    ) %>% 
    select(id, x, y)

peru_xy = peru_muni_vect %>% 
    centroids() %>% 
    geom(df=T) %>% 
    mutate(
        code = peru_muni_vect$IDDIST,
        country = "Peru",
        id = paste0(country, "_", code)
    ) %>% 
    select(id, x, y)

all_xy = brazil_xy %>% 
    rbind(colombia_xy) %>% 
    rbind(peru_xy) %>% 
    group_by(id) %>% 
    summarize(
        x = mean(x),
        y = mean(y)
    ) %>% 
    ungroup()

#Read in data to train and assess the model on
input_data = read_csv('Data/1_DataProcessing/human_dog_lulc_population_012826.csv') %>% 
    mutate(
        ecoregion = as.character(ecoregion), 
        log_Population = log(Population),
        log_area = log(area)
    ) %>% 
    left_join(all_xy)

##Correlation plot
input_data %>% 
    select(HD_ratio, PerNoWater, PerNoSewage, PerRural, PerIllit, HFI, NTL_max, Population, area, contains('prop')) %>% 
    cor(use = 'everything') %>% 
    corrplot::corrplot(method = 'number')


# I. Train model ----------------------------------------------------------

##Make training / leave-out splits
set.seed(123)
initial_split = initial_split(input_data, strata = "HD_ratio")
training = training(initial_split)
training_sf = st_as_sf(training, coords = c('x', 'y')) %>% 
    st_set_crs("EPSG:3857")
testing = testing(initial_split)

##Build model workflow
dir.create("Data/1_DataProcessing/human_dog/rf/")

#1) define recipe
rf_rec = recipe(
    HD_ratio ~ id + PerNoWater + PerRural + PerIllit + HFI + NTL_max + log_Population + log_area + 
        prop_Forest + prop_Flooded.forest + prop_Forest.plantation + prop_Wetland + prop_Grasslands_herbaceous + prop_Infrastructure.Urban + prop_Mosaic_v2,
    data = training
) %>% 
    update_role(id, new_role = "ID") %>% 
    step_impute_bag(all_predictors())
#2) Prep and juice recipe so it can be used to prep data sets (i.e. training and testing)
rf_prepped = prep(rf_rec)
rf_juiced = juice(rf_prepped)

#3) Define random forest specification; here, we are just tuning the parameters mtry, trees, min_n on a regression based "Ranger" random forest
rf_tune_spec = rand_forest(
    mtry = tune(),
    trees = tune(),
    min_n = tune()
) %>% 
    set_mode("regression") %>% 
    set_engine("ranger")

#4) Define tuning workflow, putting together the recipe and spec
rf_tune_wf = workflow() %>% 
    add_recipe(rf_rec) %>% 
    add_model(rf_tune_spec)

#5) Tune the hyperparameters on 10 spatially clustered training folds
set.seed(123)
rf_folds = spatialsample::spatial_clustering_cv(training_sf, v = 10)
message('Tune grid start')
set.seed(123)
#Tuning grid of 20 parameter sets
tune_res <- tune_grid(
    rf_tune_wf,
    resamples = rf_folds,
    grid = 20
)
dir.create("Data/1_DataProcessing/human_dog/rf/")
saveRDS(tune_res, "Data/1_DataProcessing/human_dog/rf/tune_res.rds")
###View results and choose a subset of parameter ranges to maximize performance
tune_res %>%
    collect_metrics() %>%
    filter(.metric == "rmse") %>%
    select(mean, trees, min_n, mtry) %>%
    pivot_longer(trees:mtry,
                 values_to = "value",
                 names_to = "parameter"
    ) %>%
    ggplot(aes(value, mean, color = parameter)) +
    geom_point(show.legend = FALSE) +
    facet_wrap(~parameter, scales = "free_x") +
    labs(x = NULL, y = "RMSE")
tune_res %>%
    collect_metrics() %>%
    filter(.metric == "rmse") %>%
    arrange(mean)

#6) After visually inspecting the above graphs, choose a subset range of each parameter
rf_grid = grid_regular(
    min_n(range=c(1, 5)),
    mtry(range = c(1, 2)),
    trees(range = c(200, 500)),
    levels = 6
)
t0=Sys.time()
#7) Run a tune grid on these subset ranges
message('Regular res start')
set.seed(123)
regular_res = tune_grid(
    rf_tune_wf,
    resamples = rf_folds,
    grid = rf_grid,
)
Sys.time() - t0
saveRDS(regular_res, "Data/1_DataProcessing/human_dog/rf/regular_res.rds")
regular_res = readRDS("Data/1_DataProcessing/human_dog/rf/regular_res.rds")

regular_res %>%
    collect_metrics() %>%
    filter(.metric == "rmse") %>%
    select(mean, trees, min_n, mtry, trees) %>%
    mutate(min_n = factor(min_n)) %>%
    ggplot(aes(mtry, mean, color = min_n)) +
    geom_line(alpha = 0.5, size = 1.5) +
    geom_point() +
    facet_wrap(~trees) +
    labs(x = NULL, y = "RMSE")

#8) Get the best performing parameter sets
best_rmse <- select_best(regular_res, metric = "rmse")

#9) View the performance metrics on each spatial fold
cv_metrics = map(
    1:nrow(regular_res),
    function(i){
        metrics_i = regular_res$.metrics[[i]] %>% 
            filter(.config==best_rmse$.config) %>% 
            mutate(fold=i)
        return(metrics_i)
        
    }
) %>% 
    bind_rows() %>% 
    arrange(.metric, fold)

write_csv(cv_metrics, 'Data/1_DataProcessing/human_dog/rf/cvMetrics.csv')

#10) Define functions to plot RMSE and R2 on each spatial fold
plotRMSE = function(fold){
    foldRMSE = cv_metrics %>% 
        filter(fold==!!fold, .metric=='rmse') %>% 
        pull(.estimate)
    foldAssessment = regular_res$splits[[fold]] %>% 
        assessment() %>% 
        select(geometry) %>% 
        mutate(fold_rmse = foldRMSE)
}
plotR2 = function(fold){
    foldR2 = cv_metrics %>% 
        filter(fold==!!fold, .metric=='rsq') %>% 
        pull(.estimate)
    foldAssessment = regular_res$splits[[fold]] %>% 
        assessment() %>% 
        select(geometry) %>% 
        mutate(fold_r2 = foldR2)
}
plot_rmse = map(1:10, plotRMSE) %>% 
    bind_rows() %>% 
    vect()
plot_r2 = map(1:10, plotR2) %>% 
    bind_rows() %>% 
    vect()
ggplot() + 
    geom_spatvector(data=plot_rmse, aes(color=fold_rmse)) +
    theme_classic() + 
    labs(
        title = 'RMSE across assessment folds (cross-validation)',
        color = 'RMSE'
    )
ggsave('Data/1_DataProcessing/human_dog/rf/cvRMSE.png', width=2400, height=1800, bg='white', units='px')
ggplot() + 
    geom_spatvector(data=plot_r2, aes(color=fold_r2)) +
    theme_classic() + 
    labs(
        title = 'R-squared across assessment folds (cross-validation)',
        color = 'R-squared'
    )
ggsave('Data/1_DataProcessing/human_dog/rf/cvRSQ.png', width=2400, height=1800, bg='white', units='px')


#11) Define final model using the best parameter set
final_rf <- finalize_model(
    rf_tune_spec,
    best_rmse
) %>%
    set_engine("ranger", importance = "permutation")

final_rf_fit = workflow() %>%
    add_recipe(rf_rec) %>%
    add_model(final_rf) %>%
    fit(training)

saveRDS(final_rf, 'Data/1_DataProcessing/human_dog/rf/final_rf_training.rds')
saveRDS(final_rf_fit, 'Data/1_DataProcessing/human_dog/rf/final_rf_fit_training.rds')

set.seed(123)
##"Final" model fitted on training data, tested on testing data
final_wf = workflow() %>%
    add_recipe(rf_rec) %>%
    add_model(final_rf)

final_res = final_wf %>%
    last_fit(initial_split)

final_res %>%
    collect_metrics()

testing_pred = testing %>% 
    mutate(pred = predict(final_rf_fit, new_data=.)$.pred)
testing_rmse = rmse(testing_pred, truth=HD_ratio, estimate=pred)
#View RMSE on testing data
testing_rmse

#12) Retrain on all data 
dir.create('Data/1_DataProcessing/human_dog/rf/')

set.seed(123)
#13) Similar recipe as above, except using entire data set to determine how to impute missing values (training + testing)
retrain_rec = recipe(
    HD_ratio ~ id + PerNoWater + PerRural + PerIllit + HFI + NTL_max + log_Population + log_area + 
        prop_Forest + prop_Flooded.forest + prop_Forest.plantation + prop_Wetland + prop_Grasslands_herbaceous + prop_Infrastructure.Urban + prop_Mosaic_v2,
    data = input_data
) %>%
    update_role(id, new_role = "ID") %>%
    step_impute_bag(all_predictors())

#14) Now train the model using the final parameter set and fitted on the input data
retrain_fit = workflow() %>%
    add_recipe(retrain_rec) %>%
    add_model(final_rf) %>%
    fit(input_data)
saveRDS(retrain_fit, 'Data/1_DataProcessing/human_dog/rf/final_fit.rds')


# II. Explore model -------------------------------------------------------

#Variable importance
set.seed(123)
vi = retrain_fit %>% 
    vi() %>% 
    mutate(
        Variable = case_when(
            Variable=='PerNoWater'~'% with no water',
            Variable=='PerRural'~'% rural',
            Variable=='PerIllit'~'% illiterate',
            Variable=='HFI'~'Human footprint index',
            Variable=='NTL_max'~'Nighttime lights (max)',
            Variable=='log_Population'~'Population (log)',
            Variable=='log_area'~'Area (log)',
            Variable=='prop_Forest'~'Forest (proportion)',
            Variable=='prop_Flooded.forest'~'Flooded forest (proportion)',
            Variable=='prop_Wetland'~'Wetland (proportion)',
            Variable=='prop_Grasslands_herbaceous'~'Grassland (proportion)',
            Variable=='prop_Infrastructure.Urban'~'Urban (proportion)',
            Variable=='prop_Forest.plantation'~'Forest plantation (proportion)',
            Variable=='prop_Mosaic_v2'~'Mosaic of uses (proportion)'
        )
    ) 

vip = vi %>%
    vip(geom = "col") +
    theme_classic()
dir.create('Data/1_DataProcessing/human_dog/rf/png', recursive = T)
ggsave(plot=vip, filename='Data/1_DataProcessing/human_dog/rf/png/rf_vip.png', height=2400, width=3600, bg='white', units='px')
write_csv(vi, 'Data/1_DataProcessing/human_dog/rf/png/rf_vip.csv')


#PDP

explainer = explain_tidymodels(
    retrain_fit,
    data = training %>%
        select(-HD_ratio),
    y = training$HD_ratio
)
dir.create('Data/1_DataProcessing/human_dog/rf/png/pdp')

plotPDP = function(profile, country = F){
    tibble = as_tibble(profile$agr_profiles) %>%
        mutate(`_label_` = str_remove(`_label_`, "workflow_"))
    n_label = length(unique(tibble$`_label_`))
    varname = profile$agr_profiles$`_vname_` %>% unique()
    if(country){
        output.filename = paste0('Data/1_DataProcessing/human_dog/rf/png/pdp/rf_', varname, 'Xcountry.png')
    } else{
        output.filename = paste0('Data/1_DataProcessing/human_dog/rf/png/pdp/rf_', varname, '.png')
    }
    
    if(n_label==1){
        p = ggplot(tibble, aes(`_x_`, `_yhat_`)) +
            geom_line(size = 1.2, alpha = 0.8) +
            labs(
                x = varname,
                y = 'Predicted human-dog ratio',
                color=NULL,
                title = paste0("Partial dependence of the response on a single predictor (", varname, ")")
            )
    } else{
        p = ggplot(tibble, aes(`_x_`, `_yhat_`, color = `_label_`)) +
            geom_line(size = 1.2, alpha = 0.8) +
            labs(
                x = varname,
                y = 'Predicted human-dog ratio',
                color=NULL,
                title = paste0("Partial dependence of the response on a single predictor (", varname, ")")
            )
    }
    
    p
    ggsave(output.filename)
    return(p)
}

plotPDPall = function(explainer){
    var_names = explainer$model$pre$mold$predictors %>% 
        names()
    mp_all = model_profile(
        explainer,
        type = 'partial',
        variables = var_names
    )
    mp_all_country = model_profile(
        explainer,
        type = 'partial',
        variables = var_names,
        groups = 'country'
    )
    mp_all_profiles = mp_all$agr_profiles %>% 
        mutate(
            `_vname_` = case_when(
                `_vname_`=='PerNoWater'~'% with no water',
                `_vname_`=='PerRural'~'% rural',
                `_vname_`=='PerIllit'~'% illiterate',
                `_vname_`=='HFI'~'Human footprint index',
                `_vname_`=='NTL_max'~'Nighttime lights (max)',
                `_vname_`=='log_Population'~'Population (log)',
                `_vname_`=='log_area'~'Area (log)',
                `_vname_`=='prop_Forest'~'Forest (proportion)',
                `_vname_`=='prop_Flooded.forest'~'Flooded forest (proportion)',
                `_vname_`=='prop_Wetland'~'Wetland (proportion)',
                `_vname_`=='prop_Grasslands_herbaceous'~'Grassland (proportion)',
                `_vname_`=='prop_Infrastructure.Urban'~'Urban (proportion)',
                `_vname_`=='prop_Forest.plantation'~'Forest plantation (proportion)',
                `_vname_`=='prop_Mosaic_v2'~'Mosaic of uses (proportion)'
            )
        ) %>% 
        rename(x=`_x_`, yhat = `_yhat_`, vname = `_vname_`)
    mp_all_country_profiles = mp_all_country$agr_profiles %>% 
        mutate(
            `_vname_` = case_when(
                `_vname_`=='PerNoWater'~'% with no water',
                `_vname_`=='PerRural'~'% rural',
                `_vname_`=='PerIllit'~'% illiterate',
                `_vname_`=='HFI'~'Human footprint index',
                `_vname_`=='NTL_max'~'Nighttime lights (max)',
                `_vname_`=='log_Population'~'Population (log)',
                `_vname_`=='log_area'~'Area (log)',
                `_vname_`=='prop_Forest'~'Forest (proportion)',
                `_vname_`=='prop_Flooded.forest'~'Flooded forest (proportion)',
                `_vname_`=='prop_Wetland'~'Wetland (proportion)',
                `_vname_`=='prop_Grasslands_herbaceous'~'Grassland (proportion)',
                `_vname_`=='prop_Infrastructure.Urban'~'Urban (proportion)',
                `_vname_`=='prop_Forest.plantation'~'Forest plantation (proportion)',
                `_vname_`=='prop_Mosaic_v2'~'Mosaic of uses (proportion)'
            ),
            `_label_` = case_when(
                `_label_`=='workflow_Brazil' ~ 'Brazil',
                `_label_`=='workflow_Colombia' ~ 'Colombia',
                `_label_`=='workflow_Peru' ~ 'Peru'
            )
        ) %>% 
        rename(x=`_x_`, yhat = `_yhat_`, vname = `_vname_`, Country = `_label_`)
    
    gg_all = ggplot(mp_all_profiles) + 
        geom_line(
            aes(x = x, y = yhat), color = mp_all$color
        ) + 
        facet_wrap(~vname, scales='free', nrow=5) +
        theme_classic() +
        theme(
            axis.title.y = element_text(margin = margin(r = 10))
        )
    
    gg_all_country = ggplot(mp_all_country_profiles) + 
        geom_line(
            aes(x = x, y = yhat, color = Country)
        ) + 
        facet_wrap(~vname, scales='free', nrow=5) +
        theme_classic() +
        theme(
            axis.title.y = element_text(margin = margin(r = 10))
        )
    
    ggsave(
        plot=gg_all, filename='Data/1_DataProcessing/human_dog/rf/png/pdp/partial_all.png',
        width=2800,
        height=3600,
        units='px',
        bg='white'
    )
    ggsave(
        plot=gg_all_country, filename='Data/1_DataProcessing/human_dog/rf/png/pdp/partial_allXcountry.png',
        width=2800,
        height=3600,
        units='px',
        bg='white'
    )
    
    write_csv(mp_all_profiles, 'Data/1_DataProcessing/human_dog/rf/png/pdp/partial_all.csv')
    write_csv(mp_all_country_profiles, 'Data/1_DataProcessing/human_dog/rf/png/pdp/partial_allXcountry.csv')
}

plotPDPall(explainer)

#Model performance assessments
model_results = tibble(
    nTrees = retrain_fit$fit$fit$fit$num.trees,
    sampleSize = retrain_fit$fit$fit$fit$num.samples, 
    numIndependentVariables = retrain_fit$fit$fit$fit$num.independent.variables,
    mtry = retrain_fit$fit$fit$fit$mtry,
    targetNodeSize = retrain_fit$fit$fit$fit$min.node.size,
    oobMSE = retrain_fit$fit$fit$fit$prediction.error,
    oobRMSE = sqrt(retrain_fit$fit$fit$fit$prediction.error),
    oobRSQ = retrain_fit$fit$fit$fit$r.squared
)
write_csv(model_results, 'Data/1_DataProcessing/human_dog/rf/png/model_results.csv')


# III. Predict on census data to get map of risk --------------------------

retrain_pred = augment(retrain_fit, input_data)
ggplot(retrain_pred, aes(x= .pred, y = HD_ratio)) +
    geom_point() +
    geom_smooth() +
    geom_abline(slope=1)

##Predict on census sets
prev_census = read_csv('Data/1_DataProcessing/human_dog_lulc_population_projection_set_prev.csv') %>%
    mutate(
        ecoregion = as.character(ecoregion),
        log_Population = log(Population),
        log_area = log(area)
    ) %>%
    mutate(census = 'prev')
rec_census = read_csv('Data/1_DataProcessing/human_dog_lulc_population_projection_set_rec.csv') %>%
    mutate(
        ecoregion = as.character(ecoregion),
        log_Population = log(Population),
        log_area = log(area)
    ) %>%
    mutate(census = 'rec')

prev_census_pred = augment(retrain_fit, prev_census)
rec_census_pred = augment(retrain_fit, rec_census)

write_csv(prev_census_pred, 'Data/1_DataProcessing/human_dog/rf/prev_census_pred.csv')
write_csv(rec_census_pred, 'Data/1_DataProcessing/human_dog/rf/rec_census_pred.csv')

#Explore distribution of predictions
retrain_pred %>%
    mutate(census = 'train') %>%
    select(census, .pred) %>%
    rbind(prev_census_pred %>%
              select(census, .pred)) %>%
    rbind(rec_census_pred %>%
              select(census, .pred)) %>%
    ggplot() +
    geom_density(aes(x = .pred, color = census))

#Join predictions with shape files and save as new shape files
brazil_muni_vect_prev_pred = brazil_muni_vect %>%
    select(code=CD_MUN) %>%
    full_join(
        prev_census_pred %>%
            filter(country=="Brazil") %>%
            select(code, .pred)
    )
brazil_muni_vect_rec_pred = brazil_muni_vect %>%
    select(code=CD_MUN) %>%
    full_join(
        rec_census_pred %>%
            filter(country=="Brazil") %>%
            select(code, .pred)
    )
colombia_muni_vect_prev_pred = colombia_muni_vect %>%
    select(code=MPIO_CCNCT) %>%
    full_join(
        prev_census_pred %>%
            filter(country=="Colombia") %>%
            select(code, .pred)
    )
colombia_muni_vect_rec_pred = colombia_muni_vect %>%
    select(code=MPIO_CCNCT) %>%
    full_join(
        rec_census_pred %>%
            filter(country=="Colombia") %>%
            select(code, .pred)
    )
peru_muni_vect_prev_pred = peru_muni_vect %>%
    select(code=IDDIST) %>%
    full_join(
        prev_census_pred %>%
            filter(country=="Peru") %>%
            select(code, .pred)
    )
peru_muni_vect_rec_pred = peru_muni_vect %>%
    select(code=IDDIST) %>%
    full_join(
        rec_census_pred %>%
            filter(country=="Peru") %>%
            select(code, .pred)
    )
dir.create('Data/1_DataProcessing/human_dog/rf/pred_shps')
writeVector(brazil_muni_vect_prev_pred, 'Data/1_DataProcessing/human_dog/rf/pred_shps/brazil_muni_vect_prev_pred.shp', overwrite=T)
writeVector(brazil_muni_vect_rec_pred, 'Data/1_DataProcessing/human_dog/rf/pred_shps/brazil_muni_vect_rec_pred.shp', overwrite=T)
writeVector(colombia_muni_vect_prev_pred, 'Data/1_DataProcessing/human_dog/rf/pred_shps/colombia_muni_vect_prev_pred.shp', overwrite=T)
writeVector(colombia_muni_vect_rec_pred, 'Data/1_DataProcessing/human_dog/rf/pred_shps/colombia_muni_vect_rec_pred.shp', overwrite=T)
writeVector(peru_muni_vect_prev_pred, 'Data/1_DataProcessing/human_dog/rf/pred_shps/peru_muni_vect_prev_pred.shp', overwrite=T)
writeVector(peru_muni_vect_rec_pred, 'Data/1_DataProcessing/human_dog/rf/pred_shps/peru_muni_vect_rec_pred.shp', overwrite=T)

#Plot each prediction and save as png
dir.create('Data/1_DataProcessing/human_dog/rf/png/pred', recursive=T)
ggplot(data = brazil_muni_vect_prev_pred) +
    geom_spatvector(aes(fill = .pred), linewidth=0) +
    labs(
        fill = "Predicted",
        title = "Predicted Human-Dog Ratio",
        subtitle = "Brazil (2010)"
    ) +
    theme_void()
ggsave('Data/1_DataProcessing/human_dog/rf/png/pred/brazil_muni_vect_prev_pred.png')
ggplot(data = brazil_muni_vect_rec_pred) +
    geom_spatvector(aes(fill = .pred), linewidth=0) +
    labs(
        fill = "Predicted",
        title = "Predicted Human-Dog Ratio",
        subtitle = "Brazil (2022)"
    ) +
    theme_void()
ggsave('Data/1_DataProcessing/human_dog/rf/png/pred/brazil_muni_vect_rec_pred.png')

ggplot(data = colombia_muni_vect_prev_pred) +
    geom_spatvector(aes(fill = .pred), linewidth=0) +
    labs(
        fill = "Predicted",
        title = "Predicted Human-Dog Ratio",
        subtitle = "Colombia (2005)"
    ) +
    scale_fill_continuous(limits = c(0, 28)) +
    theme_void()
ggsave('Data/1_DataProcessing/human_dog/rf/png/pred/colombia_muni_vect_prev_pred.png')
ggplot(data = colombia_muni_vect_rec_pred) +
    geom_spatvector(aes(fill = .pred), linewidth=0) +
    labs(
        fill = "Predicted",
        title = "Predicted Human-Dog Ratio",
        subtitle = "Colombia (2018)"
    ) +
    theme_void()
ggsave('Data/1_DataProcessing/human_dog/rf/png/pred/colombia_muni_vect_rec_pred.png')

ggplot(data = peru_muni_vect_prev_pred) +
    geom_spatvector(aes(fill = .pred), linewidth=0) +
    labs(
        fill = "Predicted",
        title = "Predicted Human-Dog Ratio",
        subtitle = "Peru (2007)"
    ) +
    theme_void()
ggsave('Data/1_DataProcessing/human_dog/rf/png/pred/peru_muni_vect_prev_pred.png')
ggplot(data = peru_muni_vect_rec_pred) +
    geom_spatvector(aes(fill = .pred), linewidth=0) +
    labs(
        fill = "Predicted",
        title = "Predicted Human-Dog Ratio",
        subtitle = "Peru (2017)"
    ) +
    theme_void()
ggsave('Data/1_DataProcessing/human_dog/rf/png/pred/peru_muni_vect_rec_pred.png')
