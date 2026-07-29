# ------------------------------------------------------------------------------------- #
#### INITIAL SET-UP ####
# ------------------------------------------------------------------------------------- #

# List of packages needed
needed_packages <- c("tidyverse",
                     "stringi",
                     "sf",
                     "caret",
                     "gridExtra",
                     "corrplot",
                     "tidymodels",
                     "workflowsets",
                     "kknn",
                     "bonsai",
                     "future"
                     )


# Loop to check, install, and load packages from CRAN
for (pkg in needed_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE, repos = "http://cran.us.r-project.org")
    library(pkg, character.only = TRUE)
  }
}

# Check if CatBoost is installed; if not, install it and its dependencies.
if (!require("catboost", quietly = TRUE)) {
  if (!require("remotes", quietly = TRUE)) {
    install.packages("remotes")
  }
  remotes::install_url(
    "https://github.com/catboost/catboost/releases/download/v1.2.7/catboost-R-Windows-1.2.7.tgz", 
    INSTALL_opts = c("--no-multiarch", "--no-test-load")
  )
}

# Download the dataset if missing
ds <- "dataset.zip"
base_url <- "https://github.com/mauroguzo/PH125.9x_cyo_project/blob/main"
raw <- "?raw=true"

if(!file.exists(ds))
  download.file(paste(base_url, ds, raw, sep="/"), ds, mode = "wb")

# Unzip dataset file
unzip(ds)

# Read dataset
raw_data <- read.csv("dataset/data.csv")
raw_data %>% head(5)

# Removal of variables that are no longer needed
rm(needed_packages, pkg, ds, base_url, raw)

# ------------------------------------------------------------------------------------- #
#### EXPLORATORY ANALYSIS ####
# ------------------------------------------------------------------------------------- #

# Check for NAs
any(is.na(raw_data))

# Remove the address column from the dataset; the location will be based on the district.
work_data <- raw_data %>% select(-address)
work_data %>% head(5)

# Function to clean text (convert to uppercase, removed accents, punctuation and spaces)
clean_text <- function(text){
  clean <- str_to_upper(text) # uppercase
  clean <- stri_trans_general(clean, "Latin-ASCII") # accents
  clean <- str_squish(clean) # spaces
  clean <- str_remove_all(clean, "[:punct:]") # punctuation
  return(clean)
}

# Clean the district column
work_data$district <- clean_text(work_data$district)
work_data %>% head(5)

# Translate property types to English
work_data$type <- work_data$type %>% 
  replace_values(
    "Studio e kitnet" ~ "STUDIO",
    "Apartamento" ~ "APARTMENT",
    "Casa em condomínio" ~ "GATED COMMUNITY HOUSE",
    "Casa" ~ "HOUSE"
    )
work_data %>% head(5)

# Convert strings to factors for machine learning
work_data$type <- as.factor(work_data$type)
work_data$district <- as.factor(work_data$district)

# Filter unusual values
work_data <- work_data %>% 
  filter(area >= 20, 
         rent < 20000, 
         !(type == "STUDIO" & bedrooms > 1), 
         !(type == "APARTMENT" & bedrooms < 1),
         !(type == "HOUSE" & bedrooms < 1)
         )

# Adding "expenses" and removing "total"
work_data <- work_data %>% mutate(expenses = total - rent) %>% select(-total)
work_data %>% head(5)

# ------------------------------------------------------------------------------------- #
#### MAPS ####
# ------------------------------------------------------------------------------------- #

# Summarize rental and property metrics by district
district_avg <- work_data %>% 
  group_by(district) %>% 
  summarize(
    n = n(), # Total count of listings per district
    avg_rent = mean(rent), 
    avg_area = mean(area), 
    avg_bed = mean(bedrooms),
    avg_gar = mean(garage)
    )

# Filter out districts with 4 or fewer observations to ensure data reliability
district_avg <- district_avg %>% filter(n > 4)

# Define relative file paths for shapefiles (base district boundaries and neighborhoods)
base <- "dataset/maps/DEINFO_DISTRITOS.shp"
district <- "dataset/maps/DEINFO_BAIRROS.shp"

# Read shapefiles into simple features (sf) spatial objects
base_map <- st_read(base)
district_map <- st_read(district)

# Rename the 'BAIRRO' column to 'district' to match data key names
district_map <- district_map %>% rename("district" = "BAIRRO")

# Remove duplicate district names, keeping only the first occurrence along with its attributes
district_map <- district_map %>% distinct(district, .keep_all = TRUE)

# Merge district average metrics with spatial neighborhood polygons
rent_avg_map <- district_map %>% left_join(district_avg, by = "district")

# Remove map features that have no matching rental data
rent_avg_map <- rent_avg_map %>% filter(!is.na(n))

# Assign Coordinate Reference Systems (CRS): 
# SIRGAS 2000 / UTM zone 23S (31983) and WGS 84 (4326)
st_crs(base_map) <- 31983
st_crs(rent_avg_map) <- 4326

# Reproject base map coordinates to standard WGS 84 (EPSG 4326)
base_map <- st_transform(base_map, crs = 4326)

# Create a data frame for the geographic center of the city (São Paulo center coordinates)
city_center <- tibble(
  local = "CENTER",
  longitude = -46.63494,
  latitude = -23.5522
)

# Convert center coordinates into a spatial sf point object with WGS 84 CRS
city_center_sf <- st_as_sf(city_center, coords = c("longitude", "latitude"), crs = 4326)

# Standardize column name by copying 'DENO' into 'DISTR' and removing 'DENO
base_map$DISTR <- base_map$DENO
base_map <- select(base_map, -DENO)

# Join non-spatial district metadata to base map geometries and filter out unmapped districts
complete_map <- base_map %>% left_join(st_drop_geometry(district_map), by = "DISTR")
complete_map <- complete_map %>% filter(!is.na(district))

# Aggregate district-level averages from neighborhood-level summary data (dropping geometry for speed)
district_avg_map <- st_drop_geometry(rent_avg_map) %>% 
  group_by(DISTR) %>% 
  summarize(
    n = sum(n), 
    avg_rent = mean(avg_rent), 
    avg_area = mean(avg_area), 
    avg_bed = mean(avg_bed),
    avg_gar = mean(avg_gar)
    )

# Merge aggregated district-level metrics back into the base spatial map
complete_map <- base_map %>% left_join(district_avg_map, by = "DISTR")

# ------------------------------------------------------------------------------------- #
#### FEATURE ENGINEERING ####
# ------------------------------------------------------------------------------------- #

# data_split stores the indices of which rows go to training and which go to testing
set.seed(2026)
data_split <- initial_split(work_data, prop = 0.8, strata = rent)

# Separate the training and test sets
train_set <- training(data_split)
test_set  <- testing(data_split)

# Cost per m² for each type
cost_m2_type <- train_set %>%
  mutate(cost_m2 = rent/area) %>% 
  group_by(type) %>%
  summarize(cost_m2_type = mean(cost_m2))

# Calculating cost per m² by district and type from training set
cost_m2_district_type <- train_set %>% 
  mutate(cost_m2 = rent/area) %>% 
  group_by(district, type) %>% 
  summarize(cost_m2_district_type = mean(cost_m2), .groups = "drop")

# Joining cost per m² on training set
train_set <- train_set %>%
  left_join(cost_m2_district_type, by = c("district","type")) %>%
  mutate(cost_m2 = cost_m2_district_type) %>%
  select(-cost_m2_district_type)


# Joining cost per m² on test set - replacing by the general cost per m² when district do not match
test_set <- test_set %>%
  left_join(cost_m2_district_type, by = c("district","type")) %>%
  left_join(cost_m2_type, by = "type") %>%
  mutate(cost_m2 = coalesce(cost_m2_district_type, cost_m2_type)) %>%
  select(- c("cost_m2_district_type", "cost_m2_type"))


# Applying the logarithmic transformation to the training and test sets
train_set <- train_set %>% mutate(rent_log = log(rent), cost_m2_log = log(cost_m2), expenses_log = log(expenses)) %>% select(-c("rent","cost_m2","expenses"))
test_set <- test_set %>% mutate(rent_log = log(rent), cost_m2_log = log(cost_m2), expenses_log = log(expenses)) %>% select(-c("rent","cost_m2","expenses"))


# Stacks the updated data frames into a single dataset to reset the indices
full_data <- bind_rows(train_set, test_set)

# Reset the index vectors for the training and test sets
train_idx <- 1:nrow(train_set)
test_idx  <- (nrow(train_set) + 1):nrow(full_data)

# Creates the rsplit object, passing the named list containing the indices.
data_split_updated <- make_splits(
  x = list(analysis = train_idx, assessment = test_idx),
  data = full_data
)

# ------------------------------------------------------------------------------------- #
### MACHINNE LEARNING ####
# ------------------------------------------------------------------------------------- #

# Configure the cross-validation blocks
set.seed(2026)
cv_folds <- vfold_cv(train_set, v = 10, strata = rent_log)

# Defining the metrics set
my_metric_set <- metric_set(mae, rmse, rsq)

##### Model 1: Linear Model #####

# Linear Model: Recipe
rec_lin <- recipe(rent_log ~ ., data = train_set) %>% 
  step_novel(all_nominal_predictors()) %>%
  step_dummy(all_nominal_predictors()) %>%
  step_nzv(all_predictors())

# Linear Model: Specification
spec_lin <- linear_reg() %>% 
  set_engine("lm")

##### Model 2: KNN #####

# KNN: Recipe
rec_knn <- recipe(rent_log ~ ., data = train_set) %>% 
  step_novel(all_nominal_predictors()) %>%
  step_dummy(all_nominal_predictors(), one_hot = TRUE) %>%
  step_nzv(all_predictors()) %>%
  step_center(all_numeric_predictors()) %>%
  step_scale(all_numeric_predictors())
  
# KNN: Specification
spec_knn <- nearest_neighbor(neighbors = tune()) %>% 
  set_engine("kknn") %>% 
  set_mode("regression")

# KNN: Tuning Grid
grid_knn <- grid_regular(neighbors(range = c(3, 21)), levels = 10)

##### Model 3: Random Forest #####

# Random Forest: Recipe
rec_rdf <- recipe(rent_log ~ ., data = train_set)

# Random Forest: Specification
spec_rdf <- rand_forest(
  mtry = tune(),
  trees = 500,
  min_n = tune()
) %>% 
  set_engine("ranger", num.threads = 1) %>% 
  set_mode("regression")

# Random Forest: Tuning Grid
grid_rdf <- grid_space_filling(
  mtry(range = c(1, 7)),
  min_n(range = c(2, 7)),
  size = 15
)

##### Model 4: XGBoost #####

# XGBoost: Recipe
rec_xgb <- recipe(rent_log ~ ., data = train_set) %>%
  step_novel(all_nominal_predictors()) %>%
  step_dummy(all_nominal_predictors()) %>%
  step_nzv(all_predictors())

# XGBoost: Specification
spec_xgb <- boost_tree(
  trees = 500,
  tree_depth = tune(), 
  min_n = tune(), 
  loss_reduction = tune(), 
  learn_rate = tune(),
) %>% 
  set_engine("xgboost", nthread = 1) %>%
  set_mode("regression")

# XGBoost: Tuning Grid
grid_xgb <- grid_space_filling(
  tree_depth(range = c(3, 8)),
  min_n(range = c(5, 30)),
  loss_reduction(range = c(-10, 1.5), trans = log10_trans()),
  learn_rate(range = c(-3, -1), trans = log10_trans()),
  size = 20
)

##### Model 5: CatBoost #####

# CatBoost: Recipe
rec_ctb <- recipe(rent_log ~ ., data = train_set)

# CatBoost: Specification
spec_ctb <- boost_tree(
  trees = 500,
  tree_depth = tune(),
  learn_rate = tune(),
  min_n = tune(),
  stop_iter = 30
) %>% 
  set_engine("catboost", thread_count = 1) %>% 
  set_mode("regression")

# CatBoost: Tuning Grid
grid_ctb <- grid_space_filling(
  tree_depth(range = c(4, 10)),
  min_n(range = c(5, 30)),
  learn_rate(range = c(-2.0, -0.5), trans = log10_trans()),
  size = 20
)

##### Model Set #####

# Creating the model set by combining the right recipe with the right model
model_set <- workflow_set(
  preproc = list(lin = rec_lin, knn = rec_knn, rdf = rec_rdf, xgb = rec_xgb, ctb = rec_ctb),
  models = list(LinearModel = spec_lin, KNN = spec_knn, RandomForest = spec_rdf, XGBoost = spec_xgb, CatBoost = spec_ctb),
  cross = FALSE # Maintains 1-to-1 alignment: linear with LinearModel (...)
)

# Inject specific grids for each ID
model_set_grid <- model_set %>%
  option_add(grid = grid_knn, id = "knn_KNN") %>%
  option_add(grid = grid_rdf, id = "rdf_RandomForest") %>%
  option_add(grid = grid_xgb, id = "xgb_XGBoost") %>%
  option_add(grid = grid_ctb, id = "ctb_CatBoost")

##### Tuning #####

# Configure R to use the maximum number of threads minus 1
plan(multisession, workers = availableCores() - 1)

# Perform tuning using the custom grids
set.seed(2026)
tuning <- model_set_grid %>%
  workflow_map(
    fn = "tune_grid",
    resamples = cv_folds,
    metrics = my_metric_set,
    verbose = TRUE
  )

# Returning to single session
plan(sequential)

# Best tuning for each model based on RMSE.
best_results <- rank_results(tuning, rank_metric = "rmse", select_best = TRUE)

# Tuning Results
tuning_summary_table <- best_results %>%
  mutate(
    sd = std_err * sqrt(n),
    metric_formatted = sprintf("%.3f (±%.3f)", mean, sd)
  ) %>%
  select(wflow_id, .metric, metric_formatted) %>%
  pivot_wider(
    names_from = .metric, 
    values_from = metric_formatted
  ) %>%
  rename(
    Model = wflow_id, 
    MAE = mae, 
    RMSE = rmse, 
    `R² (RSQ)` = rsq
  )

tuning_summary_table

# Best Workflow Id
best_wf_id <- best_results %>% 
  slice(1) %>% 
  pull(wflow_id)

print(paste("Best Workflow:", best_wf_id))

# Extracts the results and the best hyperparameters for the best workflow.
best_fit_results <- extract_workflow_set_result(tuning, id = best_wf_id)
best_hyperparams  <- select_best(best_fit_results, metric = "rmse")
best_hyperparams

# Finalize the best model
best_workflow <- extract_workflow(tuning, id = best_wf_id) %>% 
  finalize_workflow(best_hyperparams)

# Final tuning and evaluation on the test set
final_fit <- last_fit(
  best_workflow, 
  split = data_split_updated,
  metrics = my_metric_set
  )

# Final metrics
collect_metrics(final_fit)

##### Stratified Subgroup Error Analysis ####

# Calculate the raw residual (observed - predicted)
test_predictions <- augment(final_fit)


# Calculate the residual offset for Gated Community Houses
gated_offset <- test_predictions %>%
  filter(type == "GATED COMMUNITY HOUSE") %>%
  summarize(median_resid = median(.resid)) %>%
  pull(median_resid)

# Applies the offset correction
calibrated_predictions <- test_predictions %>%
  mutate(
    .pred_calibrated = if_else(type == "GATED COMMUNITY HOUSE", .pred + gated_offset, .pred),
    .resid_calibrated = rent_log - .pred_calibrated
  )

# Subgroup Metrics (Gated Community House) – Before and After Correction
subgroup_comparison <- calibrated_predictions %>%
  filter(type == "GATED COMMUNITY HOUSE") %>%
  summarize(
    bias_before = median(.resid),
    bias_after  = median(.resid_calibrated),
    rmse_before = rmse_vec(rent_log, .pred),
    rmse_after  = rmse_vec(rent_log, .pred_calibrated),
    mae_before  = mae_vec(rent_log, .pred),
    mae_after   = mae_vec(rent_log, .pred_calibrated)
  )
subgroup_comparison

# Global Metrics - Before and After
global_metrics_before <- metrics(calibrated_predictions, truth = rent_log, estimate = .pred)
global_metrics_after  <- metrics(calibrated_predictions, truth = rent_log, estimate = .pred_calibrated)

# Final table of metrics before and after the correction, including the variation.
metrics_table <- global_metrics_before %>%
  select(.metric, before = .estimate) %>%
  left_join(
    global_metrics_after %>% select(.metric, after = .estimate),
    by = ".metric"
  ) %>%
  mutate(
    Metric = toupper(.metric),
    Delta = after - before
  ) %>%
  select(
    `Metric` = Metric,
    `Baseline (Before)` = before,
    `Calibrated (After)` = after,
    `Delta` = Delta
  )
metrics_table

# Diagnosis of error on the original scale (R$)
test_predictions_real <- calibrated_predictions %>%
  mutate(
    rent_real = exp(rent_log),
    pred_real = exp(.pred),
    erro_abs_reais = abs(rent_real - pred_real)
  )

cat("Mean Absolute Error (MAE) in Reais: R$", round(mean(test_predictions_real$erro_abs_reais), 2))