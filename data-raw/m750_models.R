# M750 MODELS ----
#
# Builds data/m750_models.rda: a Model Table with two workflows fitted to
# training(m750_splits).
#
#   1. ARIMA: arima_reg() with the auto_arima engine, on the date only.
#   2. GLMNET: an elastic net (linear_reg() with the glmnet engine) on time
#      series signature and Fourier features of the date.
#
# The dataset has no prophet model, so using it needs no prophet install.
# Predicting with the GLMNET model needs glmnet.
#
# Run from the package root with the development version loaded:
#
#   Rscript -e 'pkgload::load_all(); source("data-raw/m750_models.R")'
#
# It needs recipes, workflows, parsnip, rsample, timetk, forecast and glmnet.

library(parsnip)
library(recipes)
library(workflows)
library(rsample)
library(timetk)

train <- training(m750_splits)

# Shared recipe: time series signature and Fourier features of the date
recipe_spec <- recipe(value ~ date, data = train) %>%
    step_timeseries_signature(date) %>%
    step_rm(matches("(.iso$)|(.xts$)")) %>%
    step_normalize(matches("(index.num$)|(_year$)")) %>%
    step_dummy(all_nominal()) %>%
    step_fourier(date, K = 1, period = 12)

# Model 1: ARIMA on the date only
wflw_fit_arima <- workflow() %>%
    add_model(arima_reg() %>% set_engine("auto_arima")) %>%
    add_recipe(recipe_spec %>% step_rm(all_predictors(), -date)) %>%
    fit(train)

# Model 2: elastic net on the features, without the date
wflw_fit_glmnet <- workflow() %>%
    add_model(
        linear_reg(penalty = 4.36e-06, mixture = 0.9) %>%
            set_engine("glmnet")
    ) %>%
    add_recipe(recipe_spec %>% step_rm(date)) %>%
    fit(train)

m750_models <- fc_table(
    wflw_fit_arima,
    wflw_fit_glmnet
)

stopifnot(
    identical(m750_models$.model_desc, c("ARIMA(0,1,1)(0,1,1)[12]", "GLMNET"))
)

save(m750_models, file = "data/m750_models.rda", compress = "bzip2", version = 2)
