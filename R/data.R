
# M750 ----

#' The 750th Monthly Time Series used in the M4 Competition
#'
#'
#' @format
#' A `tibble` with 306 rows and 3 variables:
#'
#'  - `id` Factor. Unique series identifier
#'  - `date` Date. Timestamp information. Monthly format.
#'  - `value` Numeric. Value at the corresponding timestamp.
#'
#' @examples
#' m750
#'
#' @source
#'  - M4 Competition Website: https://www.unic.ac.cy/iff/research/forecasting/m-competitions/m4/
#'
"m750"


# M750 SPLITS ----

#' The results of train/test splitting the M750 Data
#'
#'
#' @format
#' An `rsplit` object split into approximately 23.5-years of training data
#' and 2-years of testing data
#'
#' @details
#'
#' ``` {r eval = FALSE}
#' library(timetk)
#' m750_splits <- time_series_split(m750, assess = "2 years", cumulative = TRUE)
#' ```
#'
#' @examples
#' library(rsample)
#'
#' m750_splits
#'
#' training(m750_splits)
#'
"m750_splits"

# M750 TSCV RESAMPLES ----

#' The Time Series Cross Validation Resamples the M750 Data (Training Set)
#'
#'
#' @format
#' An `time_series_cv` object with 6 slices of Time Series Cross Validation
#' resamples made on the `training(m750_splits)`
#'
#' @details
#'
#' ``` {r eval = FALSE}
#' library(timetk)
#' m750_training_resamples <- time_series_cv(
#'     data        = training(m750_splits),
#'     assess      = "2 years",
#'     skip        = "2 years",
#'     cumulative  = TRUE,
#'     slice_limit = 6
#' )
#' ```
#'
#' @examples
#' library(rsample)
#'
#' m750_training_resamples
#'
#'
#'
"m750_training_resamples"


# M750 MODELS ----

#' Two (2) Models trained on the M750 Data (Training Set)
#'
#'
#' @format
#' A Model Table (class `fc_tbl`) with 2 rows and 3 variables:
#'
#'  - `.model_id` Integer. The model ids, 1 and 2.
#'  - `.model` List. Workflows fitted to `training(m750_splits)`: an ARIMA
#'    model (`arima_reg()`, engine "auto_arima") on the date, and an elastic
#'    net (`linear_reg()`, engine "glmnet") on time series signature and
#'    Fourier features of the date.
#'  - `.model_desc` Character. `"ARIMA(0,1,1)(0,1,1)[12]"` and `"GLMNET"`.
#'
#' @details
#' The script `data-raw/m750_models.R` in the package's source repository
#' builds the table:
#'
#' ``` {r eval = FALSE}
#' m750_models <- fc_table(
#'     wflw_fit_arima,
#'     wflw_fit_glmnet
#' )
#' ```
#'
#' Predicting with the GLMNET model needs the glmnet package.
#'
#' @examples
#' m750_models
"m750_models"


