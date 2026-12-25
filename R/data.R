
# M750 ----

#' Series M750 from the M4 competition
#'
#' Series 750 of the monthly data in the M4 forecasting competition.
#'
#' @format
#' A tibble with 306 rows and 3 columns:
#'
#'  - `id` Factor. Series identifier, `"M750"` in every row.
#'  - `date` Date. First day of the month, from January 1990.
#'  - `value` Numeric. Value for that month.
#'
#' @examples
#' m750
#'
#' @source
#'  - M4 Competition Website: https://www.unic.ac.cy/iff/research/forecasting/m-competitions/m4/
#'
"m750"


# M750 SPLITS ----

#' Train/test split of the M750 data
#'
#' A split of [m750] that holds out the last 2 years for testing.
#'
#' @format
#' An `rsplit` object with 282 training rows (23.5 years) and 24 testing rows
#' (2 years).
#'
#' @details
#' This code creates the split:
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

#' Cross-validation resamples of the M750 training data
#'
#' Time series cross-validation resamples of `training(m750_splits)`.
#'
#' @format
#' A `time_series_cv` object with 6 slices. Each slice tests on 24 months. The first
#' slice trains on 258 months, and each later slice ends 24 months earlier.
#'
#' @details
#' This code creates the resamples:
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
"m750_training_resamples"


# M750 MODELS ----

#' Two models trained on the M750 data
#'
#' A Model Table with an ARIMA model and an elastic net, both fitted to
#' `training(m750_splits)`.
#'
#' @format
#' A Model Table (class `fc_tbl`) with 2 rows and 3 columns:
#'
#'  - `.model_id` Integer. The model ids, 1 and 2.
#'  - `.model` List. Fitted workflows: an ARIMA model (`arima_reg()`, engine
#'    "auto_arima") on the date, and an elastic net (`linear_reg()`, engine
#'    "glmnet") on time series signature and Fourier features of the date.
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
#' To predict with the GLMNET model, install the glmnet package.
#'
#' @examples
#' m750_models
"m750_models"


