# NEW FCFLOW BRIDGE ----

# Tests ----

test_that("fcflow bridge: Good Structure", {

    skip_on_cran()

    #

    lm_model <- lm(value ~ as.numeric(date) + lubridate::hour(date) + lubridate::wday(date, label = TRUE),
                   data = timetk::taylor_30_min)

    data = tibble(
        date        = timetk::taylor_30_min$date, # Important - The column name must match the modeled data
        # These are standardized names: .value, .fitted, .resid
        .actual     = timetk::taylor_30_min$value,
        .fitted     = lm_model$fitted.values %>% as.numeric(),
        .residuals  = lm_model$residuals %>% as.numeric()
    )

    bridge <- new_fc_bridge(
        class  = "lm_time_series_impl",
        models = list(model_1 = lm_model),
        data   = data,
        extras = NULL,
        desc   = NULL
    )


    # fcflow bridge: Good Structure

    expect_s3_class(bridge, "lm_time_series_impl")

    expect_s3_class(bridge$models$model_1, "lm")


    # fcflow bridge: Bad Structures

    # Class missing
    expect_error({
        new_fc_bridge(

            models = list(model_1 = lm_model),
            data   = data,
            extras = NULL
        )
    }, "'class' must be a character vector")

    # Class not a number
    expect_error({
        new_fc_bridge(
            class  = 12,
            models = list(model_1 = lm_model),
            data   = data,
            extras = NULL
        )
    }, "'class' must be a character vector")

    # models missing
    expect_error({
        new_fc_bridge(
            class  = "lm_time_series_impl",

            data   = data,
            extras = NULL
        )
    }, "'models' is missing")

    # Bad model names
    expect_error({
        new_fc_bridge(
            class  = "lm_time_series_impl",
            models = list("lm" = lm_model),
            data   = data,
            extras = NULL
        )
    }, "'models' has missing or bad list names")

    # Missing data
    expect_error({
        new_fc_bridge(
            class  = "lm_time_series_impl",
            models = list("model_1" = lm_model),

            extras = NULL
        )
    }, "'data' is missing")

    # data not formatted correctly
    expect_error({
        new_fc_bridge(
            class  = "lm_time_series_impl",
            models = list("model_1" = lm_model),
            data   = tibble(target = "black"),
            extras = NULL
        )
    }, "'data' does not have 4 columns")

    # data: 4 columns but bad column name detected
    expect_error({
        new_fc_bridge(
            class  = "lm_time_series_impl",
            models = list("model_1" = lm_model),
            data   = tibble(
                date = 1,
                .value = 2,
                .resid = 3,
                bad_column_name = 4
            ),
            extras = NULL
        )
    }, "Column names don't contain")

    # extras not a list
    expect_error({
        new_fc_bridge(
            class  = "lm_time_series_impl",
            models = list("model_1" = lm_model),
            data   = data,
            extras = 1
        )
    }, "'extras' should be a list")

    # desc not a character
    expect_error({
        new_fc_bridge(
            class  = "lm_time_series_impl",
            models = list("model_1" = lm_model),
            data   = data,
            extras = NULL,
            desc   = 1
        )
    }, "'desc' is not of class character")

    # desc not length 1
    expect_error({
        new_fc_bridge(
            class  = "lm_time_series_impl",
            models = list("model_1" = lm_model),
            data   = data,
            extras = NULL,
            desc   = c("a", "b")
        )
    }, "'desc' length is not 1")


})


