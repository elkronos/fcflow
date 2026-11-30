test_that("fc_calibrate() and fc_residuals() keep the row order of the data for every model", {

    skip_on_cran()
    skip_if_not_installed("xgboost")
    skip_if_not_installed("glmnet")

    data <- walmart_sales_weekly %>%
        dplyr::select(ID = id, date = Date, value = Weekly_Sales)


    splits <- data %>% time_series_split(assess = "3 months", cumulative = TRUE)


    rec_obj <- recipes::recipe(value ~ ., rsample::training(splits)) %>%
        recipes::step_mutate(ID = droplevels(ID)) %>%
        step_timeseries_signature(date) %>%
        recipes::step_rm(date) %>%
        recipes::step_zv(recipes::all_predictors()) %>%
        recipes::step_dummy(recipes::all_nominal_predictors(), one_hot = TRUE)



    # Workflow
    wflw_xgb <- workflows::workflow() %>%
        workflows::add_model(
            boost_tree("regression") %>% parsnip::set_engine("xgboost")
        ) %>%
        workflows::add_recipe(rec_obj) %>%
        fit(rsample::training(splits))

    wflw_glmnet <- workflows::workflow() %>%
        workflows::add_model(
            linear_reg(penalty = 1) %>%
                parsnip::set_engine("glmnet")
        ) %>%
        workflows::add_recipe(rec_obj) %>%
        fit(rsample::training(splits))


    model_tbl <- fc_table(
        wflw_xgb,
        wflw_glmnet
    )


    # Order is not changed for the training set
    calib_tbl_train <- model_tbl %>%
        fc_calibrate(
            rsample::training(splits)
        )

    for (i in seq_len(nrow(model_tbl))) {
        expect_equal(rsample::training(splits)$value, calib_tbl_train$.calibration_data[[i]]$.actual)
    }

    # fc_residuals() keeps the calibration order of each model
    resid_tbl_train <- fc_residuals(calib_tbl_train)
    for (i in seq_len(nrow(model_tbl))) {
        expect_equal(
            dplyr::filter(resid_tbl_train, .model_id == i)$.actual,
            rsample::training(splits)$value
        )
    }


    # Usage of the full data set
    # if i want to refit and than I use calibrate row order is changed
    refit_tbl <- model_tbl %>%
        fc_refit(data)

    # Calibrating on the refit data warns that the residuals are in-sample
    expect_warning(
        calib_tbl <- refit_tbl %>%
            fc_calibrate(
                data
            ),
        "fall within the data passed to fc_refit"
    )

    for (i in seq_len(nrow(model_tbl))) {
        expect_equal(data$value, calib_tbl$.calibration_data[[i]]$.actual)
    }

    resid_tbl <- suppressMessages(fc_residuals(calib_tbl))
    for (i in seq_len(nrow(model_tbl))) {
        expect_equal(dplyr::filter(resid_tbl, .model_id == i)$.actual, data$value)
    }

})
