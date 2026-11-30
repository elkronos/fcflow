# FORECAST PLOTS -----

# SETUP ----

# Data
m750   <- timetk::m4_monthly %>% dplyr::filter(id == "M750")
splits <- rsample::initial_time_split(m750, prop = 0.8)


# ACCURACY ----

test_that("Test fcflow Accuracy", {

    skip_on_cran()
    skip_if_not_installed("prophet")

    #

    # Model Spec
    model_fit_arima <- arima_reg() %>%
        parsnip::set_engine("auto_arima") %>%
        fit(value ~ date, rsample::training(splits))

    model_fit_prophet <- prophet_reg() %>%
        parsnip::set_engine("prophet") %>%
        fit(value ~ date, rsample::training(splits))

    model_fit_lm <- linear_reg() %>%
        parsnip::set_engine("lm") %>%
        fit(value ~ splines::ns(date, df = 5)
            + lubridate::month(date, label = TRUE),
            rsample::training(splits))

    # Model Table
    model_tbl <- fc_table(
        model_fit_arima,
        model_fit_prophet,
        model_fit_lm
    )

    calibration_tbl <- model_tbl %>%
        fc_calibrate(rsample::testing(splits))

    # Test fcflow Accuracy


    acc_tbl_1 <- calibration_tbl %>% fc_accuracy()

    acc_tbl_2 <- model_tbl %>% fc_accuracy(rsample::testing(splits))

    acc_tbl_3 <- calibration_tbl %>% fc_accuracy(rsample::training(splits))

    acc_tbl_4 <- model_tbl %>% fc_accuracy(rsample::training(splits))

    # Structure
    nms_expected <- c(".model_id", ".model_desc", ".type",
                      "mae", "mape", "mase", "smape", "rmse", "rsq")

    expect_true(all(nms_expected %in% names(acc_tbl_1)))

    # Results
    expect_false(any(is.na(acc_tbl_1$mae)))
    expect_equal(acc_tbl_1$.type, rep("Test", 3))

    expect_false(any(is.na(acc_tbl_3$mae)))
    expect_equal(acc_tbl_3$.type, c("Fitted", "Fitted", "Test"))

    # Equivalence
    expect_equal(acc_tbl_1, acc_tbl_2)

    expect_equal(acc_tbl_3, acc_tbl_4)

    # Metric set
    met_set <- yardstick::metric_set(yardstick::mae, yardstick::rmse)

    acc_tbl_5 <- calibration_tbl %>% fc_accuracy(metric_set = met_set)

    nms_expected <- c(".model_id", ".model_desc", ".type",
                      "mae", "rmse")

    expect_true(all(nms_expected %in% names(acc_tbl_5)))

    # Errors
    expect_error({
        # Missing new_data or calibration data
        model_tbl %>% fc_accuracy()
    }, "must be calibrated")



    # Modifying Default Forecast Accuracy Metric Set

    my_metric_set <- default_forecast_accuracy_metric_set(
        yardstick::metric_tweak("mase12", yardstick::mase, m = 12)
    )

    acc_tbl_6 <- calibration_tbl %>%
        fc_accuracy(
            metric_set = my_metric_set
        )

    nms_expected <- c(".model_id", ".model_desc", ".type",
                      "mae", "mape", "mase", "smape", "rmse", "rsq", "mase12")

    expect_true(all(nms_expected %in% names(acc_tbl_6)))



    # TABLES ----

    skip_if_not_installed("reactable")
    skip_if_not_installed("gt")

    accuracy_tbl <- calibration_tbl %>%
        fc_accuracy()

    # * Reactable table ----
    react <- accuracy_tbl %>%
        table_fc_accuracy()

    # * GT table ----
    gt_tab <- accuracy_tbl %>%
        table_fc_accuracy(.interactive = FALSE)



    # accuracy table, GT - Parsnip Interface

    # Structure
    expect_s3_class(gt_tab, "gt_tbl")
    expect_equal(gt_tab$`_heading`$title, "Accuracy Table")



    # accuracy table, Reactable - Parnsip Interface

    # Structure
    expect_s3_class(react, "reactable")

})









test_that("accuracy table, GT - Workflow Interface", {

    skip_on_cran()
    skip_if_not_installed("reactable")
    skip_if_not_installed("gt")

    #

    # WORKFLOW INTERFACE ----

    # Model Spec
    model_spec <- arima_reg(seasonal_period = 12) %>%
        parsnip::set_engine("auto_arima")

    # Recipe spec
    recipe_spec <- recipes::recipe(value ~ date, data = rsample::training(splits)) %>%
        recipes::step_log(value, skip = FALSE)

    # Workflow
    wflw <- workflows::workflow() %>%
        workflows::add_recipe(recipe_spec) %>%
        workflows::add_model(model_spec)

    wflw_fit <- wflw %>%
        fit(rsample::training(splits))

    accuracy_tbl <- wflw_fit %>%
        fc_calibrate(rsample::testing(splits)) %>%
        fc_accuracy()

    # * Reactable table ----
    react <- accuracy_tbl %>%
        table_fc_accuracy()

    # * GT table ----
    gt_tab <- accuracy_tbl %>%
        table_fc_accuracy(.interactive = FALSE)

    # accuracy table, GT - Workflow Interface

    # Structure
    expect_s3_class(gt_tab, "gt_tbl")
    expect_equal(gt_tab$`_heading`$title, "Accuracy Table")



    # accuracy table, Reactable - Workflow Interface

    # Structure
    expect_s3_class(react, "reactable")

})



# METRIC VALUES ----

test_that("fc_accuracy() gives the yardstick metrics of each model's calibration data", {

    train <- rsample::training(splits)
    test  <- rsample::testing(splits)

    model_tbl <- fc_table(
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            fit(value ~ as.numeric(date), data = train),
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            fit(value ~ as.numeric(date) + factor(format(date, "%m")), data = train)
    )
    calib_tbl <- fc_calibrate(model_tbl, new_data = test)
    acc_tbl   <- fc_accuracy(calib_tbl)

    expect_equal(acc_tbl$.model_id, 1:2)
    for (i in 1:2) {
        cal <- calib_tbl$.calibration_data[[i]]
        expect_equal(acc_tbl$mae[i],   yardstick::mae_vec(cal$.actual, cal$.prediction))
        expect_equal(acc_tbl$mape[i],  yardstick::mape_vec(cal$.actual, cal$.prediction))
        expect_equal(acc_tbl$mase[i],  yardstick::mase_vec(cal$.actual, cal$.prediction))
        expect_equal(acc_tbl$smape[i], yardstick::smape_vec(cal$.actual, cal$.prediction))
        expect_equal(acc_tbl$rmse[i],  yardstick::rmse_vec(cal$.actual, cal$.prediction))
        expect_equal(acc_tbl$rsq[i],   yardstick::rsq_vec(cal$.actual, cal$.prediction))
        expect_equal(acc_tbl$mae[i],   mean(abs(test$value - cal$.prediction)))
    }
    # The month model fits the seasonal series better
    expect_lt(acc_tbl$mae[2], acc_tbl$mae[1])

    # By series: the metrics of each series' rows
    panel <- dplyr::bind_rows(
        dplyr::mutate(m750, id = "a"),
        dplyr::mutate(m750, id = "b", value = 2 * value)
    )
    panel_train <- dplyr::filter(panel, date <  as.Date("2012-01-01"))
    panel_test  <- dplyr::filter(panel, date >= as.Date("2012-01-01"))

    panel_tbl <- fc_table(
        parsnip::linear_reg() %>%
            parsnip::set_engine("lm") %>%
            fit(value ~ as.numeric(date) + id, data = panel_train)
    )
    calib_panel <- fc_calibrate(panel_tbl, new_data = panel_test, id = "id")
    acc_id      <- fc_accuracy(calib_panel, acc_by_id = TRUE)

    expect_equal(acc_id$id, c("a", "b"))
    cal <- calib_panel$.calibration_data[[1]]
    for (k in c("a", "b")) {
        rows <- cal$id == k
        expect_equal(acc_id$mae[acc_id$id == k], yardstick::mae_vec(cal$.actual[rows], cal$.prediction[rows]))
        expect_equal(acc_id$rmse[acc_id$id == k], yardstick::rmse_vec(cal$.actual[rows], cal$.prediction[rows]))
        expect_equal(acc_id$mase[acc_id$id == k], yardstick::mase_vec(cal$.actual[rows], cal$.prediction[rows]))
    }
})
