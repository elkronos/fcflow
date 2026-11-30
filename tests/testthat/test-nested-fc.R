# FCFLOW NESTED (ITERATIVE) FORECASTING -----


# NESTED WORKFLOW ----

test_that("FCFLOW NESTED (ITERATIVE) FORECASTING", {

    skip_on_cran()
    skip_if_not_installed("xgboost")

    # SETUP

    # DATA PREP FUNCTIONS ----

    data_prep_tbl <- walmart_sales_weekly %>%
        dplyr::select(id, date = Date, value = Weekly_Sales)

    tib_1 <- data_prep_tbl %>%
        dplyr::filter(id %in% c("1_1", "1_3"))

    tib_2 <- data_prep_tbl %>%
        dplyr::filter(id %in% c("1_8")) %>%
        dplyr::slice_tail(n = 10)

    data_start_tbl <- dplyr::bind_rows(tib_1, tib_2)



    # NESTED DATA ----

    # Id 1_8 has 10 rows, too few for a 52-row test split
    expect_warning(
        nested_data_tbl <- data_start_tbl %>%

            extend_timeseries(
                .id_var        = id,
                .date_var      = date,
                .length_future = 52
            ) %>%

            # >> Can add xregs in here <<

            nest_timeseries(
                .id_var        = id,
                .length_future = 52,
                .length_actual = 52*2
            ) %>%

            split_nested_timeseries(
                .length_test = 52
            ),
        "Problem Splitting ID: 1_8"
    )
    expect_null(nested_data_tbl$.splits[[3]])


    # MODELING ----

    # * XGBoost ----

    rec_xgb <- recipes::recipe(value ~ ., extract_nested_train_split(nested_data_tbl)) %>%
        step_timeseries_signature(date) %>%
        recipes::step_rm(date) %>%
        recipes::step_zv(recipes::all_predictors()) %>%
        recipes::step_dummy(recipes::all_nominal_predictors(), one_hot = TRUE)

    wflw_xgb <- workflows::workflow() %>%
        workflows::add_model(boost_tree("regression") %>% parsnip::set_engine("xgboost")) %>%
        workflows::add_recipe(rec_xgb)

    # * Bad Model ----
    #   - Xgboost can't handle dates

    recipe_bad <- recipes::recipe(value ~ ., extract_nested_train_split(nested_data_tbl))

    wflw_bad <- workflows::workflow() %>%
        workflows::add_model(boost_tree("regression") %>% parsnip::set_engine("xgboost")) %>%
        workflows::add_recipe(recipe_bad)

    # * Prophet ----
    # rec_prophet <- recipes::recipe(value ~ date, extract_nested_train_split(nested_data_tbl))
    #
    # wflw_prophet <- workflows::workflow() %>%
    #     workflows::add_model(
    #         prophet_reg("regression", seasonality_yearly = TRUE) %>%
    #             parsnip::set_engine("prophet")
    #     ) %>%
    #     workflows::add_recipe(rec_prophet)


    # "fc_nested_fit: Good + Bad Model"

    # ** Fit ----
    expect_warning({
        nested_fc_table <- nested_data_tbl %>%
            fc_nested_fit(
                wflw_xgb,
                wflw_bad,
                # wflw_prophet,

                control = control_nested_fit(verbose = TRUE)
            )
    }, "Some models had errors")


    attrib <- attributes(nested_fc_table)

    expect_equal(attrib$fit_column, ".splits")
    expect_equal(attrib$id, "id")

    acc_tbl <- nested_fc_table %>% extract_nested_test_accuracy()

    expect_equal(nrow(acc_tbl), 6)
    expect_equal(ncol(acc_tbl), 10)

    err_tbl <- nested_fc_table %>% extract_nested_error_report()

    expect_equal(nrow(err_tbl), 4)

    fcast_tbl <- nested_fc_table %>%
        extract_nested_test_forecast()

    # fcast_tbl %>% group_by(id) %>% plot_fc_forecast()

    expect_equal(nrow(fcast_tbl), 312)
    expect_equal(ncol(fcast_tbl), 8)

    fcast_tbl <- nested_fc_table %>%
        extract_nested_test_forecast(.include_actual = FALSE)

    expect_equal(nrow(fcast_tbl), 104)
    expect_equal(ncol(fcast_tbl), 8)

    fcast_tbl <- nested_fc_table %>%
        extract_nested_test_forecast(.include_actual = FALSE, .id_subset = "1_1")

    expect_equal(nrow(fcast_tbl), 52)
    expect_equal(ncol(fcast_tbl), 8)

    # ** Select Best ----

    expect_warning(
        best_nested_fc_tbl <- nested_fc_table %>%
            fc_nested_select_best(metric = "rsq", minimize = FALSE),
        "did not have a best local model"
    )


    best_model_report <- best_nested_fc_tbl %>%
        extract_nested_best_model_report()

    expect_equal(nrow(best_model_report), 3)
    expect_equal(ncol(best_model_report), 10)

    fcast_tbl <- best_nested_fc_tbl %>%
        extract_nested_test_forecast()

    # fcast_tbl %>% group_by(id) %>% plot_fc_forecast()

    expect_equal(nrow(fcast_tbl), 312)
    expect_false(any(is.na(fcast_tbl$.model_desc)))
    expect_equal(ncol(fcast_tbl), 8)

    # ** Refit ----

    expect_warning({
        nested_fc_refit_tbl <- best_nested_fc_tbl %>%
            fc_nested_refit(
                control = control_nested_refit(verbose = TRUE)
            )
    }, "Some models had errors")

    # Only id 1_8, which has no train/test split, has no model to refit
    refit_err_tbl <- nested_fc_refit_tbl %>% extract_nested_error_report()

    expect_equal(as.character(refit_err_tbl$id), "1_8")
    expect_equal(refit_err_tbl$.stage, "fit")
    expect_match(refit_err_tbl$.error_desc, "no model to refit")

    fcast_tbl <- nested_fc_refit_tbl %>%
        extract_nested_future_forecast()

    expect_equal(nrow(fcast_tbl), 312)
    expect_equal(ncol(fcast_tbl), 8)

    # fcast_tbl %>% group_by(id) %>% plot_fc_forecast()



    # fc_nested_fit: Bad Model Only

    # ** Fit ----
    expect_warning({
        nested_fc_table <- nested_data_tbl %>%
            fc_nested_fit(
                # wflw_xgb,
                wflw_bad,

                control = control_nested_fit(verbose = TRUE)
            )
    }, "Some models had errors")


    attrib <- attributes(nested_fc_table)

    expect_equal(attrib$fit_column, ".splits")
    expect_equal(attrib$id, "id")

    acc_tbl <- nested_fc_table %>% extract_nested_test_accuracy()

    expect_equal(nrow(acc_tbl), 3)
    expect_equal(ncol(acc_tbl), 3)

    err_tbl <- nested_fc_table %>% extract_nested_error_report()

    expect_equal(nrow(err_tbl), 3)
    expect_equal(ncol(err_tbl), 5)
    expect_equal(unique(err_tbl$.stage), "fit")

    fcast_tbl <- nested_fc_table %>%
        extract_nested_test_forecast()

    # fcast_tbl %>% group_by(id) %>% plot_fc_forecast()

    expect_equal(nrow(fcast_tbl), 0)
    expect_equal(ncol(fcast_tbl), 0)

    fcast_tbl <- nested_fc_table %>%
        extract_nested_test_forecast(.include_actual = FALSE)

    expect_equal(nrow(fcast_tbl), 0)
    expect_equal(ncol(fcast_tbl), 0)

    fcast_tbl <- nested_fc_table %>%
        extract_nested_test_forecast(.include_actual = FALSE, .id_subset = "1_1")

    expect_equal(nrow(fcast_tbl), 0)
    expect_equal(ncol(fcast_tbl), 0)

    # ** Select Best ----

    expect_error({
        nested_fc_table %>%
            fc_nested_select_best(metric = "rsq", minimize = FALSE)
    }, "rsq is not detected")


    # ** Refit ----

    expect_warning({
        nested_fc_refit_tbl <- nested_fc_table %>%
            fc_nested_refit(
                control = control_nested_refit(verbose = TRUE)
            )
    }, "Some models had errors")

    # No id has a model to refit
    refit_err_tbl <- nested_fc_refit_tbl %>% extract_nested_error_report()

    expect_equal(as.character(refit_err_tbl$id), c("1_1", "1_3", "1_8"))
    expect_equal(unique(refit_err_tbl$.stage), "fit")
    expect_match(refit_err_tbl$.error_desc, "no model to refit")

    fcast_tbl <- nested_fc_refit_tbl %>%
        extract_nested_future_forecast(.include_actual = FALSE)

    expect_equal(nrow(fcast_tbl), 0)
    expect_equal(ncol(fcast_tbl), 0)

    # fcast_tbl %>%
    #     dplyr::group_by(id) %>%
    #     plot_fc_forecast()


})





