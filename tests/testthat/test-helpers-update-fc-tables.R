# * Pluck Model Table Works ----

test_that("TEST MODEL TABLE HELPERS", {

    skip_on_cran()

    # SETUP

    # Data
    m750   <- timetk::m4_monthly %>% dplyr::filter(id == "M750")
    splits <- rsample::initial_time_split(m750, prop = 0.8)

    # Model Specs

    # This model updates
    model_spec_arima_1 <- arima_reg(seasonal_period = 1) %>%
        parsnip::set_engine("auto_arima")

    # This model does not update
    model_spec_arima_12 <- arima_reg(seasonal_period = 12) %>%
        parsnip::set_engine("auto_arima")



    # PARSNIP INTERFACE ----

    model_fit_arima_1 <- model_spec_arima_1 %>%
        fit(log(value) ~ date, data = rsample::training(splits))

    model_fit_arima_12 <- model_spec_arima_12 %>%
        fit(log(value) ~ date, data = rsample::training(splits))

    # WORKFLOW INTERFACE ----
    recipe_spec <- recipes::recipe(value ~ date, rsample::training(splits)) %>%
        recipes::step_log(value)

    workflow_fit_arima_1 <- workflows::workflow() %>%
        workflows::add_model(model_spec_arima_1) %>%
        workflows::add_recipe(recipe_spec) %>%
        fit(rsample::training(splits))

    workflow_fit_arima_12 <- workflows::workflow() %>%
        workflows::add_model(model_spec_arima_12) %>%
        workflows::add_recipe(recipe_spec) %>%
        fit(rsample::training(splits))

    # TESTS ----

    model_tbl <- fc_table(
        model_fit_arima_1,
        model_fit_arima_12,
        workflow_fit_arima_1,
        workflow_fit_arima_12
    )

    # Pluck Model

    mdl_1 <- model_tbl %>%
        pluck_fc_model(1)

    expect_s3_class(mdl_1, "model_fit")

    expect_error({
        "Hi" %>%
            pluck_fc_model(1)
    }, "no applicable method")


    # 1 - Description Updates, Automatic

    # The orders come from forecast::auto.arima() and can change with its
    # version, so check the form of the descriptions, not the orders
    expect_match(model_tbl$.model_desc, "^ARIMA\\(")
    expect_equal(model_tbl$.model_desc[1:2], model_tbl$.model_desc[3:4])
    expect_match(model_tbl$.model_desc[c(2, 4)], "\\[12\\]$")
    expect_no_match(model_tbl$.model_desc[c(1, 3)], "\\[12\\]")


    # 2 - Description Updates, Post Refit

    updated_model_tbl <- model_tbl %>%
        update_model_description(1, "ARIMA - Parsnip") %>%
        update_model_description(2, "ARIMA - Workflow")

    expected <- c(
        "ARIMA - Parsnip",
        "ARIMA - Workflow",
        model_tbl$.model_desc[3:4]
    )

    expect_equal(updated_model_tbl$.model_desc, expected)



    # Description Updates, Post Refit

    refit_tbl <- updated_model_tbl %>%
        fc_calibrate(rsample::training(splits)) %>%
        fc_refit(m750)

    # A description set with update_model_description() stays. A model with
    # an automatic description whose orders changed in the refit gets
    # "UPDATE: " and its new description; the others keep the description in
    # the table
    desc_before <- unname(purrr::map_chr(updated_model_tbl$.model, get_model_description))
    desc_after  <- unname(purrr::map_chr(refit_tbl$.model, get_model_description))
    updated     <- desc_before != desc_after

    # The non-seasonal models pick other orders on the longer data. The
    # seasonal model 4 keeps its orders only by a small margin of the
    # information criterion, so its expected description follows `updated`
    expect_true(all(updated[c(1, 3)]))
    expect_equal(refit_tbl$.model_desc[1:2], c("ARIMA - Parsnip", "ARIMA - Workflow"))
    expect_match(refit_tbl$.model_desc[3], "^UPDATE: ARIMA\\(")
    expect_equal(
        refit_tbl$.model_desc[3:4],
        ifelse(updated[3:4], paste0("UPDATE: ", desc_after[3:4]), updated_model_tbl$.model_desc[3:4])
    )
    expect_null(names(refit_tbl$.model_desc))



    # Names given in fc_table() are descriptions the user chose

    named_tbl <- fc_table(my_arima = model_fit_arima_1, model_fit_arima_1)

    expect_equal(named_tbl$.model_desc, c("my_arima", desc_before[1]))
    expect_null(names(named_tbl$.model_desc))

    refit_named <- fc_refit(named_tbl, m750)

    expect_equal(
        refit_named$.model_desc,
        c("my_arima", paste0("UPDATE: ", desc_after[1]))
    )
    expect_null(names(refit_named$.model_desc))

    # "UPDATE: " marks an automatic description, so the next refit that
    # changes the model updates it again
    refit_back <- fc_refit(refit_named, rsample::training(splits))

    expect_equal(
        refit_back$.model_desc,
        c("my_arima", paste0("UPDATE: ", desc_before[1]))
    )
    expect_null(names(refit_back$.model_desc))

    # as_fc_table() gives no names to the descriptions either
    expect_null(names(as_fc_table(list(a = model_fit_arima_1, model_fit_arima_12))$.model_desc))

})


test_that("fc_refit() keeps the workflow ids that fc_fit_workflowset() gives as descriptions", {

    skip_on_cran()
    skip_if_not_installed("workflowsets")

    m750   <- timetk::m4_monthly %>% dplyr::filter(id == "M750")
    splits <- rsample::initial_time_split(m750, prop = 0.8)

    wfsets <- workflowsets::workflow_set(
        preproc = list(base = recipes::recipe(value ~ date, rsample::training(splits))),
        models  = list(arima = arima_reg(seasonal_period = 1) %>% parsnip::set_engine("auto_arima"))
    )

    model_tbl <- fc_fit_workflowset(
        wfsets, rsample::training(splits),
        control = control_fit_workflowset(allow_par = FALSE)
    )
    expect_equal(model_tbl$.model_desc, "BASE_ARIMA")

    refit_tbl <- fc_refit(model_tbl, m750)

    # The refit picks other orders, and the description stays
    expect_false(identical(
        get_model_description(model_tbl$.model[[1]]),
        get_model_description(refit_tbl$.model[[1]])
    ))
    expect_equal(refit_tbl$.model_desc, "BASE_ARIMA")

})


test_that("fc_refit() shortens the new description of a nested model table again", {

    # fc_nested_fit() describes a model without a name by its shortened
    # description, such as "ETSMAA" for "ETS(M,A,A)". A refit that changes
    # the model gives the shortened new description, as fc_nested_refit()
    # does. A name that equals the shortened form of the new description
    # stays as it is.
    expect_equal(
        fcflow:::refit_model_desc(
            desc = c("ETSMAA", "ARIMA"),
            old  = c("ETS(M,A,A)", "ARIMA(2,1,1) WITH DRIFT"),
            new  = c("ETS(A,A,A)", "ARIMA(2,1,2) WITH DRIFT")
        ),
        c("ETSAAA", "ARIMA")
    )

    # Unchanged models keep the shortened description; names the user chose
    # and automatic descriptions follow the rules for other Model Tables
    expect_equal(
        fcflow:::refit_model_desc(
            desc = c("ETSMAA", "my_ets", "ETS(M,A,A)", NA),
            old  = c("ETS(M,A,A)", "ETS(M,A,A)", "ETS(M,A,A)", "ETS(M,A,A)"),
            new  = c("ETS(M,A,A)", "ETS(A,A,A)", "ETS(A,A,A)", "ETS(A,A,A)")
        ),
        c("ETSMAA", "my_ets", "UPDATE: ETS(A,A,A)", "UPDATE: ETS(A,A,A)")
    )

})


test_that("drop_fc_model() names the Model Table class when given other data", {

    expect_error(
        drop_fc_model(mtcars, .model_id = 1),
        "object must be a Model Table (class 'fc_tbl'). Try using `fc_table()`.",
        fixed = TRUE
    )

})


# CALIBRATED TABLES ----

test_that("table helpers on a calibrated table keep or remove the calibration as documented", {

    m750   <- timetk::m4_monthly %>% dplyr::filter(id == "M750")
    splits <- rsample::initial_time_split(m750, prop = 0.8)
    train  <- rsample::training(splits)
    test   <- rsample::testing(splits)

    lm_fit <- function(formula) {
        parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% fit(formula, data = train)
    }
    fit_trend  <- lm_fit(value ~ as.numeric(date))
    fit_month  <- lm_fit(value ~ as.numeric(date) + factor(format(date, "%m")))
    fit_spline <- lm_fit(value ~ splines::ns(as.numeric(date), df = 3))

    calib_tbl <- fc_table(fit_trend, fit_month) %>% fc_calibrate(new_data = test)
    acc_tbl   <- fc_accuracy(calib_tbl)
    fcast_tbl <- fc_forecast(calib_tbl, new_data = test, actual_data = m750)

    # drop_fc_model() keeps the ids and the calibration of the other models
    dropped <- drop_fc_model(calib_tbl, .model_id = 1)
    expect_s3_class(dropped, "fc_tbl")
    expect_equal(dropped$.model_id, 2L)
    expect_identical(dropped$.calibration_data, calib_tbl$.calibration_data[2])
    expect_equal(fc_accuracy(dropped), acc_tbl[2, ])
    expect_equal(
        fc_forecast(dropped, new_data = test, actual_data = m750),
        dplyr::filter(fcast_tbl, is.na(.model_id) | .model_id == 2),
        ignore_attr = TRUE
    )

    # update_model_description() and pluck_fc_model() leave the calibration
    renamed <- update_model_description(calib_tbl, 2, "LM - MONTH")
    expect_equal(renamed$.model_desc, c(calib_tbl$.model_desc[1], "LM - MONTH"))
    expect_identical(renamed$.calibration_data, calib_tbl$.calibration_data)
    expect_identical(pluck_fc_model(calib_tbl, 2), fit_month)

    # add_fc_model() and combine_fc_tables() remove the calibration, number
    # the models again and need fc_calibrate() before accuracy
    expect_message(
        added <- add_fc_model(calib_tbl, fit_spline),
        "Calibration data is being removed"
    )
    expect_named(added, c(".model_id", ".model", ".model_desc"))
    expect_equal(added$.model_id, 1:3)
    expect_error(fc_accuracy(added), "must be calibrated")

    expect_message(
        added_top <- add_fc_model(calib_tbl, fit_spline, location = "top"),
        "Calibration data is being removed"
    )
    expect_identical(added_top$.model[[1]], fit_spline)
    expect_equal(added_top$.model_id, 1:3)

    expect_message(
        combined <- combine_fc_tables(calib_tbl, fc_table(fit_spline)),
        "Calibration data is being removed"
    )
    expect_equal(combined, added)

    # Calibrating again gives the first two models their former accuracy
    acc_added <- fc_accuracy(fc_calibrate(added, new_data = test))
    expect_equal(acc_added[1:2, ], acc_tbl)
    expect_equal(nrow(acc_added), 3)
})
