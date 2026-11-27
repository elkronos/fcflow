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

    # A model whose orders changed in the refit gets "UPDATE: " and its new
    # description; the others keep the description in the table
    desc_before <- purrr::map_chr(updated_model_tbl$.model, get_model_description)
    desc_after  <- purrr::map_chr(refit_tbl$.model, get_model_description)
    updated     <- desc_before != desc_after

    # The non-seasonal model picks other orders on the longer data
    expect_true(all(updated[c(1, 3)]))
    expect_match(refit_tbl$.model_desc[updated], "^UPDATE: ARIMA\\(")
    expect_equal(refit_tbl$.model_desc[updated], paste0("UPDATE: ", desc_after[updated]))
    expect_equal(refit_tbl$.model_desc[!updated], updated_model_tbl$.model_desc[!updated])

})


test_that("drop_fc_model() names the Model Table class when given other data", {

    expect_error(
        drop_fc_model(mtcars, .model_id = 1),
        "object must be a Model Table (class 'fc_tbl'). Try using `fc_table()`.",
        fixed = TRUE
    )

})
