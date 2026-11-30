

test_that("refit works in parallel", {

    skip_if_quick()
    skip_on_cran()
    skip_if_not_installed("prophet")
    skip_if_not_installed("xgboost")
    skip_if_not_installed("kernlab")

    parallel_stop()
    withr::defer(parallel_stop())
    before <- backend_state()

    m4_monthly_jumbled <- timetk::m4_monthly %>%
        dplyr::arrange(dplyr::desc(date))

    data_set <- m4_monthly_jumbled

    recipe_spec <- recipes::recipe(value ~ date + id, data_set) %>%
        recipes::step_mutate(date_num = as.numeric(date)) %>%
        recipes::step_mutate(month_lbl = lubridate::month(date, label = TRUE)) %>%
        recipes::step_dummy(recipes::all_nominal(), one_hot = TRUE)

    set.seed(123)
    wflw_fit_prophet <- workflows::workflow() %>%
        workflows::add_model(
            prophet_boost(
                seasonality_yearly = FALSE,
                seasonality_weekly = FALSE,
                seasonality_daily  = FALSE
            ) %>%
                parsnip::set_engine("prophet_xgboost")) %>%
        workflows::add_recipe(recipe_spec) %>%
        fit(data_set)

    set.seed(123)
    wflw_fit_svm <- workflows::workflow() %>%
        workflows::add_model(parsnip::svm_rbf("regression") %>% parsnip::set_engine("kernlab")) %>%
        workflows::add_recipe(recipe_spec %>% recipes::update_role(date, new_role = "ID")) %>%
        fit(data_set)


    model_tbl <- fc_table(
        wflw_fit_prophet,
        wflw_fit_svm
    )

    refit_tbl <- model_tbl %>%
        fc_refit(
            data = m4_monthly_jumbled,
            control = control_refit(
                verbose   = TRUE,
                allow_par = TRUE,
                cores     = 2 # R CMD CHECK ONLY ALLOWS 2 CORES MAX
            )
        )

    expect_equal(nrow(refit_tbl), 2)

    # A failed refit leaves a NULL model with the description "NULL"
    expect_false(any(purrr::map_lgl(refit_tbl$.model, is.null)))
    expect_false(any(refit_tbl$.model_desc == "NULL"))
    expect_s3_class(refit_tbl$.model[[1]], "workflow")
    expect_s3_class(refit_tbl$.model[[2]], "workflow")

    # The refit models forecast every series
    fcast <- fc_forecast(refit_tbl, new_data = dplyr::slice_head(m4_monthly_jumbled, n = 20))
    expect_false(anyNA(fcast$.value))

    # The backend made for the call is gone afterwards
    expect_identical(backend_state(), before)

})
