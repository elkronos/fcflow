# fc_fit_workflowset() and workflows with tune() placeholders
#
# A workflow with a parameter marked with tune() cannot be fitted. Before,
# each such model became a NULL model in the table with only a message.

fwt_data <- tibble::tibble(
    date  = seq(as.Date("2020-01-01"), by = "month", length.out = 36),
    value = round(100 + 1:36 + 3 * sin(1:36), 2)
)

fwt_recipe <- function() {
    recipes::recipe(value ~ date, fwt_data) %>%
        recipes::step_mutate(date_num = as.numeric(date)) %>%
        recipes::step_rm(date)
}

test_that("P3-5: fc_fit_workflowset() stops when a workflow has tune() placeholders", {

    skip_if_not_installed("workflowsets")

    wfsets <- workflowsets::workflow_set(
        preproc = list(rec = fwt_recipe()),
        models  = list(
            lm    = parsnip::linear_reg() %>% parsnip::set_engine("lm"),
            tuned = parsnip::linear_reg(penalty = hardhat::tune(), mixture = hardhat::tune()) %>%
                parsnip::set_engine("glmnet")
        ),
        cross = TRUE
    )

    err <- expect_error(
        fc_fit_workflowset(wfsets, fwt_data, control = control_fit_workflowset(allow_par = FALSE)),
        regexp = "tune()",
        fixed  = TRUE
    )
    msg <- conditionMessage(err)
    expect_match(msg, "rec_tuned", fixed = TRUE)
    expect_match(msg, "penalty", fixed = TRUE)
    expect_match(msg, "mixture", fixed = TRUE)
    expect_no_match(msg, "rec_lm", fixed = TRUE)
    expect_match(msg, "finalize_workflow", fixed = TRUE)
})

test_that("P3-5: a tune() placeholder in a recipe step also stops the fit", {

    skip_if_not_installed("workflowsets")

    rec_tuned <- recipes::recipe(value ~ date, fwt_data) %>%
        recipes::step_mutate(date_num = as.numeric(date)) %>%
        recipes::step_rm(date) %>%
        recipes::step_poly(date_num, degree = hardhat::tune())

    wfsets <- workflowsets::workflow_set(
        preproc = list(poly = rec_tuned),
        models  = list(lm = parsnip::linear_reg() %>% parsnip::set_engine("lm")),
        cross   = TRUE
    )

    expect_error(
        fc_fit_workflowset(wfsets, fwt_data, control = control_fit_workflowset(allow_par = FALSE)),
        regexp = "poly_lm.*degree"
    )
})

test_that("P3-5: workflows without tune() placeholders are fitted", {

    skip_if_not_installed("workflowsets")

    wfsets <- workflowsets::workflow_set(
        preproc = list(rec = fwt_recipe()),
        models  = list(lm = parsnip::linear_reg() %>% parsnip::set_engine("lm")),
        cross   = TRUE
    )

    expect_no_error(
        tbl <- fc_fit_workflowset(wfsets, fwt_data, control = control_fit_workflowset(allow_par = FALSE))
    )
    expect_s3_class(tbl, "fc_tbl")
    expect_false(is.null(tbl$.model[[1]]))
})
