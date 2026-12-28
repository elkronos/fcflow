# ifelse() on a factor gives its codes, which then replaced the names of models

test_that("a factor .model_desc keeps its labels in forecasts and plots", {
    data  <- data.frame(date = seq(as.Date("2020-01-01"), by = "month", length.out = 48), value = 1:48 + sin(1:48))
    train <- data[1:36, ]
    lm_f  <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ date, train)
    table <- fc_table(zlm = lm_f, nv = lm_f)
    as_fct <- function(x) dplyr::mutate(x, .model_desc = factor(.model_desc, levels = rev(unique(.model_desc))))

    expected <- fc_forecast(table, new_data = data[37:48, ], actual_data = data)
    actual   <- fc_forecast(as_fct(table), new_data = data[37:48, ], actual_data = data)
    expect_identical(as.character(actual$.model_desc), expected$.model_desc)

    # One model
    actual_1 <- fc_forecast(as_fct(table)[2, ], new_data = data[37:48, ], actual_data = data)
    expect_setequal(as.character(actual_1$.model_desc), c("ACTUAL", "nv"))

    skip_if_not_installed("ggplot2")
    labels <- function(forecast) {
        plot <- plot_fc_forecast(forecast, .interactive = FALSE, .conf_interval_show = FALSE)
        levels(plot$data$.model_desc)
    }
    expect_identical(labels(as_fct(expected)), labels(expected))
    expect_setequal(labels(as_fct(expected)), c("ACTUAL", "1_zlm", "2_nv"))
})

test_that("models in a table with a factor .model_desc can be renamed and replaced", {
    data  <- data.frame(date = seq(as.Date("2020-01-01"), by = "month", length.out = 36), value = 1:36 + sin(1:36))
    lm_f  <- parsnip::linear_reg() %>% parsnip::set_engine("lm") %>% parsnip::fit(value ~ date, data)
    table <- fc_table(zlm = lm_f, nv = lm_f)
    fct   <- dplyr::mutate(table, .model_desc = factor(.model_desc))

    expect_identical(update_model_description(fct, 1, "new")$.model_desc, c("new", "nv"))
    expect_identical(update_fc_model(fct, 2, lm_f)$.model_desc, update_fc_model(table, 2, lm_f)$.model_desc)
})
