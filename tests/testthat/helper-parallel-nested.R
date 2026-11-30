# Fixtures shared by the parallel and nested test files

lm_table <- function(data) {
    wflw <- workflows::workflow() %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, data) %>%
                recipes::step_mutate(date_num = as.numeric(date)) %>%
                recipes::step_rm(date)
        ) %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        fit(data)
    fc_table(wflw, wflw)
}

m750_p1 <- timetk::m4_monthly %>% dplyr::filter(id == "M750")

# The foreach backend and the future plan, to check that a call leaves them
# as it found them
backend_state <- function() {
    has_future <- rlang::is_installed("future")
    list(
        dopar   = foreach::getDoParName(),
        workers = foreach::getDoParWorkers(),
        plan    = if (has_future) class(future::plan()) else NA,
        n_plan  = if (has_future) future::nbrOfWorkers() else NA
    )
}

# Run times differ between runs
drop_time <- function(x) {
    if (!is.null(x)) attr(x, "time_elapsed") <- NULL
    x
}

# NESTED FIXTURES ----

make_nested_p1 <- function(n = 30, ids = c("a", "b", "c"), length_test = 6) {
    set.seed(1)
    tidyr::crossing(
        id   = ids,
        date = seq(as.Date("2020-01-05"), by = "week", length.out = n)
    ) %>%
        dplyr::group_by(id) %>%
        dplyr::mutate(value = 100 + cumsum(stats::rnorm(dplyr::n()))) %>%
        dplyr::ungroup() %>%
        extend_timeseries(.id_var = id, .date_var = date, .length_future = length_test) %>%
        nest_timeseries(.id_var = id, .length_future = length_test) %>%
        split_nested_timeseries(.length_test = length_test)
}

lm_workflow_p1 <- function(train, date_fun = as.numeric) {
    workflows::workflow() %>%
        workflows::add_model(parsnip::linear_reg() %>% parsnip::set_engine("lm")) %>%
        workflows::add_recipe(
            recipes::recipe(value ~ date, train) %>%
                recipes::step_mutate(date_num = date_fun(date)) %>%
                recipes::step_rm(date)
        )
}
