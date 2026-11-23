context("TEST DEVELOPER TOOLS - XREG TOOLS")

# CREATE XREG RECIPE ----

test_that("create_xreg_recipe: recipe with no compliant features returns a message and NULL value", {

    # Show the rate-limited message whatever ran earlier in the session
    rlang::local_options(rlib_message_verbosity = "verbose")

    # Recipe returns no features
    # - id is removed because of zero variance
    # - date is removed
    expect_message({
        null_recipe <- timetk::m4_monthly %>%
            dplyr::filter(id == "M750") %>%
            dplyr::select(-value) %>%
            create_xreg_recipe(prepare = TRUE, one_hot = TRUE)

    }, "Every external regressor is constant")

    # Return is NULL
    expect_null(null_recipe)

})

test_that("juice returns NULL and bake returns no columns when a recipe leaves no columns", {

    predictors <- timetk::m4_monthly %>%
        dplyr::filter(id == "M750") %>%
        dplyr::select(-value) %>%
        dplyr::mutate(event = 0)

    # prepare = FALSE returns the recipe, so the developer can prep it later
    xreg_recipe_spec <- create_xreg_recipe(predictors, prepare = FALSE)
    expect_s3_class(xreg_recipe_spec, "recipe")

    xreg_recipe_spec <- recipes::prep(xreg_recipe_spec)

    rlang::local_options(rlib_message_verbosity = "verbose")
    expect_message(
        juiced <- juice_xreg_recipe(xreg_recipe_spec, format = "matrix"),
        "Every external regressor is constant"
    )
    expect_null(juiced)

    # Models fitted before create_xreg_recipe() returned NULL stored recipes
    # like this one and predict with the 0-column data
    baked <- bake_xreg_recipe(xreg_recipe_spec, predictors, format = "matrix")
    expect_equal(dim(baked), c(nrow(predictors), 0L))
    expect_equal(ncol(bake_xreg_recipe(xreg_recipe_spec, predictors)), 0L)

})

test_that("create_xreg_recipe: dummy_encode = FALSE returns factors", {

    skip_on_cran()

    # Month
    predictors <- timetk::m4_monthly %>%
        dplyr::filter(id == "M750") %>%
        dplyr::select(-value) %>%
        dplyr::mutate(`month lbl` = lubridate::month(date, label = TRUE))

    xreg_recipe_spec <- create_xreg_recipe(predictors, prepare = TRUE, dummy_encode = FALSE)

    juiced <- juice_xreg_recipe(xreg_recipe_spec)

    expect_equal(ncol(juiced), 1)

    expect_s3_class(dplyr::pull(juiced), "factor")


})

test_that("create_xreg_recipe: dummy_encode = TRUE returns dummies", {

    skip_on_cran()

    # Month
    predictors <- timetk::m4_monthly %>%
        dplyr::filter(id == "M750") %>%
        dplyr::select(-value) %>%
        dplyr::mutate(`month lbl` = lubridate::month(date, label = TRUE))

    xreg_recipe_spec <- create_xreg_recipe(predictors, prepare = TRUE, dummy_encode = TRUE)

    juiced <- juice_xreg_recipe(xreg_recipe_spec)

    expect_equal(ncol(juiced), 11)

    expect_true(all(juiced %>% map(is.numeric) %>% unlist()))
})
