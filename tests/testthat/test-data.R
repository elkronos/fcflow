# DATASETS ----

test_that("m750_models is a Model Table that keeps no old class or package names", {

    expect_s3_class(m750_models, "fc_tbl")

    # parsnip loads the packages in spec$method$libs when it predicts
    libs <- unlist(lapply(m750_models$.model, function(wflw) wflw$fit$fit$spec$method$libs))
    expect_true("fcflow" %in% libs)

    # Classes, attributes, values and namespace references, as saved
    txt <- rawToChar(serialize(m750_models, NULL, ascii = TRUE))
    expect_false(grepl("modeltime|mdl_time|mdl_forecast|mdl_nested", txt)) # rename:keep

})
