test_that("modeltime fit registrations are namespace-qualified", {
    expected_registrations <- data.frame(
        model = c(
            "adam_reg", "adam_reg",
            "arima_boost", "arima_boost",
            "arima_reg", "arima_reg",
            "exp_smoothing", "exp_smoothing", "exp_smoothing", "exp_smoothing",
            "naive_reg", "naive_reg",
            "nnetar_reg",
            "prophet_boost", "prophet_reg",
            "seasonal_reg", "seasonal_reg", "seasonal_reg",
            "temporal_hierarchy", "window_reg"
        ),
        engine = c(
            "adam", "auto_adam",
            "auto_arima_xgboost", "arima_xgboost",
            "arima", "auto_arima",
            "ets", "croston", "theta", "smooth_es",
            "naive", "snaive",
            "nnetar",
            "prophet_xgboost", "prophet",
            "tbats", "stlm_ets", "stlm_arima",
            "thief", "window_function"
        ),
        fun = c(
            "adam_fit_impl", "auto_adam_fit_impl",
            "auto_arima_xgboost_fit_impl", "arima_xgboost_fit_impl",
            "Arima_fit_impl", "auto_arima_fit_impl",
            "ets_fit_impl", "croston_fit_impl", "theta_fit_impl", "smooth_fit_impl",
            "naive_fit_impl", "snaive_fit_impl",
            "nnetar_fit_impl",
            "prophet_xgboost_fit_impl", "prophet_fit_impl",
            "tbats_fit_impl", "stlm_ets_fit_impl", "stlm_arima_fit_impl",
            "temporal_hier_fit_impl", "window_function_fit_impl"
        ),
        stringsAsFactors = FALSE
    )

    bridges_are_exported <- vapply(
        expected_registrations$fun,
        function(fun) is.function(getExportedValue("modeltime", fun)),
        logical(1)
    )
    expect_true(
        all(bridges_are_exported),
        info = paste(
            "Unexported fit bridges:",
            paste(expected_registrations$fun[!bridges_are_exported], collapse = ", ")
        )
    )

    for (i in seq_len(nrow(expected_registrations))) {
        expected <- expected_registrations[i, ]
        fit_info <- parsnip::get_fit(expected$model)
        fit_info <- fit_info[
            fit_info$engine == expected$engine & fit_info$mode == "regression",
        ]

        expect_equal(
            nrow(fit_info),
            1L,
            info = paste(expected$model, expected$engine)
        )
        expect_identical(
            fit_info$value[[1]]$func,
            c(pkg = "modeltime", fun = expected$fun),
            info = paste(expected$model, expected$engine)
        )
    }
})
