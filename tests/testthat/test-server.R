test_that("the bivariate display ceiling leaves the density used by Plotly intact", {
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    session$setInputs(bv_dist = "bvn", b_bvn_mu1 = 0, b_bvn_mu2 = 0,
                      b_bvn_s1 = 1, b_bvn_s2 = 1, b_bvn_rho = 0.5, bv_axes = "fixed",
                      bv_x1min = -3, bv_x1max = 3, bv_x2min = -3, bv_x2max = 3,
                      bv_zmax = 0.05, bv_n = 81)
    rendered <- bv_data()
    expect_equal(rendered$zmax, 0.05)
    expect_equal(rendered$grids[[1]]$z[41, 41], 1 / (2 * pi * sqrt(0.75)))
  })
})

test_that("pinning keeps the live overlays and invalid parameters keep valid pins visible", {
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    session$setInputs(dist = "normal", u_normal_mu = 0, u_normal_sigma = 1,
                      view = "pdf", shade_on = TRUE, shade_a = -1, shade_b = 1,
                      sample_on = TRUE, sample_n = 100)
    before <- sample_vals()
    session$setInputs(pin = 1)
    expect_length(curves(), 1)
    expect_true(curves()[[1]]$live)
    expect_equal(curves()[[1]]$colour, "#0072B2")
    expect_identical(sample_vals(), before)
    geoms <- vapply(main_plot()$layers, function(layer) class(layer$geom)[1], "")
    expect_true(all(c("GeomArea", "GeomRect") %in% geoms))

    session$setInputs(pin = 2)
    expect_length(pins(), 1)
    session$setInputs(u_normal_mu = 2)
    expect_equal(vapply(curves(), `[[`, TRUE, "live"), c(FALSE, TRUE))

    session$setInputs(dist = "uniform", u_uniform_a = 2, u_uniform_b = 1)
    expect_match(param_error(), "lower bound")
    expect_length(curves(), 1)
    expect_false(curves()[[1]]$live)
    expect_null(sample_vals())
    expect_s3_class(main_plot(), "ggplot")
  })
})

test_that("a selected bivariate surface stays active after pinning", {
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    session$setInputs(bv_dist = "bvn", b_bvn_mu1 = 0, b_bvn_mu2 = 0,
                      b_bvn_s1 = 1, b_bvn_s2 = 1, b_bvn_rho = 0.5)
    session$setInputs(bv_pin = 1)
    expect_length(bv_surfaces(), 1)
    expect_true(bv_surfaces()[[1]]$live)
    session$setInputs(b_bvn_rho = -0.5)
    expect_equal(vapply(bv_surfaces(), `[[`, TRUE, "live"), c(FALSE, TRUE))
  })
})

test_that("sample-value and quantile axes preserve separate settings", {
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    session$setInputs(dist = "normal", u_normal_mu = 0, u_normal_sigma = 1,
                      view = "both", x_mode = "fixed", x_min = -3, x_max = 4,
                      y_pdf_mode = "fixed", y_pdf_min = 0, y_pdf_max = 0.7,
                      y_cdf_mode = "fixed", y_cdf_min = 0.1, y_cdf_max = 0.9)
    expect_equal(plot_limits(main_plot()), list(x = c(-3, 4), y = c(0, 0.7)))
    expect_equal(plot_limits(cdf_plot()), list(x = c(-3, 4), y = c(0.1, 0.9)))

    session$setInputs(view = "quantile")
    expect_equal(plot_limits(main_plot())$x, c(0, 1))
    session$setInputs(u_mode = "fixed", u_min = 0.25, u_max = 0.75,
                      y_quantile_mode = "fixed", y_quantile_min = -1.5, y_quantile_max = 1.5)
    expect_equal(plot_limits(main_plot()), list(x = c(0.25, 0.75), y = c(-1.5, 1.5)))
    session$setInputs(u_min = -0.1)
    expect_error(main_plot(), "between 0 and 1")
    session$setInputs(view = "cdf")
    expect_equal(plot_limits(main_plot()), list(x = c(-3, 4), y = c(0.1, 0.9)))
  })
})
