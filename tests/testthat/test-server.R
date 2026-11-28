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
