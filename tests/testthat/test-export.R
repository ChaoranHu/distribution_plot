test_that("PNG export writes the requested single and paired plots", {
  curve <- test_curve("normal")
  main <- make_uni_plot(list(curve), "pdf", c(-4, 4), shade = c(-1, 1))
  cdf <- make_uni_plot(list(curve), "cdf", c(-4, 4), shade = c(-1, 1))

  # Shiny downloadHandler supplies a temporary path, not necessarily a .png name.
  single_file <- tempfile()
  paired_file <- tempfile()
  tryCatch({
    save_uni_plots(single_file, main)
    save_uni_plots(paired_file, main, cdf)

    expect_true(file.exists(single_file))
    expect_true(file.exists(paired_file))
    expect_gt(file.info(single_file)$size, 0)
    expect_gt(file.info(paired_file)$size, 0)

    single <- png::readPNG(single_file)
    paired <- png::readPNG(paired_file)
    expect_equal(dim(single)[1:2], c(900L, 1350L))
    expect_equal(dim(paired)[1:2], c(900L, 2400L))

    # Check that each panel contains dark marks, rather than only white space.
    # This avoids a pixel-perfect snapshot tied to fonts or graphics devices.
    ink <- function(img) {
      img[, , 1] < 0.6 & img[, , 2] < 0.6 & img[, , 3] < 0.6
    }
    single_ink <- ink(single)
    paired_ink <- ink(paired)
    expect_gt(sum(single_ink), 100)
    expect_gt(sum(paired_ink[, 1:1200]), 100)
    expect_gt(sum(paired_ink[, 1201:2400]), 100)
  }, finally = unlink(c(single_file, paired_file)))
})
