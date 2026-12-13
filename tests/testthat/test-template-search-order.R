testthat::test_that("document comparison uses the RF template when another is attached", {
  project_dir <- tempfile("rf-template-")
  attach(list(templateK40 = list(K = 1L)), name = "test:competing_template")
  actual <- tryCatch(
    compare_documents(
      sample1 = testthat::test_path("fixtures", "samples1", "w0030_s01_pWOZ_r01.png"),
      sample2 = testthat::test_path("fixtures", "samples1", "w0030_s01_pWOZ_r02.png"),
      rforest = handwriterRF::random_forest,
      project_dir = project_dir
    ),
    finally = {
      detach("test:competing_template")
      unlink(project_dir, recursive = TRUE)
    }
  )

  expected <- readRDS(testthat::test_path("fixtures", "compare", "w0030_v_w0030_score_only.rds"))
  testthat::expect_equal(actual, expected)
})
