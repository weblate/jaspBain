context("Library: bainSem")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

# These are the same two fits covered in test-bainsembayesian.R.
semTolerance <- list(rtol = 1e-7)

test_that("BainSemBayesian (analysis 1) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "bainSem.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[1]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("BainSemBayesian", dataset, opts)

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-bayes-factor-matrix")

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-descriptives",
                                  columns = list(se = semTolerance))

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-main-results",
                                  columns = list(BF = semTolerance, BFu = semTolerance,
                                                 PMP2 = semTolerance, PMP3 = semTolerance))

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_pathDiagram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_path-diagram")

  snapshotTableNode <- results[["results"]][["legendTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-1-legend")

})

test_that("BainSemBayesian (analysis 2) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "bainSem.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[2]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("BainSemBayesian", dataset, opts)

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-bayes-factor-matrix",
                                  columns = list(H1 = semTolerance, H2 = semTolerance, H3 = semTolerance))

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-descriptives",
                                  columns = list(se = semTolerance))

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-main-results",
                                  columns = list(BF = semTolerance, BFu = semTolerance,
                                                 PMP1 = semTolerance, PMP2 = semTolerance, PMP3 = semTolerance))

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_pathDiagram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-2_figure-1_path-diagram")

  snapshotTableNode <- results[["results"]][["legendTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-2-legend")

})

test_that("BainSemBayesian (analysis 3) results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "bainSem.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)[[3]]
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("BainSemBayesian", dataset, opts)

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-bayes-factor-matrix")

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-descriptives",
                                   columns = list(se = list(rtol = 2e-8), lowerCI = list(rtol = 4e-8)))

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-main-results",
                                   columns = list(BF = list(rtol = 1.5e-8), BFu = list(rtol = 1.5e-8)))

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_pathDiagram"]][["collection"]][["bainContainer_pathDiagram_pathDiagram1"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-1_group-1")

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_pathDiagram"]][["collection"]][["bainContainer_pathDiagram_pathDiagram2"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-3_figure-2_group-2")

  snapshotTableNode <- results[["results"]][["legendTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "analysis-3-legend")

})

