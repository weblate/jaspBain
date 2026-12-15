context("Library: bainPairedSamples")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("BainTTestBayesianPairedSamples results match", {

  # Load from JASP example file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "bainPairedSamples.jasp")
  opts <- jaspTools::analysisOptions(jaspFile)
  dataset <- jaspTools::extractDatasetFromJASPFile(jaspFile)

  # Run analysis
  set.seed(1)
  results <- jaspTools::runAnalysis("BainTTestBayesianPairedSamples", dataset, opts)

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesPlots"]][["collection"]][["bainContainer_descriptivesPlots_postnumb - prenumb"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_postnumb-prenumb")

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "descriptives")

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "main-results")

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_posteriorProbabilityPlot"]][["collection"]][["bainContainer_posteriorProbabilityPlot_postnumb - prenumb"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_postnumb-prenumb")

})

