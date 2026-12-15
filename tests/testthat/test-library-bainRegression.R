context("Library: bainRegression")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("BainRegressionLinearBayesian results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "bainRegression.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspBain::BainRegressionLinearBayesian(
          data = NULL,
          version = "0.96.3",
          bayesFactorMatrix = TRUE,
          bayesFactorPlot = TRUE,
          covariates = ~ prenumb + postnumb,
          dependent = ~ funumb,
          descriptives = TRUE,
          model = "prenumb = postnumb = 0
postnumb > prenumb > 0",
          seed = 100,
          standardized = TRUE))

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "bayes-factor-matrix")

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "descriptives")

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "main-results")

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_posteriorProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_posterior-probabilities")

  snapshotTableNode <- results[["results"]][["legendTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "legend")

})

