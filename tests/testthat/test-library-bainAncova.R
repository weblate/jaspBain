context("Library: bainAncova")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("BainAncovaBayesian results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "bainAncova.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspBain::BainAncovaBayesian(
          data = NULL,
          version = "0.96.3",
          bayesFactorMatrix = TRUE,
          bayesFactorPlot = TRUE,
          covariates = ~ postnumb + prenumb,
          dependent = ~ funumb,
          descriptives = TRUE,
          descriptivesPlot = TRUE,
          fixedFactors = ~ site,
          model = "site1=site2=site3=site4=site5
(site2,site5) < (site3,site1,site4)",
          seed = 900))

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "bayes-factor-matrix")

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesPlots"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_adjusted-means")

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "descriptives")

  snapshotTableNode <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "main-results")

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_posteriorProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_posterior-probabilities")

  snapshotTableNode <- results[["results"]][["legendTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "legend")

})

