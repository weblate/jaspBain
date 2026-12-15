context("Bain Paired Samples T-Test")

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(100)
# tt <- t_test(sesamesim$prenumb,sesamesim$postnumb,paired = TRUE)
# bainAnalysis <- bain(tt,"difference=0;difference>0;difference<0", fraction = 1)

options <- jaspTools::analysisOptions("BainTTestBayesianPairedSamples")
options$descriptives <- TRUE
options$bayesFactorPlot <- TRUE
options$descriptivesPlot <- TRUE
options$hypothesis <- "equalBiggerSmaller"
options$bayesFactorType <- "BF01"
options$seed <- 100
options$fraction <- 1
options$pairs <- list(c("prenumb", "postnumb"))
set.seed(1)
results <- jaspTools::runAnalysis("BainTTestBayesianPairedSamples", "sesame.csv", options)


test_that("prenumb - postnumb plot matches", {
	plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesPlots"]][["collection"]][["bainContainer_descriptivesPlots_prenumb - postnumb"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "prenumb-postnumb")
})

test_that("Descriptive Statistics table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
	jaspTools::expect_snapshot_table(table, "descriptive-statistics")
})

test_that("Paired table for pre-minus-post: equal, bigger, or smaller", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "paired-table-for-pre-minus-post-equal-bigger-or-smaller")
})

test_that("prenumb - postnumb plot matches", {
	plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_posteriorProbabilityPlot"]][["collection"]][["bainContainer_posteriorProbabilityPlot_prenumb - postnumb"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "prenumb-postnumb-2")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- t_test(sesamesim$postnumb,sesamesim$prenumb,paired = TRUE)
# bainAnalysis <- bain(tt,"difference=0", fraction = 4)

test_that("Paired table for post-minus-pre: equal or not equal", {
	options <- jaspTools::analysisOptions("BainTTestBayesianPairedSamples")
	options$seed <- 900
	options$fraction <- 4
	options$hypothesis <- "equalNotEqual"
	options$bayesFactorType <- "BF01"
	options$pairs <- list(c("postnumb", "prenumb"))
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianPairedSamples", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "paired-table-for-post-minus-pre-equal-or-not-equal")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- t_test(sesamesim$postnumb,sesamesim$prenumb,paired = TRUE)
# bainAnalysis <- bain(tt,"difference=0;difference>0", fraction = 4)

test_that("Paired table for post-minus-pre: equal or bigger", {
	options <- jaspTools::analysisOptions("BainTTestBayesianPairedSamples")
	options$seed <- 900
	options$fraction <- 4
	options$hypothesis <- "equalBigger"
	options$bayesFactorType <- "BF01"
	options$pairs <- list(c("postnumb", "prenumb"))
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianPairedSamples", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "paired-table-for-post-minus-pre-equal-or-bigger")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- t_test(sesamesim$postnumb,sesamesim$prenumb,paired = TRUE)
# bainAnalysis <- bain(tt,"difference=0;difference<0", fraction = 4)

test_that("Paired table for post-minus-pre: equal or smaller", {
	options <- jaspTools::analysisOptions("BainTTestBayesianPairedSamples")
	options$seed <- 900
	options$fraction <- 4
	options$hypothesis <- "equalSmaller"
	options$bayesFactorType <- "BF01"
	options$pairs <- list(c("postnumb", "prenumb"))
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianPairedSamples", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "paired-table-for-post-minus-pre-equal-or-smaller")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- t_test(sesamesim$postnumb,sesamesim$prenumb,paired = TRUE)
# bainAnalysis <- bain(tt,"difference>0;difference<0", fraction = 4)

test_that("Paired table for post-minus-pre: bigger or smaller", {
	options <- jaspTools::analysisOptions("BainTTestBayesianPairedSamples")
	options$seed <- 900
	options$fraction <- 4
	options$hypothesis <- "biggerSmaller"
	options$bayesFactorType <- "BF01"
	options$pairs <- list(c("postnumb", "prenumb"))
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianPairedSamples", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "paired-table-for-post-minus-pre-bigger-or-smaller")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- t_test(sesamesim$postnumb,sesamesim$prenumb,paired = TRUE)
# bainAnalysis <- bain(tt,"difference=0;difference>0;difference<0", fraction = 4)

test_that("Paired table for post-minus-pre: equal, bigger, or smaller", {
	options <- jaspTools::analysisOptions("BainTTestBayesianPairedSamples")
	options$seed <- 900
	options$fraction <- 4
	options$hypothesis <- "equalBiggerSmaller"
	options$bayesFactorType <- "BF01"
	options$pairs <- list(c("postnumb", "prenumb"))
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianPairedSamples", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "paired-table-for-post-minus-pre-equal-bigger-or-smaller")
})

# ==================================================================================================