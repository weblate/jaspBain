context("Bain One Sample T-Test")

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(100)
# tt <- t_test(sesamesim$age)
# bainResult <- bain(tt,"x=51;x>51;x<51", fraction = 1)

options <- jaspTools::analysisOptions("BainTTestBayesianOneSample")
options$variables <- c("age")
options$testValue <- 51
options$descriptives <- TRUE
options$bayesFactorPlot <- TRUE
options$descriptivesPlot <- TRUE
options$hypothesis <- "equalBiggerSmaller"
options$bayesFactorType <- "BF01"
options$seed <- 100
options$fraction <- 1
set.seed(1)
results <- jaspTools::runAnalysis("BainTTestBayesianOneSample", "sesame.csv", options)


test_that("age plot matches", {
	plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesPlots"]][["collection"]][["bainContainer_descriptivesPlots_age"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "age")
})

test_that("Descriptive Statistics table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
	jaspTools::expect_snapshot_table(table, "descriptive-statistics")
})

test_that("One-sample table for age: equal, bigger, or smaller", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "one-sample-table-for-age-equal-bigger-or-smaller")
})

test_that("age plot matches", {
	plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_posteriorProbabilityPlot"]][["collection"]][["bainContainer_posteriorProbabilityPlot_age"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "age-2")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- t_test(sesamesim$postnumb)
# bainResult <- bain(tt,"x=30",fraction = 4)

test_that("One-sample table for postnumb: equal or not equal", {
	options <- jaspTools::analysisOptions("BainTTestBayesianOneSample")
	options$variables <- c("postnumb")
	options$testValue <- 30
	options$fraction <- 4
	options$hypothesis <- "equalNotEqual"
	options$bayesFactorType <- "BF01"
	options$seed <- 100
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianOneSample", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "one-sample-table-for-postnumb-equal-or-not-equal")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- t_test(sesamesim$postnumb)
# bainResult <- bain(tt,"x=30;x>30",fraction = 4)

test_that("One-sample table for postnumb: equal or bigger", {
	options <- jaspTools::analysisOptions("BainTTestBayesianOneSample")
	options$variables <- c("postnumb")
	options$testValue <- 30
	options$fraction <- 4
	options$hypothesis <- "equalBigger"
	options$bayesFactorType <- "BF01"
	options$seed <- 100
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianOneSample", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "one-sample-table-for-postnumb-equal-or-bigger")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- t_test(sesamesim$postnumb)
# bainResult <- bain(tt,"x=30;x<30", fraction = 4)

test_that("One-sample table for postnumb: equal or smaller", {
	options <- jaspTools::analysisOptions("BainTTestBayesianOneSample")
	options$variables <- c("postnumb")
	options$testValue <- 30
	options$fraction <- 4
	options$hypothesis <- "equalSmaller"
	options$bayesFactorType <- "BF01"
	options$seed <- 100
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianOneSample", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "one-sample-table-for-postnumb-equal-or-smaller")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- t_test(sesamesim$postnumb)
# bainResult <- bain(tt,"x>30;x<30", fraction = 4)

test_that("One-sample table for postnumb: bigger or smaller", {
	options <- jaspTools::analysisOptions("BainTTestBayesianOneSample")
	options$variables <- c("postnumb")
	options$testValue <- 30
	options$fraction <- 4
	options$hypothesis <- "biggerSmaller"
	options$bayesFactorType <- "BF01"
	options$seed <- 100
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianOneSample", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "one-sample-table-for-postnumb-bigger-or-smaller")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- t_test(sesamesim$postnumb)
# bainResult <- bain(tt,"x=30;x>30;x<30", fraction = 4)

test_that("One-sample table for postnumb: equal, bigger, or smaller", {
	options <- jaspTools::analysisOptions("BainTTestBayesianOneSample")
	options$variables <- c("postnumb")
	options$testValue <- 30
	options$fraction <- 4
	options$hypothesis <- "equalBiggerSmaller"
	options$bayesFactorType <- "BF01"
	options$seed <- 100
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianOneSample", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "one-sample-table-for-postnumb-equal-bigger-or-smaller")
})

# ==================================================================================================