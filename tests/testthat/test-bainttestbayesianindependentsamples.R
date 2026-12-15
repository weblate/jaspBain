context("Bain Independent Samples T-Test")

# ==================================================================================================

# library(bain)
# data("sesamesim")
# x <-sesamesim$age[which(sesamesim$sex==1)]
# y <-sesamesim$age[which(sesamesim$sex==2)]
# set.seed(100)
# tt <- t_test(x,y,paired = FALSE, var.equal = FALSE)
# bainResult <- bain(tt,"x=y;x>y;x<y", fraction = 1)

options <- jaspTools::analysisOptions("BainTTestBayesianIndependentSamples")
options$variables <- c("age")
options$groupingVariable <- "sex"
options$descriptives <- TRUE
options$bayesFactorPlot <- TRUE
options$descriptivesPlot <- TRUE
options$hypothesis <- "equalBiggerSmaller"
options$bayesFactorType <- "BF01"
options$seed <- 100
options$fraction <- 1
set.seed(1)
results <- jaspTools::runAnalysis("BainTTestBayesianIndependentSamples", "sesame.csv", options)


test_that("age plot matches", {
	plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesPlots"]][["collection"]][["bainContainer_descriptivesPlots_age"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "age")
})

test_that("Descriptive Statistics table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
	jaspTools::expect_snapshot_table(table, "descriptive-statistics")
})

test_that("Welch table for age: equal, bigger, or smaller", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "welch-table-for-age-equal-bigger-or-smaller")
})

test_that("age plot matches", {
	plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_posteriorProbabilityPlot"]][["collection"]][["bainContainer_posteriorProbabilityPlot_age"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "age-2")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# x <-sesamesim$postnumb[which(sesamesim$sex==1)]
# y <-sesamesim$postnumb[which(sesamesim$sex==2)]
# set.seed(900)
# tt <- t_test(x,y,paired = FALSE, var.equal = FALSE)
# bainResult <- bain(tt,"x=y",fraction = 4)

options <- jaspTools::analysisOptions("BainTTestBayesianIndependentSamples")
options$variables <- c("postnumb")
options$groupingVariable <- "sex"
options$seed <- 900
options$fraction <- 4
options$descriptives <- TRUE
options$hypothesis <- "equalNotEqual"
options$bayesFactorType <- "BF01"
set.seed(1)
results <- jaspTools::runAnalysis("BainTTestBayesianIndependentSamples", "sesame.csv", options)


test_that("Descriptive Statistics table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
	jaspTools::expect_snapshot_table(table, "descriptive-statistics-2")
})

test_that("Welch table for postnumb: equal or not equal", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "welch-table-for-postnumb-equal-or-not-equal")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# x <-sesamesim$postnumb[which(sesamesim$sex==1)]
# y <-sesamesim$postnumb[which(sesamesim$sex==2)]
# set.seed(900)
# tt <- t_test(x,y,paired = FALSE, var.equal = FALSE)
# bainResult <- bain(tt,"x=y;x>y", fraction = 4)

test_that("Welch table for postnumb: equal or bigger", {
	options <- jaspTools::analysisOptions("BainTTestBayesianIndependentSamples")
	options$variables <- c("postnumb")
	options$groupingVariable <- "sex"
	options$seed <- 900
	options$fraction <- 4
	options$hypothesis <- "equalBigger"
	options$bayesFactorType <- "BF01"
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianIndependentSamples", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "welch-table-for-postnumb-equal-or-bigger")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# x <-sesamesim$postnumb[which(sesamesim$sex==1)]
# y <-sesamesim$postnumb[which(sesamesim$sex==2)]
# set.seed(900)
# tt <- t_test(x,y,paired = FALSE, var.equal = FALSE)
# bainResult <- bain(tt,"x=y;x<y", fraction = 4)

test_that("Welch table for postnumb: equal or smaller", {
	options <- jaspTools::analysisOptions("BainTTestBayesianIndependentSamples")
	options$variables <- c("postnumb")
	options$groupingVariable <- "sex"
	options$seed <- 900
	options$fraction <- 4
	options$hypothesis <- "equalSmaller"
	options$bayesFactorType <- "BF01"
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianIndependentSamples", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "welch-table-for-postnumb-equal-or-smaller")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# x <-sesamesim$postnumb[which(sesamesim$sex==1)]
# y <-sesamesim$postnumb[which(sesamesim$sex==2)]
# set.seed(900)
# tt <- t_test(x,y,paired = FALSE, var.equal = FALSE)
# bainResult <- bain(tt,"x>y;x<y", fraction = 4)

test_that("Welch table for postnumb: bigger or smaller", {
	options <- jaspTools::analysisOptions("BainTTestBayesianIndependentSamples")
	options$variables <- c("postnumb")
	options$groupingVariable <- "sex"
	options$seed <- 900
	options$fraction <- 4
	options$hypothesis <- "biggerSmaller"
	options$bayesFactorType <- "BF01"
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianIndependentSamples", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "welch-table-for-postnumb-bigger-or-smaller")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# x <-sesamesim$postnumb[which(sesamesim$sex==1)]
# y <-sesamesim$postnumb[which(sesamesim$sex==2)]
# set.seed(900)
# tt <- t_test(x,y,paired = FALSE, var.equal = FALSE)
# bainResult <- bain(tt,"x=y;x>y;x<y", fraction = 4)

test_that("Welch table for postnumb: equal, bigger, or smaller", {
	options <- jaspTools::analysisOptions("BainTTestBayesianIndependentSamples")
	options$variables <- list("postnumb")
	options$groupingVariable <- "sex"
	options$seed <- 900
	options$fraction <- 4
	options$hypothesis <- "equalBiggerSmaller"
	options$bayesFactorType <- "BF01"
	set.seed(1)
	results <- jaspTools::runAnalysis("BainTTestBayesianIndependentSamples", "sesame.csv", options)
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "welch-table-for-postnumb-equal-bigger-or-smaller")
})

# ==================================================================================================