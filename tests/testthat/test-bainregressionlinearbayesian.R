context("Bain Linear Regression")

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(100)
# tt <- lm(age ~ peabody + prenumb + postnumb + funumb, sesamesim)
# bainResult <- bain(tt,"peabody < 0 & prenumb > 0;peabody = 0 & postnumb = 0;postnumb > 0 & funumb > 0",
#                standardize = FALSE, fraction = 1)

options <- jaspTools::analysisOptions("BainRegressionLinearBayesian")
options$dependent <- "age"
options$covariates <- c("peabody", "prenumb", "postnumb", "funumb")
options$bayesFactorMatrix <- TRUE
options$descriptives <- TRUE
options$bayesFactorPlot <- TRUE
options$seed <- 100
options$fraction <- 1
options$model <- "peabody < 0 & prenumb > 0;peabody = 0 & postnumb = 0;postnumb > 0 & funumb > 0"
set.seed(1)
results <- jaspTools::runAnalysis("BainRegressionLinearBayesian", "sesame.csv", options)


test_that("Bayes Factor Matrix table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
	jaspTools::expect_snapshot_table(table, "bayes-factor-matrix")
})

test_that("Coefficients for Parameters table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
	jaspTools::expect_snapshot_table(table, "coefficients-for-parameters")
})

test_that("Bain Linear Regression table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "bain-linear-regression")
})

test_that("Posterior Probabilities plot matches", {
	plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_posteriorProbabilityPlot"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "posterior-probabilities")
})

test_that("Hypothesis Legend table results match", {
	table <- results[["results"]][["legendTable"]]
	jaspTools::expect_snapshot_table(table, "hypothesis-legend")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- lm(postnumb ~ prenumb + funumb + peabody, sesamesim)
# bainResult <- bain(tt,"prenumb = funumb = peabody = 0;prenumb > 0 & funumb > 0 & peabody > 0 ",
#                standardize = FALSE, fraction = 2)

options <- jaspTools::analysisOptions("BainRegressionLinearBayesian")
options$dependent <- "postnumb"
options$covariates <- c("prenumb", "funumb", "peabody")
options$bayesFactorMatrix <- TRUE
options$descriptives <- TRUE
options$seed <- 900
options$fraction <- 2
options$model <- "prenumb = funumb = peabody = 0;prenumb > 0 & funumb > 0 & peabody > 0"
set.seed(1)
results <- jaspTools::runAnalysis("BainRegressionLinearBayesian", "sesame.csv", options)


test_that("Bayes Factor Matrix table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
	jaspTools::expect_snapshot_table(table, "bayes-factor-matrix-2")
})

test_that("Coefficients for Parameters table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
	jaspTools::expect_snapshot_table(table, "coefficients-for-parameters-2")
})

test_that("Bain Linear Regression table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "bain-linear-regression-2")
})

test_that("Hypothesis Legend table results match", {
	table <- results[["results"]][["legendTable"]]
	jaspTools::expect_snapshot_table(table, "hypothesis-legend-2")
})

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(900)
# tt <- lm(postnumb ~ prenumb + funumb + peabody, sesamesim)
# bainResult <- bain(tt,"prenumb = funumb = peabody = 0;prenumb > 0 & funumb > 0 & peabody > 0 ",
#                standardize = TRUE, fraction = 3)

options <- jaspTools::analysisOptions("BainRegressionLinearBayesian")
options$dependent <- "postnumb"
options$covariates <- c("prenumb", "funumb", "peabody")
options$bayesFactorMatrix <- TRUE
options$descriptives <- TRUE
options$seed <- 900
options$fraction <- 3
options$standardized <- TRUE
options$model <- "prenumb = funumb = peabody = 0;prenumb > 0 & funumb > 0 & peabody > 0"
set.seed(1)
results <- jaspTools::runAnalysis("BainRegressionLinearBayesian", "sesame.csv", options)


test_that("Bayes Factor Matrix table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
	jaspTools::expect_snapshot_table(table, "bayes-factor-matrix-3")
})

test_that("Coefficients for Parameters table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
	jaspTools::expect_snapshot_table(table, "coefficients-for-parameters-3")
})

test_that("Bain Linear Regression table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "bain-linear-regression-3")
})

test_that("Hypothesis Legend table results match", {
	table <- results[["results"]][["legendTable"]]
	jaspTools::expect_snapshot_table(table, "hypothesis-legend-3")
})

# ==================================================================================================
