context("Bain ANCOVA")

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(100)
# sesamesim$site <- as.factor(sesamesim$site)
# tt <- lm(age ~ site+peabody+prenumb+postnumb+funumb-1, sesamesim)
# bainResult <- bain(tt,"site1 = site2 = site3 = site4 = site5;
#                         site1 < site2 < site3 < site4 < site5;
#                         site1 > site2 > site3 > site4 > site5", fraction = 1)

options <- jaspTools::analysisOptions("BainAncovaBayesian")
options$dependent <- "age"
options$fixedFactors <- "site"
options$covariates <- c("peabody", "prenumb", "postnumb", "funumb")
options$bayesFactorMatrix <- TRUE
options$descriptives <- TRUE
options$bayesFactorPlot <- TRUE
options$descriptivesPlot <- TRUE
options$seed <- 100
options$fraction <- 1
options$model <- "site1 = site2 = site3 = site4 = site5;site1 < site2 < site3 < site4 < site5;site1 > site2 > site3 > site4 > site5"
set.seed(1)
results <- jaspTools::runAnalysis("BainAncovaBayesian", "sesame.csv", options)


test_that("Bayes Factor Matrix table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
	jaspTools::expect_snapshot_table(table, "bayes-factor-matrix")
})

test_that("Adjusted Means plot matches", {
	plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesPlots"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "adjusted-means")
})

test_that("Coefficients for Groups plus Covariates table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
	jaspTools::expect_snapshot_table(table, "coefficients-for-groups-plus-covariates")
})

test_that("Bain ANCOVA table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "bain-ancova")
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
# sesamesim$site <- as.factor(sesamesim$site)
# tt <- lm(postnumb ~ site+prenumb+funumb-1, sesamesim)
# bainResult <- bain(tt,"site1 = site2 = site3 = site4 = site5; 
#               (site1, site3, site4) < (site2, site5)", fraction = 1)

options <- jaspTools::analysisOptions("BainAncovaBayesian")
options$dependent <- "postnumb"
options$fixedFactors <- "site"
options$covariates <- c("prenumb", "funumb")
options$bayesFactorMatrix <- TRUE
options$descriptives <- TRUE
options$seed <- 900
options$fraction <- 1
options$model <- "site1 = site2 = site3 = site4 = site5;(site1, site3, site4) < (site2, site5)"
set.seed(1)
results <- jaspTools::runAnalysis("BainAncovaBayesian", "sesame.csv", options)


test_that("Bayes Factor Matrix table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
	jaspTools::expect_snapshot_table(table, "bayes-factor-matrix-2")
})

test_that("Coefficients for Groups plus Covariates table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
	jaspTools::expect_snapshot_table(table, "coefficients-for-groups-plus-covariates-2")
})

test_that("Bain ANCOVA table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "bain-ancova-2")
})

test_that("Hypothesis Legend table results match", {
	table <- results[["results"]][["legendTable"]]
	jaspTools::expect_snapshot_table(table, "hypothesis-legend-2")
})

# ==================================================================================================
