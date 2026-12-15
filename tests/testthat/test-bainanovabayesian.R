context("Bain ANOVA")

# ==================================================================================================

# library(bain)
# data("sesamesim")
# set.seed(100)
# sesamesim$site <- as.factor(sesamesim$site)
# tt <- lm(age ~ site -1, sesamesim)
# bainResult <- bain(tt,"site1 = site2 = site3 = site4 = site5;
#                         site1 < site2 < site3 < site4 < site5;
#                         site1 > site2 > site3 > site4 > site5", fraction = 1)

options <- jaspTools::analysisOptions("BainAnovaBayesian")
options$dependent <- "age"
options$fixedFactors <- "site"
options$bayesFactorMatrix <- TRUE
options$descriptives <- TRUE
options$bayesFactorPlot <- TRUE
options$descriptivesPlot <- TRUE
options$seed <- 100
options$fraction <- 1
options$model <- "site1 = site2 = site3 = site4 = site5;site1 < site2 < site3 < site4 < site5;site1 > site2 > site3 > site4 > site5"
set.seed(1)
results <- jaspTools::runAnalysis("BainAnovaBayesian", "sesame.csv", options)


test_that("Bayes Factor Matrix table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
	jaspTools::expect_snapshot_table(table, "bayes-factor-matrix")
})

test_that("Descriptives Plot matches", {
	plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesPlots"]][["data"]]
	testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
	jaspTools::expect_equal_plots(testPlot, "descriptives-plot")
})

test_that("Descriptive Statistics table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
	jaspTools::expect_snapshot_table(table, "descriptive-statistics")
})

test_that("Bain ANOVA table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "bain-anova")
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
# tt <- lm(postnumb ~ site -1, sesamesim)
# bainResult <- bain(tt,"site1 =site2=site3=site4=site5;
#               site3 < site4 < site1 < site5 < site2", fraction = 4)

options <- jaspTools::analysisOptions("BainAnovaBayesian")
options$dependent <- "postnumb"
options$fixedFactors <- "site"
options$bayesFactorMatrix <- TRUE
options$descriptives <- TRUE
options$seed <- 900
options$fraction <- 1
options$model <- "site1 = site2 = site3 = site4 = site5;site3 < site4 < site1 < site5 < site2"
set.seed(1)
results <- jaspTools::runAnalysis("BainAnovaBayesian", "sesame.csv", options)


test_that("Bayes Factor Matrix table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]]
	jaspTools::expect_snapshot_table(table, "bayes-factor-matrix-2")
})

test_that("Descriptive Statistics table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]]
	jaspTools::expect_snapshot_table(table, "descriptive-statistics-2")
})

test_that("Bain ANOVA table results match", {
	table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]]
	jaspTools::expect_snapshot_table(table, "bain-anova-2")
})

test_that("Hypothesis Legend table results match", {
	table <- results[["results"]][["legendTable"]]
	jaspTools::expect_snapshot_table(table, "hypothesis-legend-2")
})

# ==================================================================================================
