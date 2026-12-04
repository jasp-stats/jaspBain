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

  table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_bayesFactorMatrix"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, 188.681020084447, "H1", 0.00529995014629684, 1, "H2"))

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesPlots"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_adjusted-means")

  table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_descriptivesTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(60, 31.2013960944838, 35.8089751664055, 2.35084884633887, 40.4165542383273,
     "site1", 55, 27.641758853511, 32.7464871926203, 2.6045010925582,
     37.8512155317296, "site2", 64, 29.7813885881426, 34.4242544679852,
     2.36885265059203, 39.0671203478279, "site3", 43, 30.7843558713888,
     36.1867768518315, 2.75638788419395, 41.5891978322742, "site4",
     18, 21.0809083196632, 29.3456113245412, 4.21676269057439, 37.6103143294192,
     "site5", 240, 0.640463023488799, 0.898968709139919, 0.131893079510736,
     1.15747439479104, "postnumb", 240, -0.434929376787432, -0.134533883750144,
     0.153265822947141, 0.165861609287145, "prenumb"))

  table <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_mainResultsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(802.781091183232, 802.781091183232, 0.994727991237316, 0.993496946768266,
     0.993992613552061, "H1", 7.12604947602237, 4.25469976166091,
     0.00527200876268377, 0.00526548428836993, 0.00526811129761322,
     "H2", "", "", "", 0.00123756894336404, "", "Hu", "", 0.597062899433558,
     "", "", 0.000739275150325476, "Hc"))

  plotName <- results[["results"]][["bainContainer"]][["collection"]][["bainContainer_posteriorProbabilityPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_posterior-probabilities")

  table <- results[["results"]][["legendTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("site1=site2=site3=site4=site5", "H1", "(site2,site5) &lt; (site3,site1,site4)",
     "H2"))

})

