skip_on_cran()
skip_if_not(
  identical(Sys.getenv("SPSURVEY_RUN_EXTRAS"), "true"),
  "set Sys.setenv(SPSURVEY_RUN_EXTRAS = 'true') before devtools::test() to run the extras suite"
)

test_that("attributable risk applies its ordered rule to pooled cells", {
  set.seed(5)
  levels_risk <- c("Poor", "Good")
  patterns <- expand.grid(rep(list(0:1), 4))[16:1, , drop = FALSE]
  pattern_names <- apply(patterns, 1, paste0, collapse = "")
  parts <- lapply(seq_len(nrow(patterns)), function(i) {
    cells <- rep(1:4, as.integer(patterns[i, ]) * c(2, 3, 5, 7))
    if (!length(cells)) cells <- NA_integer_
    cells <- rep(cells, 2)
    n <- length(cells)
    group <- unname(pattern_names[i])
    data.frame(group = group, stratum = rep(c("A", "B"), each = n / 2),
      site = seq_len(n), weight = 2, x = runif(n), y = runif(n),
      response = factor(unname(c("Poor", "Poor", "Good", "Good")[cells]), levels_risk),
      stressor = factor(unname(c("Poor", "Good", "Poor", "Good")[cells]), levels_risk))
  })
  d <- do.call(rbind, parts)
  d$site <- seq_len(nrow(d))
  d$group <- factor(d$group, levels = pattern_names)
  d$stratum <- factor(d$stratum)

  expected <- function(group) {
    rows <- d$group == group
    cells <- c(
      sum(d$weight[rows & d$response == "Poor" & d$stressor == "Poor"], na.rm = TRUE),
      sum(d$weight[rows & d$response == "Poor" & d$stressor == "Good"], na.rm = TRUE),
      sum(d$weight[rows & d$response == "Good" & d$stressor == "Poor"], na.rm = TRUE),
      sum(d$weight[rows & d$response == "Good" & d$stressor == "Good"], na.rm = TRUE))
    A <- cells[1] + cells[2]
    B <- cells[2] + cells[4]
    if (any(!is.finite(cells)) || any(cells < 0)) {
      list(row = 1L, estimate = NA_real_)
    } else if (A == 0 || B == 0) {
      list(row = 2L, estimate = NA_real_)
    } else if (cells[2] == 0) {
      list(row = 3L, estimate = 1)
    } else if (cells[1] + cells[3] == 0) {
      list(row = 4L, estimate = 0)
    } else {
      list(row = 5L, estimate = 1 - sum(cells) * cells[2] / (A * B))
    }
  }
  run <- function(path) {
    assign("warn_df", NULL, envir = .GlobalEnv)
    args <- list(dframe = d, vars_response = "response", vars_stressor = "stressor",
      subpops = "group", siteID = "site", weight = "weight", xcoord = "x", ycoord = "y",
      vartype = "SRS")
    if (path == "stratified") args$stratumID <- "stratum"
    if (path == "GREG") {
      args$formula <- ~1
      args$popsize <- c("(Intercept)" = sum(d$weight))
    }
    result <- suppressMessages(do.call(attrisk_analysis, args))
    list(result = result, warnings = get("warn_df", envir = .GlobalEnv))
  }

  paths <- c("direct", "stratified", "GREG")
  results <- stats::setNames(lapply(paths, run), paths)
  for (group in pattern_names) {
    target <- expected(group)
    for (path in names(results)) {
      result <- results[[path]]
      row <- result$result[result$result$Subpopulation == group, , drop = FALSE]
      expect_equal(nrow(row), 1L, info = paste(path, group))
      expect_equal(row$Estimate, target$estimate, tolerance = 1e-12,
        info = paste(path, group, "estimate"))
      warning_rows <- result$warnings[result$warnings$subpop == group, , drop = FALSE]
      expected_warning_count <- if (target$row == 5L) 0L else 1L
      if (path == "GREG" && group == "0000") expected_warning_count <- 2L
      expect_equal(nrow(warning_rows), expected_warning_count,
        info = paste(path, group, "warnings"))
      if (target$row < 5L) {
        expect_true(is.na(row$StdError_log), info = paste(path, group, "SE"))
        expect_true(is.na(row$MarginofError_log), info = paste(path, group, "margin"))
        expect_true(is.na(row$LCB95Pct), info = paste(path, group, "lower bound"))
        expect_true(is.na(row$UCB95Pct), info = paste(path, group, "upper bound"))
        expect_false(any(grepl("removed from the analysis", warning_rows$warning, fixed = TRUE)))
      } else {
        expect_true(is.finite(row$StdError_log), info = paste(path, group, "SE"))
        expect_equal(row$MarginofError_log, qnorm(.975) * row$StdError_log,
          tolerance = 1e-12, info = paste(path, group, "margin"))
        theta <- 1 - row$Estimate
        expect_equal(row$LCB95Pct, 1 - exp(log(theta) + row$MarginofError_log),
          tolerance = 1e-12, info = paste(path, group, "lower bound"))
        expect_equal(row$UCB95Pct, 1 - exp(log(theta) - row$MarginofError_log),
          tolerance = 1e-12, info = paste(path, group, "upper bound"))
      }
    }
  }
})

test_that("negative calibrated cells retain summaries and return NA", {
  skip_if_not(identical(Sys.getenv("SPSURVEY_RUN_EXTRAS"), "true"))
  d <- expand.grid(a = factor(c("a0", "a1")), b = factor(c("b0", "b1")), i = 1:12)
  d$weight <- 1
  d$response <- factor(ifelse(d$a == "a1", "Poor", "Good"), c("Poor", "Good"))
  d$stressor <- factor(ifelse(d$b == "b1", "Good", "Poor"), c("Poor", "Good"))
  d$stratum <- factor(d$i %% 2)
  d$x <- runif(nrow(d))
  d$y <- runif(nrow(d))
  targets <- list(a = c(a0 = 90, a1 = 10), b = c(b0 = 90, b1 = 10))
  for (stratified in c(FALSE, TRUE)) {
    assign("warn_df", NULL, envir = .GlobalEnv)
    args <- list(dframe = d, vars_response = "response", vars_stressor = "stressor",
      weight = "weight", xcoord = "x", ycoord = "y", vartype = "SRS", popsize = targets)
    if (stratified) args$stratumID <- "stratum"
    actual <- suppressMessages(do.call(attrisk_analysis, args))
    expect_true(is.na(actual$Estimate))
    expect_true(is.na(actual$StdError_log))
    expect_true(is.na(actual$MarginofError_log))
    expect_true(is.na(actual$LCB95Pct))
    expect_true(is.na(actual$UCB95Pct))
    expect_equal(actual$WeightTotal, 100)
    expect_equal(as.numeric(actual[grep("^Count_", names(actual))]), rep(12, 4))
    expect_equal(unname(as.numeric(actual[grep("^Prop_", names(actual))])),
      c(.25, -.15, .65, .25))
    warnings <- get("warn_df", envir = .GlobalEnv)
    expect_match(warnings$warning, 'response level "Poor" and stressor level "Good"')
    expect_match(warnings$warning, "negative or non-finite")
  }

  assign("warn_df", NULL, envir = .GlobalEnv)
  greg <- suppressMessages(attrisk_analysis(d, "response", "stressor",
    weight = "weight", xcoord = "x", ycoord = "y", vartype = "SRS",
    formula = ~a + b,
    popsize = c("(Intercept)" = 100, "aa1" = 10, "bb1" = 10)))
  expect_true(is.na(greg$Estimate))
  expect_true(is.na(greg$StdError_log))
  warnings <- get("warn_df", envir = .GlobalEnv)$warning
  greg_warning <- warnings[grepl("Calibrated risk cells", warnings, fixed = TRUE)]
  expect_length(greg_warning, 1L)
  expect_match(greg_warning, "Calibrated risk cells do not support")
})

test_that("the pooled stratified cells define the interior estimate and variance", {
  skip_if_not(identical(Sys.getenv("SPSURVEY_RUN_EXTRAS"), "true"))
  d <- data.frame(stratum = rep(c("H1", "H2"), each = 20),
    site = seq_len(40), weight = 1, x = runif(40), y = runif(40))
  d$response <- factor(c(rep("Poor", 6), rep("Good", 14),
    rep("Poor", 12), rep("Good", 8)), c("Poor", "Good"))
  d$stressor <- factor(c(rep("Poor", 20), rep("Good", 20)), c("Poor", "Good"))
  d$t11 <- as.numeric(d$response == "Poor" & d$stressor == "Poor")
  d$t12 <- as.numeric(d$response == "Poor" & d$stressor == "Good")
  d$t21 <- as.numeric(d$response == "Good" & d$stressor == "Poor")
  d$t22 <- as.numeric(d$response == "Good" & d$stressor == "Good")

  actual <- suppressMessages(attrisk_analysis(d, "response", "stressor",
    weight = "weight", xcoord = "x", ycoord = "y", stratumID = "stratum",
    vartype = "SRS"))
  design <- survey::svydesign(ids = ~1, strata = ~stratum, weights = ~weight, data = d)
  totals <- survey::svytotal(~t11 + t12 + t21 + t22, design)
  reference <- survey::svycontrast(totals,
    quote(log((t11 + t12 + t21 + t22) * t12 / ((t11 + t12) * (t12 + t22)))))
  expect_equal(actual$Estimate, -1 / 3, tolerance = 1e-12)
  expect_equal(actual$Estimate, 1 - exp(as.numeric(stats::coef(reference))),
    tolerance = 1e-12)
  expect_equal(actual$StdError_log, as.numeric(survey::SE(reference)),
    tolerance = 1e-10)
})

test_that("the stratified SRS attributable-risk log SE matches survey", {
  skip_if_not(identical(Sys.getenv("SPSURVEY_RUN_EXTRAS"), "true"))
  p <- sf::st_drop_geometry(NLA_PNW)
  coordinates <- sf::st_coordinates(NLA_PNW)
  p$X <- coordinates[, 1]
  p$Y <- coordinates[, 2]
  levels_risk <- c("Poor", "Good")
  set.seed(11)
  p$R <- factor(ifelse(p$NITR_COND == "Good", "Good", "Poor"), levels_risk)
  p$S <- factor(ifelse(runif(nrow(p)) < .5, "Good", "Poor"), levels_risk)
  actual <- suppressMessages(attrisk_analysis(p, "R", "S", weight = "WEIGHT",
    xcoord = "X", ycoord = "Y", stratumID = "STATE", vartype = "SRS"))
  p$t11 <- as.numeric(p$R == "Poor" & p$S == "Poor")
  p$t21 <- as.numeric(p$R == "Good" & p$S == "Poor")
  p$t12 <- as.numeric(p$R == "Poor" & p$S == "Good")
  p$t22 <- as.numeric(p$R == "Good" & p$S == "Good")
  design <- survey::svydesign(ids = ~1, strata = ~STATE, weights = ~WEIGHT, data = p)
  totals <- survey::svytotal(~t11 + t21 + t12 + t22, design)
  reference <- survey::svycontrast(totals,
    quote(log((t11 + t12 + t21 + t22) * t12 / ((t11 + t12) * (t12 + t22)))))
  expect_equal(actual$Estimate, 1 - exp(as.numeric(stats::coef(reference))), tolerance = 1e-12)
  expect_equal(actual$StdError_log, as.numeric(survey::SE(reference)), tolerance = 1e-10)
})

test_that("an observed third category uses the four selected cells for N", {
  skip_if_not(identical(Sys.getenv("SPSURVEY_RUN_EXTRAS"), "true"))
  d <- declared_category_fixture()
  d$weight <- 2
  d$response[5:8] <- "Absent"
  for (vartype in c("SRS", "Local")) {
    direct <- suppressMessages(attrisk_analysis(d, "response", "stressor",
      weight = "weight", xcoord = "x", ycoord = "y", vartype = vartype))
    greg <- suppressMessages(attrisk_analysis(d, "response", "stressor",
      weight = "weight", xcoord = "x", ycoord = "y", vartype = vartype,
      formula = ~1, popsize = c("(Intercept)" = sum(d$weight))))
    expect_equal(direct$Estimate, 0)
    expect_equal(direct$StdError_log, greg$StdError_log, tolerance = 1e-10)
    expect_equal(direct$WeightTotal, 96)
    expect_equal(greg$WeightTotal, 88)
    expect_equal(direct$nResp, 48)
  }
})

test_that("popsize scaling and redistribution use the four-cell total", {
  skip_if_not(identical(Sys.getenv("SPSURVEY_RUN_EXTRAS"), "true"))
  p <- sf::st_drop_geometry(NLA_PNW)
  xy <- sf::st_coordinates(NLA_PNW)
  p$X <- xy[, 1]
  p$Y <- xy[, 2]
  set.seed(11)
  p$response <- factor(ifelse(p$NITR_COND == "Good", "Good", "Poor"),
    c("Poor", "Good"))
  p$stressor <- factor(ifelse(runif(nrow(p)) < .5, "Good", "Poor"),
    c("Poor", "Good"))
  state_totals <- tapply(p$WEIGHT, p$STATE, sum)

  for (stratified in c(FALSE, TRUE)) {
    estimates <- vapply(c(1, 1.1, 2), function(scale) {
      args <- list(dframe = p, vars_response = "response", vars_stressor = "stressor",
        weight = "WEIGHT", xcoord = "X", ycoord = "Y", vartype = "SRS",
        popsize = list(STATE = state_totals * scale))
      if (stratified) args$stratumID <- "STATE"
      suppressMessages(do.call(attrisk_analysis, args))$Estimate
    }, numeric(1))
    expect_equal(estimates, rep(estimates[[1]], 3), tolerance = 1e-10,
      info = paste("stratified", stratified))
  }

  d <- declared_category_fixture()
  d$response <- droplevels(d$response)
  targets <- data.frame(domain = c("East", "West"), Freq = c(60, 60))
  redistributed <- suppressMessages(attrisk_analysis(d, "response", "stressor",
    subpops = "domain", All_Sites = TRUE, weight = "weight", xcoord = "x",
    ycoord = "y", vartype = "SRS", popsize = targets))
  cell_formula <- 1 - redistributed$Prop_RespPoor_StressGood /
    ((redistributed$Prop_RespPoor_StressPoor + redistributed$Prop_RespPoor_StressGood) *
      (redistributed$Prop_RespPoor_StressGood + redistributed$Prop_RespGood_StressGood))
  expect_equal(redistributed$Estimate, cell_formula, tolerance = 1e-12)
  expect_equal(setNames(redistributed$Estimate, redistributed$Subpopulation)[c("East", "West")],
    c(East = 0, West = 0), tolerance = 1e-12)
})

test_that("stratified two-stage SRS skips covariance for a pooled boundary", {
  skip_if_not(identical(Sys.getenv("SPSURVEY_RUN_EXTRAS"), "true"))
  set.seed(5)
  d <- data.frame(siteID = seq_len(160), cluster = rep(1:16, each = 10),
    weight = runif(160, 2, 4), weight1 = rep(seq(3, 6, length.out = 16), each = 10),
    xcoord = runif(160), ycoord = runif(160), xcoord1 = rep(runif(16), each = 10),
    ycoord1 = rep(runif(16), each = 10), stratum = rep(c("H1", "H2"), each = 80))
  d$domain <- factor(ifelse(d$cluster <= 5, "empty", "used"), levels = c("empty", "used"))
  d$response <- factor(ifelse(d$siteID %% 2 == 0, "Poor", "Good"), c("Poor", "Good"))
  d$stressor <- factor(ifelse(d$siteID %% 4 < 2, "Poor", "Good"), c("Poor", "Good"))
  d$response[d$domain == "empty"] <- NA
  assign("warn_df", NULL, envir = .GlobalEnv)
  actual <- suppressMessages(attrisk_analysis(d, "response", "stressor", subpops = "domain",
    siteID = "siteID", weight = "weight", clusterID = "cluster", weight1 = "weight1",
    xcoord = "xcoord", ycoord = "ycoord", xcoord1 = "xcoord1", ycoord1 = "ycoord1",
    stratumID = "stratum", vartype = "SRS"))
  empty <- actual[actual$Subpopulation == "empty", , drop = FALSE]
  used <- actual[actual$Subpopulation == "used", , drop = FALSE]
  expect_true(is.na(empty$Estimate))
  expect_true(is.na(empty$StdError_log))
  expect_true(is.finite(used$Estimate))
  expect_true(is.finite(used$StdError_log))
  expect_true(any(get("warn_df", envir = .GlobalEnv)$subpop == "empty"))
})

test_that("GREG attributable-risk boundary warnings identify the stressor", {
  skip_if_not(identical(Sys.getenv("SPSURVEY_RUN_EXTRAS"), "true"))
  p <- sf::st_drop_geometry(NLA_PNW)
  coordinates <- sf::st_coordinates(NLA_PNW)
  p$X <- coordinates[, 1]
  p$Y <- coordinates[, 2]
  levels_risk <- c("Poor", "Good")
  set.seed(11)
  p$R <- factor(ifelse(p$NITR_COND == "Good", "Good", "Poor"), levels_risk)
  p$S <- factor(ifelse(runif(nrow(p)) < .5, "Good", "Poor"), levels_risk)
  p$S3 <- p$S
  p$S3[p$URBAN == "Urban" & p$R == "Poor"] <- "Poor"

  assign("warn_df", NULL, envir = .GlobalEnv)
  result <- suppressMessages(attrisk_analysis(p, "R", c("S", "S3"),
    subpops = "URBAN", weight = "WEIGHT", xcoord = "X", ycoord = "Y",
    vartype = "SRS", formula = ~1,
    popsize = c("(Intercept)" = sum(p$WEIGHT))))
  warnings <- get("warn_df", envir = .GlobalEnv)
  boundary_warning <- warnings[warnings$subpop == "Urban" &
    grepl("attributable risk estimate is 1", warnings$warning, fixed = TRUE), , drop = FALSE]

  expect_equal(nrow(boundary_warning), 1L)
  expect_equal(boundary_warning$indicator, "R")
  expect_match(boundary_warning$warning, 'stressor "S3" level "Good"')
  expect_equal(result$Estimate[result$Subpopulation == "Urban" & result$Stressor == "S3"], 1)
})
