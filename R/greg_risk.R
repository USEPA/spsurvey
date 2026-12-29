attrisk_boundary <- function(cells) {
  names(cells) <- c("t11", "t12", "t21", "t22")
  invalid <- !is.finite(cells) | cells < 0
  if (any(invalid)) {
    return(list(row = 1L, proceed = FALSE, estimate = NA_real_,
      invalid = which(invalid), missing = character()))
  }

  response_poor <- cells["t11"] + cells["t12"]
  stressor_good <- cells["t12"] + cells["t22"]
  missing <- c(if (response_poor == 0) "response_poor",
    if (stressor_good == 0) "stressor_good")
  if (length(missing)) {
    return(list(row = 2L, proceed = FALSE, estimate = NA_real_,
      invalid = integer(), missing = missing))
  }
  if (cells["t12"] == 0) {
    return(list(row = 3L, proceed = FALSE, estimate = 1,
      invalid = integer(), missing = character()))
  }
  if (cells["t11"] + cells["t21"] == 0) {
    return(list(row = 4L, proceed = FALSE, estimate = 0,
      invalid = integer(), missing = character()))
  }

  list(row = 5L, proceed = TRUE, estimate = NA_real_,
    invalid = integer(), missing = character())
}

attrisk_boundary_warning <- function(boundary, response_levels, stressor_levels,
                                     stressor_name = NULL) {
  action_na <- "The attributable risk estimate and its uncertainty were set to NA.\n"
  stressor_label <- function(level) {
    name <- if (is.null(stressor_name)) "" else paste0(' "', stressor_name, '"')
    paste0("stressor", name, ' level "', level, '"')
  }
  if (boundary$row == 1L) {
    cell_labels <- c(
      paste0('response level "', response_levels[1], '" and stressor level "', stressor_levels[1], '"'),
      paste0('response level "', response_levels[1], '" and stressor level "', stressor_levels[2], '"'),
      paste0('response level "', response_levels[2], '" and stressor level "', stressor_levels[1], '"'),
      paste0('response level "', response_levels[2], '" and stressor level "', stressor_levels[2], '"'))
    affected <- cell_labels[boundary$invalid]
    noun <- if (length(affected) == 1L) "cell total" else "cell totals"
    verb <- if (length(affected) == 1L) "is" else "are"
    warning <- paste0("The estimated ", noun, " for ", paste(affected, collapse = "; "),
      " ", verb, " negative or non-finite.\n")
    return(list(warning = warning, action = action_na))
  }

  if (boundary$row == 2L) {
    missing <- character()
    if ("response_poor" %in% boundary$missing) {
      missing <- c(missing, paste0('response level "', response_levels[1], '"'))
    }
    if ("stressor_good" %in% boundary$missing) {
      missing <- c(missing, stressor_label(stressor_levels[2]))
    }
    noun <- if (length(missing) == 1L) "total" else "totals"
    verb <- if (length(missing) == 1L) "is" else "are"
    warning <- paste0("The estimated ", noun, " for ", paste(missing, collapse = " and "),
      " ", verb, " zero, so the attributable risk estimate is undefined.\n")
    return(list(warning = warning, action = action_na))
  }

  if (boundary$row == 3L) {
    warning <- paste0("The estimated cell total for response level \"", response_levels[1],
      "\" and ", stressor_label(stressor_levels[2]),
      " is zero; the attributable risk estimate is 1, but its uncertainty cannot be calculated.\n")
    action <- "The estimate is 1; its standard error and confidence bounds were set to NA.\n"
    return(list(warning = warning, action = action))
  }

  warning <- paste0("The estimated total for ", stressor_label(stressor_levels[1]),
    " is zero; the attributable risk estimate is 0, but its uncertainty cannot be calculated.\n")
  action <- "The estimate is 0; its standard error and confidence bounds were set to NA.\n"
  list(warning = warning, action = action)
}

attrisk_log_gradient <- function(cells) {
  # Input is in GREG order (t11, t12, t21, t22); output matches attrisk_var().
  t11 <- cells[1]
  t12 <- cells[2]
  t21 <- cells[3]
  t22 <- cells[4]
  N <- sum(cells)
  A <- t11 + t12
  B <- t12 + t22
  c(1 / N - 1 / A, 1 / N,
    1 / N + 1 / t12 - 1 / A - 1 / B, 1 / N - 1 / B)
}

greg_publish_warnings <- function(warn_df) {
  if (!is.null(warn_df) && nrow(warn_df)) {
    warn_df <<- warn_df
    message("GREG analysis produced warning messages; use warnprnt() to inspect warn_df.")
  }
}

greg_stat <- function(estimate, covariance, names = base::names(estimate), statistic = "total") {
  structure(as.numeric(estimate), names = names, var = covariance,
    statistic = statistic, class = "svystat")
}

greg_risk <- function(data, response_data, responses, stressors, response_levels, stressor_levels,
                      subpops, greg, design_names, vartype, conf, kind, local_nbh = 4, local_context = NULL) {
  rows <- list()
  warn_df <- greg$warn_df
  critical <- stats::qnorm(.5 + conf / 200)
  labels <- c("RespPoor_StressPoor", "RespPoor_StressGood",
    "RespGood_StressPoor", "RespGood_StressGood")
  expression <- switch(kind,
    relrisk = quote(log(t11 / (t11 + t21)) - log(t12 / (t12 + t22))),
    diffrisk = quote(t11 / (t11 + t21) - t12 / (t12 + t22)),
    attrisk = quote(log((t11 + t12 + t21 + t22) * t12 / ((t11 + t12) * (t12 + t22)))))
  suffix <- if (kind == "diffrisk") "" else "_log"
  results <- data.frame(Type = NA_character_, Subpopulation = NA_character_,
    Response = NA_character_, Stressor = NA_character_, nResp = NA_real_, Estimate = NA_real_)
  if (kind == "relrisk") {
    results$Estimate_num <- NA_real_
    results$Estimate_denom <- NA_real_
  } else if (kind == "diffrisk") {
    results$Estimate_StressPoor <- NA_real_
    results$Estimate_StressGood <- NA_real_
  }
  for (name in c(paste0("StdError", suffix), paste0("MarginofError", suffix),
                 paste0("LCB", conf, "Pct"), paste0("UCB", conf, "Pct"), "WeightTotal",
                 paste0("Count_", labels), paste0("Prop_", labels))) results[[name]] <- NA_real_
  for (type in subpops) for (domain in greg_observed_domains(levels(data[[type]]), data[[type]])) {
    for (response in responses) for (stressor in stressors) {
      r <- response_data[[response]]
      s <- response_data[[stressor]]
      rl <- response_levels[[response]]
      sl <- stressor_levels[[stressor]]
      keep <- data[[type]] %in% domain & !is.na(r) & !is.na(s)
      q <- cbind(r == rl[1] & s == sl[1], r == rl[1] & s == sl[2],
        r == rl[2] & s == sl[1], r == rl[2] & s == sl[2]) * 1
      est <- greg_estimate(greg$contexts[[type]][[domain]], q, keep, FALSE,
        vartype, design_names, conf, warn_df, c(type, domain, response), local_nbh = local_nbh, local_context = local_context)
      warn_df <- est$warn_df
      cells <- est$estimate
      total <- sum(cells)
      estimate <- se <- lower <- upper <- NA_real_
      if (kind == "attrisk") {
        boundary <- attrisk_boundary(cells)
        valid <- boundary$proceed
        estimate <- boundary$estimate
      } else {
        risks <- cells[1:2] / (cells[1:2] + cells[3:4])
        valid <- all(is.finite(cells)) && all(cells >= 0) &&
          all(cells[1:2] + cells[3:4] > 0)
        if (kind == "relrisk") valid <- valid && all(cells[1:2] > 0)
      }
      if (valid) {
        transformed <- risk_contrast(greg_stat(cells, est$covariance, c("t11", "t12", "t21", "t22")), expression)
        value <- as.numeric(stats::coef(transformed))
        se <- as.numeric(survey::SE(transformed))
        ci <- as.numeric(stats::confint(transformed, level = conf / 100))
        if (kind == "relrisk") {
          estimate <- exp(value)
          lower <- exp(ci[1])
          upper <- exp(ci[2])
        } else if (kind == "attrisk") {
          estimate <- 1 - exp(value)
          lower <- 1 - exp(ci[2])
          upper <- 1 - exp(ci[1])
        } else {
          estimate <- value
          lower <- ci[1]
          upper <- ci[2]
        }
      } else if (kind == "attrisk" && boundary$row != 1L) {
        boundary_warning <- attrisk_boundary_warning(boundary, rl, sl, stressor)
        warn_df <- greg_warning(warn_df, boundary_warning$warning,
          boundary_warning$action, c(type, domain, response))
      } else {
        warn_df <- greg_warning(warn_df,
          "Calibrated risk cells do not support the requested ratio or logarithmic transformation.",
          "Risk inference was set to NA; cell totals and proportions were retained.",
          c(type, domain, response))
      }
      row <- results
      row$Type <- type
      row$Subpopulation <- domain
      row$Response <- response
      row$Stressor <- stressor
      row$nResp <- sum(keep)
      row$Estimate <- estimate
      if (kind == "relrisk") {
        row$Estimate_num <- risks[1]
        row$Estimate_denom <- risks[2]
      } else if (kind == "diffrisk") {
        row$Estimate_StressPoor <- risks[1]
        row$Estimate_StressGood <- risks[2]
      }
      row[[paste0("StdError", suffix)]] <- se
      row[[paste0("MarginofError", suffix)]] <- critical * se
      row[[paste0("LCB", conf, "Pct")]] <- lower
      row[[paste0("UCB", conf, "Pct")]] <- upper
      row$WeightTotal <- total
      row[paste0("Count_", labels)] <- as.list(colSums(q[keep, , drop = FALSE]))
      row[paste0("Prop_", labels)] <- as.list(cells / total)
      rows[[length(rows) + 1L]] <- row
    }
  }
  greg_publish_warnings(warn_df)
  if (!length(rows)) return(results[0, , drop = FALSE])
  do.call(rbind, rows)
}
