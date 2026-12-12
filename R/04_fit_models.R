# Fit the bivariate copula model reported in the manuscript.
#
# Both outcomes are Bernoulli with a logit link. The linear predictor contains
# the screened covariates, a thin-plate spline of the child's age, a thin-plate
# spline of the mother's age, a thin-plate spline of longitude and latitude,
# and an enumeration-area random effect. Sampling weights enter the likelihood.
# The standard errors are the model-based standard errors returned by gjrm.
# Six copula families are compared by AIC and BIC. The manuscript reports the
# Frank copula, which those criteria select.
#
# The spline basis dimensions are the mgcv defaults. In particular, the spatial
# term is not restricted to 10 basis functions: its effective degrees of freedom
# in the published table are about 24.6, which a basis of size 10 cannot produce.

fit_copula_models <- function(data, selected, output_dir) {
  candidates <- unique(selected$screen$variable)
  model_columns <- unique(c(
    "V001", "V022", "V001_f", "LONGNUM", "LATNUM", "WEIGHTS",
    "malaria_response", "anemia_response", "AGE_CHILD", "MOTHERS_AGE",
    candidates, selected$malaria, selected$anaemia
  ))
  missing_columns <- setdiff(model_columns, names(data))
  if (length(missing_columns) > 0) {
    stop("Missing columns: ", paste(missing_columns, collapse = ", "))
  }
  model_data <- data[, model_columns, drop = FALSE]

  smooth <- "s(AGE_CHILD) + s(MOTHERS_AGE) + s(LONGNUM, LATNUM) + s(V001_f, bs = 're')"
  eq_malaria <- as.formula(paste(
    "malaria_response ~", paste(selected$malaria, collapse = " + "), "+", smooth
  ))
  eq_anaemia <- as.formula(paste(
    "anemia_response ~", paste(selected$anaemia, collapse = " + "), "+", smooth
  ))
  formulas <- list(eq_malaria, eq_anaemia)

  families <- c(
    Frank = "F",
    Joe = "J0",
    "Clayton (rotated 180)" = "C180",
    Plackett = "PL",
    Gumbel = "G0",
    "Bivariate Normal" = "N"
  )

  comparison <- data.frame(
    Copula = names(families),
    Code = unname(families),
    logLik = NA_real_,
    AIC = NA_real_,
    BIC = NA_real_,
    stringsAsFactors = FALSE
  )
  model_frank <- NULL

  for (i in seq_along(families)) {
    message("Fitting ", names(families)[i], " copula (", families[i], ")")
    fit <- gjrm(
      formulas,
      margins = c("logit", "logit"),
      copula = unname(families[i]),
      model = "B",
      data = model_data,
      weights = model_data$WEIGHTS
    )
    comparison$logLik[i] <- as.numeric(logLik(fit))
    comparison$AIC[i] <- AIC(fit)
    comparison$BIC[i] <- BIC(fit)
    if (unname(families[i]) == "F") {
      model_frank <- fit
    } else {
      rm(fit)
    }
  }

  comparison <- comparison[order(comparison$AIC), ]
  comparison$delta_AIC <- comparison$AIC - min(comparison$AIC)
  comparison$delta_BIC <- comparison$BIC - min(comparison$BIC)
  rownames(comparison) <- NULL
  rio::export(comparison, file.path(output_dir, "table_copula_selection.csv"))
  print(comparison, row.names = FALSE)

  if (is.null(model_frank)) {
    stop("The Frank model was not fitted.")
  }
  best <- comparison$Copula[which.min(comparison$AIC)]
  message("Lowest AIC: ", best)
  if (best != "Frank") {
    warning(
      "AIC selected ", best,
      " rather than the Frank copula reported in the manuscript."
    )
  }

  tau <- frank_kendall_tau(model_frank$theta.a)
  message(sprintf(
    "Frank theta = %.3f, Kendall's tau = %.3f",
    as.numeric(model_frank$theta.a)[1], tau
  ))

  smooth_margins <- "s(AGE_CHILD) + s(MOTHERS_AGE) + s(LONGNUM, LATNUM)"
  list(
    model = model_frank,
    data = model_data,
    eq_malaria = eq_malaria,
    eq_anaemia = eq_anaemia,
    eq_malaria_map = as.formula(paste(
      "malaria_response ~", paste(selected$malaria, collapse = " + "), "+", smooth_margins
    )),
    eq_anaemia_map = as.formula(paste(
      "anemia_response ~", paste(selected$anaemia, collapse = " + "), "+", smooth_margins
    )),
    comparison = comparison,
    tau = tau
  )
}

# Table 4: odds ratios for the parametric terms, and the smooth-term tests.
write_model_tables <- function(fitted, output_dir) {
  summ <- summary(fitted$model)
  malaria <- extract_odds_ratios(summ$tableP1)
  anaemia <- extract_odds_ratios(summ$tableP2)
  malaria$margin <- "malaria"
  anaemia$margin <- "anaemia"
  odds_ratios <- rbind(malaria, anaemia)
  odds_ratios <- odds_ratios[, c(
    "margin", "term", "estimate", "std_error", "odds_ratio",
    "ci_low", "ci_high", "OR", "p_value", "p_value_rounded"
  )]

  smooth <- rbind(
    smooth_terms(summ$tableNP1, "malaria"),
    smooth_terms(summ$tableNP2, "anaemia")
  )
  dependence <- data.frame(
    copula = "Frank",
    theta = as.numeric(fitted$model$theta.a)[1],
    kendall_tau = fitted$tau,
    edf = fitted$model$t.edf,
    n = fitted$model$n,
    stringsAsFactors = FALSE
  )

  rio::export(odds_ratios, file.path(output_dir, "table_odds_ratios.csv"))
  rio::export(smooth, file.path(output_dir, "table_smooth_terms.csv"))
  rio::export(dependence, file.path(output_dir, "table_dependence.csv"))
  message("Wrote the model tables to ", output_dir)
  invisible(list(odds_ratios = odds_ratios, smooth = smooth, dependence = dependence))
}

smooth_terms <- function(table_np, margin) {
  tab <- as.data.frame(table_np, stringsAsFactors = FALSE, check.names = FALSE)
  data.frame(
    margin = margin,
    term = rownames(tab),
    edf = tab[[1]],
    ref_df = tab[[2]],
    chi_sq = tab[[3]],
    p_value = tab[[4]],
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}
