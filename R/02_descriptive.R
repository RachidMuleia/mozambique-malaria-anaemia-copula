# Weighted descriptive results reported in the manuscript.
#
# Table 2 is the joint distribution of the two outcomes.
# Table 3 is the prevalence of each outcome, and of their co-occurrence,
# by covariate. Percentages are survey-weighted. Counts are unweighted.
# Tests are Rao-Scott chi-square tests (survey::svychisq default).

write_descriptive_tables <- function(data, output_dir) {
  data <- as.data.frame(data)
  design_numeric <- make_design(data)

  prevalence <- survey::svymean(
    ~ malaria_response + anemia_response + comorbid,
    design_numeric,
    na.rm = TRUE
  )
  overall <- data.frame(
    outcome = c("malaria", "moderate_to_severe_anaemia", "co_occurrence"),
    weighted_prevalence_percent = round(100 * as.numeric(prevalence), 1),
    unweighted_n = c(
      sum(data$malaria_response == 1),
      sum(data$anemia_response == 1),
      sum(data$comorbid == 1)
    ),
    sample_size = nrow(data),
    stringsAsFactors = FALSE
  )

  data$malaria_f <- factor(
    data$malaria_response, levels = c(0, 1), labels = c("Negative", "Positive")
  )
  data$anemia_f <- factor(
    data$anemia_response, levels = c(0, 1), labels = c("Not anaemic", "Anaemic")
  )
  design <- make_design(data)

  counts <- as.data.frame(table(Malaria = data$malaria_f, Anaemia = data$anemia_f))
  names(counts)[names(counts) == "Freq"] <- "unweighted_n"
  weighted <- as.data.frame(survey::svytable(~ malaria_f + anemia_f, design))
  names(weighted) <- c("Malaria", "Anaemia", "weighted_total")
  joint <- merge(counts, weighted, by = c("Malaria", "Anaemia"))
  joint$weighted_percent <- round(100 * joint$weighted_total / sum(joint$weighted_total), 1)
  joint$weighted_total <- NULL

  raw_association <- chisq.test(table(data$malaria_f, data$anemia_f), correct = TRUE)
  association <- survey::svychisq(~ malaria_f + anemia_f, design, statistic = "Chisq")
  association_f <- survey::svychisq(~ malaria_f + anemia_f, design)
  uncorrected_tau <- cor(
    data$malaria_response, data$anemia_response,
    method = "kendall", use = "complete.obs"
  )
  association_table <- data.frame(
    pearson_chisq_yates = unname(raw_association$statistic),
    pearson_df = unname(raw_association$parameter),
    pearson_p = raw_association$p.value,
    rao_scott_chisq = unname(association$statistic),
    rao_scott_df = unname(association$parameter),
    rao_scott_p = association$p.value,
    rao_scott_F = unname(association_f$statistic),
    rao_scott_F_p = association_f$p.value,
    uncorrected_kendall_tau = uncorrected_tau,
    stringsAsFactors = FALSE
  )

  age_child <- as.numeric(quantile(data$AGE_CHILD, c(0.25, 0.5, 0.75), na.rm = TRUE))
  age_mother <- as.numeric(quantile(data$MOTHERS_AGE, c(0.25, 0.5, 0.75), na.rm = TRUE))
  age_child_w <- as.numeric(coef(survey::svyquantile(
    ~AGE_CHILD, design_numeric, quantiles = c(0.25, 0.5, 0.75), na.rm = TRUE, ci = FALSE
  )))
  age_mother_w <- as.numeric(coef(survey::svyquantile(
    ~MOTHERS_AGE, design_numeric, quantiles = c(0.25, 0.5, 0.75), na.rm = TRUE, ci = FALSE
  )))
  quantiles <- data.frame(
    variable = c("AGE_CHILD", "MOTHERS_AGE"),
    q25 = c(age_child[1], age_mother[1]),
    q50 = c(age_child[2], age_mother[2]),
    q75 = c(age_child[3], age_mother[3]),
    weighted_q25 = c(age_child_w[1], age_mother_w[1]),
    weighted_q50 = c(age_child_w[2], age_mother_w[2]),
    weighted_q75 = c(age_child_w[3], age_mother_w[3]),
    stringsAsFactors = FALSE
  )

  covariates <- c(
    "SEX_CHILD", "RELIGION", "MOTHER_EDUCATION", "MARITAL_STATUS",
    "RESIDENCE", "REGION", "WEALTH_INDEX", "HEAD_HOUSEHOLD",
    "NUMBER_HOUSEHOLD", "NUMBER_CHILD_FIVE", "BIRTH_ORDER",
    "ENOUGH_WATER", "WATER_TREATMENT", "PLACE_WASH_HANDS",
    "MOTHER_OCCUPATION", "RECEIVED_VITAMIN_A", "stunted", "underweight",
    "had_fever", "has_mosquito_net"
  )
  # svytable needs factors. The screening regressions keep the numeric outcomes
  # on the original data frame; this copy is used only for the tables.
  data$malaria_response <- factor(data$malaria_response, levels = c(0, 1))
  data$anemia_response <- factor(data$anemia_response, levels = c(0, 1))
  data$comorbid <- factor(data$comorbid, levels = c(0, 1))
  for (covariate in covariates) {
    data[[covariate]] <- factor(data[[covariate]])
  }
  design <- make_design(data)

  by_malaria <- do.call(rbind, lapply(covariates, function(v) {
    prevalence_one(data, design, v, "malaria_response")
  }))
  by_anaemia <- do.call(rbind, lapply(covariates, function(v) {
    prevalence_one(data, design, v, "anemia_response")
  }))
  by_both <- do.call(rbind, lapply(covariates, function(v) {
    prevalence_one(data, design, v, "comorbid")
  }))

  prevalence_by_covariate <- data.frame(
    variable = by_malaria$variable,
    variable_label = by_malaria$variable_label,
    level = by_malaria$level,
    level_label = by_malaria$level_label,
    sample_size = by_malaria$n_level,
    malaria_n = by_malaria$n_positive,
    malaria_percent = round(by_malaria$weighted_prevalence, 1),
    malaria_p = by_malaria$p_value,
    anaemia_n = by_anaemia$n_positive,
    anaemia_percent = round(by_anaemia$weighted_prevalence, 1),
    anaemia_p = by_anaemia$p_value,
    comorbidity_n = by_both$n_positive,
    comorbidity_percent = round(by_both$weighted_prevalence, 1),
    comorbidity_p = by_both$p_value,
    stringsAsFactors = FALSE
  )
  prevalence_by_covariate$malaria_cell <- paste0(
    prevalence_by_covariate$malaria_n, " (", prevalence_by_covariate$malaria_percent, ")"
  )
  prevalence_by_covariate$anaemia_cell <- paste0(
    prevalence_by_covariate$anaemia_n, " (", prevalence_by_covariate$anaemia_percent, ")"
  )
  prevalence_by_covariate$comorbidity_cell <- paste0(
    prevalence_by_covariate$comorbidity_n, " (", prevalence_by_covariate$comorbidity_percent, ")"
  )

  rio::export(overall, file.path(output_dir, "table_prevalence_overall.csv"))
  rio::export(joint, file.path(output_dir, "table_outcome_crosstab.csv"))
  rio::export(association_table, file.path(output_dir, "table_outcome_association.csv"))
  rio::export(quantiles, file.path(output_dir, "table_age_quantiles.csv"))
  rio::export(prevalence_by_covariate, file.path(output_dir, "table_prevalence_by_covariate.csv"))
  message("Wrote the descriptive tables to ", output_dir)
  invisible(list(overall = overall, association = association_table))
}
