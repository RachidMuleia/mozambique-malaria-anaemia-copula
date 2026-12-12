# Shared functions for the Mozambique malaria and anaemia analysis.
# The estimation steps live in the numbered scripts; this file only holds
# functions that more than one step uses.

# Remove haven value labels so recodes compare the underlying numeric codes.
zap_if_labelled <- function(data) {
  data[] <- lapply(data, function(column) {
    if (inherits(column, "haven_labelled") || inherits(column, "labelled")) {
      haven::zap_labels(column)
    } else {
      column
    }
  })
  data
}

# Survey design used for the descriptive tables and the screening regressions.
# Enumeration area (V001) is the primary sampling unit. V022 is the DHS stratum
# (province by urban/rural). Weights are V005 divided by 1,000,000.
make_design <- function(data) {
  survey::svydesign(
    ids = ~V001,
    strata = ~V022,
    weights = ~WEIGHTS,
    data = data,
    nest = TRUE
  )
}

# Kendall's tau for a Frank copula.
# tau(theta) = 1 - (4 / theta) * (1 - D_1(theta)),
# where D_1 is the Debye function of order 1. theta is the copula parameter
# stored in a fitted gjrm object as theta.a. The published model has theta > 0.
frank_kendall_tau <- function(theta) {
  theta <- as.numeric(theta)[1]
  if (!is.finite(theta) || theta == 0) {
    stop("Frank tau is undefined for a non-finite or zero dependence parameter.")
  }
  debye_1 <- integrate(
    function(t) t / expm1(t),
    lower = 0,
    upper = theta,
    rel.tol = 1e-10
  )$value / theta
  1 - (4 / theta) * (1 - debye_1)
}

# Odds ratios from one margin of summary(gjrm_fit).
# Rounding matches the spreadsheet that was copied into Table 4:
# odds ratios to 1 decimal place, confidence limits to 2, p-values to 3.
extract_odds_ratios <- function(coefficient_table, digits_or = 1, digits_p = 3) {
  estimate <- coefficient_table[, "Estimate"]
  std_error <- coefficient_table[, "Std. Error"]
  p_value <- coefficient_table[, "Pr(>|z|)"]
  ci_low <- estimate - 1.96 * std_error
  ci_high <- estimate + 1.96 * std_error
  data.frame(
    term = rownames(coefficient_table),
    estimate = estimate,
    std_error = std_error,
    odds_ratio = exp(estimate),
    ci_low = exp(ci_low),
    ci_high = exp(ci_high),
    p_value = p_value,
    OR = paste0(
      round(exp(estimate), digits_or),
      " (", round(exp(ci_low), 2), "-", round(exp(ci_high), 2), ")"
    ),
    p_value_rounded = round(p_value, digits_p),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

# Plain-language names for the coded factor levels used in the model.
# The coded levels are what enter gjrm, because their alphabetical order sets
# the reference category (the level that starts with 1_, or "Not ..." ).
level_label <- function(variable, level) {
  labels <- c(
    "SEX_CHILD=1_MALE" = "Male",
    "SEX_CHILD=2_FEMALE" = "Female",
    "RELIGION=1_Christian" = "Christian",
    "RELIGION=2_MUSLIM" = "Muslim",
    "RELIGION=3_OTHER_NORELIGION" = "No religion/other",
    "MOTHER_EDUCATION=1_NO_EDUCATION" = "No education",
    "MOTHER_EDUCATION=2_PRIMARY" = "Primary",
    "MOTHER_EDUCATION=3_SECONDARY_HIGHER" = "Secondary or higher",
    "MARITAL_STATUS=1_SINGLE" = "Single",
    "MARITAL_STATUS=2_MARRIED" = "Married or living with partner",
    "MARITAL_STATUS=3_WIDOWED_DIVORCE" = "Widowed, divorced, or separated",
    "RESIDENCE=1_URBAN" = "Urban",
    "RESIDENCE=2_RURAL" = "Rural",
    "REGION=1_NORTH" = "Northern",
    "REGION=2_CENTER" = "Center",
    "REGION=3_SOUTH" = "Southern",
    "WEALTH_INDEX=1_POORER" = "Poor",
    "WEALTH_INDEX=2_MIDDLE" = "Middle",
    "WEALTH_INDEX=RICH" = "Rich",
    "MOTHER_OCCUPATION=1_YES" = "Yes",
    "MOTHER_OCCUPATION=2_N0" = "No",
    "RECEIVED_VITAMIN_A=1_YES" = "Yes",
    "RECEIVED_VITAMIN_A=2_NO" = "No",
    "HEAD_HOUSEHOLD=1_MALE" = "Male",
    "HEAD_HOUSEHOLD=2_FEMALE" = "Female",
    "NUMBER_HOUSEHOLD=1_LESS_FIVA" = "Fewer than 5",
    "NUMBER_HOUSEHOLD=2_FIVE_MORE" = "5 or more",
    "NUMBER_CHILD_FIVE=1_Less_Three" = "Fewer than 3",
    "NUMBER_CHILD_FIVE=2_Greater_Three" = "3 or more",
    "BIRTH_ORDER=1_1-3" = "1-3",
    "BIRTH_ORDER=2_4-6" = "4-6",
    "BIRTH_ORDER=3_>6" = "> 6",
    "ENOUGH_WATER=1_YES" = "Yes",
    "ENOUGH_WATER=2_NO" = "No",
    "WATER_TREATMENT=1_YES" = "Yes",
    "WATER_TREATMENT=2_NO" = "No",
    "PLACE_WASH_HANDS=1_OBSERVED" = "Observed",
    "PLACE_WASH_HANDS=2_NOT_OBSERVED" = "Not observed",
    "stunted=Not Stunted" = "Not stunted",
    "stunted=Stunted" = "Stunted",
    "underweight=Not Underweight" = "Not underweight",
    "underweight=Underweight" = "Underweight",
    "had_fever=1_YES" = "Yes",
    "had_fever=2_NO" = "No",
    "has_mosquito_net=1_YES" = "Yes",
    "has_mosquito_net=2_NO" = "No"
  )
  key <- paste(variable, level, sep = "=")
  out <- ifelse(key %in% names(labels), unname(labels[key]), as.character(level))
  unname(out)
}

variable_label <- function(variable) {
  labels <- c(
    SEX_CHILD = "Sex of the child",
    RELIGION = "Religion",
    MOTHER_EDUCATION = "Mother's education",
    MARITAL_STATUS = "Mother's marital status",
    RESIDENCE = "Place of residence",
    REGION = "Region",
    WEALTH_INDEX = "Wealth index",
    MOTHER_OCCUPATION = "Mother's occupation",
    RECEIVED_VITAMIN_A = "Vitamin A in the previous 6 months",
    HEAD_HOUSEHOLD = "Sex of the household head",
    NUMBER_HOUSEHOLD = "Number of household members",
    NUMBER_CHILD_FIVE = "Number of children under five",
    BIRTH_ORDER = "Birth order",
    ENOUGH_WATER = "Enough drinking water",
    WATER_TREATMENT = "Water treatment",
    PLACE_WASH_HANDS = "Place to wash hands",
    stunted = "Stunting",
    underweight = "Underweight",
    had_fever = "Fever in the previous two weeks",
    has_mosquito_net = "Household owns a mosquito net"
  )
  out <- ifelse(variable %in% names(labels), unname(labels[variable]), variable)
  unname(out)
}

# Weighted prevalence of a binary 0/1 outcome within each level of a covariate,
# together with the unweighted counts and a Rao-Scott chi-square test.
prevalence_one <- function(data, design, covariate, outcome) {
  formula <- as.formula(paste("~", covariate, "+", outcome))
  weighted <- survey::svytable(formula, design)
  percent <- prop.table(weighted, margin = 1) * 100
  counts <- table(data[[covariate]], data[[outcome]])
  test <- survey::svychisq(formula, design)
  levels_cov <- unname(rownames(counts))
  positive_column <- "1"
  if (!positive_column %in% colnames(counts)) {
    stop("Outcome ", outcome, " has no category coded 1.")
  }
  data.frame(
    variable = covariate,
    variable_label = variable_label(covariate),
    level = levels_cov,
    level_label = level_label(covariate, levels_cov),
    n_level = unname(as.integer(rowSums(counts))),
    n_positive = unname(as.integer(counts[, positive_column])),
    weighted_prevalence = unname(as.numeric(percent[levels_cov, positive_column])),
    p_value = rep(unname(test$p.value), length(levels_cov)),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

format_p <- function(p) {
  ifelse(is.na(p), NA_character_,
    ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p))
  )
}
