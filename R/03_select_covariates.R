# Screen covariates for the joint model.
#
# Each candidate is entered alone in a survey-weighted logistic regression.
# A variable is retained for an outcome when any of its coefficients has
# p < 0.25. Child's age and mother's age are not screened: both enter as
# smooth functions. Household ownership of a mosquito net is retained on the
# malaria margin whether or not it passes the screen, as in the published model.
# Region is reported in the descriptive table and is not a candidate here.

screen_covariates <- function(data) {
  candidates <- c(
    "SEX_CHILD", "RELIGION", "MOTHER_EDUCATION", "MARITAL_STATUS",
    "RESIDENCE", "WEALTH_INDEX", "MOTHER_OCCUPATION", "RECEIVED_VITAMIN_A",
    "HEAD_HOUSEHOLD", "NUMBER_HOUSEHOLD", "NUMBER_CHILD_FIVE", "BIRTH_ORDER",
    "ENOUGH_WATER", "WATER_TREATMENT", "PLACE_WASH_HANDS",
    "has_mosquito_net", "stunted", "underweight", "had_fever", "had_diarreha"
  )
  design <- make_design(data)

  screen_one <- function(outcome) {
    do.call(rbind, lapply(candidates, function(variable) {
      fit <- survey::svyglm(
        as.formula(paste(outcome, "~", variable)),
        design = design,
        family = quasibinomial()
      )
      p_values <- summary(fit)$coefficients[-1, 4]
      data.frame(
        outcome = outcome,
        variable = variable,
        min_p = min(p_values),
        selected = any(p_values < 0.25),
        stringsAsFactors = FALSE
      )
    }))
  }

  screen <- rbind(
    screen_one("malaria_response"),
    screen_one("anemia_response")
  )
  selected_malaria <- screen$variable[screen$outcome == "malaria_response" & screen$selected]
  selected_anaemia <- screen$variable[screen$outcome == "anemia_response" & screen$selected]
  selected_malaria <- unique(c(selected_malaria, "has_mosquito_net"))

  message("Malaria margin: ", paste(selected_malaria, collapse = ", "))
  message("Anaemia margin: ", paste(selected_anaemia, collapse = ", "))
  list(
    screen = screen,
    malaria = selected_malaria,
    anaemia = selected_anaemia
  )
}
