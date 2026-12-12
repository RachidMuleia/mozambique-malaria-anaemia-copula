# Build the child-level analysis file from the DHS recodes and the GPS file.
#
# A row is one living child aged 6-59 months who slept in the household the
# night before the interview and whose household was selected for biomarker
# collection. Malaria and haemoglobin are missing outside the ages eligible
# for those tests, so the age restriction is applied by dropping children
# with a missing outcome. Children in enumeration areas without GPS
# coordinates are also dropped, because the spatial smooth needs a location.

prepare_analysis_data <- function(path_kr, path_hr, path_pr, path_gps) {
  for (path in c(path_kr, path_hr, path_pr, path_gps)) {
    if (!file.exists(path)) {
      stop("File not found: ", path, "\nEdit config.R. See config.example.R.")
    }
  }

  kids <- zap_if_labelled(rio::import(path_kr))
  households <- zap_if_labelled(rio::import(path_hr))
  members <- zap_if_labelled(rio::import(path_pr))

  # HV201B enough drinking water, HV237 anything done to treat water,
  # HV230A place to wash hands observed.
  kids <- merge(
    kids,
    households[, c("HV001", "HV002", "HV201B", "HV237", "HV230A")],
    by.x = c("V001", "V002"),
    by.y = c("HV001", "HV002")
  )

  # Biomarkers live on the household-member recode. B16 is the child's line
  # number in the household. HC60 on the member file is the mother's line.
  biomarker_columns <- c(
    "HV001", "HV002", "HV003", "HML32", "HML35", "HA57",
    "HC1", "HV042", "HV103", "HVIDX", "HC60", "HC56",
    "HV227", "HML1", "HV213", "HV214", "HV215", "SH136A", "HML21"
  )
  kids <- merge(
    kids,
    members[, biomarker_columns],
    by.x = c("B16", "V001", "V002", "V003"),
    by.y = c("HVIDX", "HV001", "HV002", "HC60")
  )

  kids <- dplyr::mutate(
    kids,
    # HC56 is haemoglobin in g/L. Below 80 g/L is below 8.0 g/dL,
    # the moderate-to-severe threshold used in the paper.
    anemia_response = dplyr::case_when(
      HC56 < 80 ~ 1,
      HC56 >= 80 ~ 0
    ),
    # HML35 is the result of the rapid diagnostic test: 1 positive, 0 negative.
    malaria_response = dplyr::case_when(
      HML35 == 1 ~ 1,
      HML35 == 0 ~ 0
    ),
    has_mosquito_net = dplyr::case_when(
      HV227 == 0 ~ "2_NO",
      HV227 == 1 ~ "1_YES"
    ),
    had_fever = dplyr::case_when(
      H22 == 0 ~ "2_NO",
      H22 == 1 ~ "1_YES"
    ),
    had_diarreha = dplyr::case_when(
      H11 == 0 ~ "2_NO",
      H11 %in% c(1, 2) ~ "1_YES"
    ),
    SEX_CHILD = dplyr::case_when(
      B4 == 1 ~ "1_MALE",
      B4 == 2 ~ "2_FEMALE"
    ),
    RELIGION = dplyr::case_when(
      V130 %in% c(1, 3, 4, 5) ~ "1_Christian",
      V130 == 2 ~ "2_MUSLIM",
      V130 %in% c(6, 96) ~ "3_OTHER_NORELIGION"
    ),
    MOTHER_EDUCATION = dplyr::case_when(
      V106 == 0 ~ "1_NO_EDUCATION",
      V106 == 1 ~ "2_PRIMARY",
      V106 %in% c(2, 3) ~ "3_SECONDARY_HIGHER"
    ),
    MARITAL_STATUS = dplyr::case_when(
      V501 == 0 ~ "1_SINGLE",
      V501 %in% c(1, 2) ~ "2_MARRIED",
      V501 %in% c(3, 4, 5) ~ "3_WIDOWED_DIVORCE"
    ),
    RESIDENCE = dplyr::case_when(
      V025 == 1 ~ "1_URBAN",
      V025 == 2 ~ "2_RURAL"
    ),
    REGION = dplyr::case_when(
      V024 %in% c(1, 2, 3) ~ "1_NORTH",
      V024 %in% c(4, 5, 6, 7) ~ "2_CENTER",
      V024 %in% c(8, 9, 10, 11) ~ "3_SOUTH"
    ),
    # Poorest and poorer are combined, and richer and richest are combined.
    WEALTH_INDEX = dplyr::case_when(
      V190 %in% c(1, 2) ~ "1_POORER",
      V190 == 3 ~ "2_MIDDLE",
      V190 %in% c(4, 5) ~ "RICH"
    ),
    MOTHER_OCCUPATION = dplyr::case_when(
      V714 == 1 ~ "1_YES",
      V714 == 0 ~ "2_N0"
    ),
    RECEIVED_VITAMIN_A = dplyr::case_when(
      H34 == 0 ~ "2_NO",
      H34 == 1 ~ "1_YES"
    ),
    AGE_CHILD = B19,
    MOTHERS_AGE = V012,
    WEIGHTS = V005 / 1000000,
    HEAD_HOUSEHOLD = dplyr::case_when(
      V151 == 1 ~ "1_MALE",
      V151 == 2 ~ "2_FEMALE"
    ),
    NUMBER_HOUSEHOLD = dplyr::if_else(V136 < 5, "1_LESS_FIVA", "2_FIVE_MORE"),
    # V137 is the number of children under five in the household.
    # The cut used in the fitted model is 3, not 5.
    NUMBER_CHILD_FIVE = dplyr::case_when(
      V137 < 3 ~ "1_Less_Three",
      V137 >= 3 ~ "2_Greater_Three"
    ),
    # HW70 and HW72 are the DHS height-for-age and weight-for-age z-scores.
    # The published analysis cuts them at -2, as written in the original script.
    # In the SPSS recode these variables are stored in hundredths, so -2 is not
    # the same cut as a z-score of -2. The threshold is left unchanged so that
    # the tables match the manuscript.
    stunted = dplyr::case_when(
      HW70 < -2 ~ "Stunted",
      HW70 >= -2 ~ "Not Stunted"
    ),
    underweight = dplyr::case_when(
      HW72 < -2 ~ "Underweight",
      HW72 >= -2 ~ "Not Underweight"
    ),
    ENOUGH_WATER = dplyr::case_when(
      HV201B == 0 ~ "2_NO",
      HV201B == 1 ~ "1_YES"
    ),
    WATER_TREATMENT = dplyr::case_when(
      HV237 == 0 ~ "2_NO",
      HV237 == 1 ~ "1_YES"
    ),
    PLACE_WASH_HANDS = dplyr::case_when(
      HV230A %in% c(1, 2) ~ "1_OBSERVED",
      HV230A %in% c(3, 4, 5) ~ "2_NOT_OBSERVED"
    ),
    BIRTH_ORDER = dplyr::case_when(
      dplyr::between(BORD, 1, 3) ~ "1_1-3",
      dplyr::between(BORD, 4, 6) ~ "2_4-6",
      BORD > 6 ~ "3_>6"
    )
  )

  # B5 = 1 child is alive. HV103 = 1 slept in the household last night.
  # HV042 = 1 household selected for haemoglobin and malaria testing.
  kids <- dplyr::filter(kids, B5 == 1 & HV103 == 1 & HV042 == 1)

  gps <- sf::st_read(path_gps, quiet = TRUE)
  gps <- sf::st_drop_geometry(gps)
  gps <- gps[, c("DHSCLUST", "LATNUM", "LONGNUM")]

  keep <- c(
    "V001", "V022",
    "SEX_CHILD", "RELIGION", "MOTHER_EDUCATION", "MARITAL_STATUS",
    "RESIDENCE", "REGION", "WEALTH_INDEX", "MOTHER_OCCUPATION",
    "RECEIVED_VITAMIN_A", "HEAD_HOUSEHOLD", "NUMBER_HOUSEHOLD",
    "AGE_CHILD", "MOTHERS_AGE", "NUMBER_CHILD_FIVE", "BIRTH_ORDER",
    "ENOUGH_WATER", "WATER_TREATMENT", "PLACE_WASH_HANDS",
    "has_mosquito_net", "stunted", "underweight", "had_fever", "had_diarreha",
    "malaria_response", "anemia_response", "WEIGHTS"
  )
  analysis <- merge(
    kids[, keep],
    gps,
    by.x = "V001",
    by.y = "DHSCLUST"
  )
  analysis <- analysis[
    !is.na(analysis$malaria_response) & !is.na(analysis$anemia_response),
    ,
    drop = FALSE
  ]
  analysis$comorbid <- as.integer(
    analysis$malaria_response == 1 & analysis$anemia_response == 1
  )
  analysis$V001_f <- factor(analysis$V001)
  analysis <- as.data.frame(analysis)
  rownames(analysis) <- NULL

  message(
    "Analysis sample: ", nrow(analysis),
    " children in ", length(unique(analysis$V001)), " enumeration areas."
  )
  analysis
}
