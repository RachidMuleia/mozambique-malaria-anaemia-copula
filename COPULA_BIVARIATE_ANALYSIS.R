
##------------------------- JOINT MODELING- BIVARIATE COPULA ---------------------------------
library(rio)
# install_formats()  # skip in batch runs; requires CRAN mirror
library(survey)
library(tidyverse)
library(GJRM)
library(sf)
library(patchwork)
library(ggspatial)
library(stars)
library(ggpubr)
library("psych") # to compute uncorrected kendal tau 
options(survey.lonely.psu = "average")


# read the data 

kid_path <- "/Users/rachidmuleia/Dropbox/DHS_DATA_2021/MZ_2022-23_DHS_05102024_917_55954/MZKR81SV/MZKR81FL.SAV"
household_pah <- "/Users/rachidmuleia/Dropbox/DHS_DATA_2021/MZ_2022-23_DHS_05102024_917_55954/MZHR81SV/MZHR81FL.SAV"
birth_df <- "/Users/rachidmuleia/Dropbox/DHS_DATA_2021/MZ_2022-23_DHS_05102024_917_55954/MZBR81SV/MZBR81FL.SAV"
pr_file <- "/Users/rachidmuleia/Dropbox/DHS_DATA_2021/MZ_2022-23_DHS_05102024_917_55954/MZPR81SV/MZPR81FL.SAV"
#View(household_data)
save_tables <- "/Users/rachidmuleia/Dropbox/INS/ARTIGO_COPULA_BIVARIATE/TABELAS"
list.files("/Users/rachidmuleia/Dropbox/DHS_DATA_2021/MZ_2022-23_DHS_05102024_917_55954/")

kid_data <- import(kid_path)
household_data <- import(household_pah)
birth_data <- import(birth_df)
pr_df <- import(pr_file)

#View(kid_data)


variable_names <- lapply(names(kid_data),\(x){
  attr(kid_data[, x], "label")
})

var_names <- do.call(rbind, variable_names)
var_names1 <- cbind(names(kid_data), var_names)
#View(var_names1)



variable_names <- lapply(names(household_data),\(x){
  attr(household_data[, x], "label")
})

var_names <- do.call(rbind, variable_names)
var_names2 <- cbind(names(household_data), var_names)
#View(var_names2)




variable_names <- lapply(names(birth_data),\(x){
  attr(birth_data[, x], "label")
})

var_names <- do.call(rbind, variable_names)
var_names3 <- cbind(names(birth_data), var_names)
#View(var_names1)




variable_names <- lapply(names(birth_data),\(x){
  attr(birth_data[, x], "label")
})

variable_names <- lapply(names(pr_df),\(x){
  attr(pr_df[, x], "label")
})
var_names <- do.call(rbind, variable_names)
var_names4 <- cbind(names(pr_df), var_names)
#View(var_names4)
# merge kid data and household data 
# first select the variables to be used in the analysis that are in the houshold dataset

household_data[, c("HV001", "HV002", "HV201B", "HV237", "HV230A")]
kid_data <- merge(kid_data, household_data[, c("HV001", "HV002", "HV201B", "HV237", "HV230A")],
                  by.x = c("V001", "V002"), by.y = c("HV001", "HV002"))


kid_df <- merge(kid_data, pr_df[, c("HV001", "HV002", "HV003","HML32" ,"HML35", "HA57", 
                                    "HC1", "HV042", "HV103", "HVIDX","HC60", "HC56", 
                                    "HV227", "HML1", "HV213", "HV214", "HV215","SH136A", "HML21")],
                  by.x = c("B16", "V001", "V002","V003"), by.y = c("HVIDX","HV001", "HV002", "HC60"))

kid_df <- kid_df |>
  mutate(
    anemia_response = case_when(
      HC56 < 80 ~ 1,
      HC56 >= 80 ~ 0
    ),
    
    
    malaria_response = case_when(
      HML35 == 1 ~ 1,
      HML35 == 0 ~ 0
    ),
    
    has_mosquito_net = dplyr::recode(HV227, "0" = "2_NO", "1" = "1_YES"),
    
    slept_under_net = case_when(
      HML21 == 0 | HV227 == 0 ~ "2_NO",
      HML21 == 1 ~ "1_YES"
    ),
    
    had_fever = case_when(
      H22 == 0 ~ "2_NO",
      H22 == 1 ~ "1_YES"
    ),
    
    had_diarreha = case_when(
      H11 == 0 ~ "2_NO",
      H11 %in% c(1,2) ~ "1_YES",
    ),
    number_mosquito_net = case_when(
      HML1 == 0 ~ "1_NONE",
      HML1 == 1 ~ "1",
      HML1 == 2  ~ "2",
      HML1 > 2 ~ "3+"
    ),
    
    floor_material = case_when(
      HV213 %in% c(10,20,12,21,22,11) ~ "1_natural_rudmentary",
      HV213 %in% c(32,30,34,31,33) ~ "2_morden"
    ),
    
    wall_material = case_when(
      HV214 %in% c(10, 11, 12, 20,23,24,21,22) ~ "1_natural_rudmentary",
      HV214 %in% c(30,31,32,33,24) ~ "2_morden"
    ),
    
    roof_material = case_when(
      HV215 %in% c(10, 11,12,20,22) ~ "1_natural_rudmentary",
      HV215 %in% c(30,31,33,34) ~ "2_morden"
    ),
    
    indoor_spraying = case_when(
      SH136A == 0 ~ "2_NO",
      SH136A == 1 ~ "1_YES"
    ),
    
    SEX_CHILD = dplyr::recode(B4, "1" = "1_MALE", "2" = "2_FEMALE"), 
    
    RELIGION = case_when(
      #V130 == 1 ~ "1_CHRISTIAN",
      V130 %in% c(1,3,4,5) ~ "1_Christian",
      V130 == 2 ~ "2_MUSLIM",
      V130 %in% c(6,96) ~ "3_OTHER_NORELIGION"
    ), 
    MOTHER_EDUCATION = case_when(
      V106 == 0 ~ "1_NO_EDUCATION",
      V106 == 1 ~ "2_PRIMARY",
      V106 %in% c(2,3) ~ "3_SECONDARY_HIGHER"
    ),
    
    MARITAL_STATUS = case_when(
      V501 == 0 ~ "1_SINGLE",
      V501 %in% c(1,2) ~ "2_MARRIED",
      V501 %in% c(3,4,5) ~ "3_WIDOWED_DIVORCE"
    ),
    RESIDENCE = dplyr::recode(V025, "1" = "1_URBAN", "2" = "2_RURAL"),
    
    REGION = case_when(
      V024  %in% c(1,2,3) ~ "1_NORTH",
      V024 %in% c(4,5,6,7) ~ "2_CENTER",
      V024 %in% c(8,9,10,11) ~ "3_SOUTH"
    ),
    PROVINCE = factor(case_when(
      V024 == 1 ~ "01_Niassa",
      V024 == 2 ~ "02_Cabo_Delgado",
      V024 == 3 ~ "03_Nampula",
      V024 == 4 ~ "04_Zambezia",
      V024 == 5 ~ "05_Tete",
      V024 == 6 ~ "06_Manica",
      V024 == 7 ~ "07_Sofala",
      V024 == 8 ~ "08_Inhambane",
      V024 == 9 ~ "09_Gaza",
      V024 == 10 ~ "10_Maputo_Province",
      V024 == 11 ~ "11_Maputo_City"
    )),
    
    WEALTH_INDEX = case_when(
      V190 %in% c(1,2) ~ "1_POORER",
      V190 == 3 ~ "2_MIDDLE",
      V190 %in% c(4,5) ~ "RICH",
    ),
    
    SOURCE_WATER = case_when(
      V113 %in% c(10, 11, 12, 13, 14, 20, 30, 40,51, 71, 31,43,62,21) ~ "1_IMPROVED",
      V113 %in% c(41, 42 , 61,32,96) ~ "2_UNIMPROVED"
    ),
    TYPE_SANITATION = case_when(
      V116 %in% c(10, 11, 12, 13, 15 ,20, 21, 22, 41) ~ "1_IMPROVED",
      
      V116 %in% c(14, 42, 43, 50, 51, 52, 53, 54,31,96,31,23) ~ "2_UNIMPROVED"
      
    ),
    
    MOTHER_OCCUPATION = dplyr::recode(V714, "1" = "1_YES", "0" = "2_N0"),
    
    
    DURATION_BREAST_FEED = case_when(
      M5 == 0 | M4 == 94 ~ "1_NEVER_BREAST",
      between(M5, 1,5) ~ "2_LESS_SIX_MONTH",
      between(M5, 6,35) ~ "3_MORE_SIX_MONTH",
      M5 == 93 ~ "4_EVER_BREAST_FED"
    ),
    
    RECEIVED_VITAMIN_A = case_when(
      H34 == 0 ~ "2_NO", 
      H34 == 1 ~ "1_YES"
    ),
    
    ACUTE_RESPIRATORY = case_when(
      (H31C %in% c(1,3)  & H31B == 1) ~ "1_YES",
      TRUE ~ "2_NO"
      
    ),
    
    DIARRHEA = dplyr::recode(H11, "2" = "1_YES", "0" = "2_NO"),
    
    AGE_CHILD = B19,
    
    FATHERS_AGE = V730,
    
    MOTHERS_AGE = V012,
    
    MOTHERS_AGE_CAT = case_when(
      between(MOTHERS_AGE, 15,24) ~ "1_15-24",
       between(MOTHERS_AGE,25,34) ~ "2_25-34",
      between(MOTHERS_AGE,35,49) ~ "3_35-49"
    ),
    
    WEIGHTS = V005/1000000,
    
    COMORBIDITY = case_when(
      ACUTE_RESPIRATORY == "1_YES" & DIARRHEA == "1_YES" ~ "1_YES",
      ACUTE_RESPIRATORY != "1_YES" | DIARRHEA == "1_YES" ~ "2_NO"
    ),
    
    HEAD_HOUSEHOLD = dplyr::recode( V151, "1" = "1_MALE", "2" = "2_FEMALE"),
    NUMBER_HOUSEHOLD = if_else(V136 < 5, "1_LESS_FIVA", "2_FIVE_MORE"),
    
    
    ENERGY_SOURCE = case_when(
      V161 %in% c(1, 2, 3, 4, 5, 6, 15,7,8) ~ "1_Modern_Clean",
      V161 %in% c(9, 10, 11, 12, 13, 14, 17,16) ~ "2_Traditional_Solid Biomass",
      TRUE ~ NA_character_
    ),
    
    ACCESS_MEDIA = case_when(
      V157 %in% c(1,2,3) |  V158 %in% c(1,2,3) | V159 %in% c(1,2,3) ~ "1_YES",
      TRUE ~ "2_NO"
    ),
    
    newspaper_never = if_else(V157 == 0,1,0),
    newspaper_less_week = if_else(V157 == 1,1,0),
    newspaper_once_week = if_else(V157 == 2, 1,0),
    newspaper_every_day = if_else(V157 == 3, 1, 0),
    
    television_never = if_else(V158 == 0,1,0),
    television_less_week = if_else(V158 == 1, 1, 0),
    television_once_week = if_else(V158 == 2, 1,0),
    television_every_day = if_else(V158 == 3,1,0),
    
    radio_never = if_else(V159 == 0,1,0),
    radio_less_week = if_else(V159 == 1,1,0),
    radio_once_week = if_else(V159 == 2, 1, 0),
    radio_every_day = if_else(V159 == 3, 1, 0),
    
    internet_never = if_else(V171B == 0, 1, 0),
    internet_less_week = if_else(V171B == 1, 1, 0),
    internet_once_week = if_else(V171B == 2, 1, 0),
    internet_every_day = if_else(V171B == 3, 1, 0),
    
    
    
    bcg = H2 %in% c(1, 2, 3),
    dpt1 = H3 %in% c(1, 2, 3),
    dpt2 = H5 %in% c(1, 2, 3),
    dpt3 = H7 %in% c(1, 2, 3),
    polio1 = H4 %in% c(1, 2, 3),
    polio2 = H6 %in% c(1, 2, 3),
    polio3 = H8 %in% c(1, 2, 3),
    measles = H9 %in% c(1, 2, 3),
    
   fully_vaccinated = bcg & dpt1 & dpt2 & dpt3 & polio1 & polio2 & polio3 & measles,
   FULL_VACCIN = case_when(
     fully_vaccinated == TRUE ~ "1_YES",
     fully_vaccinated == FALSE ~ "2_NO"
   ),
   
   NUMBER_CHILD_FIVE = case_when(
     V137 <3 ~ "1_Less_Three",
     V137 >=3 ~ "2_Greater_Three"
   ),
   
   DISTANCE_HOSPITAL = case_when(
     V467D == 1 ~ "1_BIG_PROBLEM",
     V467D == 2 ~ "2_NOT_BIG_PROBLEM"
   ),
   
   
   stunted = case_when(
     HW70 < -2 ~ "Stunted",
     HW70 >= -2 ~ "Not Stunted",
     TRUE ~ NA_character_
   ),
   wasted = case_when(
     HW71 < -2 ~ "Wasted",
     HW71 >= -2 ~ "Not Wasted",
     TRUE ~ NA_character_
   ),
   underweight = case_when(
     HW72 < -2 ~ "Underweight",
     HW72 >= -2 ~ "Not Underweight",
     TRUE ~ NA_character_
   ),
   
   ENOUGH_WATER = dplyr::recode(HV201B, "0" = "2_NO", "1" = "1_YES"),
   WATER_TREATMENT = dplyr::recode(HV237, "0" = "2_NO", "1" = "1_YES"),
   PLACE_WASH_HANDS = case_when(
     HV230A %in% c(1,2) ~ "1_OBSERVED",
     HV230A %in% c(3,4,5) ~ "2_NOT_OBSERVED"
   ),
   BIRTH_ORDER = case_when(
     between(BORD, 1,3 ) ~ "1_1-3",
     between(BORD, 4,6 ) ~ "2_4-6",
     BORD > 6 ~ "3_>6"
   )
   
   
  
    
    

)|> dplyr::filter(B5 == 1 & HV103 ==1 & HV042 == 1)



#construnct media access using PCA
media_index <- prcomp(~ newspaper_never + newspaper_less_week + newspaper_once_week +
                        newspaper_every_day + television_never + television_less_week +
                        television_once_week + television_every_day + radio_never +
                        radio_less_week + radio_once_week + radio_every_day + 
                        internet_never + internet_less_week + internet_once_week + internet_every_day,
                         kid_df, center = TRUE)

# extract the score to the define the media index 
media_data <- kid_df |>
  dplyr::select(newspaper_never , newspaper_less_week , newspaper_once_week ,
                  newspaper_every_day , television_never , television_less_week ,
                  television_once_week , television_every_day , radio_never ,
                  radio_less_week , radio_once_week , radio_every_day , 
                  internet_never , internet_less_week , internet_once_week , internet_every_day)

kid_df$media_score <- as.numeric(as.matrix(media_data) %*% media_index$rotation[, 1])

kid_df <- kid_df |>
  mutate(
    media_tertiles = ntile(media_score, 3),

    media_access_cat = case_when(
      media_tertiles == 1 ~ "1_LOW",
      media_tertiles == 2 ~ "2_MODERATE",
      media_tertiles == 3 ~ "3_HIGH"
    ),
    media_access_cat1 = case_when(
      media_score < -1.4576326 ~ "1_LOW",
      between(media_score, -1.4576326, -0.485585) ~ "2_MODERATE",
      media_score > -0.485585 ~ "3_HIGH"
    )
  )


table(kid_df$media_access_cat1)


#---------- read the spatial data 

path_map <- '/Users/rachidmuleia/Dropbox/INS/ARTIGO_COPULA_BIVARIATE/TABELAS'
map_moz <- st_read(paste(path_map, "MZGE81FL.shp", sep = '/'))


#------------------merge survey data with spatial data ------------------------------------------------------

var_exp <- c("SEX_CHILD", "RELIGION", "MOTHER_EDUCATION",  "MARITAL_STATUS",
             "RESIDENCE", "REGION", "WEALTH_INDEX", "SOURCE_WATER", "TYPE_SANITATION", 
             "MOTHER_OCCUPATION", "RECEIVED_VITAMIN_A", "HEAD_HOUSEHOLD", "NUMBER_HOUSEHOLD", 
             "ENERGY_SOURCE", "AGE_CHILD", "MOTHERS_AGE", 
             "NUMBER_CHILD_FIVE", "malaria_response", "anemia_response", "WEIGHTS", 
             "DIARRHEA", "ACUTE_RESPIRATORY", "BIRTH_ORDER",
             "ENOUGH_WATER", "WATER_TREATMENT", "PLACE_WASH_HANDS", "media_access_cat1",
             "floor_material", "roof_material", "wall_material", "number_mosquito_net",
             "has_mosquito_net", "stunted", "underweight", "wasted", "slept_under_net", "had_fever", "had_diarreha") 




kid_df <- merge(kid_df[,c("V001", "V022", "PROVINCE", var_exp)], map_moz[, c("DHSCLUST", "LATNUM", "LONGNUM")], by.x = "V001", by.y = "DHSCLUST")



#------------------------- Sample description ------------------------------------------------------------
descriptive_pri<-function(data, surveydesign, vector_var,rd){
  prop_svy<-list()
  tab<-list()
  for(i in 1:length(vector_var)){
    prop_svy[[i]]=svymean(~data[,vector_var[i]], surveydesign, na.rm=TRUE)
    tab[[i]]<-table(data[,vector_var[i]])
  }
  conf_int<-lapply(prop_svy, confint)
  pop<-lapply(prop_svy,function(x){round(x*100,rd)})
  conf<-lapply(conf_int,function(x){round(x*100,rd)})
  vec<-list()
  vec_res<-list()
  for(i in 1: length(prop_svy)){
    
    vec[[i]]<-paste(pop[[i]][1:length(prop_svy[[i]])], ' (', paste(conf[[i]][,1],conf[[i]][,2],sep='-'), ')', sep='')
    vec_res[[i]]<-data.frame(Var=rep(vector_var[i],length(names(tab[[i]]))),categoria=names(tab[[i]]),N=tab[[i]],Est=t(t(vec[[i]])))
  }
  result<-do.call(rbind, vec_res)
  return(result)
}



kid_df <- kid_df |>
  mutate(comorbid = case_when(
    malaria_response == 1 & anemia_response == 1 ~ 1, 
    TRUE ~ 0
  ),
  comorbid = factor(comorbid, level = c(0,1), labels = c("2_NO", "1_YES"))
  ) |>
  filter( !is.na(malaria_response) & !is.na(anemia_response))

kid_desing <-svydesign(id=~V001, strata=~V022, data=kid_df, weights =~WEIGHTS, nest = TRUE)

var_explanatory <- c("SEX_CHILD", "RELIGION", "MOTHER_EDUCATION","MARITAL_STATUS",
                     "RESIDENCE", "REGION", "WEALTH_INDEX",
                     "MOTHER_OCCUPATION", 
                     "RECEIVED_VITAMIN_A", "HEAD_HOUSEHOLD" ,"NUMBER_HOUSEHOLD", "NUMBER_CHILD_FIVE",  "BIRTH_ORDER",
                     "ENOUGH_WATER",
                     "WATER_TREATMENT", "PLACE_WASH_HANDS" ,"stunted", "had_fever", "has_mosquito_net", "underweight")

sample_tab <- descriptive_pri(data = kid_df, surveydesign = kid_desing, vector_var = var_explanatory, rd = 1)

descriptive_pri(data = kid_df, surveydesign = kid_desing, vector_var = "malaria_response", rd = 1)
descriptive_pri(data = kid_df, surveydesign = kid_desing, vector_var = "anemia_response", rd = 1)



descriptive_pri(data = kid_df, surveydesign = kid_desing, vector_var = "comorbid", rd = 1)

rio::export(sample_tab, paste(save_tables, "DESCRIPTIVE_TABLE.xlsx", sep = '/'))

# ---------------------- compute the prevalence by selected covariates -----------------------------------

# function to compute the prevalence and chisquare test
cross_svy <- function(data, var_vec, response, tsdesign){
  
  if(length(na.omit(unique(data[,response]))) != 2) {
    stop("Error: response must have two categories")
  }
  
  list_for<- lapply(var_vec, \(x){
    as.formula(paste("~",paste(x, response, sep = "+")))
  })
  
  prop_svy <- lapply(list_for, \(x){
    round(prop.table(svytable(x, design = tsdesign),1)*100,1)
  })
  
  p_value <- lapply(list_for, \(x){
    svychisq(x, design = tsdesign)
  })
  
  raw_table <- lapply(var_vec, \(x){
    table(data[,x], data[,response])
  })
  
  
  p_value <- lapply(list_for, \(x){
    svychisq(x, design = tsdesign)
  })
  
  table_ls <- list()
  for(i in 1: length(var_vec)){
    col1<-paste(raw_table[[i]][,1], " (",  prop_svy[[i]][,1], ")",sep = "")
    
    col2<-paste(raw_table[[i]][,2], " (",  prop_svy[[i]][,2], ")",sep = "")
    
    table_ls[[i]] <- data.frame(var = rep(var_vec[i],length(rownames(raw_table[[i]]))),
                                category = rownames(raw_table[[i]]),
                                col1 = col1, col2 = col2, 
                                p_value = rep(round(p_value[[i]]$p.value,3),length(rownames(raw_table[[i]])) ))
  }
  
  

  
  table_descr <- do.call(rbind, table_ls)
  names(table_descr)[c(3,4)] <- sort(na.omit(unique(data[,response])))
  return(table_descr)
}


kid_df$malaria_response <- factor(kid_df$malaria_response, levels = c(0,1), labels = c("2_NO", "1_YES"))
kid_df$anemia_response <- factor(kid_df$anemia_response, levels = c(0,1), labels = c("2_NO", "1_YES"))
kid_df$media_access_cat1 <- factor(kid_df$media_access_cat1)
kid_df <- kid_df |>
  mutate(comorbid = case_when(
    malaria_response == "1_YES" & anemia_response == "1_YES" ~ 1, 
    TRUE ~ 0
  ))
kid_desing <-svydesign(id=~V001, strata=~V022, data=kid_df, weights =~WEIGHTS, nest = TRUE)


malaria_crosstab <- cross_svy(data = kid_df, var_vec = var_explanatory, response = "malaria_response", tsdesign = kid_desing)
anemia_crosstab <-cross_svy(data = kid_df, var_vec = var_explanatory, response = "anemia_response", tsdesign = kid_desing)

cross_svy(data = kid_df, var_vec = "malaria_response", response = "anemia_response", tsdesign = kid_desing)

prop.table(svytable(~malaria_response+anemia_response, design = kid_desing))


comorbidit_crosstab <-cross_svy(data = kid_df, var_vec = var_explanatory, response = "comorbid", tsdesign = kid_desing)



rio::export(malaria_crosstab , paste(save_tables, "TABELA_MALARIA.xlsx",sep = "/"))
rio::export(anemia_crosstab ,  paste(save_tables, "TABELA_ANEMIA.xlsx",sep = "/"))
rio::export(comorbidit_crosstab, paste(save_tables, "TABELA_COMORBIDIT.xlsx",sep = "/"))




#------------------------------- fit regression model - copula bivariate ----------------------------------------------------

# GJRM / svyglm need 0/1 numeric outcomes (tables used factor labels above)
kid_df$malaria_response <- as.integer(kid_df$malaria_response == "1_YES")
kid_df$anemia_response  <- as.integer(kid_df$anemia_response == "1_YES")

# run bivariate logistic regression to select important covariate

var_exp <- c("SEX_CHILD", "RELIGION", "MOTHER_EDUCATION",  "MARITAL_STATUS",
             "RESIDENCE", "WEALTH_INDEX", 
             "MOTHER_OCCUPATION", "RECEIVED_VITAMIN_A", "HEAD_HOUSEHOLD", "NUMBER_HOUSEHOLD", 
             "AGE_CHILD", "MOTHERS_AGE", 
             "NUMBER_CHILD_FIVE", "malaria_response", "anemia_response", "WEIGHTS", 
              "BIRTH_ORDER",
             "ENOUGH_WATER", "WATER_TREATMENT", "PLACE_WASH_HANDS",
             "has_mosquito_net", "stunted", "underweight", "had_fever", "had_diarreha") 


kid_desing <-svydesign(id=~V001, strata=~V022, data=kid_df[, c("V001", "V022",var_exp) ], weights =~WEIGHTS, nest = TRUE)



# fit the bivariate logistic regressioxn for diarrhea
var_exp1 <- var_exp[-which(var_exp %in% c("malaria_response", "anemia_response", "WEIGHTS", "AGE_CHILD", "MOTHERS_AGE"))]
bivariate_model <- list()
for(i in 1:length(var_exp1)){
  bivariate_model[[i]] <- svyglm(as.formula(paste("malaria_response ~ ", var_exp1[i])), design = kid_desing, family =quasibinomial())
}

summ_model <- lapply(bivariate_model, summary)
var_selected <- c()
var_not_selected <- c()
for(i in 1:length(var_exp1)){
  if( any(summ_model[[i]]$coefficients[-1,4] < 0.25)){
    var_selected[i] <- var_exp1[i]
  } else {
    var_not_selected[i] <- var_exp1[i]
  }
}



var_marginal_malaria <- na.omit(var_selected)
var_marginal_malaria <- var_marginal_malaria
#var_marginal_malaria <- var_marginal_malaria[-c(1,26,16,12,5,20,17,13,11,3)]


bivariate_model_anemia <- list()

for(i in 1:length(var_exp1)){
  bivariate_model_anemia[[i]] <- svyglm(as.formula(paste("anemia_response ~ ", var_exp1[i])), design = kid_desing, family =quasibinomial())
}

summ_model_ari <- lapply(bivariate_model_anemia, summary)
var_selected_ari <- c()
var_not_selected_ari <- c()
for(i in 1:length(var_exp1)){
  if( any(summ_model_ari[[i]]$coefficients[-1,4] < 0.25)){
    var_selected_ari[i] <- var_exp1[i]
  } else {
    var_not_selected_ari[i] <- var_exp1[i]
  }
}


var_marginal_anemia <- na.omit(var_selected_ari) 


#var_marginal_anemia <-var_marginal_anemia[-c(17,18,19,20,21, 23,24,25,14,12,11,10,4)]

#------------------------------------------- fit the copula bivariate model --------------------------------------------



eq1 <- as.formula(paste("malaria_response~", paste(c(var_marginal_malaria, "has_mosquito_net"), collapse = "+"),"+s(AGE_CHILD)+s(MOTHERS_AGE)+s(LONGNUM, LATNUM)"))


eq2 <- as.formula(paste("anemia_response~", paste(var_marginal_anemia, collapse = "+"),"+s(AGE_CHILD)+s(MOTHERS_AGE)+s(LONGNUM, LATNUM)"))

fl <- list(eq1, eq2)

# Columns needed for GJRM (avoid missing columns like MOTHERS_AGE_CAT / wall_material)
vars_gjrm <- unique(c(
  "LONGNUM", "LATNUM", "WEIGHTS",
  var_exp1, var_marginal_malaria, var_marginal_anemia,
  "has_mosquito_net", "malaria_response", "anemia_response",
  "AGE_CHILD", "MOTHERS_AGE"
))
dat_gjrm <- kid_df[, vars_gjrm]

# Set TRUE only if you want the full 23-copula family search (very slow)
RUN_FULL_COPULA_FAMILY_SEARCH <- FALSE

if (isTRUE(RUN_FULL_COPULA_FAMILY_SEARCH)) {
  out <- gjrm(fl, margins = c("probit", "probit"), copula = "C0",
              model = "B", data = dat_gjrm, weights = dat_gjrm[, "WEIGHTS"])
  summary(out)

  copula_family <- c("N", "C0", "C90", "C180", "C270", "GAL0", "GAL90",
                     "GAL180", "GAL270", "J0", "J90", "J180", "J270",
                     "G0", "G90", "G180", "G270", "F", "AMH", "FGM",
                     "T", "PL", "HO")

  model1 <- list()
  for (i in seq_along(copula_family)) {
    model1[[i]] <- gjrm(fl, margins = c("probit", "probit"), copula = copula_family[i],
                        model = "B", data = dat_gjrm, weights = dat_gjrm[, "WEIGHTS"])
  }
  AIC_model1 <- unlist(lapply(model1, AIC))
  BIC_model1 <- unlist(lapply(model1, BIC))
  print(copula_family[which.min(AIC_model1)])
  print(copula_family[which.min(BIC_model1)])

  model2 <- list()
  for (i in seq_along(copula_family)) {
    model2[[i]] <- gjrm(fl, margins = c("logit", "logit"), copula = copula_family[i],
                        model = "B", data = dat_gjrm, weights = dat_gjrm[, "WEIGHTS"])
  }
  AIC_model2 <- unlist(lapply(model2, AIC))
  BIC_model2 <- unlist(lapply(model2, BIC))
  print(copula_family[which.min(AIC_model2)])
  print(copula_family[which.min(BIC_model2)])

  model3 <- list()
  for (i in seq_along(copula_family)) {
    model3[[i]] <- gjrm(fl, margins = c("logit", "probit"), copula = copula_family[i],
                        model = "B", data = dat_gjrm, weights = dat_gjrm[, "WEIGHTS"])
  }
  AIC_model3 <- unlist(lapply(model3, AIC))
  print(copula_family[which.min(AIC_model3)])

  model4 <- list()
  for (i in seq_along(copula_family)) {
    model4[[i]] <- gjrm(fl, margins = c("probit", "logit"), copula = copula_family[i],
                        model = "B", data = dat_gjrm, weights = dat_gjrm[, "WEIGHTS"])
  }
  AIC_model4 <- unlist(lapply(model4, AIC))
  print(copula_family[which.min(AIC_model4)])
}

# Selected specification from prior search: logit-logit Gumbel (G0)
model2_final <- gjrm(
  fl,
  margins = c("logit", "logit"),
  copula = "G0",
  model = "B",
  data = dat_gjrm,
  weights = dat_gjrm[, "WEIGHTS"]
)
summary(model2_final)
#--------------------- EA-level random effect (enumeration area = V001) --------------------
# Compare selected bivariate copula (logit-logit, Gumbel G0) with vs without
# a cluster random effect s(V001, bs = "re") on both margins.

kid_df$V001_f <- factor(kid_df$V001)

eq1_re <- as.formula(paste(
  "malaria_response~",
  paste(c(var_marginal_malaria, "has_mosquito_net"), collapse = "+"),
  "+s(AGE_CHILD)+s(MOTHERS_AGE)+s(LONGNUM, LATNUM)+s(V001_f, bs='re')"
))
eq2_re <- as.formula(paste(
  "anemia_response~",
  paste(var_marginal_anemia, collapse = "+"),
  "+s(AGE_CHILD)+s(MOTHERS_AGE)+s(LONGNUM, LATNUM)+s(V001_f, bs='re')"
))
fl_re <- list(eq1_re, eq2_re)

# V001 and V022 are the design PSU and stratum. They are not in the linear
# predictor; they are kept so adjCovSD() can use the same rows as the fit.
vars_copula_re <- unique(c("V001", "V022", "V001_f", "PROVINCE", vars_gjrm))
dat_copula_re <- kid_df[, vars_copula_re]

# Baseline without RE (same specification / data as model2_final)
model2_final_nore <- gjrm(
  fl,
  margins = c("logit", "logit"),
  copula = "G0",
  model = "B",
  data = dat_copula_re,
  weights = dat_copula_re[, "WEIGHTS"]
)

# With EA random effect on both margins
model2_final_re <- gjrm(
  fl_re,
  margins = c("logit", "logit"),
  copula = "G0",
  model = "B",
  data = dat_copula_re,
  weights = dat_copula_re[, "WEIGHTS"]
)

summary(model2_final_re)
aic_nore <- AIC(model2_final_nore)
bic_nore <- BIC(model2_final_nore)
aic_re   <- AIC(model2_final_re)
bic_re   <- BIC(model2_final_re)

# Likelihood ratio test (nested models: no RE ⊂ with RE)
# H0: EA-level random-effect variances = 0 on both margins
ll_nore <- logLik(model2_final_nore)
ll_re   <- logLik(model2_final_re)
lrt_stat <- as.numeric(2 * (ll_re - ll_nore))
edf_nore <- as.numeric(attr(ll_nore, "df"))
edf_re   <- as.numeric(attr(ll_re, "df"))
delta_edf <- edf_re - edf_nore

# Test the 2 variance components (one s(V001_f, bs='re') per margin).
# Do NOT use delta_edf as df for this test (that would treat RE levels as fixed effects).
df_vc <- 2
p_lrt <- pchisq(lrt_stat, df = df_vc, lower.tail = FALSE)

# Boundary correction (variances tested at the boundary 0):
# mixture 0.25*chi^2(0) + 0.5*chi^2(1) + 0.25*chi^2(2)
# For LRT > 0, chi^2(0) contributes 0 to the upper-tail probability.
p_lrt_boundary <- 0.5 * pchisq(lrt_stat, df = 1, lower.tail = FALSE) +
  0.25 * pchisq(lrt_stat, df = 2, lower.tail = FALSE)

compare_re <- data.frame(
  Model = c("Without EA random effect", "With EA random effect s(V001_f, bs='re')"),
  logLik = c(as.numeric(ll_nore), as.numeric(ll_re)),
  edf = c(edf_nore, edf_re),
  AIC = c(aic_nore, aic_re),
  BIC = c(bic_nore, bic_re),
  delta_AIC = c(0, aic_re - aic_nore),
  delta_BIC = c(0, bic_re - bic_nore)
)
print(compare_re)

lrt_re <- data.frame(
  Comparison = "With EA RE vs without EA RE",
  logLik_no_RE = as.numeric(ll_nore),
  logLik_with_RE = as.numeric(ll_re),
  LRT = lrt_stat,
  df_variance_components = df_vc,
  p_value_chi2 = p_lrt,
  p_value_boundary_mixture = p_lrt_boundary,
  delta_edf_info = delta_edf
)
print(lrt_re)
message(
  sprintf(
    "LRT = %.2f on %d df (variance components); p = %.4g (chi2), p = %.4g (boundary mixture)",
    lrt_stat, df_vc, p_lrt, p_lrt_boundary
  )
)
message(
  "Preferred by AIC: ",
  compare_re$Model[which.min(compare_re$AIC)],
  " | Preferred by BIC: ",
  compare_re$Model[which.min(compare_re$BIC)]
)
rio::export(compare_re, paste(save_tables, "COMPARE_AIC_BIC_EA_RE.xlsx", sep = "/"))
rio::export(lrt_re, paste(save_tables, "LRT_EA_RE.xlsx", sep = "/"))

#--------------------- Province in the random-effect model ------------------------------
# Sampling strata are province by place of residence. PROVINCE (V024) is added
# to model2_final_re. REGION is a collapse of province, so it is removed here.
# Coefficients become within-province associations. The spatial spline then
# describes residual geographic variation after the province means.
# A session built before PROVINCE was kept does not have that column.
# Province is constant within V001, so it is matched from the survey file.
if (!"PROVINCE" %in% names(dat_copula_re)) {
  prov_src <- as.data.frame(rio::import(kid_path, col_select = c("V001", "V024")))
  prov_src <- unique(prov_src)
  prov_src$V024 <- as.integer(prov_src$V024)
  prov_src$PROVINCE <- factor(dplyr::case_when(
    prov_src$V024 == 1 ~ "01_Niassa",
    prov_src$V024 == 2 ~ "02_Cabo_Delgado",
    prov_src$V024 == 3 ~ "03_Nampula",
    prov_src$V024 == 4 ~ "04_Zambezia",
    prov_src$V024 == 5 ~ "05_Tete",
    prov_src$V024 == 6 ~ "06_Manica",
    prov_src$V024 == 7 ~ "07_Sofala",
    prov_src$V024 == 8 ~ "08_Inhambane",
    prov_src$V024 == 9 ~ "09_Gaza",
    prov_src$V024 == 10 ~ "10_Maputo_Province",
    prov_src$V024 == 11 ~ "11_Maputo_City"
  ))
  dat_copula_re$PROVINCE <- prov_src$PROVINCE[match(dat_copula_re$V001, prov_src$V001)]
  if (anyNA(dat_copula_re$PROVINCE)) {
    stop("PROVINCE could not be matched to every cluster in dat_copula_re.")
  }
}
drop_region <- function(x) setdiff(x, "REGION")
eq1_prov <- as.formula(paste(
  "malaria_response~",
  paste(c(drop_region(var_marginal_malaria), "has_mosquito_net", "PROVINCE"), collapse = "+"),
  "+s(AGE_CHILD)+s(MOTHERS_AGE)+s(LONGNUM, LATNUM)+s(V001_f, bs='re')"
))
eq2_prov <- as.formula(paste(
  "anemia_response~",
  paste(c(drop_region(var_marginal_anemia), "PROVINCE"), collapse = "+"),
  "+s(AGE_CHILD)+s(MOTHERS_AGE)+s(LONGNUM, LATNUM)+s(V001_f, bs='re')"
))
model2_final_re_prov <- gjrm(
  list(eq1_prov, eq2_prov),
  margins = c("logit", "logit"),
  copula = "G0",
  model = "B",
  data = dat_copula_re,
  weights = dat_copula_re[, "WEIGHTS"]
)
summary(model2_final_re_prov)

prov_term_se <- function(fit, model_name) {
  summ <- summary(fit)
  tabs <- lapply(1:2, function(margin) {
    tab <- as.data.frame(
      summ[[paste0("tableP", margin)]],
      stringsAsFactors = FALSE, check.names = FALSE
    )
    data.frame(
      margin = if (margin == 1) "malaria" else "anemia",
      term = rownames(tab),
      estimate = tab[, "Estimate"],
      std_error = tab[, "Std. Error"],
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, tabs)
  names(out)[names(out) == "estimate"] <- paste0("estimate_", model_name)
  names(out)[names(out) == "std_error"] <- paste0("se_", model_name)
  out
}
compare_province <- merge(
  prov_term_se(model2_final_re, "re"),
  prov_term_se(model2_final_re_prov, "province"),
  by = c("margin", "term")
)
compare_province$delta_estimate <- compare_province$estimate_province - compare_province$estimate_re
compare_province$se_ratio <- compare_province$se_province / compare_province$se_re
compare_province <- compare_province[order(compare_province$margin, compare_province$term), ]
rownames(compare_province) <- NULL
compare_province_fit <- data.frame(
  Model = c("model2_final_re", "model2_final_re plus PROVINCE"),
  logLik = c(as.numeric(logLik(model2_final_re)), as.numeric(logLik(model2_final_re_prov))),
  edf = c(attr(logLik(model2_final_re), "df"), attr(logLik(model2_final_re_prov), "df")),
  AIC = c(AIC(model2_final_re), AIC(model2_final_re_prov)),
  BIC = c(BIC(model2_final_re), BIC(model2_final_re_prov)),
  theta = c(model2_final_re$theta.a, model2_final_re_prov$theta.a)
)
print(compare_province_fit)
print(compare_province)
rio::export(compare_province_fit, paste(save_tables, "COMPARE_PROVINCE_FIT.xlsx", sep = "/"))
rio::export(compare_province, paste(save_tables, "COMPARE_PROVINCE_COEF.xlsx", sep = "/"))

# Summary of RE variance components (if fitted)
summary(model2_final_re)
res.check(model2_final_re, intervals = TRUE)


# Compute Kendall's tau for the Frank copula (EA random-effect model)
# Frank: tau(theta) = 1 - (4/theta) * (1 - D1(theta)),
# where D1 is the Debye function of order 1.

# Compute the Debye function of order 1
d1 <- integrate(function(t) t / expm1(t), lower = 0, upper = model2_final_re$theta.a)$value/model2_final_re$theta.a
tau_frank <- 1 - (4 / model2_final_re$theta.a) * (1 - d1)
print(tau_frank)


# Now lets plot the spline effects for the best model with EA random effect for child's age and mother's age
# let's use ggplot2 to plot the spline effects
smooth_data <- plot(model2_final_re, eq = 1,select = 1, term = "s(AGE_CHILD)", plot = FALSE)
smooth_data1 <- plot(model2_final_re, eq = 1,select = 2, term = "s(MOTHERS_AGE)", plot = FALSE)
smooth_data2 <- plot(model2_final_re, eq = 2,select = 1, term = "s(AGE_CHILD)", plot = FALSE)
smooth_data3 <- plot(model2_final_re, eq = 2,select = 2, term = "s(MOTHERS_AGE)", plot = FALSE)

df_smooth <- data.frame(
  x = smooth_data[[1]]$x,
  fit = smooth_data[[1]]$fit,
  se = smooth_data[[1]]$se
) %>%
  mutate(
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )

df_smooth1 <- data.frame(
  x = smooth_data1[[2]]$x,
  fit = smooth_data1[[2]]$fit,
  se = smooth_data1[[2]]$se
) %>%
  mutate(
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )

df_smooth2 <- data.frame(
  x = smooth_data2[[1]]$x,
  fit = smooth_data2[[1]]$fit,
  se = smooth_data2[[1]]$se
) %>%
  mutate(
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )

df_smooth3 <- data.frame(
  x = smooth_data3[[2]]$x,
  fit = smooth_data3[[2]]$fit,
  se = smooth_data3[[2]]$se
) %>%
  mutate(
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )

# Publication theme for smooth-effect panels
theme_pub_smooth <- theme_bw(base_size = 14) +
  theme(
    axis.title = element_text(face = "bold", size = 13, colour = "black"),
    axis.text = element_text(size = 12, colour = "black"),
    axis.line = element_line(colour = "black", linewidth = 0.6),
    axis.ticks = element_line(colour = "black", linewidth = 0.5),
    panel.grid.major = element_line(colour = "grey90", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.8),
    plot.margin = margin(6, 8, 6, 6)
  )

malaria_plot_child_re <- ggplot(df_smooth, aes(x = x, y = fit)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.5) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey70", alpha = 0.35, colour = NA) +
  geom_line(colour = "#000000", linewidth = 1.1) +
  annotate("text", x = min(df_smooth$x, na.rm = TRUE), y = 2.2,
           label = "(a)", size = 5, fontface = "bold", hjust = 0) +
  labs(
    x = "Child's age (months)",
    y = "Effect on malaria"
  ) +
  coord_cartesian(ylim = c(-4, 2.5), expand = TRUE) +
  theme_pub_smooth

malaria_plot_mother_re <- ggplot(df_smooth1, aes(x = x, y = fit)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.5) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey70", alpha = 0.35, colour = NA) +
  geom_line(colour = "#000000", linewidth = 1.1) +
  annotate("text", x = min(df_smooth1$x, na.rm = TRUE),
           y = 2.2,
           label = "(c)", size = 5, fontface = "bold", hjust = 0, vjust = 1) +
  labs(
    x = "Mother's age (years)",
    y = "Effect on malaria"
  ) + 
  coord_cartesian(ylim = c(-4, 2.5), expand = TRUE) +
  theme_pub_smooth

anemia_plot_child_re <- ggplot(df_smooth2, aes(x = x, y = fit)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.5) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey70", alpha = 0.35, colour = NA) +
  geom_line(colour = "#000000", linewidth = 1.1) +
  annotate("text", x = min(df_smooth2$x, na.rm = TRUE), y = 2.2,
           label = "(b)", size = 5, fontface = "bold", hjust = 0) +
  labs(
    x = "Child's age (months)",
    y = "Effect on anaemia"
  ) +
  coord_cartesian(ylim = c(-4, 2.5), expand = TRUE) +
  theme_pub_smooth

anemia_plot_mother_re <- ggplot(df_smooth3, aes(x = x, y = fit)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.5) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "grey70", alpha = 0.35, colour = NA) +
  geom_line(colour = "#000000", linewidth = 1.1) +
  annotate("text", x = min(df_smooth3$x, na.rm = TRUE),
           y = 2.2,
           label = "(d)", size = 5, fontface = "bold", hjust = 0, vjust = 1) +
  labs(
    x = "Mother's age (years)",
    y = "Effect on anaemia"
  ) +
  coord_cartesian(ylim = c(-4, 2.5), expand = TRUE) +
  theme_pub_smooth

all_plot_re <- (malaria_plot_child_re | anemia_plot_child_re) /
  (malaria_plot_mother_re | anemia_plot_mother_re)

ggsave(
  paste(save_tables, "smooth_effects_RE.jpeg", sep = "/"),
  plot = all_plot_re,
  width = 8.5,
  height = 8,
  dpi = 600
)
ggsave(
  paste(save_tables, "smooth_effects_RE.pdf", sep = "/"),
  plot = all_plot_re,
  width = 8.5,
  height = 8
)



# Geographic distribution of estimated probabilities and dependence structure from the copula model. 
#(a)  marginal probability of malaria.  
#(b) Marginal probability of moderate-to-severe anaemia. 
#(c) Joint probability of malaria and moderate-to-severe anaemia . 
#(d) Spatial variation of Kendall’s $\tau$, representing the strength of dependence between the two conditions

# ---- Spatial prediction maps (a–d) ------------------------------------------------
# Margins keep spatial smooths; copula parameter varies spatially via s(LONGNUM, LATNUM)
# so Kendall's tau can vary over space. EA RE is omitted for grid prediction.

eq3_map <- ~ s(LONGNUM, LATNUM)
fl_map <- list(eq1, eq2, eq3_map)

model_map_spatial <- gjrm(
  fl_map,
  margins = c("logit", "logit"),
  copula = "F",   # Frank (matches Kendall-tau calculation used in the paper)
  model = "B",
  data = dat_gjrm,
  weights = dat_gjrm[, "WEIGHTS"]
)

path_map_admin <- "/Users/rachidmuleia/Dropbox/INS/ARTIGO_SEX_DEBUT/DATA"
path_shape <- "/Users/rachidmuleia/Dropbox/PhD Material/OMS  Consultoria/Data Science/Consultoria OMS/Bases de Dados/SHAPEFILE"
shape_f <-  st_read(paste(path_shape,"I_CapacidadeAdaptativa.shp",sep = "/"), quiet = TRUE)

map_admin <- st_read(paste(path_map_admin, "MOZ-level_1.shp", sep = "/"), quiet = TRUE)
map_admin <- shape_f
if (is.na(st_crs(map_admin))) {
  st_crs(map_admin) <- 4326
}

grd_map <- st_make_grid(map_admin, n = 200)
idx_map <- which(lengths(st_intersects(grd_map, map_admin)) > 0)
fishnet_map <- grd_map[idx_map]
grid_map <- as.data.frame(st_coordinates(fishnet_map)[, c("X", "Y")])
names(grid_map) <- c("LONGNUM", "LATNUM")

# Reference covariate profile (means / modal categories)
grid_map <- grid_map |>
  mutate(
    RELIGION = unique(na.omit(kid_df$RELIGION))[1],
    MOTHER_EDUCATION = unique(na.omit(kid_df$MOTHER_EDUCATION))[1],
    MARITAL_STATUS = unique(na.omit(kid_df$MARITAL_STATUS))[1],
    RESIDENCE = unique(na.omit(kid_df$RESIDENCE))[1],
    WEALTH_INDEX = unique(na.omit(kid_df$WEALTH_INDEX))[1],
    MOTHER_OCCUPATION = unique(na.omit(kid_df$MOTHER_OCCUPATION))[1],
    RECEIVED_VITAMIN_A = unique(na.omit(kid_df$RECEIVED_VITAMIN_A))[1],
    HEAD_HOUSEHOLD = unique(na.omit(kid_df$HEAD_HOUSEHOLD))[1],
    NUMBER_HOUSEHOLD = unique(na.omit(kid_df$NUMBER_HOUSEHOLD))[1],
    NUMBER_CHILD_FIVE = unique(na.omit(kid_df$NUMBER_CHILD_FIVE))[1],
    AGE_CHILD = mean(kid_df$AGE_CHILD, na.rm = TRUE),
    MOTHERS_AGE = mean(kid_df$MOTHERS_AGE, na.rm = TRUE),
    BIRTH_ORDER = unique(na.omit(kid_df$BIRTH_ORDER))[1],
    WATER_TREATMENT = unique(na.omit(kid_df$WATER_TREATMENT))[1],
    ENOUGH_WATER = unique(na.omit(kid_df$ENOUGH_WATER))[1],
    PLACE_WASH_HANDS = unique(na.omit(kid_df$PLACE_WASH_HANDS))[1],
    had_fever = "1_YES",
    has_mosquito_net = "1_YES",
    stunted = "Not Stunted",
    underweight = "Not Underweight",
    SEX_CHILD = unique(na.omit(kid_df$SEX_CHILD))[1]
  )

# Align factor levels with estimation data where possible
for (v in names(grid_map)) {
  if (v %in% names(dat_gjrm) && is.factor(dat_gjrm[[v]])) {
    grid_map[[v]] <- factor(as.character(grid_map[[v]]), levels = levels(dat_gjrm[[v]]))
  }
}

grid_map$pred_joint <- NA_real_
grid_map$theta <- NA_real_
grid_map$tau <- NA_real_

message("Predicting joint probability / theta / tau over ", nrow(grid_map), " grid cells...")

for (i in seq_len(nrow(grid_map))) {
  est_i <- tryCatch(
    copula.prob(
      model_map_spatial,
      y1 = 1, y2 = 1,
      newdata = grid_map[i, , drop = FALSE],
      theta = TRUE, tau = TRUE
    ),
    error = function(e) NULL
  )
  if (!is.null(est_i)) {
    grid_map$pred_joint[i] <- as.numeric(est_i[1, 1])
    grid_map$theta[i] <- as.numeric(est_i[1, 2])
    grid_map$tau[i] <- as.numeric(est_i[1, 3])
  }
}

# Some GJRM versions return joint on % scale
if (isTRUE(max(grid_map$pred_joint, na.rm = TRUE) > 1.5)) {
  grid_map$pred_joint <- grid_map$pred_joint / 100
}

grid_map$prob_malaria <- as.numeric(
  predict(model_map_spatial, type = "response", newdata = grid_map, eq = 1)
)
grid_map$prob_anemia <- as.numeric(
  predict(model_map_spatial, type = "response", newdata = grid_map, eq = 2)
)

# Fallback tau from Debye if copula.prob did not return tau
if (all(is.na(grid_map$tau)) && exists("kendall_tau_frank")) {
  grid_map$tau <- kendall_tau_frank(grid_map$theta)
}

theme_pub_map <- theme_bw(base_size = 12) +
  theme(
    axis.line = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.6),
    legend.position = "right",
    legend.title = element_text(),
    legend.text = element_text(),
    plot.margin = margin(4, 4, 4, 4)
  )

map_outline <- st_cast(map_admin, "MULTILINESTRING")

map_a_malaria <- ggplot(grid_map) +
  geom_tile(aes(x = LONGNUM, y = LATNUM, fill = prob_malaria)) +
  geom_sf(data = map_outline, colour = "grey20", linewidth = 0.25, inherit.aes = FALSE) +
  coord_sf(lims_method = "geometry_bbox") +
  scale_fill_gradientn("",colours = terrain.colors(5)) +
  annotate("text", x = 32, y = -11.5, label = "(a)", size = 5, fontface = "bold") +
  theme_pub_map

map_b_anemia <- ggplot(grid_map) +
  geom_tile(aes(x = LONGNUM, y = LATNUM, fill = prob_anemia)) +
  geom_sf(data = map_outline, colour = "grey20", linewidth = 0.25, inherit.aes = FALSE) +
  coord_sf(lims_method = "geometry_bbox") +
  scale_fill_gradientn("",colours = terrain.colors(5))+
  annotate("text", x = 32, y = -11.5, label = "(b)", size = 5, fontface = "bold") +
  theme_pub_map

map_c_joint <- ggplot(grid_map) +
  geom_tile(aes(x = LONGNUM, y = LATNUM, fill = pred_joint)) +
  geom_sf(data = map_outline, colour = "grey20", linewidth = 0.25, inherit.aes = FALSE) +
  coord_sf(lims_method = "geometry_bbox") +
  scale_fill_gradientn("",colours = terrain.colors(5)) +
  annotate("text", x = 32, y = -11.5, label = "(c)", size = 5, fontface = "bold") +
  theme_pub_map

map_d_tau <- ggplot(grid_map) +
  geom_tile(aes(x = LONGNUM, y = LATNUM, fill = tau)) +
  geom_sf(data = map_outline, colour = "grey20", linewidth = 0.25, inherit.aes = FALSE) +
  coord_sf(lims_method = "geometry_bbox") +
  scale_fill_gradientn("",colours = terrain.colors(5)) +
  annotate("text", x = 32, y = -11.5, label = "(d)", size = 5, fontface = "bold") +
  theme_pub_map

all_map_spatial <- (map_a_malaria | map_b_anemia) / (map_c_joint | map_d_tau)

ggsave(
  paste(save_tables, "maps_prob_tau_spatial.jpeg", sep = "/"),
  plot = all_map_spatial,
  width = 9,
  height = 8.5,
  dpi = 600
)
ggsave(
  paste(save_tables, "maps_prob_tau_spatial.pdf", sep = "/"),
  plot = all_map_spatial,
  width = 9,
  height = 8.5
)
message("Saved maps_prob_tau_spatial.jpeg / .pdf")


# ----------------- RUN THE MODEL WITH RANDOM EFFECTS WITH different copula families --------------------------
# Model selection for copula family with EA random effect on both margins
# Families: Gumbel (G0), Bivariate Normal (N), Clayton 180 (C180), Joe (J0), Plackett (PL), Frank (F)

copula_family_re <- c(
  Gumbel = "G0",
  Bivariate_Normal = "N",
  Clayton_rotated_180 = "C180",
  Joe = "J0",
  Plackett = "PL",
  Frank = "F"
)

model_re_copula <- vector("list", length(copula_family_re))
names(model_re_copula) <- names(copula_family_re)

aic_re_copula <- setNames(rep(NA_real_, length(copula_family_re)), names(copula_family_re))
bic_re_copula <- setNames(rep(NA_real_, length(copula_family_re)), names(copula_family_re))
ll_re_copula  <- setNames(rep(NA_real_, length(copula_family_re)), names(copula_family_re))

for (i in seq_along(copula_family_re)) {
  fam <- unname(copula_family_re[i])
  message("Fitting EA-RE copula model: ", names(copula_family_re)[i], " (", fam, ")")
  # Reuse Frank fit from Kendall-tau chunk above
  if (fam == "F" && exists("model_frank_re") && !is.null(model_frank_re)) {
    fit_i <- model_frank_re
  } else {
    fit_i <- tryCatch(
      gjrm(
        fl_re,
        margins = c("logit", "logit"),
        copula = fam,
        model = "B",
        data = dat_copula_re,
        weights = dat_copula_re[, "WEIGHTS"]
      ),
      error = function(e) {
        warning("Failed for copula ", fam, ": ", conditionMessage(e))
        NULL
      }
    )
  }
  model_re_copula[[i]] <- fit_i
  if (!is.null(fit_i)) {
    aic_re_copula[i] <- AIC(fit_i)
    bic_re_copula[i] <- BIC(fit_i)
    ll_re_copula[i]  <- as.numeric(logLik(fit_i))
  }
}

compare_re_copula <- data.frame(
  Copula = names(copula_family_re),
  Code = unname(copula_family_re),
  logLik = ll_re_copula,
  AIC = aic_re_copula,
  BIC = bic_re_copula,
  row.names = NULL
)
compare_re_copula <- compare_re_copula[order(compare_re_copula$AIC), ]
compare_re_copula$delta_AIC <- compare_re_copula$AIC - min(compare_re_copula$AIC, na.rm = TRUE)
compare_re_copula$delta_BIC <- compare_re_copula$BIC - min(compare_re_copula$BIC, na.rm = TRUE)

print(compare_re_copula)
message(
  "Best EA-RE copula by AIC: ",
  compare_re_copula$Copula[which.min(compare_re_copula$AIC)],
  " | by BIC: ",
  compare_re_copula$Copula[which.min(compare_re_copula$BIC)]
)
rio::export(
  compare_re_copula,
  paste(save_tables, "COMPARE_COPULA_FAMILY_EA_RE.xlsx", sep = "/")
)

# Keep best-by-AIC RE model for downstream use
best_re_name <- compare_re_copula$Copula[which.min(compare_re_copula$AIC)]
model2_final_re <- model_re_copula[[best_re_name]]
message("model2_final_re set to best AIC family: ", best_re_name)
summary(model2_final_re)

#------------------ Extract the OR for the best model with EA random effect --------------------------
summary_model <- summary(model2_final_re)
rownames(summary_model$tableP1)

# function to extract OR 
extract_or_copula <- function(obj_summary,rd, rd.pvalue){
  or <- exp(obj_summary[,1])
  p_value <- obj_summary[,4]
  ci_l <- obj_summary[,1] - 1.96*obj_summary[,2]
  ci_s <- obj_summary[,1] + 1.96*obj_summary[,2]
  or_pvalue <- data.frame(variables =rownames(obj_summary), OR =  paste(round(or,rd), " (", round(exp(ci_l),2), "-", round(exp(ci_s),2), ")",sep = ""), p_value = round(p_value,rd.pvalue) )
  return(or_pvalue)
  
}

malaria_marginal_re <- extract_or_copula(obj_summary = summary_model$tableP1, rd=1, rd.pvalue = 3)
anemia_marginal_re <- extract_or_copula(obj_summary = summary_model$tableP2, rd=1, rd.pvalue = 3)

# save the OR to excel file 
rio::export(malaria_marginal_re, paste(save_tables, "MALARIA_MARGINAL_RE.xlsx",sep = "/"))
rio::export(anemia_marginal_re, paste(save_tables, "ANEMIA_MARGINAL_RE.xlsx",sep = "/"))


# Stop here for faster batch runs focused on RE comparison / LRT / copula family
STOP_AFTER_EA_RE_COMPARE <- TRUE
if (isTRUE(STOP_AFTER_EA_RE_COMPARE)) {
  message("Stopping after EA RE AIC/BIC/LRT/copula-family comparison (STOP_AFTER_EA_RE_COMPARE = TRUE).")
  quit(save = "no", status = 0)
}


# allow the theta to vary with covariate

eq3 <- ~ s(LONGNUM, LATNUM)
fl1 <- list(eq1, eq2, eq3)
model_cop_var <- gjrm(
  fl1,
  margins = c("logit", "logit"),
  copula = "G0",
  model = "B",
  data = dat_gjrm,
  weights = dat_gjrm[, "WEIGHTS"]
)



#--------------------------------- EXTRACT THE OR ----------------------------------

# extract the odds ration and export to excel 

#summary_model <- summary(model2[[22]])
summary_model <- summary(model2_final)
rownames(summary_model$tableP1)

# function to extract OR 
extract_or_copula <- function(obj_summary,rd, rd.pvalue){
  or <- exp(obj_summary[,1])
  p_value <- obj_summary[,4]
  ci_l <- obj_summary[,1] - 1.96*obj_summary[,2]
  ci_s <- obj_summary[,1] + 1.96*obj_summary[,2]
  or_pvalue <- data.frame(variables =rownames(obj_summary), OR =  paste(round(or,rd), " (", round(exp(ci_l),2), "-", round(exp(ci_s),2), ")",sep = ""), p_value = round(p_value,rd.pvalue) )
  return(or_pvalue)
  
}

extract_or_copula(obj_summary = summary_model$tableP1, rd=1, rd.pvalue = 3)

malaria_marginal <- extract_or_copula(obj_summary = summary_model$tableP1, rd=1, rd.pvalue = 3)

anemia_marginal <- extract_or_copula(obj_summary = summary_model$tableP2, rd=1, rd.pvalue = 3)

# export to excel 


rio::export(malaria_marginal, paste(save_tables, "MALARIA_MARGINAL.xlsx",sep = "/"))

rio::export(anemia_marginal, paste(save_tables, "ANEMIA_MARGINAL.xlsx",sep = "/"))

#---------------------plot the non-linear effects -------------------------------

# extract the effect of age on malaria  to plot on ggplot 
smooth_data <- plot(model2_final, eq = 1,select = 1, term = "s(AGE_CHILD)", plot = FALSE)
smooth_data1 <- plot(model2_final, eq = 1,select = 2, term = "s(MOTHERS_AGE)", plot = FALSE)



df_smooth <- data.frame(
  x = smooth_data[[1]]$x,
  fit = smooth_data[[1]]$fit,
  se = smooth_data[[1]]$se
) %>%
  mutate(
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )


df_smooth1 <- data.frame(
  x = smooth_data1[[2]]$x,
  fit = smooth_data1[[2]]$fit,
  se = smooth_data1[[2]]$se
) %>%
  mutate(
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )


malaria_plot_child <- ggplot(df_smooth, aes(x = x, y = fit)) +
  geom_line(color = "blue") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2) +
  annotate("text", x = 10, y = 2, label = "(a)", size = 4, color = "black")+
  labs(x = "Child's age in months", y = "Effect of age on malaria ") +
  ylim(-4, 2.5)+
  theme_bw()


malaria_plot_mother <- ggplot(df_smooth1, aes(x = x, y = fit)) +
  geom_line(color = "blue") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2) +
  annotate("text", x = 10, y = 2, label = "(c)", size = 4, color = "black")+
  labs(x = "Mother's age in years", y = "Effect of age on malaria ") +
  ylim(-4, 2.5)+
  theme_bw()


# extract the effect of age on anemia  to plot on ggplot 
smooth_data <- plot(model2_final, eq = 2 ,select = 1, term = "s(AGE_CHILD)", plot = FALSE)
smooth_data1 <- plot(model2_final, eq = 2 ,select = 2, term = "s(MOTHERS_AGE)", plot = FALSE)

library(dplyr)

df_smooth <- data.frame(
  x = smooth_data[[1]]$x,
  fit = smooth_data[[1]]$fit,
  se = smooth_data[[1]]$se
) %>%
  mutate(
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )


df_smooth_mother <- data.frame(
  x = smooth_data1[[2]]$x,
  fit = smooth_data1[[2]]$fit,
  se = smooth_data1[[2]]$se
) %>%
  mutate(
    lower = fit - 1.96 * se,
    upper = fit + 1.96 * se
  )


library(ggplot2)

anemia_plot_child <- ggplot(df_smooth, aes(x = x, y = fit)) +
  geom_line(color = "blue") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2) +
  annotate("text", x = 10, y = 2, label = "(b)", size = 4, color = "black")+
  labs(x = "Child's age in months", y = "Effect of age on anemia") +
  ylim(-4, 2.5)+
  theme_bw()




anemia_plot_mother <- ggplot(df_smooth_mother, aes(x = x, y = fit)) +
  geom_line(color = "blue") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2) +
  annotate("text", x = 10, y = 2, label = "(d)", size = 4, color = "black")+
  labs(x = "Mother's age in years", y = "Effect of age on anemia") +
  ylim(-4, 2.5)+
  theme_bw()

all_plot <- malaria_plot_child + anemia_plot_child+ malaria_plot_mother + anemia_plot_mother
all_plot 

# save 

ggsave(paste(save_tables, "smooth_effects.jpeg", sep ="/"), plot = all_plot, width = 8, height = 8, dpi = 300)

#----------------------- predict the spatial effect ---------------------------
path_shape <- "/Users/rachidmuleia/Dropbox/PhD Material/OMS  Consultoria/Data Science/Consultoria OMS/Bases de Dados/SHAPEFILE"

shape_f <-  st_read(paste(path_shape,"I_CapacidadeAdaptativa.shp",sep = "/"), quiet = TRUE)

fit <- model2_final
# Create prediction grid

# Create a grid of spatial coordinates
lon_seq <- seq(min(kid_df$LONGNUM), max(kid_df$LONGNUM), length.out = 100)
lat_seq <- seq(min(kid_df$LATNUM), max(kid_df$LATNUM), length.out = 100)
grid <- expand.grid(LONGNUM = lon_seq, LATNUM = lat_seq)


path_map <- '/Users/rachidmuleia/Dropbox/INS/ARTIGO_SEX_DEBUT/DATA'
map <- st_read(paste(path_map, "MOZ-level_1.shp", sep = '/'))
map <- shape_f

# make a fishnet grid over the countries
grd <- st_make_grid(map, n = 200)
# visualize the grid
plot(grd)

# find which grid points intersect `polygons` (countries) 
# and create an index to subset from
index <- which(lengths(st_intersects(grd, map)) > 0)

# subset the grid to make a fishnet
fishnet <- grd[index]
grid <- st_coordinates(fishnet)

grid <- pred.loc1 <- as.data.frame(grid[, c('X', 'Y')])
names(grid) <- c("LONGNUM", "LATNUM")



# Add average or reference values for other covariates
for (var in setdiff(names(grid), c("LONGNUM", "LATNUM", "malaria_response", "anemia_response"))) {
  grid[[var]] <- mean(kid_df[[var]], na.rm = TRUE)
}



grid <- grid |>
  mutate(
    #SEX_CHILD = "1_MALE",
    RELIGION  = unique(kid_df$RELIGION)[1],
    MOTHER_EDUCATION = unique(kid_df$MOTHER_EDUCATION)[1],
    MARITAL_STATUS = unique(kid_df$MARITAL_STATUS)[1],
    RESIDENCE = unique(kid_df$RESIDENCE)[1],
    REGION = unique(kid_df$REGION)[1],
    WEALTH_INDEX = unique(kid_df$WEALTH_INDEX)[1],
    #SOURCE_WATER = unique(kid_df$SOURCE_WATER)[1],
    #TYPE_SANITATION = unique(kid_df$TYPE_SANITATION)[1],
    MOTHER_OCCUPATION = unique(kid_df$MOTHER_OCCUPATION)[1],
    RECEIVED_VITAMIN_A = unique(kid_df$RECEIVED_VITAMIN_A)[1],
    HEAD_HOUSEHOLD = unique(kid_df$HEAD_HOUSEHOLD)[1],
    NUMBER_HOUSEHOLD = unique(kid_df$NUMBER_HOUSEHOLD)[1],
    NUMBER_CHILD_FIVE = unique(kid_df$NUMBER_CHILD_FIVE)[1],
    #ENERGY_SOURCE = unique(kid_df$ENERGY_SOURCE)[1],
    AGE_CHILD = mean(kid_df$AGE_CHILD,na.rm = TRUE ),
    MOTHERS_AGE = mean(kid_df$MOTHERS_AGE, na.rm = TRUE),
    #ACCESS_MEDIA = unique(kid_df$ACCESS_MEDIA)[1],
    #NUMBER_CHILD_FIVE = unique(kid_df$NUMBER_CHILD_FIVE)[1],
    BIRTH_ORDER = unique(kid_df$BIRTH_ORDER)[1],
    WATER_TREATMENT = unique(kid_df$WATER_TREATMENT)[1],
    ENOUGH_WATER = unique(kid_df$ENOUGH_WATER)[1],
    PLACE_WASH_HANDS = unique(kid_df$PLACE_WASH_HANDS)[1],
    #media_access_cat1 = unique(kid_df$media_access_cat)[1],
    #floor_material = unique(kid_df$floor_material)[2],
    #roof_material = unique(kid_df$roof_material)[1],
    #wall_material = unique(kid_df$wall_material)[1],
    had_fever = "1_YES",
    has_mosquito_net = "1_YES",
    stunted = "Not Stunted",
    underweight = "Not Underweight"
    
  )






# Create an empty vector to store predictions
grid$pred_joint <- NA
grid$theta <- NA
grid$tau <- NA
# Loop over each row of the grid
for (i in 1:nrow(grid)) {
  copula_estimates <- copula.prob(model_cop_var, y1 = 1, y2 = 1, newdata = grid[i, ], theta = TRUE, tau = TRUE)
  grid$pred_joint[i] <- copula_estimates[1,1]
  grid$theta[i] <- copula_estimates[1,2]
  grid$tau[i] <- copula_estimates[1,3]
  
}

grid$pred_joint1 <- grid$pred_joint/100
# Add to your grid
grid$prob_malaria <- predict(model_cop_var, type = "response", newdata = grid, eq =1)
grid$prob_anemia <- predict(model_cop_var, type = "response", newdata = grid, eq =2)

logit(grid$prob_ari)

map1 <- ggplot(grid) + geom_tile(aes(x = LONGNUM, y = LATNUM, fill = prob_malaria))+
  geom_sf(data =st_cast(map, "MULTILINESTRING"),linewidth = 0.3)+
  coord_sf(lims_method = "geometry_bbox")+
  scale_fill_gradientn("resp",colours = terrain.colors(5))+
  #scale_fill_viridis_c()+
  annotate("text", x = 32, y = -12, label = "(a)", size = 4, color = "black")+
  theme_bw()+
  theme(axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title = element_blank())



map2 <- ggplot(grid) + geom_tile(aes(x = LONGNUM, y = LATNUM, fill = prob_anemia))+
  geom_sf(data =st_cast(map, "MULTILINESTRING"), linewidth = 0.3)+
  coord_sf(lims_method = "geometry_bbox")+
  scale_fill_gradientn("resp",colours = terrain.colors(5))+
  annotate("text", x = 32, y = -12, label = "(b)", size = 4, color = "black")+
  theme_bw()+
  theme(axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title = element_blank())


# plot the joint probability
map3 <- ggplot(grid) +
  geom_tile(aes(x = LONGNUM, y = LATNUM, fill = pred_joint)) +
  geom_sf(data = st_cast(map, "MULTILINESTRING"),linewidth = 0.3) +
  coord_sf(lims_method = "geometry_bbox") +
  scale_fill_gradientn("resp",colours = terrain.colors(5))+
  annotate("text", x = 32, y = -12, label = "(c)", size = 4, color = "black")+
  theme_bw()+
  theme(axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title = element_blank())




# Predict the kendal tau correlation 



# 2. Predict copula parameter (theta) over the grid

model_cop_var <- gjrm(
  formula = fl1,
  data = kid_df[,c("LONGNUM", "LATNUM",var_exp1,"malaria_response", "anemia_response", "AGE_CHILD", "MOTHERS_AGE")],weights = kid_df[, "WEIGHTS"],
  model = "B",
  copula = "G0",
  margins = c("probit", "probit")
)

theta_grid <- predict(model_cop_var, newdata = grid[, c("RESIDENCE", "LATNUM", "LONGNUM")], type = "theta", eq =3)

# 3. Compute Kendall's tau for Gumbel 
tau_grid <- 1-1/model_cop_var$theta

# 4. Visualize
library(ggplot2)
grid$dependece <- 2-2^(1/as.numeric(grid$theta))

# plot the tau parameter
grid$tau1 <-unlist(grid$tau)
map4 <- ggplot(grid) +
  geom_tile(aes(x = LONGNUM, y = LATNUM, fill = tau)) +
  geom_sf(data = st_cast(map, "MULTILINESTRING"),linewidth = 0.3) +
  coord_sf(lims_method = "geometry_bbox") +
  scale_fill_gradientn("resp",colours = terrain.colors(6))+
  annotate("text", x = 32, y = -12, label = "(d)", size = 4, color = "black")+
  theme_bw()+
  theme(axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title = element_blank())



# plot the tau parameter 
map5 <- ggplot(grid) +
  geom_tile(aes(x = LONGNUM, y = LATNUM, fill = dependece)) +
  geom_sf(data = st_cast(map, "MULTILINESTRING"),linewidth = 0.3) +
  coord_sf(lims_method = "geometry_bbox") +
  scale_fill_gradientn("resp",colours = terrain.colors(5))+
  annotate("text", x = 32, y = -12, label = "(d)", size = 4, color = "black")+
  theme_bw()+
  theme(axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        axis.title.x=element_blank(),
        axis.title.y=element_blank(),
        legend.title = element_blank())



all_map <- (map1|map2)/ (map3 |map4)

ggsave(paste(save_tables, "maps_all.jpeg", sep ="/"), plot = all_map, width = 8, height = 8,dpi = 300)


# mean spearman rho
theta_s <- fit1$theta.a
tau_s <- ((theta_s + 1) / (theta_s - 1)) - 
  (2 * theta_s * log(theta_s)) / ((theta_s - 1)^2)

theta_s <- 3.34
tau_s <- ((theta_s + 1) / (theta_s - 1)) - 
  (2 * theta_s * log(theta_s)) / ((theta_s - 1)^2)


theta_s <- 65.3
tau_s <- ((theta_s + 1) / (theta_s - 1)) - 
  (2 * theta_s * log(theta_s)) / ((theta_s - 1)^2)



library(ggplot2)
library(sf)
library(dplyr)

# Suponha que você tenha um data frame chamado `grid` com:
# LONGNUM, LATNUM, tau, malaria_prev, anemia_prev

# Criar uma variável de prevalência combinada
grid <- grid %>%
  mutate(combined_prev = prob_malaria + prob_anemia,
         highlight = ifelse(tau > 0.75 & prob_malaria < 0.05 & prob_anemia < 0.05, "Alta dependência, baixa ocorrência", NA))

# Mapa
ggplot(grid) +
  geom_tile(aes(x = LONGNUM, y = LATNUM, fill = tau)) +
  geom_point(aes(x = LONGNUM, y = LATNUM, size = combined_prev), color = "blue", alpha = 0.4) +
  geom_point(data = filter(grid, !is.na(highlight)),
             aes(x = LONGNUM, y = LATNUM),
             color = "green", size = 3, shape = 21, stroke = 1.5) +
  scale_fill_gradientn(name = "Tau", colours = terrain.colors(5)) +
  scale_size_continuous(name = "Prevalência combinada") +
  labs(title = "Mapa de Tau com Prevalência de Malária e Anemia",
       subtitle = "Regiões verdes têm alta dependência e baixa ocorrência") +
  theme_minimal()


#--------------------- Frank model with stratum factor: AIC comparison -------------------
# Selected model for inference: logit-logit Frank copula with the enumeration-area
# random effect. The sampling stratum V022 enters as a factor on both margins.
# RESIDENCE and REGION are constant inside each stratum, so they are removed;
# otherwise the fixed part of the model is singular.
# A lower AIC for the stratum model means the stratum means improve the fit
# enough to justify the extra parameters.
if (exists("model_re_copula") && !is.null(model_re_copula[["Frank"]])) {
  model_frank <- model_re_copula[["Frank"]]
} else if (exists("model2_final_re") && identical(as.character(model2_final_re$BivD), "F")) {
  model_frank <- model2_final_re
} else {
  model_frank <- gjrm(
    fl_re,
    margins = c("logit", "logit"),
    copula = "F",
    model = "B",
    data = dat_copula_re,
    weights = dat_copula_re[, "WEIGHTS"]
  )
}
summary(model_frank)

dat_copula_re$V022_f <- factor(dat_copula_re$V022)
drop_nested_strata <- function(x) setdiff(x, c("RESIDENCE", "REGION"))
eq1_frank_str <- as.formula(paste(
  "malaria_response~",
  paste(c(drop_nested_strata(var_marginal_malaria), "has_mosquito_net", "V022_f"), collapse = "+"),
  "+s(AGE_CHILD)+s(MOTHERS_AGE)+s(LONGNUM, LATNUM)+s(V001_f, bs='re')"
))
eq2_frank_str <- as.formula(paste(
  "anemia_response~",
  paste(c(drop_nested_strata(var_marginal_anemia), "V022_f"), collapse = "+"),
  "+s(AGE_CHILD)+s(MOTHERS_AGE)+s(LONGNUM, LATNUM)+s(V001_f, bs='re')"
))
model_frank_strata <- gjrm(
  list(eq1_frank_str, eq2_frank_str),
  margins = c("logit", "logit"),
  copula = "F",
  model = "B",
  data = dat_copula_re,
  weights = dat_copula_re[, "WEIGHTS"]
)
summary(model_frank_strata)

compare_frank_strata <- data.frame(
  Model = c("Frank, no stratum factor", "Frank, factor(V022)"),
  logLik = c(as.numeric(logLik(model_frank)), as.numeric(logLik(model_frank_strata))),
  edf = c(attr(logLik(model_frank), "df"), attr(logLik(model_frank_strata), "df")),
  AIC = c(AIC(model_frank), AIC(model_frank_strata)),
  BIC = c(BIC(model_frank), BIC(model_frank_strata))
)
compare_frank_strata$delta_AIC <- compare_frank_strata$AIC - min(compare_frank_strata$AIC)
compare_frank_strata$delta_BIC <- compare_frank_strata$BIC - min(compare_frank_strata$BIC)
print(compare_frank_strata)
message(
  "Preferred by AIC: ",
  compare_frank_strata$Model[which.min(compare_frank_strata$AIC)],
  " (delta AIC = ",
  round(abs(diff(compare_frank_strata$AIC)), 2),
  ")"
)
rio::export(
  compare_frank_strata,
  paste(save_tables, "COMPARE_AIC_FRANK_STRATUM.xlsx", sep = "/")
)

#--------------------- Stratified design-based covariance ------------------------------------
# Selected model: logit-logit Gumbel with EA random effects (model2_final_re).
# adjCovSD() replaces Vb only. Coefficients are unchanged.
# gjrm() drops every row with a missing value before the scores are formed.
# The design has to contain those same rows, in the same order. A design built
# on the full data frame (including incomplete rows) makes adjCovSD() fail with
# "arguments must have same length".
# The age splines, spatial spline, and s(V001_f, bs = "re") are penalties;
# GJRM warns that this sandwich may not be appropriate for penalized fits.
n_fit <- nrow(model2_final_re$X1)
dat_design <- dat_copula_re[complete.cases(dat_copula_re), , drop = FALSE]
if (nrow(dat_design) != n_fit) {
  model_vars <- unique(c(unlist(lapply(model2_final_re$formula, all.vars)), "WEIGHTS"))
  model_vars <- intersect(model_vars, names(dat_copula_re))
  dat_design <- dat_copula_re[complete.cases(dat_copula_re[, model_vars, drop = FALSE]), , drop = FALSE]
  dat_design <- dat_design[complete.cases(dat_design[, c("V001", "V022", "WEIGHTS")]), , drop = FALSE]
}
if (inherits(dat_design, "sf")) dat_design <- sf::st_drop_geometry(dat_design)
if (nrow(dat_design) != n_fit) {
  stop(
    "Design rows (", nrow(dat_design), ") do not match the fitted sample (", n_fit,
    "). dat_copula_re is not the data frame passed to gjrm()."
  )
}
design <- svydesign(
  id = ~V001, strata = ~V022, weights = ~WEIGHTS,
  data = dat_design, nest = TRUE
)
model2_final_re1 <- adjCovSD(model2_final_re, design)
summary(model2_final_re1)

#--------------------- Simple model: factors versus survey sandwich --------------------
# Two categorical covariates, no splines. Sex of the child varies within
# enumeration areas; maternal education is a second categorical covariate.
# simple_fe puts the sampling stratum (V022) and the cluster (V001) in the
# linear predictor as factors. Each cluster belongs to one stratum, so the
# stratum dummies are aliased with the cluster dummies; the covariate
# coefficients are within-cluster associations.
# simple_design uses the same two covariates only. Clustering and
# stratification enter through svydesign and adjCovSD, not as factors.
# Coefficients of simple_design are not within-cluster associations.
dat_simple <- dat_copula_re[, c(
  "malaria_response", "anemia_response", "SEX_CHILD", "MOTHER_EDUCATION",
  "V001", "V022", "WEIGHTS"
)]
dat_simple$SEX_CHILD <- factor(dat_simple$SEX_CHILD)
dat_simple$MOTHER_EDUCATION <- factor(dat_simple$MOTHER_EDUCATION)
dat_simple$V001_f <- factor(dat_simple$V001)
dat_simple$V022_f <- factor(dat_simple$V022)
dat_simple <- dat_simple[complete.cases(dat_simple), , drop = FALSE]
if (inherits(dat_simple, "sf")) dat_simple <- sf::st_drop_geometry(dat_simple)

simple_fe <- gjrm(
  list(
    malaria_response ~ SEX_CHILD + MOTHER_EDUCATION + V022_f + V001_f,
    anemia_response ~ SEX_CHILD + MOTHER_EDUCATION + V022_f + V001_f
  ),
  margins = c("logit", "logit"),
  copula = "G0",
  model = "B",
  data = dat_simple,
  weights = dat_simple$WEIGHTS
)
summary(simple_fe)

simple_plain <- gjrm(
  list(
    malaria_response ~ SEX_CHILD + MOTHER_EDUCATION,
    anemia_response ~ SEX_CHILD + MOTHER_EDUCATION
  ),
  margins = c("logit", "logit"),
  copula = "G0",
  model = "B",
  data = dat_simple,
  weights = dat_simple$WEIGHTS
)
design_simple <- svydesign(
  id = ~V001, strata = ~V022, weights = ~WEIGHTS,
  data = dat_simple, nest = TRUE
)
simple_design <- simple_plain
simple_design$Vb <- simple_plain$Vb
simple_design <- adjCovSD(simple_design, design_simple)
summary(simple_design)

simple_term_se <- function(fit, model_name) {
  summ <- summary(fit)
  tabs <- lapply(1:2, function(margin) {
    tab <- as.data.frame(
      summ[[paste0("tableP", margin)]],
      stringsAsFactors = FALSE, check.names = FALSE
    )
    data.frame(
      margin = if (margin == 1) "malaria" else "anemia",
      term = rownames(tab),
      estimate = tab[, "Estimate"],
      std_error = tab[, "Std. Error"],
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, tabs)
  names(out)[names(out) == "estimate"] <- paste0("estimate_", model_name)
  names(out)[names(out) == "std_error"] <- paste0("se_", model_name)
  out
}
compare_simple <- merge(
  simple_term_se(simple_fe, "factor"),
  simple_term_se(simple_design, "design"),
  by = c("margin", "term")
)
compare_simple$se_ratio_design_vs_factor <- compare_simple$se_design / compare_simple$se_factor
compare_simple <- compare_simple[order(compare_simple$margin, compare_simple$term), ]
rownames(compare_simple) <- NULL
print(compare_simple)
rio::export(compare_simple, paste(save_tables, "COMPARE_SIMPLE_FE_VS_DESIGN.xlsx", sep = "/"))

#--------------------- model1, clustering only, clustering and stratification ----------
# model1: selected copula without s(V001_f, bs = "re").
# model2: model1 with standard errors corrected for clustering only (V001).
# model3: model1 with standard errors corrected for clustering and stratification
#         (V001 and V022). Coefficients stay those of model1.
# The comparison is model3 against model2_final_re1 (random-effect model whose
# covariance was replaced with the V001 + V022 design).
model1 <- gjrm(
  fl,
  margins = c("logit", "logit"),
  copula = "G0",
  model = "B",
  data = dat_copula_re,
  weights = dat_copula_re[, "WEIGHTS"]
)
summary(model1)

n_model1 <- nrow(model1$X1)
dat_model1 <- dat_copula_re[complete.cases(dat_copula_re), , drop = FALSE]
if (nrow(dat_model1) != n_model1) {
  model_vars1 <- unique(c(unlist(lapply(model1$formula, all.vars)), "WEIGHTS"))
  model_vars1 <- intersect(model_vars1, names(dat_copula_re))
  dat_model1 <- dat_copula_re[complete.cases(dat_copula_re[, model_vars1, drop = FALSE]), , drop = FALSE]
  dat_model1 <- dat_model1[complete.cases(dat_model1[, c("V001", "V022", "WEIGHTS")]), , drop = FALSE]
}
if (inherits(dat_model1, "sf")) dat_model1 <- sf::st_drop_geometry(dat_model1)
if (nrow(dat_model1) != n_model1) {
  stop(
    "Design rows (", nrow(dat_model1), ") do not match model1 (", n_model1, ")."
  )
}

design_cluster <- svydesign(
  id = ~V001, weights = ~WEIGHTS,
  data = dat_model1, nest = TRUE
)
design_cluster_strata <- svydesign(
  id = ~V001, strata = ~V022, weights = ~WEIGHTS,
  data = dat_model1, nest = TRUE
)
model2 <- model1
model3 <- model1
model2$Vb <- model1$Vb
model3$Vb <- model1$Vb
model2 <- adjCovSD(model2, design_cluster)
summary(model2)
model3 <- adjCovSD(model3, design_cluster_strata)
summary(model3)

parametric_se <- function(fit, model_name) {
  summ <- summary(fit)
  tabs <- lapply(1:2, function(margin) {
    tab <- as.data.frame(
      summ[[paste0("tableP", margin)]],
      stringsAsFactors = FALSE, check.names = FALSE
    )
    data.frame(
      margin = if (margin == 1) "malaria" else "anemia",
      term = rownames(tab),
      estimate = tab[, "Estimate"],
      std_error = tab[, "Std. Error"],
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, tabs)
  names(out)[names(out) == "estimate"] <- paste0("estimate_", model_name)
  names(out)[names(out) == "std_error"] <- paste0("se_", model_name)
  out
}

se_model3 <- parametric_se(model3, "model3")
se_re1 <- parametric_se(model2_final_re1, "re1")
compare_model3_re1 <- merge(se_model3, se_re1, by = c("margin", "term"), all = TRUE)
compare_model3_re1$se_ratio_re1_vs_model3 <- compare_model3_re1$se_re1 / compare_model3_re1$se_model3
compare_model3_re1 <- compare_model3_re1[order(compare_model3_re1$margin, compare_model3_re1$term), ]
rownames(compare_model3_re1) <- NULL
print(compare_model3_re1)
rio::export(compare_model3_re1, paste(save_tables, "COMPARE_SE_MODEL3_VS_RE1.xlsx", sep = "/"))

#--------------------- Stratification via factor(V022) in the mean --------------------
# V022 is the DHS sampling stratum (province x place of residence). V002 is the
# household number and is not a stratum. Conditioning on factor(V022) is the
# model-based counterpart of stratification: coefficients become within-stratum
# associations and the model-based standard errors are conditional on V022.
# RESIDENCE and REGION are constant inside each stratum, so they are removed.
# model2_final_re1 keeps the original coefficients and only replaces the
# covariance. This refit changes the coefficients, so the two are not nested.
dat_copula_re$V022_f <- factor(dat_copula_re$V022)
drop_nested <- function(x) setdiff(x, c("RESIDENCE", "REGION"))

eq1_str <- as.formula(paste(
  "malaria_response~",
  paste(c(drop_nested(var_marginal_malaria), "has_mosquito_net", "V022_f"), collapse = "+"),
  "+s(AGE_CHILD)+s(MOTHERS_AGE)+s(LONGNUM, LATNUM)+s(V001_f, bs='re')"
))
eq2_str <- as.formula(paste(
  "anemia_response~",
  paste(c(drop_nested(var_marginal_anemia), "V022_f"), collapse = "+"),
  "+s(AGE_CHILD)+s(MOTHERS_AGE)+s(LONGNUM, LATNUM)+s(V001_f, bs='re')"
))

model2_final_strata <- gjrm(
  list(eq1_str, eq2_str),
  margins = c("logit", "logit"),
  copula = "G0",
  model = "B",
  data = dat_copula_re,
  weights = dat_copula_re[, "WEIGHTS"]
)
summ_str <- summary(model2_final_strata)
print(summ_str)

coef_margin <- function(summ, margin, model_name) {
  tab <- as.data.frame(summ[[paste0("tableP", margin)]], stringsAsFactors = FALSE, check.names = FALSE)
  data.frame(
    margin = if (margin == 1) "malaria" else "anemia",
    term = rownames(tab),
    estimate = tab[, "Estimate"],
    std_error = tab[, "Std. Error"],
    model = model_name,
    stringsAsFactors = FALSE
  )
}

summ_adj <- summary(model2_final_re1)
coef_adj <- rbind(coef_margin(summ_adj, 1, "adjCovSD"), coef_margin(summ_adj, 2, "adjCovSD"))
coef_str <- rbind(coef_margin(summ_str, 1, "factor_V022"), coef_margin(summ_str, 2, "factor_V022"))
# Stratum dummies exist only in the refit. Compare the covariates present in both.
compare_stratification <- merge(
  coef_adj, coef_str,
  by = c("margin", "term"),
  suffixes = c("_adjCovSD", "_V022")
)
compare_stratification$delta_estimate <- compare_stratification$estimate_V022 - compare_stratification$estimate_adjCovSD
compare_stratification$se_ratio <- compare_stratification$std_error_V022 / compare_stratification$std_error_adjCovSD
compare_stratification <- compare_stratification[order(compare_stratification$margin, compare_stratification$term), ]
rownames(compare_stratification) <- NULL

# Gumbel (G0): Kendall's tau = 1 - 1/theta. adjCovSD does not change theta.
compare_fit <- data.frame(
  Model = c("adjCovSD, stratum in the variance only", "factor(V022) in both margins"),
  logLik = c(as.numeric(logLik(model2_final_re1)), as.numeric(logLik(model2_final_strata))),
  edf = c(attr(logLik(model2_final_re1), "df"), attr(logLik(model2_final_strata), "df")),
  AIC = c(AIC(model2_final_re1), AIC(model2_final_strata)),
  BIC = c(BIC(model2_final_re1), BIC(model2_final_strata)),
  theta = c(model2_final_re1$theta.a, model2_final_strata$theta.a),
  kendall_tau = c(1 - 1 / model2_final_re1$theta.a, 1 - 1 / model2_final_strata$theta.a)
)
print(compare_fit)
print(compare_stratification)
rio::export(compare_fit, paste(save_tables, "COMPARE_STRATIFICATION_FIT.xlsx", sep = "/"))
rio::export(compare_stratification, paste(save_tables, "COMPARE_STRATIFICATION_COEF.xlsx", sep = "/"))


