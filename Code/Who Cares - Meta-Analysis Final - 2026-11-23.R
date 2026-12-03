
#' ---
#' title: "Who Cares About Political Division? Meta-Analysis code and output"
#' author: "Cindy C. Zhang"
#' date: "2026-11-23"
#' ---

#+ setup, include = FALSE
knitr::opts_chunk$set(warning = FALSE, message = FALSE)

# ---- Setup ----

library(tidyverse)
library(haven)
library(car)
library(patchwork)
library(metafor)
library(emmeans)

#+ echo = FALSE
# Folder containing the 13 survey data files
folder <- "path/to/survey_data_folder"

#+
all_files <- list.files(
  path = folder,
  recursive = TRUE,
  full.names = TRUE
)

file_paths <- all_files[grepl("\\.(sav|por)$", all_files, ignore.case = TRUE)]

data_list <- file_paths %>%
  set_names(basename) %>%
  map(read_spss)

names(data_list) <- c("d1", "d2", "d3", "d4", "d5","d6","d7","d8","d9","d10","d11","d12","d13")

list2env(data_list, envir = .GlobalEnv)

stage1 <- list()

# ---- Main text analysis ----

## ---- stage 1 ----

# d1
d1$div_time_1 <- ifelse(d1$q52 == 9, NA, 2 - d1$q52)
d1$div_time_2 <- ifelse(d1$q53 == 9, NA,
                        ifelse(d1$q53 == 1, 3,
                               ifelse(d1$q53 == 2, 1,
                                      ifelse(d1$q53 == 3, 2, NA))))
d1$educ <- ifelse(d1$educ2 == 9, NA, d1$educ2)
d1$race01 <- ifelse(d1$racethn == 1, 1,
                   ifelse(d1$racethn %in% c(2, 3, 4), 0, NA))
d1$income[d1$income == 10] <- NA
d1$partysum <- ifelse(d1$partysum == 9, NA, d1$partysum - 1)

nrow(d1)
d1_complete <- na.omit(d1[, c("race01", "educ", "partysum","income", "div_time_1","div_time_2")])
nrow(d1_complete)

d1_z <- d1_complete
d1_z[c("race01", "partysum", "educ", "income", "div_time_1", "div_time_2")] <- scale(d1_complete[c("race01", "partysum", "educ", "income", "div_time_1", "div_time_2")])

d1_model <- lm(cbind(div_time_1, div_time_2) ~ partysum + race01 + educ + income, 
                data = d1_z)
summary(d1_model)

stage1$d1 <- list(
  coefs = coef(d1_model),
  vcov  = vcov(d1_model),
  N     = nrow(d1_z),
  dvs   = c("div_time_1", "div_time_2"),
  construct = "perception",
  survey_id = "d1"          
)


# d2
d2$div_time_1 <- 2 - d2$Q13
d2$div_time_2 <- ifelse(d2$Q14 == 1, 3,
                        ifelse(d2$Q14 == 2, 1,
                               ifelse(d2$Q14 == 3, 2, NA)))
d2$race01 <- ifelse(d2$RACETH == 1, 1,
                    ifelse(d2$RACETH %in% c(2, 3, 4), 0, NA))
d2$partysum <- ifelse(!is.na(d2$POLITICS) & d2$POLITICS == 2, 0,
                      ifelse(!is.na(d2$POLITICS) & d2$POLITICS == 1, 1,
                             ifelse(d2$INDEP == 2, 0,
                                    ifelse(d2$INDEP == 1, 1, NA))))
d2$income <- d2$HHINCOME
d2$educ <- d2$EDUCATIO

nrow(d2) 
d2_complete <- na.omit(d2[, c("race01", "educ", "partysum","income", "div_time_1","div_time_2")])
nrow(d2_complete) 

d2_z <- d2_complete
d2_z[c("race01", "partysum", "educ", "income", "div_time_1", "div_time_2")] <- scale(d2_complete[c("race01", "partysum", "educ", "income", "div_time_1", "div_time_2")])

d2_model <- lm(cbind(div_time_1, div_time_2) ~ partysum + race01 + educ + income, 
               data = d2_z)
summary(d2_model)

stage1$d2 <- list(
  coefs = coef(d2_model),
  vcov  = vcov(d2_model),
  N     = nrow(d2_z),
  dvs   = c("div_time_1", "div_time_2"),
  construct = "perception",
  survey_id = "d2"          
)


# d3
d3$div_threat <- 6 - d3$Q8F
d3$race01 <- ifelse(d3$RACETH == 1, 1,
                    ifelse(d3$RACETH %in% c(2, 3, 4), 0, NA))
d3$partysum <- ifelse(!is.na(d3$POLITICS) &d3$POLITICS == 2, 0,
                      ifelse(!is.na(d3$POLITICS) &d3$POLITICS == 1, 1,
                             ifelse(d3$INDEP == 2, 0,
                                    ifelse(d3$INDEP == 1, 1, NA))))
d3$income <- d3$HHINCOME
d3$educ <- d3$EDUCATIO

nrow(d3) 
d3_complete <- na.omit(d3[, c("race01", "educ", "partysum","income", "div_threat")])
nrow(d3_complete) 

d3_z <- d3_complete
d3_z[c("race01", "partysum", "educ", "income", "div_threat")] <- scale(d3_complete[c("race01", "partysum", "educ", "income", "div_threat")])

d3_model <- lm(div_threat ~ partysum + race01 + educ + income, data = d3_z)
summary(d3_model)

car::vif(d3_model)

stage1$d3 <- list(
  coefs = coef(d3_model),
  vcov  = vcov(d3_model),
  N     = nrow(d3_z),
  dvs   = c("div_threat"),
  construct = "concern",
  survey_id = "d3"          
)


# d4
d4$div_time <- ifelse(d4$DIVISION == 1, 3,
                      ifelse(d4$DIVISION == 2, 1,
                             ifelse(d4$DIVISION == 3, 2, NA)))
d4$race01 <- ifelse(d4$F_RACETH == 1, 1,
                    ifelse(d4$F_RACETH %in% c(2, 3, 4), 0, NA))
d4$partysum <- ifelse(d4$F_PARTYS == 9, NA, d4$F_PARTYS - 1)
d4$income <- ifelse(d4$F_INCOME == 99, NA, d4$F_INCOME)
d4$educ <- ifelse(d4$F_EDUC_1 == 99, NA, d4$F_EDUC_1)

nrow(d4)
d4_complete <- na.omit(d4[, c("race01", "educ", "partysum","income","div_time")])
nrow(d4_complete)

d4_z <- d4_complete
d4_z[c("race01", "partysum", "educ", "income", "div_time")] <- scale(d4_complete[c("race01", "partysum", "educ", "income", "div_time")])

d4_model <- lm(div_time ~ partysum + race01 + educ + income, data = d4_z)
summary(d4_model)

car::vif(d4_model)

stage1$d4 <- list(
  coefs = coef(d4_model),
  vcov  = vcov(d4_model),
  N     = nrow(d4_z),
  dvs   = c("div_time"),
  construct = "perception",
  survey_id = "d4"          
)


# d5
d5$div_time <- ifelse(d5$DIVISI_1 == 1, 3,
                      ifelse(d5$DIVISI_1 == 2, 1,
                             ifelse(d5$DIVISI_1 == 3, 2, NA)))
d5$div_threat <- ifelse(d5$DIVISION == 99, NA, 5 - d5$DIVISION)
d5$race01 <- ifelse(d5$F_RACETH == 1, 1,
                    ifelse(d5$F_RACETH %in% c(2, 3, 4, 5), 0, NA))
d5$partysum <- ifelse(d5$F_PARTYS == 9, NA, d5$F_PARTYS - 1)
d5$income <- ifelse(d5$F_INC_SD == 99, NA, d5$F_INC_SD)
d5$educ <- ifelse(d5$F_EDUC_1 == 99, NA, d5$F_EDUC_1)

nrow(d5)
d5_complete1 <- na.omit(d5[, c("race01", "educ", "partysum","income", "div_threat")])
nrow(d5_complete1) 

d5_complete2 <- na.omit(d5[, c("race01", "educ", "partysum","income", "div_time")])
nrow(d5_complete2) 

d5_n_total <- sum(
  complete.cases(d5[, c("race01", "educ", "partysum", "income")]) &
    (!is.na(d5$div_threat) | !is.na(d5$div_time))
)
d5_n_total 

d5_z1 <- d5_complete1
d5_z1[c("race01", "partysum", "educ", "income", "div_threat")] <- scale(d5_complete1[c("race01", "partysum", "educ", "income", "div_threat")])

d5_z2 <- d5_complete2
d5_z2[c("race01", "partysum", "educ", "income", "div_time")] <- scale(d5_complete2[c("race01", "partysum", "educ", "income", "div_time")])

d5_model1 <- lm(div_threat ~ partysum + race01 + educ + income, data = d5_z1)
summary(d5_model1)
car::vif(d5_model1)

stage1$d5_concern <- list(
  coefs = coef(d5_model1),   
  vcov  = vcov(d5_model1),
  N     = nrow(d5_z1),
  dvs   = "div_threat",
  construct = "concern",
  survey_id = "d5"
)

d5_model2 <- lm(div_time ~ partysum + race01 + educ + income, data = d5_z2)
summary(d5_model2)
car::vif(d5_model2)

stage1$d5_perception <- list(
  coefs = coef(d5_model2),   
  vcov  = vcov(d5_model2),
  N     = nrow(d5_z2),
  dvs   = "div_time",
  construct = "perception",
  survey_id = "d5"            
)

# d6
d6$div_threat <- d6$GRID_GRO1_3_GRO1
d6$race01 <- ifelse(d6$US01ETH == 1, 1,
                    ifelse(d6$US01ETH %in% c(2, 3, 4, 5, 6, 7, 8), 0, NA))
d6$partysum <- ifelse(!is.na(d6$QPID1) & d6$QPID1 == 1, 1,
                      ifelse(!is.na(d6$QPID1) & d6$QPID1 == 2, 0,
                             ifelse(d6$QPID_I == 1, 1,
                                    ifelse(d6$QPID_I == 2, 0, NA))))
d6$income <- d6$DP_USHHI2
d6$educ <- d6$DP_EDUCATION_BAN

nrow(d6)
d6_complete <- na.omit(d6[, c("race01", "educ", "partysum","income", "div_threat")])
nrow(d6_complete) 

d6_z <- d6_complete
d6_z[c("race01", "partysum", "educ", "income", "div_threat")] <- scale(d6_complete[c("race01", "partysum", "educ", "income", "div_threat")])

d6_model <- lm(div_threat ~ partysum + race01 + educ + income, data = d6_z)
summary(d6_model)
car::vif(d6_model)

stage1$d6 <- list(
  coefs = coef(d6_model),   
  vcov  = vcov(d6_model),
  N     = nrow(d6_z),
  dvs   = "div_threat",
  construct = "concern",
  survey_id = "d6"            
)


# d7
d7$div_threat <- ifelse(d7$Q4_3 == -1, NA, d7$Q4_3)
d7$race01 <- ifelse(d7$ppethm == 1, 1,
                    ifelse(d7$ppethm %in% c(2, 3, 4, 5), 0, NA))
d7$partysum <- ifelse(d7$QPID100 == 1, 0,
                      ifelse(d7$QPID100 == 2, 1,
                             ifelse(d7$QPID130 == 1, 0,
                                    ifelse(d7$QPID130 == 2, 1, NA))))
d7$income <- d7$ppincimp
d7$educ <- d7$ppeduc

nrow(d7)
d7_complete <- na.omit(d7[, c("race01", "educ", "partysum","income", "div_threat")])
nrow(d7_complete) 

d7_z <- d7_complete
d7_z[c("race01", "partysum", "educ", "income", "div_threat")] <- scale(d7_complete[c("race01", "partysum", "educ", "income", "div_threat")])

d7_model <- lm(div_threat ~ partysum + race01 + educ + income, data = d7_z)
summary(d7_model)

car::vif(d7_model)

stage1$d7 <- list(
  coefs = coef(d7_model),   
  vcov  = vcov(d7_model),
  N     = nrow(d7_z),
  dvs   = "div_threat",
  construct = "concern",
  survey_id = "d7"            
)

# d8
d8$div_solve <- ifelse(d8$GRID_GZX5A_3_GZX5A == 5, NA, 5 - d8$GRID_GZX5A_3_GZX5A)
d8$div_threat <- ifelse(d8$GRID_GZX8_1_GZX8 == 5, NA, 5 - d8$GRID_GZX8_1_GZX8)
d8$div_time_1 <- ifelse(d8$GRID_GZX6A_3_GZX6A == 5, NA, d8$GRID_GZX6A_3_GZX6A)
d8$div_time_2 <- ifelse(d8$GZX9 == 1, 3,
                        ifelse(d8$GZX9 == 2, 2,
                               ifelse(d8$GZX9 == 3, 1, NA)))
d8$race01 <- ifelse(d8$USRACE4_der == 1 & d8$DP_HISPANIC_BAN == 2, 1, 
                    ifelse(d8$USRACE4_der == 1 & d8$DP_HISPANIC_BAN == 3, NA, 0))
d8$partysum <- ifelse(d8$PID_Grid <= 3, 1,
                      ifelse(d8$PID_Grid >= 4 & d8$PID_Grid < 7, 0, NA))
d8$income <- d8$DP_USHHI2
d8$educ <- d8$DP_EDUCATION_BAN

nrow(d8) 
nrow(na.omit(d8[, c("race01", "educ", "partysum","income", "div_solve", "div_threat")])) 
nrow(na.omit(d8[, c("race01", "educ", "partysum","income", "div_time_1", "div_time_2")])) 

d8_complete1 <- na.omit(d8[, c("race01", "educ", "partysum", "income", "div_solve")])
nrow(d8_complete1)

d8_complete2 <- na.omit(d8[, c("race01", "educ", "partysum", "income", "div_threat")])
nrow(d8_complete2) 

d8_complete3 <- na.omit(d8[, c("race01", "educ", "partysum", "income", "div_time_1")])
nrow(d8_complete3) 

d8_complete4 <- na.omit(d8[, c("race01", "educ", "partysum", "income", "div_time_2")])
nrow(d8_complete4) 

d8_n_total <- sum(
  complete.cases(d8[, c("race01", "educ", "partysum", "income")]) &
    (!is.na(d8$div_solve) | !is.na(d8$div_threat) | !is.na(d8$div_time_1) | !is.na(d8$div_time_2))
)
d8_n_total 

d8_z1 <- d8_complete1
d8_z1[c("race01", "partysum", "educ", "income", "div_solve")] <- scale(d8_complete1[c("race01", "partysum", "educ", "income", "div_solve")])

d8_z2 <- d8_complete2
d8_z2[c("race01", "partysum", "educ", "income", "div_threat")] <- scale(d8_complete2[c("race01", "partysum", "educ", "income", "div_threat")])

d8_z3 <- d8_complete3
d8_z3[c("race01", "partysum", "educ", "income", "div_time_1")] <- scale(d8_complete3[c("race01", "partysum", "educ", "income", "div_time_1")])

d8_z4 <- d8_complete4
d8_z4[c("race01", "partysum", "educ", "income", "div_time_2")] <- scale(d8_complete4[c("race01", "partysum", "educ", "income", "div_time_2")])

d8_model1 <- lm(div_solve ~ partysum + race01 + educ + income, data = d8_z1)
summary(d8_model1)
car::vif(d8_model1)

d8_model2 <- lm(div_threat ~ partysum + race01 + educ + income, data = d8_z2)
summary(d8_model2)
car::vif(d8_model2)

d8_model3 <- lm(div_time_1 ~ partysum + race01 + educ + income, data = d8_z3)
summary(d8_model3)
car::vif(d8_model3)

d8_model4 <- lm(div_time_2 ~ partysum + race01 + educ + income, data = d8_z4)
summary(d8_model4)
car::vif(d8_model4)

stage1$d8_perception_1 <- list(
  coefs = coef(d8_model3),
  vcov  = vcov(d8_model3),
  N     = nrow(d8_z3),
  dvs   = "div_time_1",
  construct = "perception",
  survey_id = "d8"          
)

stage1$d8_perception_2 <- list(
  coefs = coef(d8_model4),
  vcov  = vcov(d8_model4),
  N     = nrow(d8_z4),
  dvs   = "div_time_2",
  construct = "perception",
  survey_id = "d8"          
)

stage1$d8_concern_1 <- list(
  coefs = coef(d8_model1),
  vcov  = vcov(d8_model1),
  N     = nrow(d8_z1),
  dvs   = "div_solve",
  construct = "concern",
  survey_id = "d8"          
)

stage1$d8_concern_2 <- list(
  coefs = coef(d8_model2),
  vcov  = vcov(d8_model2),
  N     = nrow(d8_z2),
  dvs   = "div_threat",
  construct = "concern",
  survey_id = "d8"          
)


# d9
d9$div_solve <- ifelse(d9$GRID_GVM5_2_GVM5 == 5, NA, 5 - d9$GRID_GVM5_2_GVM5)
d9$race01 <- ifelse(d9$USRACE4_der == 1 & d9$DP_HISPANIC_BAN == 2, 1, 
                    ifelse(d9$USRACE4_der == 1 & d9$DP_HISPANIC_BAN == 3, NA, 0))
d9$partysum <- ifelse(d9$PID_Grid <= 3, 1,
                      ifelse(d9$PID_Grid >= 4 & d9$PID_Grid < 7, 0, NA))
d9$income <- d9$DP_USHHI2
d9$educ <- d9$DP_EDUCATION_BAN

nrow(d9)
d9_complete <- na.omit(d9[, c("race01", "educ", "partysum","income", "div_solve")])
nrow(d9_complete) 

d9_z <- d9_complete
d9_z[c("race01", "partysum", "educ", "income", "div_solve")] <- scale(d9_complete[c("race01", "partysum", "educ", "income", "div_solve")])

d9_model <- lm(div_solve ~ partysum + race01 + educ + income, data = d9_z)
summary(d9_model)
car::vif(d9_model)

stage1$d9 <- list(
  coefs = coef(d9_model),
  vcov  = vcov(d9_model),
  N     = nrow(d9_z),
  dvs   = c("div_solve"),
  construct = "concern",
  survey_id = "d9"          
)

# d10
d10$div_threat <- ifelse(d10$GRID_HOB5_1_HOB5 == 5, NA, 5 - d10$GRID_HOB5_1_HOB5)
d10$race01 <- ifelse(d10$USRACE4_der == 1 & d10$DP_HISPANIC_BAN == 2, 1, 
                    ifelse(d10$USRACE4_der == 1 & d10$DP_HISPANIC_BAN == 3, NA, 0))
d10$partysum <- ifelse(d10$PID_Grid <= 3, 1,
                      ifelse(d10$PID_Grid >= 4 & d10$PID_Grid < 7, 0, NA))
d10$income <- d10$DP_USHHI2
d10$educ <- d10$DP_EDUCATION_BAN

nrow(d10)
d10_complete <- na.omit(d10[, c("race01", "educ", "partysum","income", "div_threat")])
nrow(d10_complete) 

d10_z <- d10_complete
d10_z[c("race01", "partysum", "educ", "income", "div_threat")] <- scale(d10_complete[c("race01", "partysum", "educ", "income", "div_threat")])

d10_model <- lm(div_threat ~ partysum + race01 + educ + income, data = d10_z)
summary(d10_model)
car::vif(d10_model)

stage1$d10 <- list(
  coefs = coef(d10_model),
  vcov  = vcov(d10_model),
  N     = nrow(d10_z),
  dvs   = c("div_threat"),
  construct = "concern",
  survey_id = "d10"          
)

# d11
d11$div_time <- ifelse(d11$DIVISIONSRD_W53 == 1, 3,
                       ifelse(d11$DIVISIONSRD_W53 == 2, 1, 
                              ifelse(d11$DIVISIONSRD_W53 == 3, 2, NA)))
d11$div_threat <- ifelse(d11$DIVISIONSCONC_W53 == 99, NA, 5 - d11$DIVISIONSCONC_W53)
d11$race01 <- ifelse(d11$F_RACETHN == 1, 1,
                     ifelse(d11$F_RACETHN %in% c(2, 3, 4), 0, NA))
d11$partysum <- ifelse(d11$F_PARTYSUM_FINAL == 9, NA, d11$F_PARTYSUM_FINAL - 1)
d11$income <- ifelse(d11$F_INCOME == 99, NA, d11$F_INCOME)
d11$educ <- ifelse(d11$F_EDUCCAT2 == 99, NA, d11$F_EDUCCAT2)

nrow(d11)
d11_complete1 <- na.omit(d11[, c("race01", "educ", "partysum","income", "div_threat")])
nrow(d11_complete1) 

d11_complete2 <- na.omit(d11[, c("race01", "educ", "partysum","income", "div_time")])
nrow(d11_complete2) 

d11_n_total <- sum(
  complete.cases(d11[, c("race01", "educ", "partysum", "income")]) &
    (!is.na(d11$div_threat) | !is.na(d11$div_time))
)
d11_n_total 

d11_z1 <- d11_complete1
d11_z1[c("race01", "partysum", "educ", "income", "div_threat")] <- scale(d11_complete1[c("race01", "partysum", "educ", "income", "div_threat")])

d11_z2 <- d11_complete2
d11_z2[c("race01", "partysum", "educ", "income", "div_time")] <- scale(d11_complete2[c("race01", "partysum", "educ", "income", "div_time")])

d11_model1 <- lm(div_threat ~ partysum + race01 + educ + income, data = d11_z1)
summary(d11_model1)
car::vif(d11_model1)

d11_model2 <- lm(div_time ~ partysum + race01 + educ + income, data = d11_z2)
summary(d11_model2)
car::vif(d11_model2)
 
stage1$d11_perception <- list(
  coefs = coef(d11_model2),
  vcov  = vcov(d11_model2),
  N     = nrow(d11_z2),
  dvs   = c("div_time"),
  construct = "perception",
  survey_id = "d11"          
)

stage1$d11_concern <- list(
  coefs = coef(d11_model1),
  vcov  = vcov(d11_model1),
  N     = nrow(d11_z1),
  dvs   = c("div_threat"),
  construct = "concern",
  survey_id = "d11"          
)

# d12
d12$div_now <- ifelse(d12$GAP21Q21_a_W82 == 99, NA, 5 - d12$GAP21Q21_a_W82)
d12$race01 <- ifelse(d12$F_RACETHNMOD == 1, 1, 
                     ifelse(d12$F_RACETHNMOD %in% c(2, 3, 4, 5), 0, NA))
d12$partysum <- ifelse(d12$F_PARTYSUM_FINAL == 9, NA, d12$F_PARTYSUM_FINAL - 1)
d12$income <- ifelse(d12$F_INC_SDT1 == 99, NA, d12$F_INC_SDT1)
d12$educ <- ifelse(d12$F_EDUCCAT2 == 99, NA, d12$F_EDUCCAT2)

nrow(d12)
d12_complete <- na.omit(d12[, c("race01", "educ", "partysum","income", "div_now")])
nrow(d12_complete)

d12_z <- d12_complete
d12_z[c("race01", "partysum", "educ", "income", "div_now")] <- scale(d12_complete[c("race01", "partysum", "educ", "income", "div_now")])

d12_model <- lm(div_now ~ partysum + race01 + educ + income, data = d12_z)
summary(d12_model)
car::vif(d12_model)

stage1$d12 <- list(
  coefs = coef(d12_model),
  vcov  = vcov(d12_model),
  N     = nrow(d12_z),
  dvs   = c("div_now"),
  construct = "perception",
  survey_id = "d12"          
)


# d13
d13$div_solve_1 <- ifelse(!(d13$Q4_50 %in% c(1:8)), NA, 9 - d13$Q4_50)
d13$div_solve_1 <- ifelse(d13$div_solve_1 == 8, 6, d13$div_solve_1)

d13$div_solve_2 <- ifelse(!(d13$Q4_51 %in% c(1:8)), NA, 9 - d13$Q4_51)
d13$div_solve_2 <- ifelse(d13$div_solve_2 == 8, 6, d13$div_solve_2)

d13$div_solve_3 <- ifelse(!(d13$Q4_64 %in% c(1:8)), NA, 9 - d13$Q4_64)
d13$div_solve_3 <- ifelse(d13$div_solve_3 == 8, 6, d13$div_solve_3)
d13$race01 <- ifelse(d13$ppethm == 1, 1,
                     ifelse(d13$ppethm %in% c(2:5), 0, NA))
d13$partysum <- ifelse(!(d13$xparty4 %in% c(1, 2)), NA, d13$xparty4 - 1)
d13$educ <- d13$ppeduc5
d13$income <- d13$ppinc7

nrow(d13)
d13_complete <- na.omit(d13[, c("race01", "educ", "partysum","income", "div_solve_1","div_solve_2", "div_solve_3")])
nrow(d13_complete) 

d13_z <- d13_complete
d13_z[c("race01", "partysum", "educ", "income", "div_solve_1", "div_solve_2", "div_solve_3")] <- scale(d13_complete[c("race01", "partysum", "educ", "income", "div_solve_1", "div_solve_2", "div_solve_3")])

d13_model <- lm(cbind(div_solve_1, div_solve_2, div_solve_3) ~ partysum + race01 + educ + income, 
               data = d13_z)
summary(d13_model)

stage1$d13 <- list(
  coefs = coef(d13_model),
  vcov  = vcov(d13_model),
  N     = nrow(d13_z),
  dvs   = c("div_solve_1","div_solve_2", "div_solve_3"),
  construct = "concern",
  survey_id = "d13"          
)


# summary
names(stage1)

table(sapply(stage1, function(x) x$construct))

data.frame(
  entry = names(stage1),
  dvs = sapply(stage1, function(x) paste(x$dvs, collapse = ", ")),
  construct = sapply(stage1, function(x) x$construct),
  survey_id = sapply(stage1, function(x) x$survey_id),
  N = sapply(stage1, function(x) x$N)
)

total_N <- sum(
  nrow(d1_complete),    
  nrow(d2_complete),    
  nrow(d3_complete),    
  nrow(d4_complete),    
  d5_n_total,         
  nrow(d6_complete),  
  nrow(d7_complete),    
  d8_n_total,           
  nrow(d9_complete),    
  nrow(d10_complete), 
  d11_n_total,        
  nrow(d12_complete),
  nrow(d13_complete))    

total_N

## ----- stage 2 ----

# Extract Betas
extract_iv_effects <- function(entry, iv_name) {
  if (is.matrix(entry$coefs)) { 
    dvs <- colnames(entry$coefs) 
    data.frame( 
      survey_id = entry$survey_id,
      dv = dvs,
      yi = entry$coefs[iv_name, ], 
      stringsAsFactors = FALSE
    )
  } else { 
    data.frame( 
      survey_id = entry$survey_id,
      dv = entry$dvs,
      yi = entry$coefs[iv_name],
      stringsAsFactors = FALSE
    )
  }
}

# Pull variances and covariances
extract_iv_vcov_block <- function(entry, iv_name) {
  if (is.matrix(entry$coefs)) { 
    dvs <- colnames(entry$coefs)
    rownames_to_pull <- paste(dvs, iv_name, sep = ":") 
    entry$vcov[rownames_to_pull, rownames_to_pull, drop = FALSE] 
  } else { 
    entry$vcov[iv_name, iv_name, drop = FALSE]
  }
}

# Meta-analysis function
run_one_ma <- function(iv_name, entries) { 
  dat <- do.call(rbind, lapply(stage1[entries], extract_iv_effects, iv_name = iv_name)) 
  dat$es_id <- paste(dat$survey_id, dat$dv, sep = "_") 
  rownames(dat) <- NULL 
  
  V <- bldiag(lapply(stage1[entries], extract_iv_vcov_block, iv_name = iv_name)) 
  
  res <- rma.mv(yi = yi, 
                V = V, 
                random = ~ 1 | survey_id/es_id, 
                data = dat, method = "REML")
  
  list(res = res, dat = dat, V = V)
}

# Identify concern vs perception models
perception_entries <- names(stage1)[sapply(stage1, function(x) x$construct == "perception")] 
concern_entries  <- names(stage1)[sapply(stage1, function(x) x$construct == "concern")] 

# Run meta-analyses
results <- list()
results$race_perception   <- run_one_ma("race01",   perception_entries)
results$race_concern    <- run_one_ma("race01",   concern_entries)

results$educ_perception   <- run_one_ma("educ",     perception_entries)
results$educ_concern    <- run_one_ma("educ",     concern_entries)

results$income_perception <- run_one_ma("income",   perception_entries)
results$income_concern  <- run_one_ma("income",   concern_entries)

results$party_perception  <- run_one_ma("partysum", perception_entries) 
results$party_concern   <- run_one_ma("partysum", concern_entries)

# View results
summary(results$race_perception$res)
summary(results$race_concern$res)
summary(results$educ_perception$res)
summary(results$educ_concern$res)
summary(results$income_perception$res)
summary(results$income_concern$res)
summary(results$party_perception$res)
summary(results$party_concern$res)

# Leave-one-out sensitivity check 
concern_entries_exd5 <- concern_entries[
  sapply(stage1[concern_entries], function(x) x$survey_id) != "d5"]
results$party_concern_exd5 <- run_one_ma("partysum", concern_entries_exd5)
summary(results$party_concern_exd5$res)

## ---- forest plot ----

survey_names <- c(
  d1  = "Pew Research, Jan 2017",  d2  = "AP-NORC, Jun 2016",
  d3  = "AP-NORC, Feb 2017",       d4  = "Pew Research, Apr 2020",
  d5  = "Pew Research, Nov 2020",  d6  = "Public Agenda, Feb 2021",
  d7  = "Public Agenda, Oct 2019", d8  = "Public Agenda, Sep 2021",
  d9  = "Public Agenda, May 2021", d10 = "Public Agenda, Aug 2022",
  d11 = "Pew Research, Sep 2019",  d12 = "Pew Research, Feb 2021",
  d13 = "With Honor, Jan 2024"
)

survey_dates <- c(
  d1  = "2017-01", d2  = "2016-06", d3  = "2017-02",
  d4  = "2020-04", d5  = "2020-11", d6  = "2021-02",
  d7  = "2019-10", d8  = "2021-09", d9  = "2021-05",
  d10 = "2022-08", d11 = "2019-09", d12 = "2021-02",
  d13 = "2024-01"
)

make_clean_slabs <- function(dat) {
  base <- survey_names[dat$survey_id]
  idx  <- ave(dat$dv, dat$survey_id, FUN = function(x) match(x, sort(unique(x))))
  dupe <- dat$survey_id %in% dat$survey_id[duplicated(dat$survey_id)]
  ifelse(dupe, paste0(base, " (Item ", idx, ")"), base)
}

forest_df <- function(ma) {
  d <- ma$dat
  d$se <- sqrt(diag(ma$V))
  d$lo <- d$yi - 1.96 * d$se
  d$hi <- d$yi + 1.96 * d$se
  d <- d[order(survey_dates[d$survey_id], d$dv), ]
  d$label <- make_clean_slabs(d)
  d$y <- rev(seq_len(nrow(d))) + 0.5
  d
}

fmt <- function(x, digits = 2) {
  while (x != 0 && round(x, digits) == 0) digits <- digits + 1
  sprintf(paste0("%.", digits, "f"), x)
}

make_panel <- function(ma, title, show_labels, xlim, pooled_pos = "below") {
  d   <- forest_df(ma)
  est <- as.numeric(ma$res$b); lo <- ma$res$ci.lb; hi <- ma$res$ci.ub
  diamond  <- data.frame(x = c(lo, est, hi, est), y = c(0, 0.15, 0, -0.15))
  header_y <- max(d$y) + 1
  no_border <- if (packageVersion("ggplot2") >= "4.0.0") list(border.colour = NA) else list(label.size = 0)
  
  pooled_layer <- if (pooled_pos == "left") {
    do.call(annotate, c(list("label", x = lo - 0.03, y = 0, hjust = 1, size = 2.3, lineheight = 0.9,
                             label = paste0("\u03b2 = ", fmt(est), "\n[", fmt(lo), ", ", fmt(hi), "]"),
                             fill = "white", label.padding = unit(0.25, "lines")), no_border))
  } else {
    do.call(annotate, c(list("label", x = est, y = -0.75, size = 2.46, lineheight = 0.9,
                             label = paste0("\u03b2 = ", fmt(est), "\n[", fmt(lo), ", ", fmt(hi), "]"),
                             fill = "white", label.padding = unit(0.2, "lines")), no_border))
  }
  
  ggplot(d, aes(x = yi, y = y)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey55", linewidth = 0.4) +
    geom_linerange(aes(xmin = lo, xmax = hi), linewidth = 0.35) +
    geom_point(shape = 15, size = 0.9) +
    geom_polygon(data = diamond, aes(x = x, y = y), inherit.aes = FALSE, fill = "black") +
    pooled_layer +
    scale_x_continuous(breaks = c(-0.5, 0, 0.5, 1),
                       labels = c("-0.50", "0", "0.50", "1.00")) +
    scale_y_continuous(breaks = c(0, d$y, header_y),
                       labels = c("Pooled estimate", d$label, "Survey (item)")) +
    coord_cartesian(xlim = xlim, ylim = c(-1.6, header_y + 0.3), expand = FALSE) +
    labs(title = title,
         x = expression(paste("Standardized ", beta, " with 95% confidence interval")), y = NULL) +
    theme_classic(base_size = 7) +
    theme(
      plot.title   = element_text(hjust = 0.5, face = "bold", size = 8),
      axis.line.y  = element_blank(),
      axis.ticks.y = element_blank(),
      axis.text.y  = if (show_labels) {
        element_text(colour = "black", size = 7, hjust = 0,
                     face = c("bold", rep("plain", nrow(d)), "bold"))
      } else element_blank(),
      axis.text.x  = element_text(colour = "black", size = 7),
      axis.title.x = element_text(size = 7, margin = margin(t = 6)),
      plot.margin  = margin(3, 12, 3, 12)
    )
}

plot_forest_set <- function(results, names, titles, pooled_pos = "below") {
  all_ci <- unlist(lapply(names, function(n) {
    d <- forest_df(results[[n]]); r <- results[[n]]$res
    c(d$lo, d$hi, r$ci.lb, r$ci.ub)
  }))
  xlim <- c(floor(min(all_ci) * 4) / 4 - 0.05, ceiling(max(all_ci) * 4) / 4 + 0.05)
  
  panels <- Map(function(n, t, i) make_panel(results[[n]], t, i == 1, xlim, pooled_pos),
                names, titles, seq_along(names))
  wrap_plots(panels, nrow = 1) +
    plot_layout(axis_titles = "collect")
}

fig_concern <- plot_forest_set(
  results,
  names      = c("race_concern", "income_concern", "educ_concern", "party_concern"),
  titles     = c("Race", "Income", "Education", "Party"),
  pooled_pos = "below"
)
fig_concern

fig_perception <- plot_forest_set(
  results,
  names      = c("race_perception", "income_perception", "educ_perception", "party_perception"),
  titles     = c("Race", "Income", "Education", "Party"),
  pooled_pos = "below"
)
fig_perception

# Folder where figures are saved
out_dir <- "path/to/output_folder"

ggsave(file.path(out_dir, "Fig1.pdf"),    fig_concern,
       width = 17.8, height = 11, units = "cm", device = cairo_pdf)

ggsave(file.path(out_dir, "FigS1.pdf"), fig_perception,
       width = 17.8, height = 9.5, units = "cm", device = cairo_pdf)

ggsave(file.path(out_dir, "Fig1.tiff"),    fig_concern,
       width = 17.8, height = 11, units = "cm", dpi = 600, compression = "lzw")
ggsave(file.path(out_dir, "FigS1.tiff"), fig_perception,
       width = 17.8, height = 9.5, units = "cm", dpi = 600, compression = "lzw")


# ---- Supplementary analyses ----

## ---- Analyses on the effect of race by subgroup ----

### 1 = White, non hisp
### 2 = Black non hisp
### 3 = Hispanic
### 4 = Other
### 5 = Asian (if applicable)
### 6 = Native (if applicable)

# d1
d1$racecat <- as.factor(d1$racethn)

d1_racecat <- na.omit(d1[, c("racecat", "educ", "partysum","income", "div_time_1","div_time_2")])
nrow(d1_racecat)
d1_rz <- d1_racecat
d1_rz[c("partysum", "educ", "income", "div_time_1", "div_time_2")] <- scale(d1_racecat[c("partysum", "educ", "income", "div_time_1", "div_time_2")])

d1_rm <- lm(cbind(div_time_1, div_time_2) ~ partysum + racecat + educ + income, data = d1_rz)
summary(d1_rm)

emmeans(d1_rm, ~ racecat | rep.meas, weights = "proportional")

# d2
d2$racecat <- as.factor(d2$RACETH)

d2_racecat <- na.omit(d2[, c("racecat", "educ", "partysum","income", "div_time_1","div_time_2")])
nrow(d2_racecat)
d2_rz <- d2_racecat
d2_rz[c("partysum", "educ", "income", "div_time_1", "div_time_2")] <- scale(d2_racecat[c("partysum", "educ", "income", "div_time_1", "div_time_2")])

d2_rm <- lm(cbind(div_time_1, div_time_2) ~ partysum + racecat + educ + income, data = d2_rz)
summary(d2_rm)

emmeans(d2_rm, ~ racecat | rep.meas, weights = "proportional")

# d3
d3$racecat <- as.factor(d3$RACETH)

d3_racecat <- na.omit(d3[, c("racecat", "educ", "partysum","income", "div_threat")])
nrow(d3_racecat)
d3_rz <- d3_racecat
d3_rz[c("partysum", "educ", "income", "div_threat")] <- scale(d3_racecat[c("partysum", "educ", "income", "div_threat")])

d3_rm <- lm(div_threat ~ partysum + racecat + educ + income, data = d3_rz)
summary(d3_rm)

emmeans(d3_rm, ~ racecat, weights = "proportional")

# d4
d4$racecat <- ifelse(d4$F_RACETH == 99, NA,
                     ifelse(d4$F_RACETH == 4 & d4$F_RACECM == 3, 5,
                            d4$F_RACETH))
d4$racecat <- as.factor(d4$racecat)

d4_racecat <- na.omit(d4[, c("racecat", "educ", "partysum","income", "div_time")])
nrow(d4_racecat)
d4_rz <- d4_racecat
d4_rz[c("partysum", "educ", "income", "div_time")] <- scale(d4_racecat[c("partysum", "educ", "income", "div_time")])

d4_rm <- lm(div_time ~ partysum + racecat + educ + income, data = d4_rz)
summary(d4_rm)

emmeans(d4_rm, ~ racecat, weights = "proportional")

# d5
d5$racecat <- ifelse(d5$F_RACETH == 99, NA, d5$F_RACETH)
d5$racecat <- as.factor(d5$racecat)

d5_racecat1 <- na.omit(d5[, c("racecat", "educ", "partysum","income", "div_threat")])
nrow(d5_racecat1)

d5_racecat2 <- na.omit(d5[, c("racecat", "educ", "partysum","income", "div_time")])
nrow(d5_racecat2)

d5_rz1 <- d5_racecat1
d5_rz1[c("partysum", "educ", "income", "div_threat")] <- scale(d5_racecat1[c("partysum", "educ", "income", "div_threat")])

d5_rz2 <- d5_racecat2
d5_rz2[c("partysum", "educ", "income", "div_time")] <- scale(d5_racecat2[c("partysum", "educ", "income", "div_time")])

d5_rm1 <- lm(div_threat ~ partysum + racecat + educ + income, data = d5_rz1)
summary(d5_rm1)

d5_rm2 <- lm(div_time ~ partysum + racecat + educ + income, data = d5_rz2)
summary(d5_rm2)

emmeans(d5_rm1, ~ racecat, weights = "proportional")
emmeans(d5_rm2, ~ racecat, weights = "proportional")

# d6
d6$racecat <- case_when(
  d6$US01ETH == 1~ 1,
  d6$US01ETH == 2~ 2, 
  d6$US01ETH == 3~ 5,
  d6$US01ETH == 4~ 6, 
  d6$US01ETH %in% c(5, 6, 7) ~ 3, 
  d6$US01ETH == 8~ 4, 
  d6$US01ETH == 9~ NA
)

d6$racecat <- as.factor(d6$racecat)

d6_racecat <- na.omit(d6[, c("racecat", "educ", "partysum", "income", "div_threat")])
nrow(d6_racecat)
d6_rz <- d6_racecat
d6_rz[c("partysum", "educ", "income", "div_threat")] <- scale(d6_racecat[c("partysum", "educ", "income", "div_threat")])

d6_rm <- lm(div_threat ~ partysum + racecat + educ + income, data = d6_rz)
summary(d6_rm)

emmeans(d6_rm, ~ racecat, weights = "proportional")

# d7
d7$racecat <- case_when(
  d7$ppethm == 1 ~ 1,
  d7$ppethm == 2 ~ 2,
  d7$ppethm %in% c(3, 5) ~ 4,
  d7$ppethm == 4 ~ 3)
d7$racecat <- as.factor(d7$racecat)

d7_racecat <- na.omit(d7[, c("racecat", "educ", "partysum", "income", "div_threat")])
nrow(d7_racecat)
d7_rz <- d7_racecat
d7_rz[c("partysum", "educ", "income", "div_threat")] <- scale(d7_racecat[c("partysum", "educ", "income", "div_threat")])

d7_rm <- lm(div_threat ~ partysum + racecat + educ + income, data = d7_rz)
summary(d7_rm)

emmeans(d7_rm, ~ racecat, weights = "proportional")

# d8
d8$racecat <- case_when(
  rowSums(d8[, paste0("USRACE4", 1:6)] == 1, na.rm = TRUE) > 1 ~ 4,
  d8$USRETH3_der == 1 ~ 3,
  d8$USRETH3_der == 2 & d8$USRACE41 == 1 ~ 1,
  d8$USRETH3_der == 2 & d8$USRACE42 == 1 ~ 2,
  d8$USRETH3_der == 2 & d8$USRACE43 == 1 ~ 6,
  d8$USRETH3_der == 2 & d8$USRACE44 == 1 ~ 5,
  d8$USRETH3_der == 2 & d8$USRACE45 == 1 ~ 4,
  d8$USRETH3_der == 2 & d8$USRACE46 == 1 ~ 4,
  TRUE ~ NA_real_
)
d8$racecat <- as.factor(d8$racecat)

d8_racecat1 <- na.omit(d8[, c("racecat", "educ", "partysum", "income", "div_solve")])
nrow(d8_racecat1)
d8_rz1 <- d8_racecat1
d8_rz1[c("partysum", "educ", "income", "div_solve")] <- scale(d8_racecat1[c("partysum", "educ", "income", "div_solve")])

d8_racecat2 <- na.omit(d8[, c("racecat", "educ", "partysum", "income", "div_threat")])
nrow(d8_racecat2)
d8_rz2 <- d8_racecat2
d8_rz2[c("partysum", "educ", "income", "div_threat")] <- scale(d8_racecat2[c("partysum", "educ", "income", "div_threat")])

d8_racecat3 <- na.omit(d8[, c("racecat", "educ", "partysum", "income", "div_time_1")])
nrow(d8_racecat3)
d8_rz3 <- d8_racecat3
d8_rz3[c("partysum", "educ", "income", "div_time_1")] <- scale(d8_racecat3[c("partysum", "educ", "income", "div_time_1")])

d8_racecat4 <- na.omit(d8[, c("racecat", "educ", "partysum", "income", "div_time_2")])
nrow(d8_racecat4)
d8_rz4 <- d8_racecat4
d8_rz4[c("partysum", "educ", "income", "div_time_2")] <- scale(d8_racecat4[c("partysum", "educ", "income", "div_time_2")])

d8_rm1 <- lm(div_solve   ~ partysum + racecat + educ + income, data = d8_rz1)
d8_rm2 <- lm(div_threat  ~ partysum + racecat + educ + income, data = d8_rz2)
d8_rm3 <- lm(div_time_1  ~ partysum + racecat + educ + income, data = d8_rz3)
d8_rm4 <- lm(div_time_2  ~ partysum + racecat + educ + income, data = d8_rz4)

summary(d8_rm1); summary(d8_rm2); summary(d8_rm3); summary(d8_rm4)

emmeans(d8_rm1, ~ racecat, weights = "proportional")
emmeans(d8_rm2, ~ racecat, weights = "proportional")
emmeans(d8_rm3, ~ racecat, weights = "proportional")
emmeans(d8_rm4, ~ racecat, weights = "proportional")

# d9
d9$racecat <- case_when(
  rowSums(d9[, paste0("USRACE4",1:6)] == 1, na.rm = TRUE) > 1 ~ 4,
  d9$USRETH3_der == 1 ~ 3,
  d9$USRETH3_der == 2 & d9$USRACE41 == 1 ~ 1,
  d9$USRETH3_der == 2 & d9$USRACE42 == 1 ~ 2,
  d9$USRETH3_der == 2 & d9$USRACE43 == 1 ~ 6,
  d9$USRETH3_der == 2 & d9$USRACE44 == 1 ~ 5,
  d9$USRETH3_der == 2 & d9$USRACE45 == 1 ~ 4,
  d9$USRETH3_der == 2 & d9$USRACE46 == 1 ~ 4,
  TRUE ~ NA_real_
)

d9$racecat <- as.factor(d9$racecat)

d9_racecat <- na.omit(d9[, c("racecat", "educ", "partysum", "income", "div_solve")])
nrow(d9_racecat)
d9_rz <- d9_racecat
d9_rz[c("partysum", "educ", "income", "div_solve")] <- scale(d9_racecat[c("partysum", "educ", "income", "div_solve")])

d9_rm <- lm(div_solve ~ partysum + racecat + educ + income, data = d9_rz)
summary(d9_rm)

emmeans(d9_rm, ~ racecat, weights = "proportional")

# d10
d10$racecat <- case_when(
  rowSums(d10[, paste0("USRACE4",1:6)] == 1, na.rm = TRUE) > 1 ~ 4,
  d10$USRETH3_der == 1 ~ 3,
  d10$USRETH3_der == 2 & d10$USRACE41 == 1 ~ 1,
  d10$USRETH3_der == 2 & d10$USRACE42 == 1 ~ 2,
  d10$USRETH3_der == 2 & d10$USRACE43 == 1 ~ 6,
  d10$USRETH3_der == 2 & d10$USRACE44 == 1 ~ 5,
  d10$USRETH3_der == 2 & d10$USRACE45 == 1 ~ 4,
  d10$USRETH3_der == 2 & d10$USRACE46 == 1 ~ 4,
  TRUE ~ NA_real_
)

d10$racecat <- as.factor(d10$racecat)

d10_racecat <- na.omit(d10[, c("racecat", "educ", "partysum", "income", "div_threat")])
nrow(d10_racecat)
d10_rz <- d10_racecat
d10_rz[c("partysum", "educ", "income", "div_threat")] <- scale(d10_racecat[c("partysum", "educ", "income", "div_threat")])

d10_rm <- lm(div_threat ~ partysum + racecat + educ + income, data = d10_rz)
summary(d10_rm)

emmeans(d10_rm, ~ racecat, weights = "proportional")

# d11
d11$racecat <- ifelse(d11$F_RACETHN == 9, NA,
                      ifelse(d11$F_RACETHN == 4 & d11$F_RACECMB == 3, 5,
                             d11$F_RACETHN))
d11$racecat <- as.factor(d11$racecat)

d11_racecat1 <- na.omit(d11[, c("racecat", "educ", "partysum", "income", "div_threat")])
nrow(d11_racecat1)
d11_rz1 <- d11_racecat1
d11_rz1[c("partysum", "educ", "income", "div_threat")] <- scale(d11_racecat1[c("partysum", "educ", "income", "div_threat")])

d11_racecat2 <- na.omit(d11[, c("racecat", "educ", "partysum", "income", "div_time")])
nrow(d11_racecat2)
d11_rz2 <- d11_racecat2
d11_rz2[c("partysum", "educ", "income", "div_time")] <- scale(d11_racecat2[c("partysum", "educ", "income", "div_time")])

d11_rm1 <- lm(div_threat ~ partysum + racecat + educ + income, data = d11_rz1)
d11_rm2 <- lm(div_time   ~ partysum + racecat + educ + income, data = d11_rz2)
summary(d11_rm1); summary(d11_rm2)

emmeans(d11_rm1, ~ racecat, weights = "proportional")
emmeans(d11_rm2, ~ racecat, weights = "proportional") 

# d12
d12$racecat <- ifelse(d12$F_RACETHNMOD == 99, NA, d12$F_RACETHNMOD)
d12$racecat <- as.factor(d12$racecat)

d12_racecat <- na.omit(d12[, c("racecat", "educ", "partysum", "income", "div_now")])
nrow(d12_racecat)

d12_rz <- d12_racecat
d12_rz[c("partysum", "educ", "income", "div_now")] <- scale(d12_racecat[c("partysum", "educ", "income", "div_now")])

d12_rm <- lm(div_now ~ partysum + racecat + educ + income, data = d12_rz)
summary(d12_rm)

emmeans(d12_rm, ~ racecat, weights = "proportional")

# d13
d13$racecat <- case_when(
  d13$ppethm == 1 ~ 1,
  d13$ppethm == 2 ~ 2,
  d13$ppethm %in% c(3, 5) ~ 4,
  d13$ppethm == 4 ~ 3)

d13$racecat <- as.factor(d13$racecat)

d13_racecat <- na.omit(d13[, c("racecat", "educ", "partysum", "income",
                               "div_solve_1", "div_solve_2", "div_solve_3")])
nrow(d13_racecat)
d13_rz <- d13_racecat
d13_rz[c("partysum", "educ", "income", "div_solve_1", "div_solve_2", "div_solve_3")] <-
  scale(d13_racecat[c("partysum", "educ", "income", "div_solve_1", "div_solve_2", "div_solve_3")])

d13_rm <- lm(cbind(div_solve_1, div_solve_2, div_solve_3) ~ partysum + racecat + educ + income, data = d13_rz)
summary(d13_rm)

emmeans(d13_rm, ~ racecat | rep.meas, weights = "proportional")


### ---- plot race ----

grab <- function(model, survey, dv, construct) {
  emm <- as.data.frame(emmeans(model, ~ racecat, weights = "proportional"))
  emm$racecat <- as.character(emm$racecat)
  
  ns <- as.data.frame(table(model.frame(model)$racecat), stringsAsFactors = FALSE)
  names(ns) <- c("racecat", "n")
  ns$racecat <- as.character(ns$racecat)
  
  emm %>%
    left_join(ns, by = "racecat") %>%
    mutate(survey = survey, dv = dv, construct = construct)
}

grab_mv <- function(model, survey, dv, construct) {
  emm <- as.data.frame(emmeans(model, ~ racecat | rep.meas, weights = "proportional"))
  emm <- emm[as.character(emm$rep.meas) == dv, ]
  emm$rep.meas <- NULL
  emm$racecat <- as.character(emm$racecat)
  
  ns <- as.data.frame(table(model.frame(model)$racecat), stringsAsFactors = FALSE)
  names(ns) <- c("racecat", "n")
  ns$racecat <- as.character(ns$racecat)
  
  emm %>%
    left_join(ns, by = "racecat") %>%
    mutate(survey = survey, dv = dv, construct = construct)
}

race_all <- bind_rows(
  grab_mv(d1_rm,   "d1",  "div_time_1",  "perception"),
  grab_mv(d1_rm,   "d1",  "div_time_2",  "perception"),
  grab_mv(d2_rm,   "d2",  "div_time_1",  "perception"),
  grab_mv(d2_rm,   "d2",  "div_time_2",  "perception"),
  grab   (d3_rm,   "d3",  "div_threat",  "concern"),
  grab   (d4_rm,   "d4",  "div_time",    "perception"),
  grab   (d5_rm1,  "d5",  "div_threat",  "concern"),
  grab   (d5_rm2,  "d5",  "div_time",    "perception"),
  grab   (d6_rm,   "d6",  "div_threat",  "concern"),
  grab   (d7_rm,   "d7",  "div_threat",  "concern"),
  grab   (d8_rm1,  "d8",  "div_solve",   "concern"),
  grab   (d8_rm2,  "d8",  "div_threat",  "concern"),
  grab   (d8_rm3,  "d8",  "div_time_1",  "perception"),
  grab   (d8_rm4,  "d8",  "div_time_2",  "perception"),
  grab   (d9_rm,   "d9",  "div_solve",   "concern"),
  grab   (d10_rm,  "d10", "div_threat",  "concern"),
  grab   (d11_rm1, "d11", "div_threat",  "concern"),
  grab   (d11_rm2, "d11", "div_time",    "perception"),
  grab   (d12_rm,  "d12", "div_now",     "perception"),
  grab_mv(d13_rm,  "d13", "div_solve_1", "concern"),
  grab_mv(d13_rm,  "d13", "div_solve_2", "concern"),
  grab_mv(d13_rm,  "d13", "div_solve_3", "concern")
)

race_labels <- c("1" = "White", "2" = "Black", "3" = "Hispanic",
                 "4" = "Other", "5" = "Asian", "6" = "Native")

race_cols <- c(White = "#2a78d6", Black = "#eb6834", Hispanic = "#1baf7a",
               Other = "#e87ba4", Asian = "#eda100", Native = "#8f6bd6")

race_all <- race_all %>%
  mutate(
    race  = factor(race_labels[racecat],
                   levels = c("White", "Black", "Hispanic", "Asian", "Native", "Other")),
    date = survey_dates[survey]
  ) %>%
  group_by(construct, survey) %>%
  mutate(
    n_items = n_distinct(dv),
    item_no = as.integer(factor(dv, levels = sort(unique(dv)))),
    label   = ifelse(n_items > 1,
                     paste0(survey_names[survey], " (Item ", item_no, ")"),
                     survey_names[survey])
  ) %>%
  ungroup() %>%
  arrange(construct, date, dv) %>%
  mutate(label = factor(label, levels = rev(unique(label))))


plot_by_race <- function(df) {
  
  df <- df %>%
    arrange(race, date, dv) %>%
    mutate(row = paste(race, label))
  
  marker <- df %>%
    group_by(race) %>%
    summarise(emmean = weighted.mean(emmean, n), .groups = "drop") %>%
    mutate(row = paste(race, "- weighted mean"))
  
  groups <- levels(droplevels(df$race))
  lev <- unlist(lapply(seq_along(groups), function(i) {
    r <- groups[i]
    c(df$row[df$race == r], paste(r, "- weighted mean"),
      if (i < length(groups)) paste(r, "spacer") else NULL)
  }))
  
  df$row     <- factor(df$row,     levels = rev(lev))
  marker$row <- factor(marker$row, levels = rev(lev))
  
  ggplot(df, aes(x = emmean, y = row, colour = race)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
    geom_pointrange(aes(xmin = lower.CL, xmax = upper.CL), size = 0.3) +
    geom_point(data = marker, size = 6.5, colour = "white", shape = 18) +
    geom_point(data = marker, size = 5, shape = 18) +
    scale_colour_manual(values = race_cols) +
    scale_y_discrete(limits = rev(lev),
                     labels = function(x) {
                       ifelse(grepl(" spacer$", x), "",
                              ifelse(grepl("- weighted mean$", x), x, sub("^\\S+ ", "", x)))
                     }) +
    labs(x = "Adjusted mean with 95% confidence interval (in SD units)", y = NULL, colour = "Race") +
    theme_minimal(base_size = 10) +
    theme(panel.grid.major.y = element_blank(),
          axis.text.y = element_text(size = 8,
                                     face = ifelse(grepl("- weighted mean$", rev(lev)), "bold", "plain")))
}

fig_race_concern    <- plot_by_race(filter(race_all, construct == "concern"))
fig_race_perception <- plot_by_race(filter(race_all, construct == "perception"))
fig_race_concern
fig_race_perception

# check weighted means
layer_data(fig_race_concern, 3)[, c("y", "x")]
layer_data(fig_race_perception, 3)[, c("y", "x")]

ggsave(file.path(out_dir, "FigS2.pdf"),  fig_race_concern,
       width = 17.8, height = 22, units = "cm", device = cairo_pdf)
ggsave(file.path(out_dir, "FigS2.tiff"), fig_race_concern,
       width = 17.8, height = 22, units = "cm", dpi = 600, compression = "lzw")

ggsave(file.path(out_dir, "FigS3.pdf"),  fig_race_perception,
       width = 17.8, height = 20, units = "cm", device = cairo_pdf)
ggsave(file.path(out_dir, "FigS3.tiff"), fig_race_perception,
       width = 17.8, height = 20, units = "cm", dpi = 600, compression = "lzw")

## ---- Analyses including independents ----

## 0 = Republican, republican-leaning
## 1 = Democrat, democrat-leaning
## 2 = Independents/other/refused, no leaning

stage1p <- list() 

# d1 
d1$partycat <- as.factor(ifelse(is.na(d1$partysum), 2, d1$partysum))
d1_partycat <- na.omit(d1[, c("race01", "educ", "partycat", "income", "div_time_1", "div_time_2")])
nrow(d1_partycat)
d1_pz <- d1_partycat
d1_pz[c("race01", "educ", "income", "div_time_1", "div_time_2")] <- scale(d1_partycat[c("race01", "educ", "income", "div_time_1", "div_time_2")])

d1_pm <- lm(cbind(div_time_1, div_time_2) ~ partycat + race01 + educ + income, data = d1_pz)
summary(d1_pm)
emmeans(d1_pm, ~ partycat | rep.meas, weights = "proportional")

stage1p$d1 <- list(coefs = coef(d1_pm), vcov = vcov(d1_pm), N = nrow(d1_pz),
                   dvs = c("div_time_1", "div_time_2"),
                   construct = "perception", survey_id = "d1")

# d2 
d2$partycat <- as.factor(ifelse(is.na(d2$partysum), 2, d2$partysum))
d2_partycat <- na.omit(d2[, c("race01", "educ", "partycat", "income", "div_time_1", "div_time_2")])
nrow(d2_partycat)
d2_pz <- d2_partycat
d2_pz[c("race01", "educ", "income", "div_time_1", "div_time_2")] <- scale(d2_partycat[c("race01", "educ", "income", "div_time_1", "div_time_2")])

d2_pm <- lm(cbind(div_time_1, div_time_2) ~ partycat + race01 + educ + income, data = d2_pz)
summary(d2_pm)
emmeans(d2_pm, ~ partycat | rep.meas, weights = "proportional")

stage1p$d2 <- list(coefs = coef(d2_pm), vcov = vcov(d2_pm), N = nrow(d2_pz),
                   dvs = c("div_time_1", "div_time_2"),
                   construct = "perception", survey_id = "d2")

# d3 
d3$partycat <- as.factor(ifelse(is.na(d3$partysum), 2, d3$partysum))
d3_partycat <- na.omit(d3[, c("race01", "educ", "partycat", "income", "div_threat")])
nrow(d3_partycat)
d3_pz <- d3_partycat
d3_pz[c("race01", "educ", "income", "div_threat")] <- scale(d3_partycat[c("race01", "educ", "income", "div_threat")])

d3_pm <- lm(div_threat ~ partycat + race01 + educ + income, data = d3_pz)
summary(d3_pm)
emmeans(d3_pm, ~ partycat, weights = "proportional")

stage1p$d3 <- list(coefs = coef(d3_pm), vcov = vcov(d3_pm), N = nrow(d3_pz),
                   dvs = "div_threat", construct = "concern", survey_id = "d3")

# d4 
d4$partycat <- as.factor(ifelse(is.na(d4$partysum), 2, d4$partysum))
d4_partycat <- na.omit(d4[, c("race01", "educ", "partycat", "income", "div_time")])
nrow(d4_partycat)
d4_pz <- d4_partycat
d4_pz[c("race01", "educ", "income", "div_time")] <- scale(d4_partycat[c("race01", "educ", "income", "div_time")])

d4_pm <- lm(div_time ~ partycat + race01 + educ + income, data = d4_pz)
summary(d4_pm)
emmeans(d4_pm, ~ partycat, weights = "proportional")

stage1p$d4 <- list(coefs = coef(d4_pm), vcov = vcov(d4_pm), N = nrow(d4_pz),
                   dvs = "div_time", construct = "perception", survey_id = "d4")

# d5 
d5$partycat <- as.factor(ifelse(is.na(d5$partysum), 2, d5$partysum))

d5_partycat1 <- na.omit(d5[, c("race01", "educ", "partycat", "income", "div_threat")])
nrow(d5_partycat1)
d5_pz1 <- d5_partycat1
d5_pz1[c("race01", "educ", "income", "div_threat")] <- scale(d5_partycat1[c("race01", "educ", "income", "div_threat")])

d5_partycat2 <- na.omit(d5[, c("race01", "educ", "partycat", "income", "div_time")])
nrow(d5_partycat2)
d5_pz2 <- d5_partycat2
d5_pz2[c("race01", "educ", "income", "div_time")] <- scale(d5_partycat2[c("race01", "educ", "income", "div_time")])

d5_pm1 <- lm(div_threat ~ partycat + race01 + educ + income, data = d5_pz1)
d5_pm2 <- lm(div_time   ~ partycat + race01 + educ + income, data = d5_pz2)
summary(d5_pm1); summary(d5_pm2)
emmeans(d5_pm1, ~ partycat, weights = "proportional"); emmeans(d5_pm2, ~ partycat, weights = "proportional")

stage1p$d5_concern <- list(coefs = coef(d5_pm1), vcov = vcov(d5_pm1), N = nrow(d5_pz1),
                           dvs = "div_threat", construct = "concern", survey_id = "d5")
stage1p$d5_perception <- list(coefs = coef(d5_pm2), vcov = vcov(d5_pm2), N = nrow(d5_pz2),
                              dvs = "div_time", construct = "perception", survey_id = "d5")

d5_pn_total <- sum(
  complete.cases(d5[, c("race01", "educ", "partycat", "income")]) &
    (!is.na(d5$div_threat) | !is.na(d5$div_time))
)
d5_pn_total

# d6 
d6$partycat <- as.factor(ifelse(is.na(d6$partysum), 2, d6$partysum))
d6_partycat <- na.omit(d6[, c("race01", "educ", "partycat", "income", "div_threat")])
nrow(d6_partycat)
d6_pz <- d6_partycat
d6_pz[c("race01", "educ", "income", "div_threat")] <- scale(d6_partycat[c("race01", "educ", "income", "div_threat")])

d6_pm <- lm(div_threat ~ partycat + race01 + educ + income, data = d6_pz)
summary(d6_pm)
emmeans(d6_pm, ~ partycat, weights = "proportional")

stage1p$d6 <- list(coefs = coef(d6_pm), vcov = vcov(d6_pm), N = nrow(d6_pz),
                   dvs = "div_threat", construct = "concern", survey_id = "d6")

# d7 
d7$partycat <- as.factor(ifelse(is.na(d7$partysum), 2, d7$partysum))
d7_partycat <- na.omit(d7[, c("race01", "educ", "partycat", "income", "div_threat")])
nrow(d7_partycat)
d7_pz <- d7_partycat
d7_pz[c("race01", "educ", "income", "div_threat")] <- scale(d7_partycat[c("race01", "educ", "income", "div_threat")])

d7_pm <- lm(div_threat ~ partycat + race01 + educ + income, data = d7_pz)
summary(d7_pm)
emmeans(d7_pm, ~ partycat, weights = "proportional")

stage1p$d7 <- list(coefs = coef(d7_pm), vcov = vcov(d7_pm), N = nrow(d7_pz),
                   dvs = "div_threat", construct = "concern", survey_id = "d7")

# d8 
d8$partycat <- as.factor(ifelse(is.na(d8$partysum), 2, d8$partysum))

d8_partycat1 <- na.omit(d8[, c("race01", "educ", "partycat", "income", "div_solve")])
nrow(d8_partycat1)
d8_pz1 <- d8_partycat1
d8_pz1[c("race01", "educ", "income", "div_solve")] <- scale(d8_partycat1[c("race01", "educ", "income", "div_solve")])

d8_partycat2 <- na.omit(d8[, c("race01", "educ", "partycat", "income", "div_threat")])
nrow(d8_partycat2)
d8_pz2 <- d8_partycat2
d8_pz2[c("race01", "educ", "income", "div_threat")] <- scale(d8_partycat2[c("race01", "educ", "income", "div_threat")])

d8_partycat3 <- na.omit(d8[, c("race01", "educ", "partycat", "income", "div_time_1")])
nrow(d8_partycat3)
d8_pz3 <- d8_partycat3
d8_pz3[c("race01", "educ", "income", "div_time_1")] <- scale(d8_partycat3[c("race01", "educ", "income", "div_time_1")])

d8_partycat4 <- na.omit(d8[, c("race01", "educ", "partycat", "income", "div_time_2")])
nrow(d8_partycat4)
d8_pz4 <- d8_partycat4
d8_pz4[c("race01", "educ", "income", "div_time_2")] <- scale(d8_partycat4[c("race01", "educ", "income", "div_time_2")])

d8_pm1 <- lm(div_solve  ~ partycat + race01 + educ + income, data = d8_pz1)
d8_pm2 <- lm(div_threat ~ partycat + race01 + educ + income, data = d8_pz2)
d8_pm3 <- lm(div_time_1 ~ partycat + race01 + educ + income, data = d8_pz3)
d8_pm4 <- lm(div_time_2 ~ partycat + race01 + educ + income, data = d8_pz4)
summary(d8_pm1); summary(d8_pm2); summary(d8_pm3); summary(d8_pm4)
emmeans(d8_pm1, ~ partycat, weights = "proportional"); emmeans(d8_pm2, ~ partycat, weights = "proportional")
emmeans(d8_pm3, ~ partycat, weights = "proportional"); emmeans(d8_pm4, ~ partycat, weights = "proportional")

stage1p$d8_concern_1 <- list(coefs = coef(d8_pm1), vcov = vcov(d8_pm1), N = nrow(d8_pz1),
                             dvs = "div_solve", construct = "concern", survey_id = "d8")
stage1p$d8_concern_2 <- list(coefs = coef(d8_pm2), vcov = vcov(d8_pm2), N = nrow(d8_pz2),
                             dvs = "div_threat", construct = "concern", survey_id = "d8")
stage1p$d8_perception_1 <- list(coefs = coef(d8_pm3), vcov = vcov(d8_pm3), N = nrow(d8_pz3),
                                dvs = "div_time_1", construct = "perception", survey_id = "d8")
stage1p$d8_perception_2 <- list(coefs = coef(d8_pm4), vcov = vcov(d8_pm4), N = nrow(d8_pz4),
                                dvs = "div_time_2", construct = "perception", survey_id = "d8")

d8_pn_total <- sum(
  complete.cases(d8[, c("race01", "educ", "partycat", "income")]) &
    (!is.na(d8$div_solve) | !is.na(d8$div_threat) | !is.na(d8$div_time_1) | !is.na(d8$div_time_2))
)
d8_pn_total

# d9 
d9$partycat <- as.factor(ifelse(is.na(d9$partysum), 2, d9$partysum))
d9_partycat <- na.omit(d9[, c("race01", "educ", "partycat", "income", "div_solve")])
nrow(d9_partycat)
d9_pz <- d9_partycat
d9_pz[c("race01", "educ", "income", "div_solve")] <- scale(d9_partycat[c("race01", "educ", "income", "div_solve")])

d9_pm <- lm(div_solve ~ partycat + race01 + educ + income, data = d9_pz)
summary(d9_pm)
emmeans(d9_pm, ~ partycat, weights = "proportional")

stage1p$d9 <- list(coefs = coef(d9_pm), vcov = vcov(d9_pm), N = nrow(d9_pz),
                   dvs = "div_solve", construct = "concern", survey_id = "d9")

# d10 
d10$partycat <- as.factor(ifelse(is.na(d10$partysum), 2, d10$partysum))
d10_partycat <- na.omit(d10[, c("race01", "educ", "partycat", "income", "div_threat")])
nrow(d10_partycat)
d10_pz <- d10_partycat
d10_pz[c("race01", "educ", "income", "div_threat")] <- scale(d10_partycat[c("race01", "educ", "income", "div_threat")])

d10_pm <- lm(div_threat ~ partycat + race01 + educ + income, data = d10_pz)
summary(d10_pm)
emmeans(d10_pm, ~ partycat, weights = "proportional")

stage1p$d10 <- list(coefs = coef(d10_pm), vcov = vcov(d10_pm), N = nrow(d10_pz),
                    dvs = "div_threat", construct = "concern", survey_id = "d10")

# d11
d11$partycat <- as.factor(ifelse(is.na(d11$partysum), 2, d11$partysum))

d11_partycat1 <- na.omit(d11[, c("race01", "educ", "partycat", "income", "div_threat")])
nrow(d11_partycat1)
d11_pz1 <- d11_partycat1
d11_pz1[c("race01", "educ", "income", "div_threat")] <- scale(d11_partycat1[c("race01", "educ", "income", "div_threat")])

d11_partycat2 <- na.omit(d11[, c("race01", "educ", "partycat", "income", "div_time")])
nrow(d11_partycat2)
d11_pz2 <- d11_partycat2
d11_pz2[c("race01", "educ", "income", "div_time")] <- scale(d11_partycat2[c("race01", "educ", "income", "div_time")])

d11_pm1 <- lm(div_threat ~ partycat + race01 + educ + income, data = d11_pz1)
d11_pm2 <- lm(div_time   ~ partycat + race01 + educ + income, data = d11_pz2)
summary(d11_pm1); summary(d11_pm2)
emmeans(d11_pm1, ~ partycat, weights = "proportional"); emmeans(d11_pm2, ~ partycat, weights = "proportional")

stage1p$d11_concern <- list(coefs = coef(d11_pm1), vcov = vcov(d11_pm1), N = nrow(d11_pz1),
                            dvs = "div_threat", construct = "concern", survey_id = "d11")
stage1p$d11_perception <- list(coefs = coef(d11_pm2), vcov = vcov(d11_pm2), N = nrow(d11_pz2),
                               dvs = "div_time", construct = "perception", survey_id = "d11")

d11_pn_total <- sum(
  complete.cases(d11[, c("race01", "educ", "partycat", "income")]) &
    (!is.na(d11$div_threat) | !is.na(d11$div_time))
)
d11_pn_total

# d12 
d12$partycat <- as.factor(ifelse(is.na(d12$partysum), 2, d12$partysum))
d12_partycat <- na.omit(d12[, c("race01", "educ", "partycat", "income", "div_now")])
nrow(d12_partycat)
d12_pz <- d12_partycat
d12_pz[c("race01", "educ", "income", "div_now")] <- scale(d12_partycat[c("race01", "educ", "income", "div_now")])

d12_pm <- lm(div_now ~ partycat + race01 + educ + income, data = d12_pz)
summary(d12_pm)
emmeans(d12_pm, ~ partycat, weights = "proportional")

stage1p$d12 <- list(coefs = coef(d12_pm), vcov = vcov(d12_pm), N = nrow(d12_pz),
                    dvs = "div_now", construct = "perception", survey_id = "d12")

# d13 
d13$partycat <- as.factor(ifelse(is.na(d13$partysum), 2, d13$partysum))
d13_partycat <- na.omit(d13[, c("race01", "educ", "partycat", "income",
                                "div_solve_1", "div_solve_2", "div_solve_3")])
nrow(d13_partycat)
d13_pz <- d13_partycat
d13_pz[c("race01", "educ", "income", "div_solve_1", "div_solve_2", "div_solve_3")] <-
  scale(d13_partycat[c("race01", "educ", "income", "div_solve_1", "div_solve_2", "div_solve_3")])

d13_pm <- lm(cbind(div_solve_1, div_solve_2, div_solve_3) ~ partycat + race01 + educ + income,
             data = d13_pz)
summary(d13_pm)
emmeans(d13_pm, ~ partycat | rep.meas, weights = "proportional")

stage1p$d13 <- list(coefs = coef(d13_pm), vcov = vcov(d13_pm), N = nrow(d13_pz),
                    dvs = c("div_solve_1", "div_solve_2", "div_solve_3"),
                    construct = "concern", survey_id = "d13")

# Summary
data.frame(
  entry = names(stage1p),
  dvs = sapply(stage1p, function(x) paste(x$dvs, collapse = ", ")),
  construct = sapply(stage1p, function(x) x$construct),
  N = sapply(stage1p, function(x) x$N)
)

total_N_p <- sum(
  nrow(d1_partycat),
  nrow(d2_partycat),
  nrow(d3_partycat),
  nrow(d4_partycat),
  d5_pn_total,
  nrow(d6_partycat),
  nrow(d7_partycat),
  d8_pn_total,
  nrow(d9_partycat),
  nrow(d10_partycat),
  d11_pn_total,
  nrow(d12_partycat),
  nrow(d13_partycat))

total_N_p

# Meta analysis function
run_one_ma_p <- function(iv_name, entries) {
  dat <- do.call(rbind, lapply(stage1p[entries], extract_iv_effects, iv_name = iv_name))
  dat$es_id <- paste(dat$survey_id, dat$dv, sep = "_")
  rownames(dat) <- NULL
  V <- bldiag(lapply(stage1p[entries], extract_iv_vcov_block, iv_name = iv_name))
  res <- rma.mv(yi = yi, V = V, random = ~ 1 | survey_id/es_id, data = dat, method = "REML")
  list(res = res, dat = dat, V = V)
}

# Identify concern vs perception models
perception_entries_p <- names(stage1p)[sapply(stage1p, function(x) x$construct == "perception")]
concern_entries_p    <- names(stage1p)[sapply(stage1p, function(x) x$construct == "concern")]

perception_entries_p
concern_entries_p

# Run meta-analyses
resultsp <- list()
resultsp$race_perception   <- run_one_ma_p("race01", perception_entries_p)
resultsp$race_concern      <- run_one_ma_p("race01", concern_entries_p)

resultsp$educ_perception   <- run_one_ma_p("educ",   perception_entries_p)
resultsp$educ_concern      <- run_one_ma_p("educ",   concern_entries_p)

resultsp$income_perception <- run_one_ma_p("income", perception_entries_p)
resultsp$income_concern    <- run_one_ma_p("income", concern_entries_p)

# View results
summary(resultsp$race_perception$res)
summary(resultsp$race_concern$res)
summary(resultsp$educ_perception$res)
summary(resultsp$educ_concern$res)
summary(resultsp$income_perception$res)
summary(resultsp$income_concern$res)

### ---- plot party ----

grab_p <- function(model, survey, dv, construct) {
  emm <- as.data.frame(emmeans(model, ~ partycat, weights = "proportional"))
  emm$partycat <- as.character(emm$partycat)
  
  ns <- as.data.frame(table(model.frame(model)$partycat), stringsAsFactors = FALSE)
  names(ns) <- c("partycat", "n")
  
  emm %>%
    left_join(ns, by = "partycat") %>%
    mutate(survey = survey, dv = dv, construct = construct)
}

grab_pm <- function(model, survey, dv, construct) {
  emm <- as.data.frame(emmeans(model, ~ partycat | rep.meas, weights = "proportional"))
  emm <- emm[emm$rep.meas == dv, ]
  emm$rep.meas <- NULL
  emm$partycat <- as.character(emm$partycat)
  
  ns <- as.data.frame(table(model.frame(model)$partycat), stringsAsFactors = FALSE)
  names(ns) <- c("partycat", "n")
  
  emm %>%
    left_join(ns, by = "partycat") %>%
    mutate(survey = survey, dv = dv, construct = construct)
}

party_all <- bind_rows(
  grab_pm(d1_pm,  "d1",  "div_time_1",  "perception"),
  grab_pm(d1_pm,  "d1",  "div_time_2",  "perception"),
  grab_pm(d2_pm,  "d2",  "div_time_1",  "perception"),
  grab_pm(d2_pm,  "d2",  "div_time_2",  "perception"),
  grab_p (d3_pm,  "d3",  "div_threat",  "concern"),
  grab_p (d4_pm,  "d4",  "div_time",    "perception"),
  grab_p (d5_pm1, "d5",  "div_threat",  "concern"),
  grab_p (d5_pm2, "d5",  "div_time",    "perception"),
  grab_p (d6_pm,  "d6",  "div_threat",  "concern"),
  grab_p (d7_pm,  "d7",  "div_threat",  "concern"),
  grab_p (d8_pm1, "d8",  "div_solve",   "concern"),
  grab_p (d8_pm2, "d8",  "div_threat",  "concern"),
  grab_p (d8_pm3, "d8",  "div_time_1",  "perception"),
  grab_p (d8_pm4, "d8",  "div_time_2",  "perception"),
  grab_p (d9_pm,  "d9",  "div_solve",   "concern"),
  grab_p (d10_pm, "d10", "div_threat",  "concern"),
  grab_p (d11_pm1,"d11", "div_threat",  "concern"),
  grab_p (d11_pm2,"d11", "div_time",    "perception"),
  grab_p (d12_pm, "d12", "div_now",     "perception"),
  grab_pm(d13_pm, "d13", "div_solve_1", "concern"),
  grab_pm(d13_pm, "d13", "div_solve_2", "concern"),
  grab_pm(d13_pm, "d13", "div_solve_3", "concern")
)

party_labels <- c("0" = "Republican", "1" = "Democrat", "2" = "Independent/Other")

party_cols <- c(Republican = "#d1352c", Democrat = "#2a78d6",
                `Independent/Other` = "#8f8d85")

party_all <- party_all %>%
  mutate(
    party = factor(party_labels[partycat],
                   levels = c("Republican", "Democrat", "Independent/Other")),
    date = survey_dates[survey]
  ) %>%
  group_by(construct, survey) %>%
  mutate(
    n_items = n_distinct(dv),
    item_no = as.integer(factor(dv, levels = sort(unique(dv)))),
    label   = ifelse(n_items > 1,
                     paste0(survey_names[survey], " (Item ", item_no, ")"),
                     survey_names[survey])
  ) %>%
  ungroup() %>%
  arrange(construct, date, dv) %>%
  mutate(label = factor(label, levels = rev(unique(label))))

plot_by_party <- function(df) {
  
  df <- df %>%
    arrange(party, date, dv) %>%
    mutate(row = paste(party, label))
  
  marker <- df %>%
    group_by(party) %>%
    summarise(emmean = weighted.mean(emmean, n), .groups = "drop") %>%
    mutate(row = paste(party, "- weighted mean"))
  
  groups <- levels(droplevels(df$party))
  lev <- unlist(lapply(seq_along(groups), function(i) {
    r <- groups[i]
    c(df$row[df$party == r], paste(r, "- weighted mean"),
      if (i < length(groups)) paste(r, "spacer") else NULL)
  }))
  
  df$row     <- factor(df$row,     levels = rev(lev))
  marker$row <- factor(marker$row, levels = rev(lev))
  
  ggplot(df, aes(x = emmean, y = row, colour = party)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
    geom_pointrange(aes(xmin = lower.CL, xmax = upper.CL), size = 0.3) +
    geom_point(data = marker, size = 6.5, colour = "white", shape = 18) +
    geom_point(data = marker, size = 5, shape = 18) +
    scale_colour_manual(values = party_cols) +
    scale_y_discrete(limits = rev(lev),
                     labels = function(x) {
                       ifelse(grepl(" spacer$", x), "",
                              ifelse(grepl("- weighted mean$", x), x, sub("^\\S+ ", "", x)))
                     }) +
    labs(x = "Adjusted mean with 95% confidence interval (in SD units)", y = NULL, colour = "Party") +
    theme_minimal(base_size = 10) +
    theme(panel.grid.major.y = element_blank(),
          axis.text.y = element_text(size = 8,
                                     face = ifelse(grepl("- weighted mean$", rev(lev)), "bold", "plain")))
}

fig_party_concern    <- plot_by_party(filter(party_all, construct == "concern"))
fig_party_perception <- plot_by_party(filter(party_all, construct == "perception"))
fig_party_concern
fig_party_perception

# check weighted means
layer_data(fig_party_concern, 3)[, c("y", "x")]
layer_data(fig_party_perception, 3)[, c("y", "x")]

ggsave(file.path(out_dir, "FigS4.pdf"),  fig_party_concern,
       width = 17.8, height = 16, units = "cm", device = cairo_pdf)
ggsave(file.path(out_dir, "FigS4.tiff"), fig_party_concern,
       width = 17.8, height = 16, units = "cm", dpi = 600, compression = "lzw")

ggsave(file.path(out_dir, "FigS5.pdf"),  fig_party_perception,
       width = 17.8, height = 14, units = "cm", device = cairo_pdf)
ggsave(file.path(out_dir, "FigS5.tiff"), fig_party_perception,
       width = 17.8, height = 14, units = "cm", dpi = 600, compression = "lzw")


## ---- Concern about political division among non-White, lower-income, less educated, and Republican respondents ----

specs <- data.frame(
  survey     = c("d3", "d5", "d6", "d7", "d8", "d8", "d9", "d10", "d11", "d13", "d13", "d13"),
  dv         = c("div_threat", "div_threat", "div_threat", "div_threat", "div_threat", "div_solve",
                 "div_solve", "div_threat", "div_threat", "div_solve_1", "div_solve_2", "div_solve_3"),
  income_under_30k = c(3, 1, 6, 8, 6, 6, 6, 6, 3, 2, 2, 2), # identify "under $30k" bins (except d13: under $25k)
  educ_lessthan_HS   = c(1, 1, 2, 8, 2, 2, 2, 2, 1, 1, 1, 1) # identify "less than high school" bins
)

means <- data.frame()   

for (i in 1:nrow(specs)) { 
  dat <- get(specs$survey[i])
  y   <- dat[[specs$dv[i]]] 
  
  row <- data.frame(
    survey           = specs$survey[i],
    dv               = specs$dv[i],
    nonwhite         = mean(y[dat$race01 == 0], na.rm = TRUE),
    income_under_30k = mean(y[dat$income <= specs$income_under_30k[i]], na.rm = TRUE),
    educ_lessthan_HS = mean(y[dat$educ   <= specs$educ_lessthan_HS[i]], na.rm = TRUE),
    republican       = mean(y[dat$partysum == 0], na.rm = TRUE)
  )
  
  means <- rbind(means, row)
}

mean_cols <- c("nonwhite", "income_under_30k", "educ_lessthan_HS", "republican")
means[, mean_cols] <- round(means[, mean_cols], 2)
means

sessionInfo()
