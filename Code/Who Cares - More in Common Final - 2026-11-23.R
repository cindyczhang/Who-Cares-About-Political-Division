
#' ---
#' title: "Who Cares About Political Division? More in common data analysis code and output"
#' author: "Cindy C. Zhang"
#' date: "2026-11-23"
#' ---

#+ setup, include = FALSE
knitr::opts_chunk$set(warning = FALSE, message = FALSE)

#+
# ---- Setup ----

library(dplyr)
library(psych)
library(emmeans)

#+ echo = FALSE
# Read More in Common "Connection Opportunity" main survey data
main <- read.csv("path/to/scp_mic_main_updated.csv")

#+
# clean data
main$race01 <- ifelse(main$race == "White", 1, 0)
main$income <- main$faminc_newV2
main$educ <- main$educ_numeric

main$PV_CHA_1  <- ifelse(main$PV_CHA_1  == 2, 0, main$PV_CHA_1)
main$PV_CHA_2  <- ifelse(main$PV_CHA_2  == 2, 0, main$PV_CHA_2)
main$PV_CHA_3  <- ifelse(main$PV_CHA_3  == 2, 0, main$PV_CHA_3)
main$PV_CHA_4  <- ifelse(main$PV_CHA_4  == 2, 0, main$PV_CHA_4)
main$PV_CHA_5  <- ifelse(main$PV_CHA_5  == 2, 0, main$PV_CHA_5)
main$PV_CHA_6  <- ifelse(main$PV_CHA_6  == 2, 0, main$PV_CHA_6)
main$PV_CHA_7  <- ifelse(main$PV_CHA_7  == 2, 0, main$PV_CHA_7)
main$PV_CHA_8  <- ifelse(main$PV_CHA_8  == 2, 0, main$PV_CHA_8)
main$PV_CHA_9  <- ifelse(main$PV_CHA_9  == 2, 0, main$PV_CHA_9)
main$PV_CHA_10 <- ifelse(main$PV_CHA_10 == 2, 0, main$PV_CHA_10)
main$PV_CHA_11 <- ifelse(main$PV_CHA_11 == 2, 0, main$PV_CHA_11)
main$PV_CHA_12 <- ifelse(main$PV_CHA_12 == 2, 0, main$PV_CHA_12)
main$PV_CHA_13 <- ifelse(main$PV_CHA_13 == 2, 0, main$PV_CHA_13)
main$PV_CHA_14 <- ifelse(main$PV_CHA_14 == 2, 0, main$PV_CHA_14)

willing_vars <- c("PV_WFFC_grid_a", "PV_WFFC_grid_b", "PV_WFFC_grid_c",
                  "PV_WFFC_grid_d", "PV_WFFC_grid_e", "PV_WFFC_grid_f",
                  "PV_WFFC_grid_g")

cha_vars <- c("PV_CHA_1", "PV_CHA_2", "PV_CHA_3", "PV_CHA_4", "PV_CHA_5",  
              "PV_CHA_6", "PV_CHA_7", "PV_CHA_8", "PV_CHA_9", "PV_CHA_10",
              "PV_CHA_11", "PV_CHA_12", "PV_CHA_13","PV_CHA_14")

# create dichotomous party variable
main$party <- ifelse(main$pid3 == 1, 1, 
                     ifelse(main$pid3 == 2, 0, NA))

# ---- Main text analysis ----

alpha(main[, willing_vars])

main$willing <- rowMeans(main[, willing_vars], na.rm = TRUE)

main_w <- na.omit(main[, c("race01", "income", "educ", "party", "willing")])
nrow(main_w) 

main_w_z <- main_w
main_w_z[c("race01", "party", "income", "educ", "willing")] <- scale(main_w[c("race01", "party", "income", "educ", "willing")])

summary(lm(willing ~ race01 + income + educ + party, data = main_w_z))

# controlling for challenges
main$cha_count <- rowSums(main[, cha_vars], na.rm = TRUE)

main_c <- na.omit(main[, c("race01", "income", "educ", "party", "willing",
                             cha_vars, "cha_count")])
nrow(main_c)

main_c_z <- main_c
main_c_z[c("race01", "party", "income", "educ", "willing", "cha_count")] <- scale(main_c[c("race01", "party", "income", "educ", "willing", "cha_count")])

summary(lm(willing ~ race01 + income + educ + party +
             PV_CHA_1 + PV_CHA_2 + PV_CHA_3 + PV_CHA_4 + PV_CHA_5 +
             PV_CHA_6 + PV_CHA_7 + PV_CHA_8 + PV_CHA_9 + PV_CHA_10 +
             PV_CHA_11 + PV_CHA_12 + PV_CHA_13 + PV_CHA_14, data = main_c_z))

summary(lm(willing ~ race01 + income + educ + party + cha_count, data = main_c_z))

# ---- Supplementary analyses ----

## ---- Analyses on the Effect of Race by Subgroup ----

main$racecat <- case_when(
  main$race == "Asian" ~ 5,
  main$race == "Black" ~ 2,
  main$race == "Hispanic" ~ 3,
  main$race == "Other" ~ 4,
  main$race == "White" ~ 1
)
main$racecat <- as.factor(main$racecat)

main_wr <- na.omit(main[, c("racecat", "income", "educ", "party", "willing")])
nrow(main_wr) 

main_wr_z <- main_wr
main_wr_z[c("party", "income", "educ", "willing")] <- scale(main_wr[c("party", "income", "educ", "willing")])

m_wr <- lm(willing ~ racecat + income + educ + party, data = main_wr_z)
summary(m_wr)

## ---- Analyses Including Independents ----

main$partycat <- factor(
  ifelse(main$pid3 == 1, 1,
         ifelse(main$pid3 == 2, 0,
                ifelse(main$pid3 %in% c(3, 4, 5), 2, NA))))

main_wp <- na.omit(main[, c("race01", "income", "educ", "partycat", "willing")])
nrow(main_wp) 

main_wp_z <- main_wp
main_wp_z[c("race01", "income", "educ", "willing")] <- scale(main_wp[c("race01", "income", "educ", "willing")])

m_wp <- lm(willing ~ race01 + income + educ + partycat, data = main_wp_z)
summary(m_wp)

emmeans(m_wp, ~ partycat, weights = "proportional")
pairs(emmeans(m_wp, ~ partycat, weights = "proportional"), adjust = "tukey")

sessionInfo()