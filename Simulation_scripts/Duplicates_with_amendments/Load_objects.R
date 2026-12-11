# This script loads all the required model and data-frame objects needed in the simulations

# Data frames from observed data used for linear regressions

test_ols <- readRDS(file = "./output/test_ols_df.rds")

test_ols_wages <- readRDS(file = "./output/test_ols_wages_df.rds")

test_ols_numeracy <- readRDS(file = "./output/test_ols_numeracy_df.rds")

# Model output from education regressions

educ_ols_simp <- readRDS(file = "./output/educ_ols_simp_mod.rds")

educ_ols_simp_num <- readRDS(file = "./output/educ_ols_simp_num_mod.rds")

# Model output from wages and total income regressions

sim_ols_wages <- readRDS(file = "./output/sim_ols_wages_mod.rds")

sim_ols <- readRDS(file = "./output/sim_ols_mod.rds")

sim_ols_num_wages <- readRDS(file = "./output/sim_ols_num_wages_mod.rds")

sim_ols_num <- readRDS(file = "./output/sim_ols_num_mod.rds")

sim_ols_inter <- readRDS(file = "./output/sim_ols_inter_mod.rds")

sim_ols_inter_num <- readRDS(file = "./output/sim_ols_inter_num_mod.rds")

sim_ols_inter_wages <- readRDS(file = "./output/sim_ols_inter_wages_mod.rds")

sim_ols_inter_num_wages <- readRDS(file = "./output/sim_ols_inter_num_wages_mod.rds")

sim_ols_controls_wages <- readRDS(file = "./output/sim_ols_controls_wages_mod.rds")

sim_ols_controls_num_wages <- readRDS(file = "./output/sim_ols_controls_num_wages_mod.rds")

sim_ols_controls_num <- readRDS(file = "./output/sim_ols_controls_num_mod.rds")

sim_ols_controls <- readRDS(file = "./output/sim_ols_controls_mod.rds")

# Target values (moments and coefficients) from observed data

target_values_simple_wages <- readRDS(file = "./output/target_values_simple_wages.rds")

target_values_simple <- readRDS(file = "./output/target_values_simple.rds")

target_values_simple_num_wages <- readRDS(file = "./output/target_values_simple_num_wages.rds")

target_values_simple_num <- readRDS(file = "./output/target_values_simple_num.rds")

target_values_inter <- readRDS(file = "./output/target_values_inter.rds")

target_values_inter_wages <- readRDS(file = "./output/target_values_inter_wages.rds")

target_values_inter_num_wages <- readRDS(file = "./output/target_values_inter_num_wages.rds")

target_values_inter_num <- readRDS(file = "./output/target_values_inter_num.rds")

target_values_controls_wages <- readRDS(file = "./output/target_values_control_wages.rds")

target_values_controls_num <- readRDS(file = "./output/target_values_controls_num.rds")

target_values_controls_num_wages <- readRDS(file = "./output/target_values_controls_num_wages.rds")

target_values_controls <- readRDS(file = "./output/target_values_controls.rds")

# Load packages

pacman::p_load(tidyverse, foreign, haven, estimatr, broom, kableExtra, FactoMineR, pcaMethods, missMDA, mlrMBO, maxLik, mlr, parallelMap)