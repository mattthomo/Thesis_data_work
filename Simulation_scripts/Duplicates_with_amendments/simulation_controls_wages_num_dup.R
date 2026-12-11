# This script houses the simulation code including numeracy scores on wages for the full sample with controls, using the optimisation method found in the simulation_simple_black_males.R


### Load required objects and packages ###

source("./Simulation_scripts/Duplicates_with_amendments/Load_objects.R")

library(tidyverse)

### Simulation Function ###

sim_function_controls_num_wages <- function(par, n, target_coefs, weights){


    params <- c(
        beta_0_educ            = par[1],
        alpha_educ             = par[2],
        theta_educ             = par[3],
        beta_0_wages          = par[4],
        gamma_wages           = par[5],
        alpha_wages           = par[6],
        theta_wages           = par[7],
        u_consc                = par[8],
        u_educ                 = par[9],
        u_wages               = par[10],
        u_num                  = par[11],
        delta_wages_white     = par[12],
        delta_wages_coloured  = par[13],
        delta_wages_asian     = par[14],
        delta_wages_female    = par[15],
        delta_wages_age       = par[16],
        delta_wages_age_squared = par[17],
        delta_wages_educ_squared = par[18],
        delta_wages_wealth    = par[19]
    )



    library(tidyverse)
    library(here)
    library(withr)

    withr::local_seed(123456L)






    #### Variables #####

    # Add race

    # simulate a factor variable, e.g. race with 4 levels
    race <- factor(sample(c("black", "coloured", "asian", "white"), n, replace = TRUE,
                          prob = c(0.8, 0.13, 0.02, 0.05)),
                   levels = c("black", "coloured", "asian", "white"))  # set probabilities to match true data

    race_coloured <- as.numeric(race == "coloured")
    race_asian <- as.numeric(race == "asian")
    race_white <- as.numeric(race == "white")



    # Add gender

    gender <- factor(sample(c("male", "female"), n, replace = T,
                            prob = c(0.47, 0.53)),
                     levels = c("male", "female"))

    gender_female <- as.numeric(gender == "female")



    # educ <- rnorm(n = 100, mean = 10, sd = 1)

    consc <- rnorm(n, mean = 0, sd = 1)

    num <- rnorm(n, mean = 0, sd = 1) # make numeracy score variable

    age <- runif(n, min = 14, max = 23)

    wealth_sim <- rnorm(n, mean = 0, sd = 1.8)


    ##### Parameters ####

    # Set in function arguments

    ##### Equations #####

    e_consc  <- rnorm(n, mean = 0, sd = exp(params["u_consc"]))
    e_educ   <- rnorm(n, mean = 0, sd = exp(params["u_educ"]))
    e_wages <- rnorm(n, mean = 0, sd = exp(params["u_wages"]))
    e_num    <- rnorm(n, mean = 0, sd = exp(params["u_num"]))

    consc_measure <- consc + e_consc # Conscientiousness PCA is noisy measure of conscientiousness

    num_measure <-
        num +
        e_num # Numeracy score equation

    educ   <- as.numeric(params["beta_0_educ"]) +
        as.numeric(params["alpha_educ"]) * consc_measure +
        as.numeric(params["theta_educ"]) * num_measure +
        e_educ # educ varies by level of conscientiousness


    log_wages <-
        as.numeric(params["beta_0_wages"]) +
        as.numeric(params["gamma_wages"]) * educ +
        as.numeric(params["alpha_wages"]) * consc_measure +
        as.numeric(params["theta_wages"]) * num_measure +
        as.numeric(params["delta_wages_educ_squared"]) * educ^2 +
        as.numeric(params["delta_wages_age"]) * age +
        as.numeric(params["delta_wages_age_squared"]) * age^2 +
        as.numeric(params["delta_wages_coloured"]) * race_coloured +
        as.numeric(params["delta_wages_asian"]) * race_asian +
        as.numeric(params["delta_wages_white"]) * race_white +
        as.numeric(params["delta_wages_female"]) * gender_female +
        as.numeric(params["delta_wages_wealth"]) * wealth_sim +
        e_wages # wage equation


    sim_df <- data.frame(
        consc        = consc,
        consc_meas   = consc_measure,
        educ         = educ,
        log_wages    = log_wages,
        num          = num,
        num_meas     = num_measure,
        age          = age,
        race_coloured = race_coloured,
        race_asian = race_asian,
        race_white = race_white,
        gender_female = gender_female,
        age_squared = age^2,
        educ_squared = educ^2,
        wealth_sim = wealth_sim
    )

    # create df of simulated moments
    simulated_moments_df <- sim_df %>%
        summarise(
            mean_log_wages = mean(log_wages, na.rm = T),
            sd_log_wages = sd(log_wages, na.rm = T),
            mean_educ = mean(educ, na.rm = T),
            sd_educ = sd(educ, na.rm = T),
            mean_consc = mean(consc, na.rm = T),
            sd_consc = sd(consc, na.rm = T),
            mean_num = mean(sim_df$num_meas),
            sd_num = sd(sim_df$num_meas),
            mean_age = mean(age, na.rm = T),
            sd_age = sd(age, na.rm = T),
            mean_wealth = mean(wealth_sim, na.rm = T),
            sd_wealth = sd(wealth_sim, na.rm = T)
        )

    # run linear models on simulated data to get coefficients

    lm1 <- lm(educ ~ consc_measure + num_measure,
              data = sim_df)

    lm2 <- lm(log_wages ~ educ + consc_measure + num_measure + educ_squared + age + age_squared + gender_female + race_coloured + race_asian + race_white + wealth_sim,
              data = sim_df)

    lm1_summary <- summary(lm1)
    lm2_summary <- summary(lm2)

    reg_results1 <- as.data.frame(lm1$coefficients) %>%
        pivot_wider(names_from = "lm1$coefficients", values_from = "lm1$coefficients") %>%
        rename("educ_reg_Intercept" = 1,
               "educ_reg_Conscientiousness" = 2,
               "educ_reg_Numeracy" = 3) %>%
        mutate(educ_reg_r_squared = lm1_summary$r.squared)

    reg_results2 <- as.data.frame(lm2$coefficients) %>%
        pivot_wider(names_from = "lm2$coefficients",
                    values_from = "lm2$coefficients") %>%
        rename("inc_reg_intercept" = 1,
               "inc_reg_educ" = 2,
               "inc_reg_consc" = 3,
               "inc_reg_num" = 4,
               "inc_reg_educ_squared" = 5,
               "inc_reg_age" = 6,
               "inc_reg_age_sq" = 7,
               "inc_reg_female" = 8,
               "inc_reg_coloured" = 9,
               "inc_reg_asian" = 10,
               "inc_reg_white" = 11,
               "inc_reg_wealth" = 12) %>%
        mutate(inc_reg_r_squared = lm2_summary$r.squared)

    sim_results <- simulated_moments_df %>%
        cbind(reg_results1, reg_results2)


    # observed_moments_df <- readRDS('/Users/matthewthompson/Documents/Stellenbosch University/Masters/Research Assignment/Data_work/output/observed_moments_controls_num_wages.rds') # call in the df with the target values of the observed moments and coefficients

    observed_moments_df <- readRDS(here("output", "observed_moments_controls_num_wages.rds"))

    loss_df <- sim_results %>%
        bind_rows(observed_moments_df) %>%
        mutate(source = c("simulated", "observed")) %>% # create this column to distinguish between what's simulated and what's observed
        pivot_longer(cols = -source,     # everything but the source column
                     names_to = "Parameter",
                     values_to = "Value")  %>%  # new column gets made with all the names and is called "Parameter"
        pivot_wider(names_from = source,
                    values_from = Value)

    loss_df

    sim_values <- loss_df$simulated

    target_values <- target_coefs

    loss <- sum(weights * ((sim_values - target_values)^2))

    return(loss)

}


### Weights vector ###


weights_vec_controls <- c(
    # distributional moments - use inverse variance (1/sd^2)
    mean_log_wages  = 1 / sd(test_ols_numeracy$l_w4_wages, na.rm = T)^2,
    sd_loginc    = 1 / (sd(test_ols_numeracy$l_w4_wages, na.rm = T)^2 / (2 * nrow(test_ols_numeracy))),
    mean_educ    = 1 / sd(test_ols_numeracy$w4_best_edu, na.rm = T)^2,
    sd_educ      = 1 / (sd(test_ols_numeracy$w4_best_edu, na.rm = T)^2 / (2 * nrow(test_ols_numeracy))),
    mean_consc   = 1 / sd(test_ols_numeracy$consc_flipped, na.rm = T)^2,
    sd_consc     = 1 / (sd(test_ols_numeracy$consc_flipped, na.rm = T)^2 / (2 * nrow(test_ols_numeracy))),
    mean_age     = 1 / sd(test_ols_numeracy$w1_age, na.rm = T)^2,
    sd_age       = 1 / (sd(test_ols_numeracy$w1_age, na.rm = T)^2 / (2 * nrow(test_ols_numeracy))),
    mean_wealth  = 1 / sd(test_ols_numeracy$wealth_index_famd, na.rm = T)^2,
    sd_wealth    = 1 / (sd(test_ols_numeracy$wealth_index_famd, na.rm = T)^2 / (2 * nrow(test_ols_numeracy))),
    mean_num     = 1 / sd(test_ols_numeracy$numeracy_score, na.rm = T)^2,
    sd_num       = 1 / (sd(test_ols_numeracy$numeracy_score, na.rm = T)^2 / (2 * nrow(test_ols_numeracy))),

    # regression coefficients - use inverse SE^2 from observed models
    educ_reg_Intercept         = 1 / summary(educ_ols_simp_num)$coefficients["(Intercept)", "Std. Error"]^2,
    educ_reg_Conscientiousness = 1 / summary(educ_ols_simp_num)$coefficients["consc_flipped", "Std. Error"]^2,
    educ_reg_Numeracy          = 1 / summary(educ_ols_simp_num)$coefficients["numeracy_score", "Std. Error"]^2,

    # r squared - assign low weight since it's a fit statistic not a moment
    educ_reg_r_squared = 0.025,

    # income regression coefficients
    inc_reg_intercept = 1 / summary(sim_ols_controls_num_wages)$coefficients["(Intercept)", "Std. Error"]^2,
    inc_reg_educ      = 1 / summary(sim_ols_controls_num_wages)$coefficients["w4_best_edu",  "Std. Error"]^2,
    inc_reg_consc     = 1 / summary(sim_ols_controls_num_wages)$coefficients["consc_flipped","Std. Error"]^2,
    inc_reg_num       = 1 / summary(sim_ols_controls_num_wages)$coefficients["numeracy_score","Std. Error"]^2,
    inc_reg_educ_squared     = 1 / summary(sim_ols_controls_num_wages)$coefficients["w4_educ_squared","Std. Error"]^2,
    inc_reg_age       = 1 / summary(sim_ols_controls_num_wages)$coefficients["w1_age","Std. Error"]^2,
    inc_reg_age_sq    = 1 / summary(sim_ols_controls_num_wages)$coefficients["age_sq","Std. Error"]^2,
    inc_reg_female    = 1 / summary(sim_ols_controls_num_wages)$coefficients["w4_best_genFemale","Std. Error"]^2,
    inc_reg_coloured  = 1 / summary(sim_ols_controls_num_wages)$coefficients["w4_best_raceColoured","Std. Error"]^2,
    inc_reg_asian     = 1 / summary(sim_ols_controls_num_wages)$coefficients["w4_best_raceAsian/Indian","Std. Error"]^2,
    inc_reg_white     = 1 / summary(sim_ols_controls_num_wages)$coefficients["w4_best_raceWhite","Std. Error"]^2,
    inc_reg_wealth    = 1 / summary(sim_ols_controls_num_wages)$coefficients["wealth_index_famd","Std. Error"]^2,

    # r squared - low weight
    inc_reg_r_squared = 0.025
)

weights_vec_controls <- weights_vec_controls / sum(weights_vec_controls)

### Define parameter space ###

par_set_controls <- makeParamSet(
    makeNumericParam("beta_0_educ",   lower = 0,  upper = 20),
    makeNumericParam("alpha_educ",    lower = 0,  upper = 10),
    makeNumericParam("theta_educ",    lower = -10,  upper = 10),
    makeNumericParam("beta_0_wages", lower = -10,  upper = 20),
    makeNumericParam("gamma_wages",  lower = -10,  upper = 10),
    makeNumericParam("alpha_wages",  lower = -5,  upper = 10),
    makeNumericParam("theta_wages",  lower = -10,  upper = 10),
    makeNumericParam("u_consc",       lower = -5,   upper = 5),
    makeNumericParam("u_educ",        lower = -5,   upper = 5),
    makeNumericParam("u_wages",      lower = -5,   upper = 5),
    makeNumericParam("u_num",         lower = -5,   upper = 5),
    makeNumericParam("delta_wages_white",   lower = -5, upper = 10),
    makeNumericParam("delta_wages_coloured",   lower = -5, upper = 10),
    makeNumericParam("delta_wages_asian",   lower = -5, upper = 10),
    makeNumericParam("delta_wages_female",   lower = -5, upper = 5),
    makeNumericParam("delta_wages_age",   lower = -5, upper = 10),
    makeNumericParam("delta_wages_age_squared",   lower = -5, upper = 5),
    makeNumericParam("delta_wages_educ_squared",   lower = -5, upper = 5),
    makeNumericParam("delta_wages_wealth",   lower = -10, upper = 10)
)


### Wrap objective function ###


obj_fun <- makeSingleObjectiveFunction(
    name = "loss",
    fn = function(x) {

        x <- as.numeric(x)


        sim_function_controls_num_wages(par = x,
                                  n = 50000,
                                  target_coefs = target_values_controls_num_wages,
                                  weights = weights_vec_controls)
    },
    par.set = par_set_controls,
    minimize = TRUE
)

### Configure Bayesian optimisation ###

mbo_ctrl <- makeMBOControl()
mbo_ctrl <- setMBOControlInfill(mbo_ctrl, crit = crit.ei)      # expected improvement
mbo_ctrl <- setMBOControlTermination(mbo_ctrl, iters = 1000, max.evals = 1000L) # iterations


### Initial values and random design generation ###


init_par <- c(
    # education equation
    10,     # beta_0_educ: intercept (mean years of education)
    0.5,    # alpha_educ: positive effect of conscientiousness on education
    0.5,    # theta_educ: positive effect of numeracy score on education

    # wages equation
    5,      # beta_0_wages: intercept
    0.3,    # gamma_wages: positive return to education
    0.2,    # alpha_wages: positive effect of conscientiousness on wages
    0.2,    # theta_wages: positive effect of numeracy score on wages

    # error SDs (on log scale because you use exp() inside sim)
    log(1), # u_consc: SD of conscientiousness error
    log(1), # u_educ: SD of education error
    log(1), # u_wages: SD of wages error
    log(1), # u_num: SD of numeracy score error

    # race effects on wages (relative to black = reference)
    0.3,    # delta_wages_white: white wage premium
    0.1,    # delta_wages_coloured: coloured wage premium
    0.2,    # delta_wages_asian: asian wage premium

    # other controls
    -0.1,    # delta_wages_female: gender wage gap
    0.05,   # delta_wages_age: age effect
    -0.001, # delta_wages_age_squared: diminishing age returns
    -0.01,  # delta_wages_educ_squared: diminishing education returns
    0.2     # delta_wages_wealth: wealth effect
)

random_design <- generateRandomDesign(n = 100, par.set = par_set_controls)

design_mat <- rbind(init_par, random_design)

# create y values to add to design mat
y_vals <- apply(design_mat, 1, function(row) {
    sim_function_controls_num_wages(
        par          = as.numeric(row),
        n            = 100000,
        target_coefs = target_values_controls_num_wages,
        weights      = weights_vec_controls
    )
})

# Add y column to design_mat
design_mat$y <- y_vals

### Run optimisation ###




### similar result to what was obtained previously
### try now with optim function

optim_result <- optim(
    par     = init_par,  # rough starting guess
    fn      = function(par) {
        sim_function_controls_num_wages(
            par          = init_par,
            n            = 10000,
            target_coefs = target_values_controls_num_wages,
            weights      = weights_vec_controls
        )
    },
    method  = "Nelder-Mead",
    control = list(maxit = 1000, reltol = 1e-8)
)

opt_result <- optim(
    par          = init_par,
    fn           = sim_function_controls_num_wages,
    target_coefs = target_values_controls_num_wages,
    n            = 100000,
    method       = "Nelder-Mead",
    weights      = weights_vec_controls
)

opt_result$value
opt_result$par


### try simulation again with opt_result values as new initial parameter values

init_par <- opt_result$par

random_design <- generateRandomDesign(n = 100, par.set = par_set_controls)

design_mat <- rbind(init_par, random_design)

# Add y column to design_mat
design_mat$y <- y_vals

### Run optimisation ###

# run in parallel
parallelStartSocket(cpus = parallel::detectCores() - 1)

parallelExport(
    "sim_function_controls_num_wages",
    "target_values_controls_num_wages",
    "weights_vec_controls"
)

# also load required packages on each worker
parallelLibrary("tidyverse")
parallelLibrary("mlrMBO")
parallelLibrary("here")

set.seed(427292, "L'Ecuyer")
result <- mbo(
    fun     = obj_fun,
    design  = design_mat,
    control = mbo_ctrl,
    show.info = TRUE
)

parallelStop()

# extract results
result$x        # optimal parameter values
result$y        # final loss value


opdf <- as.data.frame(result$opt.path)  # full history
plot(opdf$dob, opdf$y)


mbo_results_control_num_wages <- as.data.frame(result$x) %>%
    pivot_longer(cols = everything(),
                 names_to = "Parameter",
                 values_to = "Value")

write_rds(mbo_results_control_num_wages, file = '/Users/matthewthompson/Documents/Stellenbosch University/Masters/Research Assignment/Data_work/output/mbo_control_num_wages.rds')

mbo_results_control_num_wages <- readRDS(file = '/Users/matthewthompson/Documents/Stellenbosch University/Masters/Research Assignment/Data_work/output/mbo_control_num_wages.rds')

## Get standard errors through bootstrapping ##

### Bootstrap to get standard errors ###

n_boots <- 500
boot_params <- matrix(NA, nrow = n_boots, ncol = 19)
colnames(boot_params) <- c(
    "beta_0_educ", "alpha_educ", "theta_educ",
    "beta_0_wages", "gamma_wages", "alpha_wages", "theta_wages",
    "u_consc", "u_educ", "u_wages", "u_num",
    "delta_wages_white", "delta_wages_coloured", "delta_wages_asian",
    "delta_wages_female", "delta_wages_age", "delta_wages_age_squared",
    "delta_wages_educ_squared", "delta_wages_wealth"
)


# resample row indices within each group for sample size issues in numeracy df

strat_sample <- function(strata) {
    idx <- split(seq_along(strata), strata)
    unlist(
        lapply(idx, function(ix) ix[sample.int(length(ix), replace = TRUE)]),
        use.names = FALSE
    )
}

set.seed(20261127L)

# replaces your existing boot_indices
boot_indices <- replicate(
    n_boots, strat_sample(test_ols_numeracy$race_group),
    simplify = FALSE
)


# use optimal parameters from mbo as starting point
optimal_par <- as.numeric(unlist(mbo_results_control_num_wages$Value))



diagnostics <- data.frame(
    replication = seq_len(n_boots), convergence = NA_integer_,
    value = NA_real_, finite = FALSE
)

for (i in seq_len(n_boots)) {
    boot_df <- test_ols_numeracy[boot_indices[[i]], , drop = FALSE]

    # recompute target moments from bootstrapped data
    boot_lm1 <- lm(w4_best_edu ~ consc_flipped + numeracy_score, data = boot_df)
    boot_lm2 <- lm(l_w4_wages ~ w4_best_edu + consc_flipped + numeracy_score + w4_educ_squared +
                       w1_age + age_sq + gender_female + race_coloured +
                       race_asian + race_white + wealth_index_famd,
                   data = boot_df)

    # recompute bootstrap target moments (means, SDs, coefficients)
    boot_target <- c(
        mean(boot_df$l_w4_wages,        na.rm = TRUE),
        sd(boot_df$l_w4_wages,          na.rm = TRUE),
        mean(boot_df$w4_best_edu,        na.rm = TRUE),
        sd(boot_df$w4_best_edu,          na.rm = TRUE),
        mean(boot_df$consc_flipped,      na.rm = TRUE),
        sd(boot_df$consc_flipped,        na.rm = TRUE),
        mean(boot_df$numeracy_score,     na.rm = TRUE),
        sd(boot_df$numeracy_score,       na.rm = TRUE),
        mean(boot_df$w1_age,             na.rm = TRUE),
        sd(boot_df$w1_age,               na.rm = TRUE),
        mean(boot_df$wealth_index_famd,  na.rm = TRUE),
        sd(boot_df$wealth_index_famd,    na.rm = TRUE),
        coef(boot_lm1),
        educ_reg_r_squared = summary(boot_lm1)$r.squared,
        coef(boot_lm2),
        inc_reg_r_squared = summary(boot_lm2)$r.squared
    )

    if (anyNA(boot_target)) {
        diagnostics$convergence[i] <- NA_integer_
        next   # boot_params[i, ] stays NA
    }

    # rerun optim from optimal mbo values
    boot_result <- optim(
        par          = optimal_par,
        fn           = sim_function_controls_num_wages,
        n            = 10000,           # smaller n for speed
        target_coefs = boot_target,
        weights      = weights_vec_controls,
        method       = "Nelder-Mead",
        control      = list(maxit = 500)
    )

    # Inside the loop, immediately after boot_result <- optim(...):
    diagnostics$convergence[i] <- boot_result$convergence
    diagnostics$value[i] <- boot_result$value
    diagnostics$finite[i] <- all(is.finite(boot_result$par)) &&
        is.finite(boot_result$value)

    boot_params[i, ] <- boot_result$par
    cat("Bootstrap iteration", i, "of", n_boots, "complete\n")
}

# After the loop; save this before enforcing acceptance:
saveRDS(list(parameters = boot_params, diagnostics = diagnostics,
             indices = boot_indices),
        file.path('/Users/matthewthompson/Documents/Stellenbosch University/Masters/Research Assignment/Data_work/output/bootstrap_controls_wages_num.rds'))
ok <- diagnostics$convergence == 0L & diagnostics$finite
if (!all(ok)) warning("Inspect failed bootstrap fits before inference", call. = F)

bootstrap_results <- readRDS('/Users/matthewthompson/Documents/Stellenbosch University/Masters/Research Assignment/Data_work/output/bootstrap_controls_wages_num.rds')


# bootstrap standard errors (on original estimated scale)

boot_se <- apply(bootstrap_results$parameters, 2, sd, na.rm = TRUE)
boot_means <- colMeans(bootstrap_results$parameters, na.rm = T)

# apply delta method to transformed parameters

pacman::p_load(msm)

# covariance matrix from bootstrap

boot_cov <- cov(bootstrap_results$parameters, use = "complete.obs")

# delta method for each error SD
# g(x) = exp(x), so SE(exp(x)) = exp(x) * SE(x)
# x6 = u_consc, x7 = u_educ, x8 = u_wages

se_u_consc  <- deltamethod(~ exp(x8), mean = boot_means, cov = boot_cov)
se_u_educ   <- deltamethod(~ exp(x9), mean = boot_means, cov = boot_cov)
se_u_wages <- deltamethod(~ exp(x10), mean = boot_means, cov = boot_cov)
se_u_num    <- deltamethod(~ exp(x11), mean = boot_means, cov = boot_cov)

results_final_controls_num_wages <- data.frame(
    parameter = c(
        "beta_0_educ", "alpha_educ", "theta_educ",
        "beta_0_wages", "gamma_wages", "alpha_wages", "theta_wages",
        "u_consc", "u_educ", "u_wages", "u_num",
        "delta_wages_white", "delta_wages_coloured", "delta_wages_asian",
        "delta_wages_female", "delta_wages_age", "delta_wages_age_squared",
        "delta_wages_educ_squared", "delta_wages_wealth"
    ),
    estimate = c(
        optimal_par[1:7],
        exp(optimal_par[8]),    # transform back from log scale
        exp(optimal_par[9]),
        exp(optimal_par[10]),
        exp(optimal_par[11]),
        optimal_par[12:19]
    ),
    se = c(
        boot_se[1:7],           # direct bootstrap SEs
        se_u_consc,             # delta method SEs for transformed params
        se_u_educ,
        se_u_wages,
        se_u_num,
        boot_se[12:19]           # direct bootstrap SEs
    )
) %>%
    mutate(
        t_stat  = estimate / se,
        p_value = 2 * pnorm(-abs(t_stat)),
        stars   = case_when(
            p_value < 0.001 ~ "$^{***}$",
            p_value < 0.01  ~ "$^{**}$",
            p_value < 0.05  ~ "$^{*}$",
            TRUE            ~ ""
        ),
        estimate_stars = paste0(sprintf("%.4f", estimate), stars),
        se = paste0("(",sprintf("%.4f", se),")")
    ) %>%
    select(parameter, estimate_stars, se) %>%
    mutate(row = row_number()) %>%
    pivot_longer(
        cols = c(estimate_stars, se),
        names_to = "Type",
        values_to = "Value"
    ) %>%
    mutate(
        parameter = ifelse(Type == "se", "", parameter),
        Type = factor(Type, levels = c("Estimate", "se"))
    ) %>%
    fill(parameter, .direction = "down") %>%
    mutate(param_filled = parameter,
           param_filled = ifelse(param_filled == "", NA, param_filled)) %>%
    fill(param_filled, .direction = "down") %>%      # propagate name down to its se row
    mutate(param_filled = case_when(
        Type == "se" ~ paste0(param_filled, "_se"),
        Type == NA ~ parameter,
        TRUE ~ param_filled
    )) %>%
    arrange(row) %>%                  # FALSE (non-error) sorts before TRUE
    select(param_filled, Value, row) %>%
    mutate(is_row_sd = str_starts(param_filled, "u_")) %>%
    arrange(is_row_sd, row) %>%
    select(param_filled, Value)


print(results_final_controls_num_wages)

# save results
write_rds(results_final_controls_num_wages,
          '/Users/matthewthompson/Documents/Stellenbosch University/Masters/Research Assignment/Data_work/output/results_with_se_num_wages.rds')
