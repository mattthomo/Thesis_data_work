# This script houses the simulation code including numeracy scores for wages and the full sample without controls, using the optimisation method found in the simulation_simple_black_males.R

### Load required objects and packages ###

source("./Simulation_scripts/Duplicates_with_amendments/Load_objects.R")

library(tidyverse)


### Simulation function ####


sim_function_reg_num_wages <- function(par, n, target_coefs, weights){


    params <- c(
        beta_0_educ   = par[1],
        alpha_educ    = par[2],
        theta_educ    = par[3],
        beta_0_wages  = par[4],
        gamma_wages   = par[5],
        alpha_wages   = par[6],
        theta_wages   = par[7],
        u_consc       = par[8],
        u_educ        = par[9],
        u_wages       = par[10],
        u_num         = par[11]
    )



    library(tidyverse)
    library(here)
    library(withr)

    withr::local_seed(123456L)



    #### Variables #####

    consc <- rnorm(n, mean = 0, sd = 1)

    num <- rnorm(n, mean = 0, sd = 1) # make numeracy score variable


    ##### Parameters ####

    # Set in function arguments

    ##### Equations #####

    e_consc  <- rnorm(n, mean = 0, sd = exp(params["u_consc"]))
    e_educ   <- rnorm(n, mean = 0, sd = exp(params["u_educ"]))
    e_wages <- rnorm(n, mean = 0, sd = exp(params["u_wages"]))
    e_num    <- rnorm(n, mean = 0, sd = exp(params["u_num"]))

    consc_measure <-
        consc +
        e_consc # Conscientiousness equation

    num_measure <-
        num +
        e_num # Numeracy score equation

    educ   <-
        as.numeric(params["beta_0_educ"]) +
        as.numeric(params["alpha_educ"]) * consc_measure +
        as.numeric(params["theta_educ"]) * num_measure +
        e_educ

    log_wages <-
        as.numeric(params["beta_0_wages"]) +
        as.numeric(params["gamma_wages"]) * educ +
        as.numeric(params["alpha_wages"]) * consc_measure +
        as.numeric(params["theta_wages"]) * num_measure +
        e_wages


    sim_df <- data.frame(
        consc        = consc,
        consc_meas   = consc_measure,
        educ         = educ,
        log_wages    = log_wages,
        num          = num,
        num_meas     = num_measure
    )

    moments_df <- data.frame(
        mean_log_wages = mean(sim_df$log_wages),
        sd_log_wages = sd(sim_df$log_wages),
        mean_educ = mean(sim_df$educ),
        sd_educ = sd(sim_df$educ),
        mean_consc = mean(sim_df$consc_meas),
        sd_consc = sd(sim_df$consc_meas),
        mean_num = mean(sim_df$num_meas),
        sd_num = sd(sim_df$num_meas)
    )

    lm1 <- lm(educ ~ consc_measure + num_measure,
              data = sim_df)

    lm2 <- lm(log_wages ~ educ + consc_measure + num_measure,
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
               "inc_reg_num" = 4) %>%
        mutate(inc_reg_r_squared = lm2_summary$r.squared)

    sim_results <-
        cbind(reg_results1, reg_results2)

    comparison_df <- moments_df %>%
        bind_cols(sim_results)


    # observed_moments_df <- readRDS('/Users/matthewthompson/Documents/Stellenbosch University/Masters/Research Assignment/Data_work/output/observed_tab_num_wages.rds')

    observed_moments_df <- readRDS(here("output", "observed_tab_num_wages.rds"))

    loss_df <- comparison_df %>%
        bind_rows(observed_moments_df) %>%
        mutate(source = c("simulated", "observed")) %>% # create this column to distinguish between what's simulated and what's observed
        pivot_longer(cols = -source,     # everything but the source column
                     names_to = "Parameter",
                     values_to = "Value")  %>%  # new column gets made with all the names and is called "Parameter"
        pivot_wider(names_from = source,
                    values_from = Value) # gets simmulated and observed data next to each other

    loss_df

    sim_values <- loss_df$simulated

    target_values <- target_coefs

    loss <- sum(weights * ((sim_values - target_values)^2))

    return(loss)
}


### Weights vector ####


weights_vec <- c(
    # distributional moments - use inverse variance (1/sd^2)
    mean_log_wages  = 1 / sd(test_ols_numeracy$l_w4_wages, na.rm = T)^2,
    sd_log_wages    = 1 / (sd(test_ols_numeracy$l_w4_wages, na.rm = T)^2 / (2 * nrow(test_ols_numeracy))),
    mean_educ    = 1 / sd(test_ols_numeracy$w4_best_edu, na.rm = T)^2,
    sd_educ      = 1 / (sd(test_ols_numeracy$w4_best_edu, na.rm = T)^2 / (2 * nrow(test_ols_numeracy))),
    mean_consc   = 1 / sd(test_ols_numeracy$consc_flipped, na.rm = T)^2,
    sd_consc     = 1 / (sd(test_ols_numeracy$consc_flipped, na.rm = T)^2 / (2 * nrow(test_ols_numeracy))),
    mean_num     = 1 / sd(test_ols_numeracy$numeracy_score, na.rm = T)^2,
    sd_num       = 1 / (sd(test_ols_numeracy$numeracy_score, na.rm = T)^2 / (2 * nrow(test_ols_numeracy))),

    # education regression coefficients - use inverse SE^2 from observed models
    educ_reg_Intercept         = 1 / summary(educ_ols_simp_num)$coefficients["(Intercept)", "Std. Error"]^2,
    educ_reg_Conscientiousness = 1 / summary(educ_ols_simp_num)$coefficients["consc_flipped", "Std. Error"]^2,
    educ_reg_Numeracy          = 1 / summary(educ_ols_simp_num)$coefficients["numeracy_score", "Std. Error"]^2,

    # r squared - assign low weight since it's a fit statistic not a moment
    educ_reg_r_squared = 0.1,

    # income regression coefficients
    inc_reg_intercept = 1 / summary(sim_ols_num_wages)$coefficients["(Intercept)", "Std. Error"]^2,
    inc_reg_educ      = 1 / summary(sim_ols_num_wages)$coefficients["w4_best_edu",  "Std. Error"]^2,
    inc_reg_consc     = 1 / summary(sim_ols_num_wages)$coefficients["consc_flipped","Std. Error"]^2,
    inc_reg_num       = 1 / summary(sim_ols_num_wages)$coefficients["numeracy_score","Std. Error"]^2,

    # r squared - low weight
    inc_reg_r_squared = 0.1
)

weights_vec <- weights_vec / sum(weights_vec)


### Define parameter space ####

par_set_simple <- makeParamSet(
    makeNumericParam("beta_0_educ",   lower = 0,  upper = 20),
    makeNumericParam("alpha_educ",    lower = -10,  upper = 10),
    makeNumericParam("theta_educ",    lower = -10,  upper = 10),
    makeNumericParam("beta_0_wages", lower = 0,  upper = 20),
    makeNumericParam("gamma_wages",  lower = -10,  upper = 10),
    makeNumericParam("alpha_wages",  lower = -10,  upper = 10),
    makeNumericParam("theta_wages",  lower = -10,  upper = 10),
    makeNumericParam("u_consc",       lower = -5,   upper = 5),
    makeNumericParam("u_educ",        lower = -5,   upper = 5),
    makeNumericParam("u_wages",      lower = -5,   upper = 5),
    makeNumericParam("u_num",         lower = -5,   upper = 5)
)

### Wrap objective function ####


obj_fun <- makeSingleObjectiveFunction(
    name = "loss",
    fn = function(x) {

        x <- as.numeric(x)


        sim_function_reg_num_wages(par = x, n = 100000,
                             target_coefs = target_values_simple_num_wages,
                             weights = weights_vec)
    },
    par.set = par_set_simple,
    minimize = TRUE
)

### Configure Bayesian optimisation ####

mbo_ctrl <- makeMBOControl()
mbo_ctrl <- setMBOControlInfill(mbo_ctrl, crit = crit.ei)      # expected improvement
mbo_ctrl <- setMBOControlTermination(mbo_ctrl, iters = 1000, max.evals = 1000L) # iterations


### Initial values and random design generation ####

init_par <- c(
    12,       # beta_0_educ
    0.5,      # alpha_educ
    0.5,      # theta_educ
    5,        # beta_0_wages
    0.3,      # gamma_wages
    0.2,      # alpha_wages
    0.2,      # theta_wages
    log(1),   # u_consc SD (exp(0) = 1)
    log(1),   # u_educ SD
    log(1),   # u_wages SD
    log(1)    # u_num SD
)

random_design <- generateRandomDesign(n = 100, par.set = par_set_simple)

design_mat <- rbind(init_par, random_design)

# create y values to add to design mat
y_vals <- apply(design_mat, 1, function(row) {
    sim_function_reg_num_wages(
        par          = as.numeric(row),
        n            = 100000,
        target_coefs = target_values_simple_num_wages,
        weights      = weights_vec
    )
})

# Add y column to design_mat
design_mat$y <- y_vals

### Run optimisation ####

# run in parallel
parallelStartSocket(cpus = parallel::detectCores() - 1)

parallelExport(
    "sim_function_reg_num_wages",
    "target_values_simple_num_wages",
    "weights_vec"
)

# also load required packages on each worker
parallelLibrary("tidyverse")
parallelLibrary("mlrMBO")
parallelLibrary("here")


optim_result <- optim(
    par     = init_par,  # rough starting guess
    fn      = function(par) {
        sim_function_reg_num_wages(
            par          = par,
            n            = 10000,
            target_coefs = target_values_simple_num_wages,
            weights      = weights_vec
        )
    },
    method  = "Nelder-Mead",
    control = list(maxit = 1000, reltol = 1e-8)
)

optim_init_par <- optim_result$par

random_design <- generateRandomDesign(n = 100, par.set = par_set_simple)

design_mat <- rbind(optim_init_par, random_design)

# create y values to add to design mat
y_vals <- apply(design_mat, 1, function(row) {
    sim_function_reg_num_wages(
        par          = as.numeric(row),
        n            = 100000,
        target_coefs = target_values_simple_num_wages,
        weights      = weights_vec
    )
})

# Add y column to design_mat
design_mat$y <- y_vals

### Run optimisation ####

# run in parallel
parallelStartSocket(cpus = parallel::detectCores() - 1)

parallelExport(
    "sim_function_reg_num_wages",
    "target_values_simple_num_wages",
    "weights_vec"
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


opdf <- as.data.frame(result$opt.path) %>%
    arrange(y)

# full history
plot(opdf$dob, opdf$y)

mbo_results_simple_num_wages <- as.data.frame(result$x) %>%
    pivot_longer(cols = everything(),
                 names_to = "Parameter",
                 values_to = "Value")

write_rds(mbo_results_simple_num_wages, file = '/Users/matthewthompson/Documents/Stellenbosch University/Masters/Research Assignment/Data_work/output/mbo_simple_num_wages.rds')


## get SE results from bootstrapping

mbo_results_simple_num_wages <- readRDS(file = '/Users/matthewthompson/Documents/Stellenbosch University/Masters/Research Assignment/Data_work/output/mbo_simple_num_wages.rds')

n_boots <- 500
boot_params <- matrix(NA, nrow = n_boots, ncol = 11)
colnames(boot_params) <- c(
    "beta_0_educ", "alpha_educ", "theta_educ", "beta_0_wages",
    "gamma_wages", "alpha_wages", "theta_wages",
    "u_consc", "u_educ", "u_wages", "u_num"
)

# use optimal parameters from mbo as starting point
optimal_par <- as.numeric(unlist(mbo_results_simple_num_wages$Value))

set.seed(20261127L)

boot_indices <- replicate(
    n_boots, sample.int(nrow(test_ols_numeracy), replace = TRUE),
    simplify = FALSE
)

diagnostics <- data.frame(
    replication = seq_len(n_boots), convergence = NA_integer_,
    value = NA_real_, finite = FALSE
)

for (i in seq_len(n_boots)) {
    boot_df <- test_ols_numeracy[boot_indices[[i]], , drop = FALSE]

    # recompute target moments from bootstrapped data
    boot_lm1 <- lm(w4_best_edu ~ consc_flipped + numeracy_score, data = boot_df)
    boot_lm2 <- lm(l_w4_wages ~ w4_best_edu + consc_flipped + numeracy_score,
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
        coef(boot_lm1),
        educ_reg_r_squared = summary(boot_lm1)$r.squared,
        coef(boot_lm2),
        inc_reg_r_squared = summary(boot_lm2)$r.squared
    )

    # rerun optim from optimal mbo values
    boot_result <- optim(
        par          = optimal_par,
        fn           = sim_function_reg_num_wages,
        n            = 10000,           # smaller n for speed
        target_coefs = boot_target,
        weights      = weights_vec,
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
        file.path('/Users/matthewthompson/Documents/Stellenbosch University/Masters/Research Assignment/Data_work/output/bootstrap_simple_wages_num.rds'))
ok <- diagnostics$convergence == 0L & diagnostics$finite
if (!all(ok)) warning("Inspect failed bootstrap fits before inference", call. = F)


# bootstrap standard errors (on original estimated scale)
boot_se <- apply(boot_params, 2, sd)
boot_means <- colMeans(boot_params)

# apply delta method to transformed parameters

pacman::p_load(msm)

# covariance matrix from bootstrap
boot_cov <- cov(boot_params)

# delta method for each error SD
# g(x) = exp(x), so SE(exp(x)) = exp(x) * SE(x)
# x6 = u_consc, x7 = u_educ, x8 = u_income
se_u_consc  <- deltamethod(~ exp(x8), mean = boot_means, cov = boot_cov)
se_u_educ   <- deltamethod(~ exp(x9), mean = boot_means, cov = boot_cov)
se_u_wages <- deltamethod(~ exp(x10), mean = boot_means, cov = boot_cov)
se_u_num    <- deltamethod(~ exp(x11), mean = boot_means, cov = boot_cov)

results_final_simple_num_wages <- data.frame(
    parameter = c(
        "beta_0_educ", "alpha_educ", "theta_educ", "beta_0_wages",
        "gamma_wages", "alpha_wages", "theta_wages",
        "u_consc", "u_educ", "u_wages", "u_num"
    ),
    estimate = c(
        optimal_par[1:7],
        exp(optimal_par[8]),    # transform back from log scale
        exp(optimal_par[9]),
        exp(optimal_par[10]),
        exp(optimal_par[11])
    ),
    se = c(
        boot_se[1:7],           # direct bootstrap SEs
        se_u_consc,             # delta method SEs for transformed params
        se_u_educ,
        se_u_wages,
        se_u_num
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


print(results_final_simple_num_wages)

# save results
write_rds(results_final_simple_num_wages,
          '/Users/matthewthompson/Documents/Stellenbosch University/Masters/Research Assignment/Data_work/output/simple_results_with_se_num_wages.rds')
