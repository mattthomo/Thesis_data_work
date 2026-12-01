# This script houses the code for the helper functions which will be relevant for the simulations

moments_basic <- function(d) {
    m1 <- lm(educ ~ consc_meas, data = d)
    m2 <- lm(log_wages ~ educ + consc_meas, data = d)
    c(
        mean_log_wages = mean(d$log_wages, na.rm = TRUE),
        sd_log_wages = sd(d$log_wages, na.rm = TRUE),
        mean_educ = mean(d$educ, na.rm = TRUE),
        sd_educ = sd(d$educ, na.rm = TRUE),
        mean_consc = mean(d$consc_meas, na.rm = TRUE),
        sd_consc = sd(d$consc_meas, na.rm = TRUE),
        educ_reg_Intercept = unname(coef(m1)["(Intercept)"]),
        educ_reg_Conscientiousness = unname(coef(m1)["consc_meas"]),
        educ_reg_r_squared = summary(m1)$r.squared,
        inc_reg_intercept = unname(coef(m2)["(Intercept)"]),
        inc_reg_educ = unname(coef(m2)["educ"]),
        inc_reg_consc = unname(coef(m2)["consc_meas"]),
        inc_reg_r_squared = summary(m2)$r.squared
    )
}


moments_intermediate <- function(d) {
    m1 <- lm(educ ~ consc_meas, data = d)
    m2 <- lm(log_wages ~ educ + consc_meas, data = d)
    c(
        mean_log_wages = mean(d$log_wages, na.rm = TRUE),
        sd_log_wages = sd(d$log_wages, na.rm = TRUE),
        mean_educ = mean(d$educ, na.rm = TRUE),
        sd_educ = sd(d$educ, na.rm = TRUE),
        mean_consc = mean(d$consc_meas, na.rm = TRUE),
        sd_consc = sd(d$consc_meas, na.rm = TRUE),
        educ_reg_Intercept = unname(coef(m1)["(Intercept)"]),
        educ_reg_Conscientiousness = unname(coef(m1)["consc_meas"]),
        educ_reg_r_squared = summary(m1)$r.squared,
        inc_reg_intercept = unname(coef(m2)["(Intercept)"]),
        inc_reg_educ = unname(coef(m2)["educ"]),
        inc_reg_consc = unname(coef(m2)["consc_meas"]),
        inc_reg_r_squared = summary(m2)$r.squared
    )
}

moments_controls <- function(d) {
    m1 <- lm(educ ~ consc_meas, data = d)
    m2 <- lm(log_wages ~ educ + consc_meas, data = d)
    c(
        mean_log_wages = mean(d$log_wages, na.rm = TRUE),
        sd_log_wages = sd(d$log_wages, na.rm = TRUE),
        mean_educ = mean(d$educ, na.rm = TRUE),
        sd_educ = sd(d$educ, na.rm = TRUE),
        mean_consc = mean(d$consc_meas, na.rm = TRUE),
        sd_consc = sd(d$consc_meas, na.rm = TRUE),
        educ_reg_Intercept = unname(coef(m1)["(Intercept)"]),
        educ_reg_Conscientiousness = unname(coef(m1)["consc_meas"]),
        educ_reg_r_squared = summary(m1)$r.squared,
        inc_reg_intercept = unname(coef(m2)["(Intercept)"]),
        inc_reg_educ = unname(coef(m2)["educ"]),
        inc_reg_consc = unname(coef(m2)["consc_meas"]),
        inc_reg_r_squared = summary(m2)$r.squared
    )
}

moments_basic_num <- function(d) {
    m1 <- lm(educ ~ consc_meas, data = d)
    m2 <- lm(log_wages ~ educ + consc_meas, data = d)
    c(
        mean_log_wages = mean(d$log_wages, na.rm = TRUE),
        sd_log_wages = sd(d$log_wages, na.rm = TRUE),
        mean_educ = mean(d$educ, na.rm = TRUE),
        sd_educ = sd(d$educ, na.rm = TRUE),
        mean_consc = mean(d$consc_meas, na.rm = TRUE),
        sd_consc = sd(d$consc_meas, na.rm = TRUE),
        educ_reg_Intercept = unname(coef(m1)["(Intercept)"]),
        educ_reg_Conscientiousness = unname(coef(m1)["consc_meas"]),
        educ_reg_r_squared = summary(m1)$r.squared,
        inc_reg_intercept = unname(coef(m2)["(Intercept)"]),
        inc_reg_educ = unname(coef(m2)["educ"]),
        inc_reg_consc = unname(coef(m2)["consc_meas"]),
        inc_reg_r_squared = summary(m2)$r.squared
    )
}

moments_intermediate_num <- function(d) {
    m1 <- lm(educ ~ consc_meas, data = d)
    m2 <- lm(log_wages ~ educ + consc_meas, data = d)
    c(
        mean_log_wages = mean(d$log_wages, na.rm = TRUE),
        sd_log_wages = sd(d$log_wages, na.rm = TRUE),
        mean_educ = mean(d$educ, na.rm = TRUE),
        sd_educ = sd(d$educ, na.rm = TRUE),
        mean_consc = mean(d$consc_meas, na.rm = TRUE),
        sd_consc = sd(d$consc_meas, na.rm = TRUE),
        educ_reg_Intercept = unname(coef(m1)["(Intercept)"]),
        educ_reg_Conscientiousness = unname(coef(m1)["consc_meas"]),
        educ_reg_r_squared = summary(m1)$r.squared,
        inc_reg_intercept = unname(coef(m2)["(Intercept)"]),
        inc_reg_educ = unname(coef(m2)["educ"]),
        inc_reg_consc = unname(coef(m2)["consc_meas"]),
        inc_reg_r_squared = summary(m2)$r.squared
    )
}

moments_controls_num <- function(d) {
    m1 <- lm(educ ~ consc_meas, data = d)
    m2 <- lm(log_wages ~ educ + consc_meas, data = d)
    c(
        mean_log_wages = mean(d$log_wages, na.rm = TRUE),
        sd_log_wages = sd(d$log_wages, na.rm = TRUE),
        mean_educ = mean(d$educ, na.rm = TRUE),
        sd_educ = sd(d$educ, na.rm = TRUE),
        mean_consc = mean(d$consc_meas, na.rm = TRUE),
        sd_consc = sd(d$consc_meas, na.rm = TRUE),
        educ_reg_Intercept = unname(coef(m1)["(Intercept)"]),
        educ_reg_Conscientiousness = unname(coef(m1)["consc_meas"]),
        educ_reg_r_squared = summary(m1)$r.squared,
        inc_reg_intercept = unname(coef(m2)["(Intercept)"]),
        inc_reg_educ = unname(coef(m2)["educ"]),
        inc_reg_consc = unname(coef(m2)["consc_meas"]),
        inc_reg_r_squared = summary(m2)$r.squared
    )
}