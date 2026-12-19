# SQ5 models: logistic regression, odds ratios with 95% CIs
library(tidyverse)
library(fs)

DATA_DIR <- path("data", "sq5")
OUT_DIR  <- path("sq5", "output")
d <- readRDS(path(DATA_DIR, "analysis.rds"))

# model sample: rows with neighborhood and road data
d_mod <- d |>
  filter(!is.na(med_income), !is.na(pop_density), !is.na(time_band),
         !is.na(road_class), !is.na(speed_cat), !is.na(lanes_cat), !is.na(borough)) |>
  mutate(
    income_10k  = med_income / 10000,   # per $10,000
    density_10k = pop_density / 10000   # per 10,000 people per sq mi
  )

sample_sizes <- tibble(
  sample = c("all injured/killed ped+cyclist", "model sample"),
  n      = c(nrow(d), nrow(d_mod)),
  severe = c(sum(d$severe), sum(d_mod$severe)),
  killed = c(sum(d$killed), sum(d_mod$killed))
)
write_csv(sample_sizes, path(OUT_DIR, "sample_sizes.csv"))

# Model 1: crash-level controls only
m1 <- glm(severe ~ person_type + age_grp + sex + time_band + weekend + year +
            veh_class + contrib + n_veh_cat + at_intersection + borough,
          data = d_mod, family = binomial)

# Model 2: + neighborhood income and density
m2 <- update(m1, . ~ . + income_10k + density_10k)

# Model 3: + road characteristics
m3 <- update(m2, . ~ . + road_class + speed_cat + lanes_cat + truck_route)

# Model 3 with killed as the outcome
m3_killed <- update(m3, killed ~ .)

models <- list(m1 = m1, m2 = m2, m3 = m3, m3_killed = m3_killed)
saveRDS(models, path(DATA_DIR, "models.rds"))

# odds ratios and 95% CIs
or_table <- function(m, name) {
  est <- coef(summary(m))
  tibble(
    model      = name,
    term       = rownames(est),
    odds_ratio = exp(est[, "Estimate"]),
    conf.low   = exp(est[, "Estimate"] - 1.96 * est[, "Std. Error"]),
    conf.high  = exp(est[, "Estimate"] + 1.96 * est[, "Std. Error"]),
    p.value    = est[, "Pr(>|z|)"]
  )
}
or_all <- imap_dfr(models, or_table)
write_csv(or_all, path(OUT_DIR, "odds_ratios.csv"))

# model fit comparison
fit_table <- tibble(
  model = names(models),
  n     = map_int(models, nobs),
  AIC   = map_dbl(models, AIC)
)
write_csv(fit_table, path(OUT_DIR, "model_fit.csv"))

# does adding neighborhood / road variables improve fit? (likelihood-ratio test)
lrt <- anova(m1, m2, m3, test = "Chisq")
write_csv(as_tibble(lrt, rownames = "model"), path(OUT_DIR, "lrt_m1_m2_m3.csv"))

print(sample_sizes)
print(fit_table)
print(lrt)
or_all |>
  filter(model %in% c("m2", "m3", "m3_killed"),
         str_detect(term, "income|density|road_class|speed_cat|lanes_cat|truck_route")) |>
  mutate(across(where(is.numeric), \(x) round(x, 3))) |>
  print(n = Inf)
