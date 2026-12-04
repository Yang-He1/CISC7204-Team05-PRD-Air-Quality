suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(scales)
  library(sandwich)
  library(lmtest)
  library(car)
  library(quantreg)
  library(mgcv)
})

ROOT <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
OUT  <- file.path(ROOT, "outputs_r")
FIG  <- file.path(OUT, "figures")
TAB  <- file.path(OUT, "tables")
dir.create(FIG, recursive = TRUE, showWarnings = FALSE)
dir.create(TAB, recursive = TRUE, showWarnings = FALSE)

CITY_LEVELS <- c("Guangzhou", "Shenzhen", "Zhuhai", "Foshan", "Zhongshan",
                 "Jiangmen", "Dongguan", "Huizhou", "Zhaoqing")

d <- read_csv(file.path(ROOT, "data", "PRD_AQI_weather_2020_2025.csv"), show_col_types = FALSE) %>%
  mutate(
    date = as.Date(date),
    city_en = factor(city_en, levels = CITY_LEVELS),
    season = factor(ifelse(monsoon == 1, "Wet season (Apr-Sep)", "Dry season (Oct-Mar)"),
                    levels = c("Dry season (Oct-Mar)", "Wet season (Apr-Sep)"))
  )

theme_set(
  theme_minimal(base_size = 10) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", size = 11),
      plot.subtitle = element_text(size = 8.5, colour = "grey30"),
      strip.text = element_text(face = "bold", size = 8.5),
      legend.position = "bottom"
    )
)
RED <- "#B2182B"; BLUE <- "#2166AC"; TEAL <- "#2C7FB8"

desc_vars <- c("AQI", "PM2.5", "PM10", "SO2", "NO2", "O3_MDA8", "CO",
               "temp_mean", "precip_mm", "wind_speed_ms", "rh_mean")
desc <- tibble(
  variable = desc_vars,
  n       = sapply(d[desc_vars], function(x) sum(!is.na(x))),
  mean    = sapply(d[desc_vars], mean, na.rm = TRUE),
  sd      = sapply(d[desc_vars], sd, na.rm = TRUE),
  min     = sapply(d[desc_vars], min, na.rm = TRUE),
  median  = sapply(d[desc_vars], median, na.rm = TRUE),
  p95     = sapply(d[desc_vars], quantile, probs = 0.95, na.rm = TRUE),
  max     = sapply(d[desc_vars], max, na.rm = TRUE)
)
write_csv(desc, file.path(TAB, "descriptives.csv"))

city_sum <- d %>%
  group_by(city_en) %>%
  summarise(
    days = n(),
    AQI_mean = mean(.data$AQI, na.rm = TRUE),
    AQI_p95 = quantile(.data$AQI, 0.95, na.rm = TRUE),
    AQI_max = max(.data$AQI, na.rm = TRUE),
    PM25_mean = mean(.data$PM2.5, na.rm = TRUE),
    PM10_mean = mean(.data$PM10, na.rm = TRUE),
    NO2_mean = mean(.data$NO2, na.rm = TRUE),
    O3_mean = mean(.data$O3_MDA8, na.rm = TRUE),
    CO_mean = mean(.data$CO, na.rm = TRUE),
    days_AQI_gt100 = sum(.data$AQI > 100, na.rm = TRUE),
    days_O3_gt160 = sum(.data$O3_MDA8 > 160, na.rm = TRUE),
    days_PM25_gt75 = sum(.data$PM2.5 > 75, na.rm = TRUE),
    temp_mean = mean(.data$temp_mean, na.rm = TRUE),
    rain_days = sum(.data$rain_day_1mm, na.rm = TRUE),
    wind_mean = mean(.data$wind_speed_ms, na.rm = TRUE),
    rh_mean = mean(.data$rh_mean, na.rm = TRUE),
    .groups = "drop"
  ) %>% arrange(city_en)
write_csv(city_sum, file.path(TAB, "city_summary.csv"))

year_sum <- d %>%
  group_by(year) %>%
  summarise(AQI_mean = mean(AQI, na.rm = TRUE),
            PM25_mean = mean(PM2.5, na.rm = TRUE),
            O3_mean = mean(O3_MDA8, na.rm = TRUE),
            pollution_days = sum(AQI > 100, na.rm = TRUE),
            .groups = "drop")
write_csv(year_sum, file.path(TAB, "year_summary.csv"))

roll_mean <- function(x, k = 30) as.numeric(stats::filter(x, rep(1 / k, k), sides = 2))

d1 <- d %>% arrange(city_en, date) %>% group_by(city_en) %>%
  mutate(roll = roll_mean(AQI)) %>% ungroup()

p1 <- ggplot(d1, aes(x = date)) +
  geom_line(aes(y = AQI), colour = "grey55", linewidth = 0.22, alpha = 0.55) +
  geom_line(aes(y = roll), colour = RED, linewidth = 0.55) +
  geom_hline(yintercept = 100, linetype = "dashed", linewidth = 0.3, colour = "grey25") +
  facet_wrap(~city_en, ncol = 3) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(x = NULL, y = "AQI",
       title = "Daily AQI in the nine Pearl River Delta cities, 2020-2025",
       subtitle = "Grey: daily values. Red: 30-day centred moving average. Dashed line: AQI = 100 (light pollution threshold).") +
  theme(axis.text.x = element_text(size = 7.5))
ggsave(file.path(FIG, "fig1_aqi_timeseries.png"), p1, width = 10, height = 6.8, dpi = 300)

d2 <- d %>%
  group_by(month) %>%
  summarise(AQI = mean(AQI), `O3 MDA8 (ug/m3)` = mean(O3_MDA8),
            `PM2.5 (ug/m3)` = mean(PM2.5), .groups = "drop") %>%
  pivot_longer(-month, names_to = "metric", values_to = "value") %>%
  mutate(metric = factor(metric, levels = c("AQI", "O3 MDA8 (ug/m3)", "PM2.5 (ug/m3)")))

p2 <- ggplot(d2, aes(month, value)) +
  geom_line(colour = RED, linewidth = 0.7) +
  geom_point(colour = RED, size = 1.4) +
  facet_wrap(~metric, scales = "free_y", ncol = 3) +
  scale_x_continuous(breaks = c(1, 4, 7, 10), labels = c("Jan", "Apr", "Jul", "Oct")) +
  labs(x = NULL, y = NULL,
       title = "Monthly mean AQI, ozone and PM2.5 (nine-city average)",
       subtitle = "The strong annual cycle motivates the harmonic and monsoon controls in the regression.") +
  theme(axis.text.x = element_text(size = 8))
ggsave(file.path(FIG, "fig2_seasonal_cycle.png"), p2, width = 9, height = 3.4, dpi = 300)

vars   <- c("AQI", "PM2.5", "O3_MDA8", "temp_mean", "log_precip", "wind_speed_ms", "rh_mean")
labels <- c("AQI", "PM2.5", "O3 MDA8", "Temperature", "log(Precip+1)", "Wind speed", "Humidity")
cm <- cor(d[, vars], use = "complete.obs")
cm_df <- as.data.frame(as.table(cm))
names(cm_df) <- c("Var1", "Var2", "r")
cm_df$Var1 <- factor(cm_df$Var1, levels = vars, labels = labels)
cm_df$Var2 <- factor(cm_df$Var2, levels = rev(vars), labels = rev(labels))

p3 <- ggplot(cm_df, aes(Var1, Var2, fill = r)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", r)), size = 2.7, colour = "grey15") +
  scale_fill_gradient2(low = BLUE, mid = "white", high = RED, limits = c(-1, 1), name = "r") +
  coord_fixed() +
  labs(x = NULL, y = NULL, title = "Pooled correlation matrix",
       subtitle = "Nine cities, 19,728 city-days; pairwise complete observations.") +
  theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 8),
        axis.text.y = element_text(size = 8),
        panel.grid = element_blank())
ggsave(file.path(FIG, "fig3_correlation_heatmap.png"), p3, width = 7.2, height = 5.8, dpi = 300)

ann <- d %>% group_by(city_en) %>%
  summarise(r = cor(AQI, wind_speed_ms, use = "complete.obs"),
            x = max(wind_speed_ms, na.rm = TRUE), y = max(AQI, na.rm = TRUE), .groups = "drop")

p4 <- ggplot(d, aes(wind_speed_ms, AQI)) +
  geom_point(alpha = 0.10, size = 0.45, colour = TEAL) +
  geom_smooth(method = "lm", se = FALSE, colour = RED, linewidth = 0.55) +
  geom_text(data = ann, aes(x = x, y = y, label = sprintf("r = %.2f", r)),
            inherit.aes = FALSE, hjust = 1, vjust = 1.2, size = 2.7) +
  facet_wrap(~city_en, ncol = 3) +
  coord_cartesian(ylim = c(0, 280)) +
  labs(x = "Daily mean wind speed (m/s)", y = "AQI",
       title = "AQI and wind speed: negative association in every city",
       subtitle = "Points: daily observations. Red: city-specific OLS fit.")
ggsave(file.path(FIG, "figS1_wind_scatter.png"), p4, width = 9.5, height = 6.4, dpi = 300)

p5 <- ggplot(d, aes(temp_mean, AQI, colour = season)) +
  geom_point(alpha = 0.07, size = 0.4) +
  geom_smooth(method = "loess", se = TRUE, linewidth = 0.7) +
  scale_colour_manual(values = c(BLUE, RED), name = NULL) +
  labs(x = "Daily mean temperature (C)", y = "AQI",
       title = "Temperature and AQI differ between seasons",
       subtitle = "Pooled nine-city sample; loess curve with 95% confidence band.") +
  theme(legend.position = "top")
ggsave(file.path(FIG, "fig5_temp_season.png"), p5, width = 7.6, height = 5.0, dpi = 300)

f_pool <- AQI ~ temp_mean + log_precip + wind_speed_ms +
  sin1 + cos1 + sin2 + cos2 + monsoon + spring_festival + covid_2020 +
  factor(city_en)
m_pool <- lm(f_pool, data = d)

HAC_LAG <- 14
vc_pool <- NeweyWest(m_pool, lag = HAC_LAG, prewhite = FALSE, adjust = TRUE)
ct_pool <- coeftest(m_pool, vcov. = vc_pool)
pool_df <- as_tibble(data.frame(
  term = rownames(ct_pool), estimate = ct_pool[, 1], se = ct_pool[, 2],
  t = ct_pool[, 3], p = ct_pool[, 4], row.names = NULL
)) %>%
  mutate(lo = estimate - 1.96 * se, hi = estimate + 1.96 * se,
         term = gsub("factor\\(city_en\\)", "city_", term))
write_csv(pool_df, file.path(TAB, "pooled_model.csv"))

pool_fit <- tibble(
  model = "Pooled OLS (city FE, HAC lag 14)",
  n = nobs(m_pool), r2 = summary(m_pool)$r.squared,
  adj_r2 = summary(m_pool)$adj.r.squared,
  resid_acf1 = acf(resid(m_pool), plot = FALSE, lag.max = 1)$acf[2],
  bg_p = bgtest(m_pool, order = HAC_LAG)$p.value,
  dw = dwtest(m_pool)$statistic
)
write_csv(pool_fit, file.path(TAB, "pool_fit.csv"))

v <- car::vif(m_pool)
if (is.matrix(v)) v <- v[, "GVIF^(1/(2*Df))"]^2
vif_df <- tibble(term = names(v), vif = as.numeric(v))
write_csv(vif_df, file.path(TAB, "vif.csv"))

f_city <- AQI ~ temp_mean + log_precip + wind_speed_ms +
  sin1 + cos1 + sin2 + cos2 + monsoon + spring_festival + covid_2020

city_coef <- data.frame()
city_fit <- data.frame()
for (cty in CITY_LEVELS) {
  dd <- filter(d, city_en == cty)
  m  <- lm(f_city, data = dd)
  vc <- NeweyWest(m, lag = HAC_LAG, prewhite = FALSE, adjust = TRUE)
  ct <- coeftest(m, vcov. = vc)
  city_coef <- rbind(city_coef, data.frame(
    city = cty, term = rownames(ct), estimate = ct[, 1], se = ct[, 2],
    t = ct[, 3], p = ct[, 4], row.names = NULL
  ))
  city_fit <- rbind(city_fit, data.frame(
    city = cty, n = nobs(m), r2 = summary(m)$r.squared,
    adj_r2 = summary(m)$adj.r.squared,
    resid_acf1 = acf(resid(m), plot = FALSE, lag.max = 1)$acf[2],
    bg_p = bgtest(m, order = HAC_LAG)$p.value
  ))
}
city_coef <- as_tibble(city_coef) %>%
  mutate(lo = estimate - 1.96 * se, hi = estimate + 1.96 * se)
city_fit <- as_tibble(city_fit)
write_csv(city_coef, file.path(TAB, "city_coefficients.csv"))
write_csv(city_fit, file.path(TAB, "city_fit.csv"))

coef_terms <- c("temp_mean", "log_precip", "wind_speed_ms")
term_labs <- c("Temperature (C)", "log(Precipitation+1)", "Wind speed (m/s)")
cr <- city_coef %>%
  filter(term %in% coef_terms) %>%
  mutate(term = factor(term, levels = coef_terms, labels = term_labs),
         city = factor(city, levels = rev(CITY_LEVELS)))

p6 <- ggplot(cr, aes(estimate, city)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey35", linewidth = 0.35) +
  geom_pointrange(aes(xmin = lo, xmax = hi), colour = RED, size = 0.32, linewidth = 0.5) +
  facet_wrap(~term, scales = "free_x", ncol = 3) +
  labs(x = "Change in AQI per unit change in the regressor (HAC 95% CI)", y = NULL,
       title = "City-specific associations with AQI",
       subtitle = "Each model includes annual harmonics, monsoon, Spring Festival and COVID-19 controls; Newey-West SEs (lag 14).")
ggsave(file.path(FIG, "fig4_city_coefficients.png"), p6, width = 10, height = 3.8, dpi = 300)

m_log <- lm(update(f_pool, log(AQI) ~ .), data = d)
vc_log <- NeweyWest(m_log, lag = HAC_LAG, prewhite = FALSE, adjust = TRUE)
ct_log <- coeftest(m_log, vcov. = vc_log)
log_df <- data.frame(term = rownames(ct_log), estimate = ct_log[, 1],
                     se = ct_log[, 2], p = ct_log[, 4], row.names = NULL)
write_csv(log_df, file.path(TAB, "log_aqi_model.csv"))

f_q <- AQI ~ temp_mean + log_precip + wind_speed_ms +
  sin1 + cos1 + sin2 + cos2 + monsoon + spring_festival + covid_2020 +
  factor(city_en)
q50 <- rq(f_q, data = d, tau = 0.5)
q90 <- rq(f_q, data = d, tau = 0.9)
s50 <- summary(q50, se = "ker")$coefficients
s90 <- summary(q90, se = "ker")$coefficients

qdf <- as_tibble(rbind(
  data.frame(method = "OLS (mean)", term = rownames(ct_pool), estimate = ct_pool[, 1], se = ct_pool[, 2]),
  data.frame(method = "Quantile 0.50", term = rownames(s50), estimate = s50[, 1], se = s50[, 2]),
  data.frame(method = "Quantile 0.90", term = rownames(s90), estimate = s90[, 1], se = s90[, 2])
)) %>%
  filter(term %in% coef_terms) %>%
  mutate(lo = estimate - 1.96 * se, hi = estimate + 1.96 * se,
         term = factor(term, levels = coef_terms, labels = term_labs),
         method = factor(method, levels = c("OLS (mean)", "Quantile 0.50", "Quantile 0.90")))
write_csv(qdf, file.path(TAB, "quantile_coefficients.csv"))

p7 <- ggplot(qdf, aes(estimate, method, colour = method)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey35", linewidth = 0.35) +
  geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.35, linewidth = 0.6) +
  facet_wrap(~term, scales = "free_x", ncol = 3) +
  scale_colour_manual(values = c("grey30", TEAL, RED), guide = "none") +
  labs(x = "Coefficient (95% CI)", y = NULL,
       title = "Mean versus median and upper-tail associations",
       subtitle = "Pooled specification with city fixed effects; quantile standard errors from the Powell kernel estimator.")
ggsave(file.path(FIG, "fig6_quantile.png"), p7, width = 10, height = 3.2, dpi = 300)

m_gam <- gam(
  AQI ~ s(temp_mean) + s(wind_speed_ms) + log_precip +
    sin1 + cos1 + sin2 + cos2 + monsoon + spring_festival + covid_2020 +
    factor(city_en),
  data = d, method = "REML"
)
gam_tab <- summary(m_gam)
gam_smooth <- as_tibble(data.frame(
  term = rownames(gam_tab$s.table),
  edf = gam_tab$s.table[, "edf"],
  F = gam_tab$s.table[, "F"],
  p = gam_tab$s.table[, "p-value"], row.names = NULL
))
write_csv(gam_smooth, file.path(TAB, "gam_smooth_terms.csv"))
write_csv(tibble(model = "GAM (REML)", adj_r2 = gam_tab$r.sq,
                 dev_explained = gam_tab$dev.expl, n = nobs(m_gam)),
          file.path(TAB, "gam_fit.csv"))

m_rh <- lm(update(f_pool, . ~ . + rh_mean), data = d)
ct_rh <- coeftest(m_rh, vcov. = NeweyWest(m_rh, lag = HAC_LAG, prewhite = FALSE, adjust = TRUE))

m_rhdir <- lm(update(f_pool, . ~ . + rh_mean + wind_u + wind_v), data = d)
ct_rhdir <- coeftest(m_rhdir, vcov. = NeweyWest(m_rhdir, lag = HAC_LAG, prewhite = FALSE, adjust = TRUE))

extra <- as_tibble(bind_rows(
  data.frame(spec = "Main OLS", term = rownames(ct_pool), estimate = ct_pool[, 1],
             se = ct_pool[, 2], r2 = summary(m_pool)$r.squared),
  data.frame(spec = "+ RH", term = rownames(ct_rh), estimate = ct_rh[, 1],
             se = ct_rh[, 2], r2 = summary(m_rh)$r.squared),
  data.frame(spec = "+ RH + direction", term = rownames(ct_rhdir), estimate = ct_rhdir[, 1],
             se = ct_rhdir[, 2], r2 = summary(m_rhdir)$r.squared)
)) %>%
  filter(term %in% c(coef_terms, "rh_mean", "wind_u", "wind_v"))
write_csv(extra, file.path(TAB, "extra_models.csv"))

f_base <- AQI ~ sin1 + cos1 + sin2 + cos2 + monsoon + spring_festival +
  covid_2020 + factor(city_en)
r2_of <- function(vars) {
  f <- if (length(vars) == 0) f_base else
    update(f_base, paste(". ~ . +", paste(vars, collapse = " + ")))
  summary(lm(f, data = d))$r.squared
}
r2_base <- r2_of(character(0))
r2_full <- r2_of(coef_terms)

shap <- setNames(rep(0, 3), coef_terms)
perms <- list(c(1, 2, 3), c(1, 3, 2), c(2, 1, 3),
              c(2, 3, 1), c(3, 1, 2), c(3, 2, 1))
for (p in perms) {
  S <- character(0)
  for (i in p) {
    v <- coef_terms[i]
    shap[v] <- shap[v] + (r2_of(c(S, v)) - r2_of(S)) / length(perms)
    S <- c(S, v)
  }
}
partial <- sapply(coef_terms, function(v) r2_full - r2_of(setdiff(coef_terms, v)))

vd <- tibble(
  component = c("seasonal_controls", "met_block", coef_terms, paste0("partial_", coef_terms)),
  r2 = c(r2_base, r2_full, as.numeric(shap), as.numeric(partial)),
  note = c("harmonics + monsoon + CNY + COVID + city FE",
           "controls + temperature + precipitation + wind",
           rep("Shapley contribution to R2", 3),
           rep("drop-one partial R2", 3))
)
write_csv(vd, file.path(TAB, "variance_decomposition.csv"))

png(file.path(FIG, "figA1_residual_acf.png"), width = 1800, height = 1150, res = 300)
acf(resid(m_pool), lag.max = 30,
    main = "Residual autocorrelation, pooled model",
    xlab = "Lag (days)", ylab = "Autocorrelation", col = RED, lwd = 2)
dev.off()

cat("\n=== DESCRIPTIVES ===\n"); print(desc, n = 20)
cat("\n=== CITY SUMMARY ===\n"); print(city_sum, n = 20)
cat("\n=== YEAR SUMMARY ===\n"); print(year_sum, n = 10)
cat("\n=== POOLED MODEL (key terms) ===\n")
print(pool_df %>% filter(term %in% c("temp_mean", "log_precip", "wind_speed_ms", "monsoon", "spring_festival", "covid_2020")), n = 20)
cat("\n=== POOLED FIT ===\n"); print(pool_fit)
cat("\n=== VIF ===\n"); print(vif_df, n = 30)
cat("\n=== CITY FIT ===\n"); print(city_fit, n = 20)
cat("\n=== CITY COEFFICIENTS (key terms) ===\n")
print(city_coef %>% filter(term %in% coef_terms) %>%
        select(city, term, estimate, se, p) %>%
        arrange(term, desc(estimate)), n = 40)
cat("\n=== QUANTILE / OLS ===\n"); print(qdf %>% select(method, term, estimate, se), n = 20)
cat("\n=== GAM SMOOTHS ===\n"); print(gam_smooth, n = 10)
cat("\n=== GAM FIT ===\n"); print(gam_tab$r.sq)
cat("\n=== EXTRA MODELS ===\n"); print(extra, n = 30)
cat("\n=== VARIANCE DECOMPOSITION ===\n"); print(vd, n = 10)
