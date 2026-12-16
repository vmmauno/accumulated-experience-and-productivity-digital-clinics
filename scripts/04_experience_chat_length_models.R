source("R:/R/setup_libs.R")

library(readr)
library(data.table)
library(dbplyr)
library(dplyr)
library(stringr)
library(lubridate)
library(tidyr)
library(ggplot2)
library(broom)
library(purrr)
library(plm)
library(visreg)
library(patchwork)
library(fixest)
library(tibble)

##Open data

source("scripts/00_paths.R")

digivisits <- fread (f_digivisits_sameday)

setDT(digivisits)

# Collapse to one record per discussion 

discussions <- digivisits[
  , .( KASITTELIJA_TUNNISTE = first(KASITTELIJA_TUNNISTE),
       exp_cat               = first(exp_cat),
       exp                  = first(exp),
       DG_GROUP              = first(DG_GROUP),
       mins_to_last          = first(mins_to_last)      # length of discussion
  ),
  by = KESKUSTELU_TUNNISTE]


# Recode empty, blank, NA values and other than focus dg values to "Other"
discussions[DG_GROUP == "",  DG_GROUP := "Other"]
discussions[DG_GROUP == " ", DG_GROUP := "Other"]
discussions[is.na(DG_GROUP), DG_GROUP := "Other"]
discussions[DG_GROUP == "Musculoskeletal",  DG_GROUP := "Other"]
discussions[DG_GROUP == "Gastroenteritis", DG_GROUP := "Other"]
discussions[DG_GROUP == "STIs",  DG_GROUP := "Other"]
discussions[DG_GROUP == "Heartburn_and_Upper_Stomach", DG_GROUP := "Other"]
discussions[DG_GROUP == "Mental_Health",  DG_GROUP := "Mental health"]
discussions[DG_GROUP == "Urinary_tract_infection", DG_GROUP := "Urinary tract infection"]
discussions[DG_GROUP == "Dermatology", DG_GROUP := "Dermatological"]

diag_groups <- c("Dermatological",
                 "Mental health",
                 "Respiratory",
                 "Urinary tract infection",
                 "Ophthalmological",
                 "Other")

# How many discussions per diag group?

discussions_clean <- discussions %>% 
  filter(DG_GROUP %in% diag_groups)

# Discussions lengths per group - double check

discussions_clean %>%
  group_by(DG_GROUP) %>%
  summarise(
    n      = n(),
    mean   = round(mean(mins_to_last, na.rm = TRUE), 2),
    median = round(median(mins_to_last, na.rm = TRUE), 2),
    sd     = round(sd(mins_to_last, na.rm = TRUE), 2),
    min    = round(min(mins_to_last, na.rm = TRUE), 2),
    max    = round(max(mins_to_last, na.rm = TRUE), 2)
  )%>%
  arrange(desc(n))%>%
  View()

# Discussions per nurse

discussions_clean %>%
  group_by(KASITTELIJA_TUNNISTE) %>%
  summarise(
    n      = n(),
    mean   = mean(mins_to_last, na.rm = TRUE),
    median = median(mins_to_last, na.rm = TRUE),
    sd     = sd(mins_to_last, na.rm = TRUE),
    min    = min(mins_to_last, na.rm = TRUE),
    max    = max(mins_to_last, na.rm = TRUE)
  ) %>%
  arrange(desc(n))

# 1. All nurses
summary_all <- discussions_clean %>%
  summarise(
    group   = "All",
    n_nurses = n_distinct(KASITTELIJA_TUNNISTE),
    n_discs  = n(),
    mean     = mean(mins_to_last, na.rm = TRUE),
    median   = median(mins_to_last, na.rm = TRUE),
    sd       = sd(mins_to_last, na.rm = TRUE),
    min      = min(mins_to_last, na.rm = TRUE),
    max      = max(mins_to_last, na.rm = TRUE)
  )

# 2. By experience category
summary_exp <- discussions_clean %>%
  group_by(exp_cat) %>%
  summarise(
    n_nurses = n_distinct(KASITTELIJA_TUNNISTE),
    n_discs  = n(),
    mean     = mean(mins_to_last, na.rm = TRUE),
    median   = median(mins_to_last, na.rm = TRUE),
    sd       = sd(mins_to_last, na.rm = TRUE),
    min      = min(mins_to_last, na.rm = TRUE),
    max      = max(mins_to_last, na.rm = TRUE)
  ) %>%
  rename(group = exp_cat)

# Combine
summary_table <- bind_rows(summary_all, summary_exp)
print(summary_table)

rm(discussions)
gc()



# 1. FIT MODELS
# =========================================================================
discussions_all <- discussions_clean %>%
  mutate(KASITTELIJA_TUNNISTE = factor(KASITTELIJA_TUNNISTE))

# --- By diagnostic group ---
data_by_group <- map(set_names(diag_groups), ~
                       discussions_clean %>%
                       filter(DG_GROUP == .x) %>%
                       mutate(KASITTELIJA_TUNNISTE = factor(KASITTELIJA_TUNNISTE))
)

models_FE_c_group <- map(data_by_group, ~
                           feols(mins_to_last ~ exp | KASITTELIJA_TUNNISTE,
                                 data = .x, cluster = ~ KASITTELIJA_TUNNISTE)
)

models_FE_c_log_group <- map(data_by_group, ~
                               feols(mins_to_last ~ log(exp + 1) | KASITTELIJA_TUNNISTE,
                                     data = .x, cluster = ~ KASITTELIJA_TUNNISTE)
)

models_FE_c_quad_group <- map(data_by_group, ~
                                feols(mins_to_last ~ exp + I(exp^2) | KASITTELIJA_TUNNISTE,
                                      data = .x, cluster = ~ KASITTELIJA_TUNNISTE)
)


models_log_group <- map(data_by_group, ~
                          lm(mins_to_last ~ log(exp + 1), data = .x)
)

models_quad_group <- map(data_by_group, ~
                           lm(mins_to_last ~ exp + I(exp^2), data = .x)
)


# --- Overall (no grouping) ---

model_FE_c_all  <- feols(mins_to_last ~ exp | KASITTELIJA_TUNNISTE,
                         data = discussions_all, cluster = ~ KASITTELIJA_TUNNISTE)

model_FE_c_log_all  <- feols(mins_to_last ~ log(exp + 1) | KASITTELIJA_TUNNISTE,
                           data = discussions_all, cluster = ~ KASITTELIJA_TUNNISTE)

model_FE_c_quad_all <- feols(mins_to_last ~ exp + I(exp^2) | KASITTELIJA_TUNNISTE,
                           data = discussions_all, cluster = ~ KASITTELIJA_TUNNISTE)

model_log_all   <- lm(mins_to_last ~ log(exp + 1), data = discussions_all)

model_quad_all  <- lm(mins_to_last ~ exp + I(exp^2), data = discussions_all)

# =========================================================================
# 2. PREDICTION FUNCTION (reusable)
# =========================================================================

generate_predictions <- function(sub, mod_fec, mod_fec_log, mod_fec_quad,
                                 mod_log, mod_quad, group_label) {
  
  pred_grid <- data.frame(exp = seq(min(sub$exp), max(sub$exp), length.out = 500))
  
  # Log predictions
  log_pred  <- predict(mod_log, newdata = pred_grid, se.fit = TRUE)
  
  # Quadratic predictions
  quad_pred <- predict(mod_quad, newdata = pred_grid, se.fit = TRUE)
  
  # FE linear predictions
  mean_y    <- mean(sub$mins_to_last)
  mean_x    <- mean(sub$exp)
  b_fec     <- coef(mod_fec)["exp"]
  se_fec    <- sqrt(vcov(mod_fec)["exp", "exp"])
  
  # FE log predictions — extract coefficient name dynamically
  log_coef_name <- names(coef(mod_fec_log))
  mean_log_x    <- mean(log(sub$exp + 1))          # <-- match log(exp + 1)
  b_fec_log     <- coef(mod_fec_log)[log_coef_name]
  se_fec_log    <- sqrt(vcov(mod_fec_log)[log_coef_name, log_coef_name])
  
  # FE quadratic predictions — extract coefficient names dynamically
  quad_coef_names <- names(coef(mod_fec_quad))
  b_fec_q1        <- coef(mod_fec_quad)[quad_coef_names[1]]
  b_fec_q2        <- coef(mod_fec_quad)[quad_coef_names[2]]
  V_fec_quad      <- vcov(mod_fec_quad)
  mean_x2         <- mean(sub$exp^2)
  
  pred_grid %>%
    mutate(
      group        = group_label,
      log_fit      = log_pred$fit,
      log_se       = log_pred$se.fit,
      quad_fit     = quad_pred$fit,
      quad_se      = quad_pred$se.fit,
      # FE linear
      fec_fit      = mean_y + b_fec * (exp - mean_x),
      fec_se       = abs(exp - mean_x) * se_fec,
      # FE log
      fec_log_fit  = mean_y + b_fec_log * (log(exp + 1) - mean_log_x),
      fec_log_se   = abs(log(exp + 1) - mean_log_x) * se_fec_log,
      # FE quadratic
      fec_quad_fit = mean_y + b_fec_q1 * (exp - mean_x) + b_fec_q2 * (exp^2 - mean_x2),
      fec_quad_se  = {
        d1 <- exp - mean_x
        d2 <- exp^2 - mean_x2
        sqrt(d1^2 * V_fec_quad[quad_coef_names[1], quad_coef_names[1]] +
               d2^2 * V_fec_quad[quad_coef_names[2], quad_coef_names[2]] +
               2 * d1 * d2 * V_fec_quad[quad_coef_names[1], quad_coef_names[2]])
      }
    )
}

reshape_predictions <- function(pred_df) {
  pred_df %>%
    pivot_longer(
      cols      = c(log_fit, quad_fit, fec_fit, fec_log_fit, fec_quad_fit),
      names_to  = "model",
      values_to = "predicted"
    ) %>%
    mutate(
      se = case_when(
        model == "log_fit"      ~ log_se,
        model == "quad_fit"     ~ quad_se,
        model == "fec_fit"      ~ fec_se,
        model == "fec_log_fit"  ~ fec_log_se,
        model == "fec_quad_fit" ~ fec_quad_se
      ),
      lower = predicted - 1.96 * se,
      upper = predicted + 1.96 * se,
      model = case_when(
        model == "log_fit"      ~ "OLS (log)",
        model == "quad_fit"     ~ "OLS (quadratic)",
        model == "fec_fit"      ~ "FE (linear)",
        model == "fec_log_fit"  ~ "FE (log)",
        model == "fec_quad_fit" ~ "FE (quadratic)"
      )
    )
}

# =========================================================================
# 3. GENERATE PREDICTIONS — BY GROUP
# =========================================================================

pred_group_list <- map(diag_groups, function(dg) {
  generate_predictions(
    sub           = data_by_group[[dg]],
    mod_fec       = models_FE_c_group[[dg]],
    mod_fec_log   = models_FE_c_log_group[[dg]],
    mod_fec_quad  = models_FE_c_quad_group[[dg]],
    mod_log       = models_log_group[[dg]],
    mod_quad      = models_quad_group[[dg]],
    group_label   = dg
  )
})

pred_group_long <- bind_rows(pred_group_list) %>% reshape_predictions()

# =========================================================================
# 4. GENERATE PREDICTIONS — OVERALL
# =========================================================================

pred_all_long <- generate_predictions(
  sub          = discussions_all,
  mod_fec      = model_FE_c_all,
  mod_fec_log  = model_FE_c_log_all,
  mod_fec_quad = model_FE_c_quad_all,
  mod_log      = model_log_all,
  mod_quad     = model_quad_all,
  group_label  = "All discussions"
) %>% reshape_predictions()

# =========================================================================
# 5. SHARED PLOT SETTINGS
# =========================================================================

fe_colours <- scale_colour_manual(values = c(
  "FE (linear)"    = "#CC3300",
  "FE (log)"       = "#0066CC",
  "FE (quadratic)" = "#9933CC"
))

fe_fills <- scale_fill_manual(values = c(
  "FE (linear)"    = "#FF7744",
  "FE (log)"       = "#66AADD",
  "FE (quadratic)" = "#CC99EE"
))

ols_colours <- scale_colour_manual(values = c(
  "OLS (log)"       = "#1a1a1a",
  "OLS (quadratic)" = "#228B22"
))

ols_fills <- scale_fill_manual(values = c(
  "OLS (log)"       = "grey50",
  "OLS (quadratic)" = "#66CC66"
))

journal_theme <- theme_minimal(base_size = 10) +
  theme(
    legend.title     = element_blank(),
    legend.position  = "bottom",
    legend.text      = element_text(size = 8),
    axis.title       = element_text(size = 9),
    axis.text        = element_text(size = 7),
    strip.text       = element_text(size = 9, face = "bold"),
    panel.grid.minor = element_blank(),
    plot.margin      = margin(5, 10, 5, 5)
  )

# =========================================================================
# PANEL LABELLING HELPER
# =========================================================================

group_order <- c("Other", "Respiratory", "Dermatological", "Mental health", 
                 "Urinary tract infection","Ophthalmological")
panel_letters <- letters[1:length(group_order)]
panel_labels <- setNames(
  paste0(panel_letters, ") ", group_order),
  group_order
)

# Function to relabel group variable in any data frame
add_panel_labels <- function(df, group_var = "group") {
  df[[group_var]] <- factor(df[[group_var]],
                            levels = group_order,
                            labels = panel_labels[group_order])
  df
}

# =========================================================================
# 6a. MAIN FIGURE — ALL CHATS, FE (quadratic) only
# =========================================================================

pred_all_fe_best <- pred_all_long %>% filter(model == "FE (quadratic)")

fig_fe_all_chats <- ggplot(pred_all_fe_best,
                           aes(x = exp, y = predicted)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.3, fill = "#CC99EE") +
  geom_line(linewidth = 0.9, colour = "#9933CC") +
  coord_cartesian(ylim = c(0, 80), xlim = c(0, 7100)) +
  labs(
    x = "Nurse experience (number of previous chats)",
    y = "Chat length (minutes)"
  ) +
  journal_theme

# =========================================================================
# 6b. SUPPLEMENTARY — ALL CHATS, all FE models overlaid
# =========================================================================

pred_all_fe <- pred_all_long %>% filter(grepl("^FE", model))

fig_fe_all_chats_all <- ggplot(pred_all_fe,
                               aes(x = exp, y = predicted, colour = model, fill = model)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.3, colour = NA) +
  geom_line(linewidth = 0.9) +
  fe_colours +
  fe_fills +
  coord_cartesian(ylim = c(0, 80), xlim = c(0, 7100)) +
  labs(
    x = "Nurse experience (number of previous chats)",
    y = "Chat length (minutes)"
  ) +
  journal_theme

# =========================================================================
# 6c. SUPPLEMENTARY — ALL CHATS, OLS models
# =========================================================================

pred_all_ols <- pred_all_long %>% filter(grepl("^OLS", model))

fig_ols_all_chats <- ggplot(pred_all_ols,
                            aes(x = exp, y = predicted, colour = model, fill = model)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.3, colour = NA) +
  geom_line(linewidth = 0.9) +
  ols_colours +
  ols_fills +
  coord_cartesian(ylim = c(0, 80), xlim = c(0, 7100)) +
  labs(
    x = "Nurse experience (number of previous chats)",
    y = "Chat length (minutes)"
  ) +
  journal_theme

# =========================================================================
# 6d. MAIN FIGURE — BY SYMPTOM GROUP, FE (quadratic) only
# =========================================================================

pred_fe_best <- pred_group_long %>%
  filter(model == "FE (quadratic)") %>%
  add_panel_labels(group_var = "group")

fig_fe_main <- ggplot(pred_fe_best,
                      aes(x = exp, y = predicted)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.3, fill = "#CC99EE") +
  geom_line(linewidth = 0.9, colour = "#9933CC") +
  facet_wrap(~ group, ncol = 2, scales = "free_x") +
  coord_cartesian(ylim = c(0, 80), xlim = c(0, 7100)) +
  labs(
    x = "Nurse experience (number of previous chats)",
    y = "Chat length (minutes)"
  ) +
  journal_theme


# =========================================================================
# 6e. SUPPLEMENTARY — BY SYMPTOM GROUP, all FE models overlaid
# =========================================================================

pred_fe <- pred_group_long %>%
  filter(grepl("^FE", model)) %>%
  add_panel_labels(group_var = "group")

fig_fe_all <- ggplot(pred_fe,
                     aes(x = exp, y = predicted, colour = model, fill = model)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.3, colour = NA) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~ group, ncol = 2, scales = "free_x") +
  fe_colours +
  fe_fills +
  coord_cartesian(ylim = c(0, 80), xlim = c(0, 7100)) +
  labs(
    x = "Nurse experience (number of previous chats)",
    y = "Chat length (minutes)"
  ) +
  journal_theme

# =========================================================================
# 6f. SUPPLEMENTARY — BY SYMPTOM GROUP, OLS models
# =========================================================================

pred_ols <- pred_group_long %>%
  filter(grepl("^OLS", model)) %>%
  add_panel_labels(group_var = "group")

fig_ols <- ggplot(pred_ols,
                  aes(x = exp, y = predicted, colour = model, fill = model)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.3, colour = NA) +
  geom_line(linewidth = 0.9) +
  facet_wrap(~ group, ncol = 2, scales = "free_x") +
  ols_colours +
  ols_fills +
  coord_cartesian(ylim = c(0, 80), xlim = c(0, 7100)) +
  labs(
    x = "Nurse experience (number of previous chats)",
    y = "Chat length (minutes)"
  ) +
  journal_theme

# =========================================================================
# 6g. SUPPLEMENTARY — ALL CHATS, FE (quadratic) + binned means, uncropped
# =========================================================================

bins_all <- discussions_all %>%
  mutate(exp_bin = cut(exp, 
                       breaks = seq(0, max(exp, na.rm = TRUE) + 100, by = 100),
                       include.lowest = TRUE)) %>%
  group_by(exp_bin) %>%
  summarise(
    exp_mid   = mean(exp, na.rm = TRUE),
    mean_mins = mean(mins_to_last, na.rm = TRUE),
    n         = n()
  ) %>%
  filter(!is.na(exp_bin))

pred_all_fe_best <- pred_all_long %>% filter(model == "FE (quadratic)")

fig_fe_all_chats_binned <- ggplot() +
  geom_point(data = bins_all,
             aes(x = exp_mid, y = mean_mins, size = n),
             colour = "grey50", alpha = 0.5, shape = 16) +
  geom_ribbon(data = pred_all_fe_best,
              aes(x = exp, ymin = lower, ymax = upper),
              alpha = 0.3, fill = "#CC99EE") +
  geom_line(data = pred_all_fe_best,
            aes(x = exp, y = predicted),
            linewidth = 0.9, colour = "#9933CC") +
  scale_size_continuous(name = "n chats per bin", range = c(0.5, 4)) +
  labs(
    x = "Nurse experience (number of previous chats)",
    y = "Chat length (minutes)"
  ) +
  journal_theme +
  theme(legend.position = "right")

fig_fe_all_chats_binned

# =========================================================================
# 6h. SUPPLEMENTARY — BY SYMPTOM GROUP, FE (quadratic) + binned means, uncropped
# =========================================================================

bins_group <- discussions_clean %>%
  mutate(exp_bin = cut(exp,
                       breaks = seq(0, max(exp, na.rm = TRUE) + 100, by = 100),
                       include.lowest = TRUE)) %>%
  group_by(DG_GROUP, exp_bin) %>%
  summarise(
    exp_mid   = mean(exp, na.rm = TRUE),
    mean_mins = mean(mins_to_last, na.rm = TRUE),
    n         = n(),
    .groups   = "drop"
  ) %>%
  filter(!is.na(exp_bin)) %>%
  add_panel_labels(group_var = "DG_GROUP") %>%
  rename(group = DG_GROUP)

pred_fe_best_uncrop <- pred_group_long %>%
  filter(model == "FE (quadratic)") %>%
  add_panel_labels(group_var = "group")

fig_fe_group_binned <- ggplot() +
  geom_point(data = bins_group,
             aes(x = exp_mid, y = mean_mins, size = n),
             colour = "grey50", alpha = 0.5, shape = 16) +
  geom_ribbon(data = pred_fe_best_uncrop,
              aes(x = exp, ymin = lower, ymax = upper),
              alpha = 0.3, fill = "#CC99EE") +
  geom_line(data = pred_fe_best_uncrop,
            aes(x = exp, y = predicted),
            linewidth = 0.9, colour = "#9933CC") +
  scale_size_continuous(name = "n chats per bin", range = c(0.5, 4)) +
  facet_wrap(~ group, ncol = 2, scales = "free") +
  labs(
    x = "Nurse experience (number of previous chats)",
    y = "Chat length (minutes)"
  ) +
  journal_theme +
  theme(legend.position = "right")


# =========================================================================
# TIDY BY-GROUP MODELS
# =========================================================================

# FE clustered (feols) — linear
coef_FE_c_group <- map_dfr(diag_groups, function(dg) {
  tidy(models_FE_c_group[[dg]], conf.int = TRUE)) %>%
    mutate(DG_GROUP = dg, model = "FE (linear)")
})

# FE clustered (feols) — log
coef_FE_c_log_group <- map_dfr(diag_groups, function(dg) {
  tidy(models_FE_c_log_group[[dg]], conf.int = TRUE)) %>%
    mutate(DG_GROUP = dg, model = "FE (log)")
})

# FE clustered (feols) — quadratic
coef_FE_c_quad_group <- map_dfr(diag_groups, function(dg) {
  tidy(models_FE_c_quad_group[[dg]], conf.int = TRUE)) %>%
    mutate(DG_GROUP = dg, model = "FE (quadratic)")
})

# OLS log
coef_log_group <- map_dfr(diag_groups, function(dg) {
  tidy(models_log_group[[dg]], conf.int = TRUE)) %>%
    mutate(DG_GROUP = dg, model = "OLS (log)")
})

# OLS quadratic
coef_quad_group <- map_dfr(diag_groups, function(dg) {
  tidy(models_quad_group[[dg]], conf.int = TRUE)) %>%
    mutate(DG_GROUP = dg, model = "OLS (quadratic)")
})

# =========================================================================
# TIDY OVERALL MODELS
# =========================================================================

coef_FE_c_all <- tidy(model_FE_c_all, conf.int = TRUE)) %>%
  mutate(DG_GROUP = "All", model = "FE (linear)")

coef_FE_c_log_all <- tidy(model_FE_c_log_all, conf.int = TRUE)) %>%
  mutate(DG_GROUP = "All", model = "FE (log)")

coef_FE_c_quad_all <- tidy(model_FE_c_quad_all, conf.int = TRUE)) %>%
  mutate(DG_GROUP = "All", model = "FE (quadratic)")

coef_log_all <- tidy(model_log_all, conf.int = TRUE)) %>%
  mutate(DG_GROUP = "All", model = "OLS (log)")

coef_quad_all <- tidy(model_quad_all, conf.int = TRUE)) %>%
  mutate(DG_GROUP = "All", model = "OLS (quadratic)")

# =========================================================================
# COMBINE ALL
# =========================================================================

all_results <- bind_rows(
  coef_FE_c_group,      coef_log_group,      coef_quad_group,
  coef_FE_c_log_group,  coef_FE_c_quad_group,
  coef_FE_c_all,        coef_log_all,        coef_quad_all,
  coef_FE_c_log_all,    coef_FE_c_quad_all
) %>%
    select(DG_GROUP, model, term, estimate, std.error, conf.low, conf.high,
         statistic, p.value) %>%
  arrange(DG_GROUP, model, term)

# =========================================================================
#  COMPARE FITS
# =========================================================================

# Fit a linear OLS as baseline for comparison
model_lin_all <- lm(mins_to_last ~ exp, data = discussions_all)

# Compare OLS models: linear vs log vs quadratic
aic_bic <- data.frame(
  model = c("OLS (linear)", "OLS (log)", "OLS (quadratic)"),
  AIC   = c(AIC(model_lin_all), AIC(model_log_all), AIC(model_quad_all)),
  BIC   = c(BIC(model_lin_all), BIC(model_log_all), BIC(model_quad_all))
)

library(knitr)
library(kableExtra)

aic_bic %>%
  kable(
    format    = "html",
    digits    = 0,
    caption   = "Model Fit Comparison — OLS Models (All Discussions)",
    align     = c("l", "r", "r")
  ) %>%
  kable_styling(
    bootstrap_options = c("striped", "hover", "condensed"),
    full_width        = FALSE,
    position          = "left"
  )

# Extract FE fit statistics
fe_lin_fit  <- fitstat(model_FE_c_all,      ~ aic + bic)
fe_log_fit  <- fitstat(model_FE_c_log_all,  ~ aic + bic)
fe_quad_fit <- fitstat(model_FE_c_quad_all, ~ aic + bic)

# Combine OLS and FE into one table
aic_bic_all <- data.frame(
  model = c("OLS (linear)", "OLS (log)", "OLS (quadratic)",
            "FE (linear)",  "FE (log)",  "FE (quadratic)"),
  AIC   = c(AIC(model_lin_all), AIC(model_log_all), AIC(model_quad_all),
            fe_lin_fit$aic,     fe_log_fit$aic,      fe_quad_fit$aic),
  BIC   = c(BIC(model_lin_all), BIC(model_log_all), BIC(model_quad_all),
            fe_lin_fit$bic,     fe_log_fit$bic,      fe_quad_fit$bic)
)

aic_bic_all %>%
  arrange(AIC) %>%
  kable(
    format    = "html",
    digits    = 0,
    caption   = "Model Fit Comparison — All Discussions (AIC & BIC)",
    align     = c("l", "r", "r")
  ) %>%
  kable_styling(
    bootstrap_options = c("striped", "hover", "condensed"),
    full_width        = FALSE,
    position          = "left"
  )

# =========================================================================
# AIC/BIC BY DIAGNOSTIC GROUP
# =========================================================================

# Fit OLS linear models by group (needed as baseline)
models_lin_group <- map(data_by_group, ~
                          lm(mins_to_last ~ exp, data = .x)
)

# Build AIC/BIC table for each group
aic_bic_group <- map_dfr(diag_groups, function(dg) {
  
  # OLS fit stats
  ols_lin  <- models_lin_group[[dg]]
  ols_log  <- models_log_group[[dg]]
  ols_quad <- models_quad_group[[dg]]
  
  # FE fit stats
  fe_lin  <- fitstat(models_FE_c_group[[dg]],      ~ aic + bic)
  fe_log  <- fitstat(models_FE_c_log_group[[dg]],   ~ aic + bic)
  fe_quad <- fitstat(models_FE_c_quad_group[[dg]],  ~ aic + bic)
  
  data.frame(
    DG_GROUP = dg,
    model = c("OLS (linear)", "OLS (log)", "OLS (quadratic)",
              "FE (linear)",  "FE (log)",  "FE (quadratic)"),
    AIC   = c(AIC(ols_lin),   AIC(ols_log),   AIC(ols_quad),
              fe_lin$aic,     fe_log$aic,      fe_quad$aic),
    BIC   = c(BIC(ols_lin),   BIC(ols_log),   BIC(ols_quad),
              fe_lin$bic,     fe_log$bic,      fe_quad$bic)
  )
})

# Add the "All" results
aic_bic_all <- aic_bic_all %>%
  mutate(DG_GROUP = "All")

# Combine all and group
aic_bic_combined <- rbind(aic_bic_all, aic_bic_group) %>%
  arrange(DG_GROUP, AIC)

# Print as table
aic_bic_combined %>%
  kable(
    format  = "html",
    digits  = 0,
    caption = "Model Fit Comparison — AIC & BIC by Diagnostic Group",
    align   = c("l", "l", "r", "r")
  ) %>%
  kable_styling(
    bootstrap_options = c("striped", "hover", "condensed"),
    full_width        = FALSE,
    position          = "left"
  )


# =========================================================================
# 5. NS AND SINGLETONS
# =========================================================================

# By diagnostic group
singleton_info_group <- map_dfr(diag_groups, function(dg) {
  mod <- models_FE_c_group[[dg]]
  sub <- data_by_group[[dg]]
  
  data.frame(
    DG_GROUP          = dg,
    n_total           = nrow(sub),
    n_singletons      = mod$nobs_origin - mod$nobs,
    n_used            = mod$nobs,
    n_professionals_total = length(unique(sub$KASITTELIJA_TUNNISTE)),
    n_professionals_fe    = length(fixef(mod)$KASITTELIJA_TUNNISTE)
  )
})

print(singleton_info_group)

# Overall
singleton_info_all <- data.frame(
  DG_GROUP              = "All",
  n_total               = nrow(discussions_all),
  n_singletons          = model_FE_c_all$nobs_origin - model_FE_c_all$nobs,
  n_used                = model_FE_c_all$nobs,
  n_professionals_total = length(unique(discussions_all$KASITTELIJA_TUNNISTE)),
  n_professionals_fe    = length(fixef(model_FE_c_all)$KASITTELIJA_TUNNISTE)
)

print(singleton_info_all)

# Combine into one table
singleton_table <- bind_rows(singleton_info_group, singleton_info_all)
print(singleton_table)


# Save
path <- paste0(out_dir, "Final results 2026/")

# --- ALL CHATS ---
# Main — FE (quadratic)
ggsave(paste0(path, "fig_fe_all_chats.pdf"), fig_fe_all_chats,
       width = 180, height = 120, units = "mm", device = cairo_pdf)
ggsave(paste0(path, "fig_fe_all_chats.tiff"), fig_fe_all_chats,
       width = 180, height = 120, units = "mm", dpi = 600,
       compression = "lzw")

# Supplementary — all FE models
ggsave(paste0(path, "fig_fe_all_chats_suppl.pdf"), fig_fe_all_chats_all,
       width = 180, height = 120, units = "mm", device = cairo_pdf)
ggsave(paste0(path, "fig_fe_all_chats_suppl.tiff"), fig_fe_all_chats_all,
       width = 180, height = 120, units = "mm", dpi = 600,
       compression = "lzw")

# Supplementary — OLS models
ggsave(paste0(path, "fig_ols_all_chats_suppl.pdf"), fig_ols_all_chats,
       width = 180, height = 120, units = "mm", device = cairo_pdf)
ggsave(paste0(path, "fig_ols_all_chats_suppl.tiff"), fig_ols_all_chats,
       width = 180, height = 120, units = "mm", dpi = 600,
       compression = "lzw")

# --- BY SYMPTOM GROUP ---
# Main — FE (quadratic)
ggsave(paste0(path, "fig_fe_by_group.pdf"), fig_fe_main,
       width = 180, height = 140, units = "mm", device = cairo_pdf)
ggsave(paste0(path, "fig_fe_by_group.tiff"), fig_fe_main,
       width = 180, height = 140, units = "mm", dpi = 600,
       compression = "lzw")

# Supplementary — all FE models
ggsave(paste0(path, "fig_fe_by_group_suppl.pdf"), fig_fe_all,
       width = 180, height = 140, units = "mm", device = cairo_pdf)
ggsave(paste0(path, "fig_fe_by_group_suppl.tiff"), fig_fe_all,
       width = 180, height = 140, units = "mm", dpi = 600,
       compression = "lzw")

# Supplementary — OLS models
ggsave(paste0(path, "fig_ols_by_group_suppl.pdf"), fig_ols,
       width = 180, height = 140, units = "mm", device = cairo_pdf)
ggsave(paste0(path, "fig_ols_by_group_suppl.tiff"), fig_ols,
       width = 180, height = 140, units = "mm", dpi = 600,
       compression = "lzw")

# All chats — binned
ggsave(paste0(path, "fig_fe_all_chats_binned_suppl.pdf"), fig_fe_all_chats_binned,
       width = 180, height = 120, units = "mm", device = cairo_pdf)
ggsave(paste0(path, "fig_fe_all_chats_binned_suppl.tiff"), fig_fe_all_chats_binned,
       width = 180, height = 120, units = "mm", dpi = 600,
       compression = "lzw")

# By group — binned
ggsave(paste0(path, "fig_fe_group_binned_suppl.pdf"), fig_fe_group_binned,
       width = 180, height = 160, units = "mm", device = cairo_pdf)
ggsave(paste0(path, "fig_fe_group_binned_suppl.tiff"), fig_fe_group_binned,
       width = 180, height = 160, units = "mm", dpi = 600,
       compression = "lzw")

fwrite(summary_table, paste0(path, "summary_by_experience.csv"), row.names = FALSE)
fwrite(all_results, paste0(path, "all_models_res.csv"))
fwrite(singleton_table, paste0(path, "singleton_table.csv"))
fwrite(aic_bic_combined, paste0(path, "aic_bic.csv"))


# =========================================================================
# WALD TEST RESULTS
# =========================================================================

# --- Overall ---
wald_all <- wald(model_FE_c_quad_all, "exp")

wald_results <- data.frame(
  DG_GROUP = "All",
  F_stat   = round(wald_all$stat, 2),
  df1      = wald_all$df1,
  df2      = wald_all$df2,
  p_value  = wald_all$p
)

# --- By symptom group ---
wald_group <- map_dfr(names(models_FE_c_quad_group), function(dg) {
  w <- wald(models_FE_c_quad_group[[dg]], "exp")
  data.frame(
    DG_GROUP = dg,
    F_stat   = round(w$stat, 2),
    df1      = w$df1,
    df2      = w$df2,
    p_value  = w$p
  )
})

# --- Combine ---
wald_results_all <- bind_rows(wald_results, wald_group) %>%
  mutate(p_value_formatted = ifelse(p_value < 0.001, "< 0.001", 
                                    format(round(p_value, 4), nsmall = 4)))

print(wald_results_all)

# --- Save ---
path <- paste0(out_dir, "Final results 2026/")

write.csv(wald_results_all, 
          paste0(path, "wald_test_results.csv"), 
          row.names = FALSE)
