################################################################################
#######                 ammattilaiset_kaynnit_per_pv.R               #######
#######                        V. Mauno 10/2026                      #######
###############################################################################

# Install libraries
# Content: ANALYZE HOW THE NUMBER OF DIGITAL CLINIC CONTACTS PER HOUR OF 
#          HEALTHCARE PROFESSIONALS DEVELOP OVER TIME 

rm(list=ls())

# Install and load packages:
library(here)
library(data.table)
library(ggplot2)
library(scales)
library(dplyr)
library(stringr)
library(lubridate)

# data

source("scripts/00_paths.R")

digivisits <- fread (f_digivisits_sameday)
population <- fread (f_digipop_sameday)

dt <- digivisits

start_dt <- dt[
  TYPE == "customer_did_open_discussion",
  .(start = min(DT, na.rm = TRUE), professional = first(na.omit(KASITTELIJA_TUNNISTE)), 
    exp = first(na.omit(exp)), exp_cat = first(na.omit(exp_cat)),
    total_exp = first(na.omit(total_exp)), total_exp_cat = first(na.omit(total_exp_cat))),
  by = KESKUSTELU_TUNNISTE
]

end_dt <- dt[
  TYPE == "message",
  .(end = max(DT, na.rm = TRUE)),
  by = KESKUSTELU_TUNNISTE
]

visits <- merge(start_dt, end_dt, by = "KESKUSTELU_TUNNISTE")

setDT(visits)

# Make sure only logical start and end dates exist
visits <- visits[
  is.finite(start) & is.finite(end) & start <= end]

visits <- visits[,
                 work_date := as.Date(start)
]

visits <- visits[, `:=`(
  discussions_per_day = uniqueN(KESKUSTELU_TUNNISTE),
  day_start = min(start),
  day_end = max(end)),
  by = .(professional, work_date)
]

# Day length with basic min and max classification
visits <- visits[,
                 day_length := as.numeric(day_end - day_start, units = "hours"),
                 by = .(professional, work_date)
]

# One row per nurse-day, so each working day counts once (not once per chat)
nurse_days <- visits[, .(
  discussions_per_day = first(discussions_per_day),
  day_length          = first(day_length),
  exp_cat             = if (all(is.na(exp))) first(exp_cat) else exp_cat[which.max(exp)]
), by = .(professional, work_date)]

# Check: exactly one row per nurse-day
stopifnot(nurse_days[, .N, by = .(professional, work_date)][, all(N == 1)])

# Summary table 1: discussions per day and day length
summary_table_1 <- nurse_days[, .(
  avg_discussions_per_day = mean(discussions_per_day, na.rm = TRUE),
  median_discussions_per_day = median(discussions_per_day, na.rm = TRUE),
  min_discussions_per_day = min(discussions_per_day, na.rm = TRUE),
  max_discussions_per_day = max(discussions_per_day, na.rm = TRUE),
  SD_discussions_per_day = sd(discussions_per_day),
  avg_day_length = mean(day_length, na.rm = TRUE),
  median_day_length = median(day_length, na.rm = TRUE),
  min_day_length = min(day_length, na.rm = TRUE),
  max_day_length = max(day_length, na.rm = TRUE),
  SD_avg_day_length = sd(day_length, na.rm = TRUE),
  n_nurse_days      = .N,
  total_discussions = sum(discussions_per_day)
)]

# Summary table 1_1: discussions per day and day length, by experience
summary_table_1_1 <- nurse_days[, .(
  avg_discussions_per_day = mean(discussions_per_day, na.rm = TRUE),
  median_discussions_per_day = median(discussions_per_day, na.rm = TRUE),
  min_discussions_per_day = min(discussions_per_day, na.rm = TRUE),
  max_discussions_per_day = max(discussions_per_day, na.rm = TRUE),
  SD_discussions_per_day = sd(discussions_per_day),
  avg_day_length = mean(day_length, na.rm = TRUE),
  median_day_length = median(day_length, na.rm = TRUE),
  min_day_length = min(day_length, na.rm = TRUE),
  max_day_length = max(day_length, na.rm = TRUE),
  SD_avg_day_length = sd(day_length, na.rm = TRUE),
  n_nurse_days      = .N,
  total_discussions = sum(discussions_per_day)
), by = .(exp_cat)]

# Add a label to the overall summary so it has the same structure
summary_table_1[, exp_cat := "All"]

# Combine
summary_table_combined <- rbind(summary_table_1, summary_table_1_1)
setcolorder(summary_table_combined, c("exp_cat", setdiff(names(summary_table_combined), "exp_cat")))

# Reorder so "All" appears first
summary_table_combined <- summary_table_combined[order(factor(exp_cat, levels = c("All", levels(factor(summary_table_1_1$exp_cat)))))]

#################################################
### Hourly activity in digital clinic
#

# Create start and end hour for discussions
# Create start and end hour for discussions
dt <- visits[, `:=`(
  start_hour = floor_date(start, "hour"),
  end_hour   = floor_date(end, "hour")
)
]

dt_hours <- dt[
  , .(active_hour = seq(from = start_hour[1],
                        to   = end_hour[1],
                        by   = "1 hour"),
      exp, exp_cat, total_exp_cat),
  by = .(KESKUSTELU_TUNNISTE, professional)]

# Weekday (0 = Sunday, 1 = Monday, ..., 6 = Saturday)
dt_hours[, wday        := as.POSIXlt(active_hour)$wday]
dt_hours[, hour_of_day := as.integer(format(active_hour, "%H"))]
dt_hours[, day         := as.Date(active_hour)]

dt_hours[, weekday := fifelse(wday == 1, "Monday",
                              fifelse(wday == 2, "Tuesday",
                                      fifelse(wday == 3, "Wednesday",
                                              fifelse(wday == 4, "Thursday",
                                                      fifelse(wday == 5, "Friday",
                                                              fifelse(wday == 6, "Saturday", "Sunday"))))))]

# One row per nurse x day x hour: number of chats active for that nurse in that hour
hourly_counts <- dt_hours[, .(
  n_active_discussions = uniqueN(KESKUSTELU_TUNNISTE),
  exp_cat = if (all(is.na(exp))) first(exp_cat) else exp_cat[which.max(exp)],
  weekday = first(weekday)
), by = .(professional, day, hour_of_day)]

# Check: exactly one row per nurse-hour
stopifnot(hourly_counts[, .N, by = .(professional, day, hour_of_day)][, all(N == 1)])

span <- hourly_counts[, .(hour_of_day = seq(min(hour_of_day), max(hour_of_day))),
                      by = .(professional, day)]
hourly_counts_filled <- hourly_counts[span, on = .(professional, day, hour_of_day)]
hourly_counts_filled[is.na(n_active_discussions), n_active_discussions := 0L]
# carry the last known exp_cat and weekday forward within the nurse-day
hourly_counts_filled[, exp_cat := exp_cat[cummax(seq_len(.N) * !is.na(exp_cat))],
                     by = .(professional, day)]
hourly_counts_filled[, weekday := first(na.omit(weekday)), by = .(professional, day)]

# Average active discussions by hour
avg_by_hour <- hourly_counts[, .(
  avg_active_discussions = mean(n_active_discussions, na.rm = TRUE),
  median_active_discussions = median(n_active_discussions, na.rm = TRUE),
  min = min(n_active_discussions, na.rm = TRUE),
  max = max(n_active_discussions, na.rm = TRUE),
  SD = sd(n_active_discussions, na.rm = TRUE)
), by = hour_of_day][order(hour_of_day)]

# Average active discussions by hour
avg_by_hour_weekday <- hourly_counts[, .(
  avg_active_discussions = mean(n_active_discussions, na.rm = TRUE)
), by = .(hour_of_day, weekday)][order(weekday, hour_of_day)]
# Average active discussions by hour and exp_cat
avg_by_hour_exp <- hourly_counts[, .(
  avg_active_discussions    = mean(n_active_discussions, na.rm = TRUE),
  median_active_discussions = median(n_active_discussions, na.rm = TRUE),
  min                       = min(n_active_discussions, na.rm = TRUE),
  max                       = max(n_active_discussions, na.rm = TRUE),
  SD                        = sd(n_active_discussions, na.rm = TRUE)
), by = .(exp_cat, hour_of_day)][order(exp_cat, hour_of_day)]

# Total across all hours per exp_cat
avg_total_exp <- hourly_counts[, .(
  hour_of_day               = "Total",
  avg_active_discussions    = mean(n_active_discussions, na.rm = TRUE),
  median_active_discussions = as.double(median(n_active_discussions, na.rm = TRUE)),
  min                       = as.double(min(n_active_discussions, na.rm = TRUE)),
  max                       = as.double(max(n_active_discussions, na.rm = TRUE)),
  SD                        = sd(n_active_discussions, na.rm = TRUE)
), by = .(exp_cat)]

# Combine — hour_of_day becomes character to accommodate "Total"
avg_by_hour_exp[, hour_of_day := as.character(hour_of_day)]
avg_by_hour_exp <- rbind(avg_by_hour_exp, avg_total_exp)[order(exp_cat, hour_of_day != "Total", hour_of_day)]


# Average active discussions by hour, weekday, and exp_cat
avg_by_hour_weekday_exp <- hourly_counts[, .(
  avg_active_discussions = mean(n_active_discussions, na.rm = TRUE)
), by = .(exp_cat, hour_of_day, weekday)][order(exp_cat, weekday, hour_of_day)]

#Totals only

avg_total_exp_only <- hourly_counts[, .(
  avg_active_discussions    = mean(n_active_discussions, na.rm = TRUE),
  median_active_discussions = as.double(median(n_active_discussions, na.rm = TRUE)),
  min                       = as.double(min(n_active_discussions, na.rm = TRUE)),
  max                       = as.double(max(n_active_discussions, na.rm = TRUE)),
  SD                        = sd(n_active_discussions, na.rm = TRUE)
), by = .(exp_cat)][order(exp_cat)]

fwrite(summary_table_combined, paste0(out_dir, "Final results 2026/chats per day per exp.csv"))
fwrite(avg_by_hour_exp, paste0(out_dir, "Final results 2026/chats per hour per exp.csv"))
