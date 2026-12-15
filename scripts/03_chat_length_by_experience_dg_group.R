####Diagnostic group analyses

source("R:/R/setup_libs.R")

library(data.table)

source("scripts/00_paths.R")

digivisits <- fread (f_digivisits_sameday)

setDT(digivisits)

###Disc lenght per dg group and exp


## treat missing DG_GROUP explicitly so it shows up
digivisits[DG_GROUP == "", DG_GROUP := "Other"]

## ------------------------------------------------------------------
## 1. Collapse to one record per discussion -------------------------
## ------------------------------------------------------------------
discussions <- digivisits[
  , .( KASITTELIJA_TUNNISTE = first(KASITTELIJA_TUNNISTE),
       exp_cat               = first(exp_cat),
       exp                  = first(exp),
       DG_GROUP              = first(DG_GROUP),
       mins_to_last          = first(mins_to_last)      # length of discussion
  ),
  by = KESKUSTELU_TUNNISTE]

## ------------------------------------------------------------------
## 2.  Summary by experience category *and* diagnostic group --------
## ------------------------------------------------------------------
by_cat_dg <- discussions[
  , .( n_visits = uniqueN(KESKUSTELU_TUNNISTE),
       mean_mins       = mean(mins_to_last,   na.rm = TRUE),
       median_mins     = median(mins_to_last, na.rm = TRUE),
       sd_mins         = sd(mins_to_last,     na.rm = TRUE)
  ),
  by = .(exp_cat, DG_GROUP)
][order(exp_cat, DG_GROUP)]

## ------------------------------------------------------------------
## 3.  "All experience" within each diagnostic group ----------------
## ------------------------------------------------------------------
overall_exp <- discussions[
  , .( exp_cat          = "All",
       n_visits = uniqueN(KESKUSTELU_TUNNISTE),
       mean_mins        = mean(mins_to_last,   na.rm = TRUE),
       median_mins      = median(mins_to_last, na.rm = TRUE),
       sd_mins          = sd(mins_to_last,     na.rm = TRUE)
  ),
  by = DG_GROUP]

## ------------------------------------------------------------------
## 4.  Grand total (all exp × all DG) -------------------------------
## ------------------------------------------------------------------
overall_all <- discussions[
  , .( exp_cat         = "All",
       DG_GROUP        = "All",
       n_visits = uniqueN(KESKUSTELU_TUNNISTE),
       mean_mins       = mean(mins_to_last,   na.rm = TRUE),
       median_mins     = median(mins_to_last, na.rm = TRUE),
       sd_mins         = sd(mins_to_last,     na.rm = TRUE)
  )]

## ------------------------------------------------------------------
## 5.  Final table and ordering -------------------------------------
## ------------------------------------------------------------------
result <- rbindlist(list(by_cat_dg, overall_exp, overall_all), use.names = TRUE, fill = TRUE)
setorder(result, exp_cat, DG_GROUP)   # sort however you like

result

##Blanking under 3 observations

num_col <- c("n_visits", "mean_mins",
             "median_mins", "sd_mins")

result_clean <- result[ n_visits < 3 & DG_GROUP != "All",
        (num_col) := lapply(.SD, function(x) NA_real_), .SDcols = num_col ]


###Saving results
fwrite(result_clean, paste0(out_dir, "Final results 2026 June/disc_lengths_byexp_dg_group.csv"))
