library(data.table)

source("scripts/00_paths.R")

##Open data

digivisits <- fread (f_digivisits_sameday)

setDT(digivisits)

digivisits[, .(
  n_unique_kasittelija = uniqueN(KASITTELIJA_TUNNISTE),
  n_unique_henkilo     = uniqueN(HENKILOTUNNUS_TUNNISTE)
)]

# Collapse to one record per discussion
digivisits <- digivisits[
  , .(KASITTELIJA_TUNNISTE   = first(KASITTELIJA_TUNNISTE),
      HENKILOTUNNUS_TUNNISTE = first(HENKILOTUNNUS_TUNNISTE),
      exp_cat                = first(exp_cat),
      exp                    = first(exp),
      DG_GROUP               = first(DG_GROUP),
      STATE_MESSAGE_RESPONSE_TIMES_MINUTES_AVERAGE = first(STATE_MESSAGE_RESPONSE_TIMES_MINUTES_AVERAGE),
      STATE_PATIENT_MESSAGE_RESPONSE_TIMES_MINUTES_AVERAGE = first(STATE_PATIENT_MESSAGE_RESPONSE_TIMES_MINUTES_AVERAGE)
  ),
  by = KESKUSTELU_TUNNISTE]

## ---- Supplementary Table 9: Average response times ----

breaks <- c(0, 5, 10, 15, 30, 60, 120, 240, Inf)
labels <- c("< 5", "5\u201310", "10\u201315", "15\u201330",
            "30\u201360", "60\u2013120", "120\u2013240", "240+")

# One value per patient and per nurse: the last one found
rt_pat <- digivisits[, .(rt = last(STATE_PATIENT_MESSAGE_RESPONSE_TIMES_MINUTES_AVERAGE)),
                     by = HENKILOTUNNUS_TUNNISTE]
rt_nur <- digivisits[, .(rt = last(STATE_MESSAGE_RESPONSE_TIMES_MINUTES_AVERAGE)),
                     by = KASITTELIJA_TUNNISTE]

# Check: exactly one row per person
rt_pat[, .N] == digivisits[, uniqueN(HENKILOTUNNUS_TUNNISTE)]
rt_nur[, .N] == digivisits[, uniqueN(KASITTELIJA_TUNNISTE)]

# Persons whose last value is missing (excluded from the table)
rt_pat[is.na(rt), .N]
rt_nur[is.na(rt), .N]

tab_pat <- table(cut(rt_pat[!is.na(rt), rt], breaks = breaks, labels = labels, right = FALSE))
tab_nur <- table(cut(rt_nur[!is.na(rt), rt], breaks = breaks, labels = labels, right = FALSE))

response_times <- data.table(
  `Response time (min)` = labels,
  `n patients`          = as.integer(tab_pat),
  `% patients`          = round(100 * as.numeric(prop.table(tab_pat)), 1),
  `n nurses`            = as.integer(tab_nur),
  `% nurses`            = round(100 * as.numeric(prop.table(tab_nur)), 1)
)

response_times <- rbind(
  response_times,
  data.table(`Response time (min)` = "Total",
             `n patients` = sum(tab_pat), `% patients` = 100,
             `n nurses`   = sum(tab_nur), `% nurses`   = 100)
)

response_times

fwrite(response_times, paste0(out_dir, "response_times.csv"))
