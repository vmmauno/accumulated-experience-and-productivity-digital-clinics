###Describing patients and visits characteristics
###Update Feb 2026
###Outcomes to be included as variables to the master table of digital clinic users:
###1. age
###2. gender
###3. rural (3), urban settlement (2), city (1) as home municipality
###6. has been acted on behalf of an another person in the digital clinic 1/0
###7. has a linked family member in the digital clinic


library(readr)
library(data.table)
library(dbplyr)
library(dplyr)
library(stringr)
library(lubridate)
library(tidyr)


source("scripts/00_paths.R")

digivisits_same_or_next_day <- fread(f_digivisits_samenext)
digipop_new <- fread(f_digipop_samenext)
digivisits_dgs <- fread(f_digivisits_dgs)
fkayntidigi <- fread(f_fkayntidigi)

setDT(digivisits_same_or_next_day)   
setDT(digipop_new)
setDT(digivisits_dgs)
setDT(fkayntidigi)


length(unique(digivisits_same_or_next_day$HENKILOTUNNUS_TUNNISTE)) ## 
length(unique(digivisits_same_or_next_day$KASITTELIJA_TUNNISTE)) ##
length(unique(digivisits_same_or_next_day$KESKUSTELU_TUNNISTE)) ##

###Taking lifecare data and filter

fkayntidigi_98 <- fkayntidigi[fkayntidigi$DIM_ERIKOISALA == 98, ]

orig_n    <- fkayntidigi           %>% distinct(HENKILOTUNNUS_HK)           %>% nrow()
kept_n    <- fkayntidigi           %>% filter(DIM_ERIKOISALA == 98) %>% 
  distinct(HENKILOTUNNUS_HK)           %>% nrow()
dropped_n <- orig_n - kept_n
dropped_n

length(unique(fkayntidigi_98$HENKILOTUNNUS_HK))

###Age, gender, acting behalf of another/has been acted on the behalf of

digipop_new[, IKA := as.numeric(IKA)]   # ensure numeric age

## 1. Age stats
age_stats <- digipop_new[, .(
  mean   = mean(IKA, na.rm = TRUE),
  median = median(IKA, na.rm = TRUE),
  q25    = quantile(IKA, 0.25, na.rm = TRUE),
  q75    = quantile(IKA, 0.75, na.rm = TRUE),
  sd     = sd(IKA, na.rm = TRUE)
)]

## 2. Gender distribution
gender_stats <- digipop_new[, .N, keyby = DIM_SUKUPUOLI][, 
                                                perc := 100 * N / sum(N)]

## 3 & 4. IS_AGENT and AGENT_PERSON_ID
total_n <- nrow(digipop_new)

agent_stats <- digipop_new[, {
  n_is_agent  <- sum(IS_AGENT != 0 & !is.na(IS_AGENT))
  n_agent_pid <- sum(AGENT_PERSON_ID != 0 & !is.na(AGENT_PERSON_ID))
  .( n_IS_AGENT          = n_is_agent,
     pct_IS_AGENT        = 100 * n_is_agent  / .N,
     n_AGENT_PERSON_ID   = n_agent_pid,
     pct_AGENT_PERSON_ID = 100 * n_agent_pid / .N )
}]

###Municipality

kunnat <- fread(f_kunnat)
setDT(kunnat)

digipop_new<- digipop_new%>% 
  mutate(
    KUNTALUOKITUS = case_when(
      DIM_KUNTA %in% c(398, 111, 91, 286, 837, 92, 109, 49, 179, 49, 167, 491, 405, 285, 853, 694, 106, 257, 297, 740, 245, 543, 638, 734, 905,
                       272, 858)           ~ 1L,   # Kaupunkimainen
      DIM_KUNTA %in% c(98, 560, 16, 505, 434, 927)            ~ 2L,   # Taajaan asuttu
      DIM_KUNTA %in% c(142, 316, 576, 81, 781, 504, 616)      ~ 3L,   # Maaseutumainen
      TRUE                                     ~ NA_integer_  # all others
    )
  )

n_missing_kuntaluokitus <- digipop_new %>% 
  filter(is.na(KUNTALUOKITUS)) %>%          # keep only the NA rows
  distinct(ID) %>%      # make sure each person is counted once
  nrow()                                    # how many unique persons?

n_missing_kuntaluokitus

tot <- nrow(digipop_new)

# counts and percentages, NA's kept
out <- digipop_new[ , .N, by = KUNTALUOKITUS          # 1st: frequency (.N)
][ , pct := round(100 * N / tot, 1) # 2nd: percentage
][order(KUNTALUOKITUS)]             # tidy ordering

out

fwrite(out, paste0(out_dir, "Final results 2026/living area.csv"))
fwrite(agent_stats, paste0(out_dir, "Final results 2026/agent_stats.csv"))
fwrite(gender_stats, paste0(out_dir, "Final results 2026/gender_stats.csv"))
fwrite(age_stats, paste0(out_dir, "Final results 2026/age_stats.csv"))
