getwd()
setwd('~/Downloads')

### LOADING ONION DATA 
onion_13 <- read.csv('onion_2013.csv')

onion_14_15 <- read.csv('2014-15_onion_daily.csv')


onion_16_17 <- read.csv('2016-17_onion_daily.csv')


onion_18_19<- read.csv('2018-19_onion_daily.csv')


onion_20_21<- read.csv('2020-21_onion_daily.csv')


onion_22_23<- read.csv('2022-23_onion_daily.csv')


#### LOAD TCPD DATA
tcpd<- read.csv('TCPD_AE_All_States_2026-4-23.csv')
tcpd<- tcpd %>% 
  filter (Year >= '2009')
write.csv(tcpd, "tcpd_2009.csv", row.names = FALSE)
check<- read.csv('tcpd_2009.csv')
table(tcpd_2009$year)

#### AVERAGING ONION PRICES FROM 2013 - 2023
library(dplyr)
library(lubridate)
library(stringr)

aggregate_onion_monthly <- function(df) {
  df <- df %>%
    mutate(
      Arrival_Date = as.Date(Arrival_Date, format = "%d/%m/%Y"),
      year     = year(Arrival_Date),
      month    = month(Arrival_Date),                  # numeric 1-12, matches TCPD's format
      State    = str_to_title(str_trim(State)),
      District = str_to_title(str_trim(District))        # fixes "kapurthala" -> "Kapurthala" automatically
    )
  
  df %>%
    group_by(State, District, year, month) %>%
    summarise(
      modal_price_avg = mean(Modal_Price, na.rm = TRUE),
      n_obs           = n(),        # how many mandi-day records fed into this average — worth eyeballing for thin districts
      .groups = "drop"
    )
}

onion_monthly <- bind_rows(
  aggregate_onion_monthly(onion_14_15),
  aggregate_onion_monthly(onion_16_17),
  aggregate_onion_monthly(onion_18_19),
  aggregate_onion_monthly(onion_20_21),
  aggregate_onion_monthly(onion_22_23)
)

write.csv(onion_monthly, "onion_monthly_district_2014_2023.csv", row.names = FALSE)

table(onion_monthly$year)

library(dplyr)
library(lubridate)
library(stringr)

onion_2013_raw <- read.csv("onion_2013.csv", stringsAsFactors = FALSE, check.names = FALSE)

aggregate_onion_2013 <- function(df) {
  df %>%
    rename(
      State       = `State Name`,
      District    = `District Name`,
      Modal_Price = `Modal Price (Rs./Quintal)`,
      RepDate     = `Reported Date`
    ) %>%
    mutate(
      Arrival_Date = dmy(RepDate),                 # parses "09 Feb 2006" style
      year  = year(Arrival_Date),
      month = month(Arrival_Date),
      State    = str_to_title(str_trim(State)),
      District = str_to_title(str_trim(District))
    ) %>%
    filter(year == 2013) %>%                        # keep ONLY 2013 (rest already in your file)
    group_by(State, District, year, month) %>%
    summarise(
      modal_price_avg = mean(Modal_Price, na.rm = TRUE),
      n_obs = n(),
      .groups = "drop"
    )
}

onion_2013_monthly <- aggregate_onion_2013(onion_2013_raw)
View(onion_2013_monthly)

# add it to your existing combined monthly object
onion_monthly <- bind_rows(onion_monthly, onion_2013_monthly)

#### CREATING YOY ONION SHOCK WRT TCPD ELECTION MONTHS

# Onion mandi price -> YoY pre-election window -> merge onto TCPD
# =============================================================
# Order of operations (this order matters):
#   1. Get the list of state-elections (state, year, month) from TCPD
#   2. For each state-election, average the onion price over an N-month
#      window ending the month BEFORE the election, and over the same
#      window one year earlier -> compute YoY % change per district
#   3. Merge that district-election YoY table onto the full TCPD panel
# =============================================================

library(dplyr)
library(stringr)
library(tidyr)

# ---- 0. Load ------------------------------------------------
setwd('~/Documents/Thesis LSE')
write.csv(onion_monthly,
          "~/Downloads/onion_monthly_district_2013_2023.csv",
          row.names = FALSE)
onion <- read.csv("onion_monthly_district_2013_2023.csv", stringsAsFactors = FALSE)
tcpd  <- read.csv("tcpd_2009 copy.csv", stringsAsFactors = FALSE)

prev<- read.csv('agmarknet_onion_full.csv')

WINDOW <- 6   # <-- primary window length in months. Re-run with 3 and 12 for robustness.

# ---- helper: continuous month index so "N months before" is just subtraction
# (this is what makes the calendar-year rollover work automatically)
midx <- function(year, month) year * 12 + (month - 1)

# ---- 1. Build the state-election list from TCPD -------------
# Keep only elections where the poll month is known (window is undefinable otherwise).
# One row per state-year.
elections <- tcpd %>%
  filter(!is.na(month)) %>%
  distinct(State_Name, Year, month) %>%
  group_by(State_Name, Year) %>%
  summarise(elec_month = first(month), .groups = "drop") %>%
  rename(elec_year = Year)

cat("Usable state-elections (month known):", nrow(elections), "\n")

# ---- 1b. Harmonise state names across the two datasets ------
# TCPD uses "Andhra_Pradesh"; onion data uses "Andhra And Nicobar"-style Title Case.
# Normalise both to lower, no underscores/spaces, for matching.
norm_state <- function(x) {
  x %>% str_replace_all("[_]", " ") %>% str_squish() %>% str_to_lower()
}
onion$state_key     <- norm_state(onion$State)
elections$state_key <- norm_state(elections$State_Name)
tcpd$state_key<- norm_state(tcpd$State_Name)

# --- state name crosswalk: standardise onion names to TCPD's ---
state_fix <- c(
  "chattisgarh"       = "chhattisgarh",
  "nct of delhi"      = "delhi",
  "jammu and kashmir" = "jammu & kashmir",
  "uttrakhand"        = "uttarakhand"
)

# apply to the onion state_key (recode any that match, leave others unchanged)
onion$state_key <- ifelse(onion$state_key %in% names(state_fix),
                          state_fix[onion$state_key],
                          onion$state_key)
# Quick check: which election states fail to match any onion state?
unmatched_states <- setdiff(unique(elections$state_key), unique(onion$state_key))
cat("\nElection states with NO onion-price match (will drop):\n")
print(unmatched_states)

unique(onion$state_key[grepl("pond|pud|sik", onion$state_key)])
# ---- 2. Compute YoY per district per election ---------------
# For each election, pull the district-month onion averages in:
#   pre-window  : [elec_index - WINDOW, elec_index - 1]      (months before election)
#   prior-window: same, shifted back 12 months
# then collapse each window to a district mean and take % change.

onion$oidx <- midx(onion$year, onion$month)

compute_one_election <- function(st_key, e_year, e_month) {
  e_idx <- midx(e_year, e_month)
  
  pre_lo  <- e_idx - WINDOW      # inclusive lower bound of pre-election window
  pre_hi  <- e_idx - 1           # month before the election
  pri_lo  <- pre_lo - 12
  pri_hi  <- pre_hi - 12
  
  d <- onion %>% filter(state_key == st_key)
  if (nrow(d) == 0) return(NULL)
  
  pre <- d %>% filter(oidx >= pre_lo, oidx <= pre_hi) %>%
    group_by(District) %>%
    summarise(pre_avg = mean(modal_price_avg, na.rm = TRUE),
              pre_nmonths = n(), .groups = "drop")
  
  pri <- d %>% filter(oidx >= pri_lo, oidx <= pri_hi) %>%
    group_by(District) %>%
    summarise(prior_avg = mean(modal_price_avg, na.rm = TRUE),
              prior_nmonths = n(), .groups = "drop")
  
  full_join(pre, pri, by = "District") %>%
    mutate(state_key = st_key, elec_year = e_year, elec_month = e_month,
           yoy_pct = (pre_avg - prior_avg) / prior_avg * 100)
}

yoy_list <- Map(compute_one_election,
                elections$state_key, elections$elec_year, elections$elec_month)
yoy <- bind_rows(yoy_list)

yoy <- yoy %>%
  mutate(n_months_pre     = tidyr::replace_na(n_months_pre, 0L),
         n_months_prior   = tidyr::replace_na(n_months_prior, 0L),
         windows_complete = (n_months_pre == WINDOW & n_months_prior == WINDOW))
sum(is.na(yoy$yoy_pct))

write.csv(yoy, "yoy_first.csv")
cat("\nDistrict-election YoY rows computed:", nrow(yoy), "\n")
cat("Rows with a usable (non-NA) YoY   :", sum(!is.na(yoy$yoy_pct)), "\n")
cat("NA YoY (window fell outside 2014-2023 price data, or thin coverage):",
    sum(is.na(yoy$yoy_pct)), "\n")

# build the completeness flag (fill month-count NAs first, then flag full windows)
yoy <- yoy %>%
  mutate(pre_nmonths   = tidyr::replace_na(pre_nmonths, 0L),
         prior_nmonths = tidyr::replace_na(prior_nmonths, 0L),
         full_window   = (pre_nmonths == WINDOW & prior_nmonths == WINDOW))

# --- diagnostic 1: usable YoY by election year ---
yoy %>%
  group_by(elec_year) %>%
  summarise(rows       = n(),
            usable     = sum(!is.na(yoy_pct)),
            pct_usable = round(sum(!is.na(yoy_pct)) / n() * 100)) %>%
  print(n = Inf)

# --- diagnostic 2: overall NA breakdown (pre-side vs prior-side) ---
yoy %>%
  summarise(total         = n(),
            usable        = sum(!is.na(yoy_pct)),
            pre_missing   = sum(is.na(pre_avg)),
            prior_missing = sum(is.na(prior_avg)))

# --- diagnostic 3: which elections still fail on the PRIOR side (the 2012 question) ---
yoy %>%
  filter(is.na(prior_avg)) %>%
  count(elec_year, elec_month) %>%
  print(n = Inf)

### RENAMING FOR EASIER ACCESS

yoy <- yoy %>%
  rename(
    price_pre        = pre_avg,        # avg modal price, 6mo before election
    n_months_pre     = pre_nmonths,    # how many of those 6 months had data
    price_prior      = prior_avg,      # avg modal price, same 6mo one year earlier
    n_months_prior   = prior_nmonths,  # how many of those 6 months had data
    yoy_price_pct    = yoy_pct,        # % change: (pre - prior)/prior * 100
    windows_complete = full_window     # TRUE only if both windows have all 6 months
  )



# ---- 3. Merge YoY onto the full TCPD constituency panel ------
# Normalise district names on both sides for the join.
norm_dist <- function(x) x %>% str_squish() %>% str_to_lower()

tcpd$state_key <- norm_state(tcpd$State_Name)
tcpd$dist_key  <- norm_dist(tcpd$District_Name)
yoy$dist_key   <- norm_dist(yoy$District)

unmatched_dist <- setdiff(unique(tcpd$dist_key), unique(yoy$dist_key))
cat("\nElection states with NO onion-price match (will drop):\n")
print(unmatched_dist)

merged <- tcpd %>%
  left_join(
    yoy %>% select(state_key, dist_key, elec_year, elec_month,
                   yoy_pct, pre_avg, prior_avg, full_window),
    by = c("state_key" = "state_key",
           "dist_key"  = "dist_key",
           "Year"      = "elec_year",
           "month"     = "elec_month")
  )

cat("\nTCPD rows:", nrow(tcpd),
    "| merged rows:", nrow(merged),
    "| with YoY attached:", sum(!is.na(merged$yoy_pct)), "\n")

# ---- 3b. Diagnose district-name mismatches ------------------
# Districts present in a matched state-election but with no onion price row.
matched_state_elecs <- yoy %>% distinct(state_key, elec_year)
unmatched_dists <- merged %>%
  semi_join(matched_state_elecs, by = c("state_key", "Year" = "elec_year")) %>%
  filter(is.na(yoy_pct), !is.na(District_Name)) %>%
  distinct(State_Name, District_Name, Year) %>%
  arrange(State_Name, Year, District_Name)

cat("\nDistrict-name mismatches to crosswalk (sample):\n")
print(head(unmatched_dists, 30))
cat("...total unmatched district-election cells:", nrow(unmatched_dists), "\n")

write.csv(unmatched_dists, "district_name_mismatches.csv", row.names = FALSE)
write.csv(merged, "tcpd_with_onion_yoy.csv", row.names = FALSE)
cat("\nWrote: tcpd_with_onion_yoy.csv  and  district_name_mismatches.csv\n")
######

########

### YOY FOR 3 AND 12 MONTH WINDOWS AS ROBUSTNESS CHECKS
# ---- compute YoY for alternative windows, return ONLY the yoy value ----
onion$oidx <- midx(onion$year, onion$month)
"oidx" %in% names(onion)   # should now be TRUE

compute_yoy_only <- function(st_key, e_year, e_month, win) {
  e_idx  <- midx(e_year, e_month)
  pre_lo <- e_idx - win;  pre_hi <- e_idx - 1
  pri_lo <- pre_lo - 12;  pri_hi <- pre_hi - 12
  
  d <- onion %>% filter(state_key == st_key)
  if (nrow(d) == 0) return(NULL)
  
  pre <- d %>% filter(oidx >= pre_lo, oidx <= pre_hi) %>%
    group_by(District) %>% summarise(pre = mean(modal_price_avg, na.rm = TRUE), .groups = "drop")
  pri <- d %>% filter(oidx >= pri_lo, oidx <= pri_hi) %>%
    group_by(District) %>% summarise(pri = mean(modal_price_avg, na.rm = TRUE), .groups = "drop")
  
  full_join(pre, pri, by = "District") %>%
    mutate(state_key = st_key, elec_year = e_year, elec_month = e_month,
           yoy = (pre - pri) / pri * 100) %>%
    select(state_key, District, elec_year, elec_month, yoy)
}

# build 3-month and 12-month versions
yoy_3  <- bind_rows(Map(function(s,y,m) compute_yoy_only(s,y,m,3),
                        elections$state_key, elections$elec_year, elections$elec_month)) %>%
  rename(yoy_price_pct_3m = yoy)

yoy_12 <- bind_rows(Map(function(s,y,m) compute_yoy_only(s,y,m,12),
                        elections$state_key, elections$elec_year, elections$elec_month)) %>%
  rename(yoy_price_pct_12m = yoy)

# ---- join onto your existing yoy (which has the 6-month version) ----
yoy <- yoy %>%
  left_join(yoy_3,  by = c("state_key","District","elec_year","elec_month")) %>%
  left_join(yoy_12, by = c("state_key","District","elec_year","elec_month"))

# sanity check: three price columns now present
yoy %>% select(District, elec_year, yoy_price_pct, yoy_price_pct_3m, yoy_price_pct_12m) %>% head()
#####. MERGING TCPD


library(dplyr)
library(stringr)

# ---- 3. Merge YoY onto the full TCPD constituency panel ------
norm_dist <- function(x) x %>% str_squish() %>% str_to_lower()

tcpd$state_key <- norm_state(tcpd$State_Name)   # you already have norm_state defined
tcpd$dist_key  <- norm_dist(tcpd$District_Name)
yoy$dist_key   <- norm_dist(yoy$District)

merged <- tcpd %>%
  left_join(
    yoy %>% select(state_key, dist_key, elec_year, elec_month,
                   yoy_price_pct, price_pre, price_prior, windows_complete),
    by = c("state_key" = "state_key",
           "dist_key"  = "dist_key",
           "Year"      = "elec_year",
           "month"     = "elec_month")
  )

cat("TCPD rows:", nrow(tcpd),
    "| merged rows:", nrow(merged),
    "| with YoY attached:", sum(!is.na(merged$yoy_price_pct)), "\n")

# ---- 3b. Diagnose district-name mismatches (for the crosswalk) ----
matched_state_elecs <- yoy %>% distinct(state_key, elec_year)

unmatched_dists <- merged %>%
  semi_join(matched_state_elecs, by = c("state_key", "Year" = "elec_year")) %>%
  filter(is.na(yoy_price_pct), !is.na(District_Name)) %>%
  distinct(State_Name, District_Name, Year) %>%
  arrange(State_Name, Year, District_Name)

cat("\nDistrict-name mismatches to crosswalk (sample):\n")
print(head(unmatched_dists, 30))
cat("...total unmatched district-election cells:", nrow(unmatched_dists), "\n")

write.csv(unmatched_dists, "district_name_mismatches.csv", row.names = FALSE)
write.csv(merged, "tcpd_with_onion_yoy.csv", row.names = FALSE)



###### checking what doesnt match

llibrary(dplyr)

onion_names <- yoy %>%
  filter(!is.na(yoy_price_pct)) %>%
  mutate(dist_key = norm_dist(District)) %>%
  distinct(state_key, dist_key)

tcpd_unmatched <- merged %>%
  filter(is.na(yoy_price_pct), !is.na(District_Name)) %>%
  distinct(state_key, dist_key = norm_dist(District_Name)) %>%
  semi_join(distinct(onion_names, state_key), by = "state_key")   # only matched states

# how many onion districts does each state offer to match against?
state_counts <- onion_names %>% count(state_key, name = "onion_dists")

tcpd_unmatched <- tcpd_unmatched %>% left_join(state_counts, by = "state_key")

cat("Total distinct unmatched:", nrow(tcpd_unmatched), "\n")
cat("In states WITH onion districts (fuzzy can try):",
    sum(!is.na(tcpd_unmatched$onion_dists)), "\n\n")

# per-state breakdown: unmatched TCPD districts vs onion districts available
tcpd_unmatched %>%
  count(state_key, name = "unmatched_tcpd") %>%
  left_join(state_counts, by = "state_key") %>%
  arrange(desc(unmatched_tcpd)) %>%
  print(n = Inf)

# option 2: base R, no n=Inf
tab <- tcpd_unmatched %>%
  count(state_key, name = "unmatched_tcpd") %>%
  left_join(state_counts, by = "state_key") %>%
  arrange(desc(unmatched_tcpd))

print(as.data.frame(tab))   # base data.frame prints all rows, no na.print issue


### FUZZY MATCHING
# =============================================================
# Fuzzy district matching: onion <-> TCPD
# Strategy: state must match EXACTLY; district matched by Jaro-Winkler
#           WITHIN each state (so same-named districts in different
#           states can never cross-match). Outputs a reviewable table.
# =============================================================

library(stringr)
library(stringdist)

# ---- 0. normalisers -----------------------------------------
norm_state <- function(x) x %>% str_replace_all("_", " ") %>% str_squish() %>% str_to_lower()
norm_dist  <- function(x) {
  x %>%
    str_squish() %>%
    str_to_lower() %>%
    str_replace_all("[^a-z ]", "") %>%   # strip digits/punctuation/parens
    str_squish()
}

# ---- 1. build the two distinct district lists ----------------
# onion side (only districts that actually have a usable YoY)
onion_d <- yoy %>%
  filter(!is.na(yoy_price_pct)) %>%
  transmute(state_key = norm_state(state_key),   # already normalised, harmless
            onion_dist_raw = District,
            dist_key = norm_dist(District)) %>%
  distinct(state_key, onion_dist_raw, dist_key)

# tcpd side (distinct districts in states that appear in onion)
tcpd_d <- tcpd %>%
  transmute(state_key = norm_state(State_Name),
            tcpd_dist_raw = District_Name,
            dist_key = norm_dist(District_Name)) %>%
  filter(!is.na(tcpd_dist_raw)) %>%
  distinct(state_key, tcpd_dist_raw, dist_key) %>%
  semi_join(distinct(onion_d, state_key), by = "state_key")  # only matchable states

# ---- 2. exact matches first ---------------------------------
exact <- tcpd_d %>%
  inner_join(onion_d, by = c("state_key", "dist_key")) %>%
  mutate(match_type = "exact", jw = 0)

cat("Exact district matches:", nrow(exact), "\n")

# ---- 3. fuzzy-match the leftovers, WITHIN state -------------
tcpd_left <- tcpd_d %>% anti_join(exact, by = c("state_key", "dist_key"))

fuzzy_one <- function(st, tcpd_key) {
  cand <- onion_d %>% filter(state_key == st)
  if (nrow(cand) == 0) return(tibble(onion_dist_raw = NA, onion_dist_key = NA, jw = NA_real_))
  d <- stringdist(tcpd_key, cand$dist_key, method = "jw")  # Jaro-Winkler: good for typos/short strings
  i <- which.min(d)
  tibble(onion_dist_raw = cand$onion_dist_raw[i],
         onion_dist_key = cand$dist_key[i],
         jw = d[i])
}

fuzzy <- tcpd_left %>%
  rowwise() %>%
  mutate(best = list(fuzzy_one(state_key, dist_key))) %>%
  ungroup() %>%
  tidyr::unnest(best) %>%
  mutate(match_type = case_when(
    jw <= 0.10 ~ "fuzzy_strong",   # almost certainly same district
    jw <= 0.20 ~ "fuzzy_review",   # plausible, eyeball it
    TRUE       ~ "no_good_match"   # probably genuine no-coverage; do NOT force
  )) %>%
  arrange(state_key, jw)

cat("\nFuzzy tier counts:\n")
print(table(fuzzy$match_type))

# ---- 4. write reviewable crosswalk --------------------------
# columns: state, TCPD name, suggested onion name, JW distance, tier
crosswalk_review <- fuzzy %>%
  transmute(state_key,
            tcpd_district  = tcpd_dist_raw,
            onion_suggested = onion_dist_raw,
            jw_distance    = round(jw, 3),
            match_type)

write.csv(crosswalk_review, "crosswalk_to_review.csv", row.names = FALSE)
cat("\nWrote crosswalk_to_review.csv --",
    nrow(crosswalk_review), "rows to eyeball.\n")

# quick look at the borderline ones (the only ones needing human eyes)
cat("\n--- fuzzy_review tier (check these by hand) ---\n")
print(as.data.frame(crosswalk_review %>% filter(match_type == "fuzzy_review")))

cat("\n--- sample of no_good_match (likely genuine no-coverage, will drop) ---\n")
print(as.data.frame(crosswalk_review %>% filter(match_type == "no_good_match") %>% head(20)))

####### 

#########

library(dplyr); library(stringr); library(stringdist)

norm_state <- function(x) x %>% str_replace_all("_"," ") %>% str_squish() %>% str_to_lower()
norm_dist  <- function(x) x %>% str_squish() %>% str_to_lower() %>%
  str_replace_all("\\(.*\\)","") %>% str_replace_all("[^a-z ]","") %>% str_squish()

# ONE clean key per district per state, both sides
onion_keys <- yoy %>%
  filter(!is.na(yoy_price_pct)) %>%
  transmute(state_key = norm_state(state_key), onion_key = norm_dist(District)) %>%
  distinct(state_key, onion_key)                     # <-- distinct on KEY only

tcpd_keys <- tcpd %>%
  transmute(state_key = norm_state(State_Name), tcpd_key = norm_dist(District_Name)) %>%
  filter(!is.na(tcpd_key), tcpd_key != "") %>%
  distinct(state_key, tcpd_key) %>%                  # <-- distinct on KEY only
  semi_join(distinct(onion_keys, state_key), by = "state_key")

# exact first (now catches everything that truly matches on key)
exact <- tcpd_keys %>% inner_join(onion_keys, by = c("state_key","tcpd_key"="onion_key")) %>%
  mutate(onion_key = tcpd_key, jw = 0, match_type = "exact")
cat("exact:", nrow(exact), "\n")

# fuzzy only the genuine leftovers, within state
left <- tcpd_keys %>% anti_join(exact, by = c("state_key","tcpd_key"))
fuzzy_one <- function(st, key) {
  cand <- onion_keys$onion_key[onion_keys$state_key == st]
  if (!length(cand)) return(tibble(onion_key=NA, jw=NA_real_))
  d <- stringdist(key, cand, method="jw"); i <- which.min(d)
  tibble(onion_key = cand[i], jw = d[i])
}
fuzzy <- left %>% rowwise() %>% mutate(b=list(fuzzy_one(state_key,tcpd_key))) %>%
  ungroup() %>% tidyr::unnest(b) %>%
  mutate(match_type = case_when(jw<=0.10~"fuzzy_strong", jw<=0.18~"fuzzy_review", TRUE~"no_good_match")) %>%
  arrange(state_key, jw)

cat("\n"); print(table(fuzzy$match_type))

review <- bind_rows(exact, fuzzy) %>%
  select(state_key, tcpd_key, onion_key, jw, match_type) %>%
  arrange(state_key, match_type, jw)
write.csv(review, "crosswalk_v3.csv", row.names = FALSE)
print(as.data.frame(subset(review, match_type=="fuzzy_review")))


# accept the safe tiers automatically
crosswalk <- review %>%
  filter(match_type %in% c("exact", "fuzzy_strong")) %>%
  select(state_key, tcpd_key, onion_key)

# eyeball the review tier — keep the good ones, drop the rest
review %>% filter(match_type == "fuzzy_review") %>%
  select(state_key, tcpd_key, onion_key, jw) %>%
  as.data.frame() %>% print()



#### FINAL MERGE??

library(dplyr); library(stringr)

# ---- confirmed crosswalk: exact + fuzzy_strong (jw <= 0.10) only ----
crosswalk <- review %>%
  filter(match_type %in% c("exact", "fuzzy_strong")) %>%   # jw<=0.10 auto-accepted
  select(state_key, tcpd_key, onion_key) %>%
  distinct()

cat("crosswalk pairs accepted:", nrow(crosswalk), "\n")

# ---- relabel TCPD district keys to their onion equivalent ----
tcpd2 <- tcpd %>%
  mutate(state_key = norm_state(State_Name),
         tcpd_key  = norm_dist(District_Name)) %>%
  left_join(crosswalk, by = c("state_key", "tcpd_key")) %>%
  mutate(match_key = coalesce(onion_key, tcpd_key))   # crosswalked name where it exists, else self

# ---- fuzzy/final merge: YoY left-joined onto TCPD ----
onion_join <- yoy %>%
  filter(!is.na(yoy_price_pct)) %>%
  mutate(state_key = norm_state(state_key),
         match_key = norm_dist(District)) %>%
  select(state_key, match_key, elec_year, elec_month,
         yoy_price_pct, price_pre, price_prior, windows_complete)

final <- tcpd2 %>%
  left_join(onion_join,
            by = c("state_key"  = "state_key",
                   "match_key"  = "match_key",
                   "Year"       = "elec_year",
                   "month"      = "elec_month"))
yoy %>%
  select(yoy_price_pct, yoy_price_pct_3m, yoy_price_pct_12m) %>%
  summary()
cat("TCPD rows:", nrow(final),
    "| with YoY attached:", sum(!is.na(final$yoy_price_pct)), "\n")

write.csv(final, "tcpd_with_onion_yoy_FINAL.csv", row.names = FALSE)

review %>%
  filter(match_type == "fuzzy_review") %>%
  select(state_key, tcpd_key, onion_key, jw) %>%
  arrange(jw) %>%
  as.data.frame() %>%
  print()



####

library(dplyr); library(stringr); library(stringdist)

norm_state <- function(x) x %>% str_replace_all("_"," ") %>% str_squish() %>% str_to_lower()
norm_dist  <- function(x) x %>% str_squish() %>% str_to_lower() %>%
  str_replace_all("\\(.*\\)","") %>% str_replace_all("[^a-z ]","") %>% str_squish()

# ============================================================
# STEP 1: FULL side-by-side of ALL districts, both sources
# ============================================================
# distinct districts on each side (keep raw + key)
onion_all <- onion %>%                       # using the full onion object (all years)
  transmute(state_key = norm_state(State),
            onion_raw = District,
            onion_key = norm_dist(District)) %>%
  distinct(state_key, onion_raw, onion_key)

tcpd_all <- tcpd %>%
  transmute(state_key = norm_state(State_Name),
            tcpd_raw  = District_Name,
            tcpd_key  = norm_dist(District_Name),
            Year) %>%
  filter(!is.na(tcpd_raw), tcpd_key != "") %>%
  distinct(state_key, tcpd_raw, tcpd_key, Year)

# for every TCPD district, find its nearest onion district WITHIN state + score
nearest_onion <- function(st, key) {
  cand <- onion_all %>% filter(state_key == st)
  if (nrow(cand) == 0) return(tibble(onion_raw = NA, onion_key = NA, jw = NA_real_))
  d <- stringdist(key, cand$onion_key, method = "jw"); i <- which.min(d)
  tibble(onion_raw = cand$onion_raw[i], onion_key = cand$onion_key[i], jw = d[i])
}

side_by_side_full <- tcpd_all %>%
  distinct(state_key, tcpd_raw, tcpd_key) %>%          # one row per district (drop Year for matching)
  rowwise() %>%
  mutate(m = list(nearest_onion(state_key, tcpd_key))) %>%
  ungroup() %>% tidyr::unnest(m) %>%
  mutate(status = case_when(
    jw == 0    ~ "exact",
    jw <= 0.10 ~ "strong",
    jw <= 0.18 ~ "review",
    TRUE       ~ "no_match")) %>%
  arrange(state_key, jw) %>%
  # put the two names dead next to each other
  select(state_key, tcpd_raw, tcpd_key, onion_raw, onion_key, jw, status)

write.csv(side_by_side_full, "side_by_side_ALL.csv", row.names = FALSE)
cat("FULL side-by-side written. Status counts:\n")
print(table(side_by_side_full$status))

# ============================================================
# STEP 2: restrict to the 2013–2023 election window
# ============================================================
# which districts actually appear at a 2013-2023 ELECTION (from yoy, which is election-based)
elec_districts <- yoy %>%
  filter(elec_year >= 2013, elec_year <= 2023) %>%
  transmute(state_key = norm_state(state_key),
            onion_key = norm_dist(District)) %>%
  distinct()

# TCPD districts present in the 2013-2023 panel
tcpd_1323 <- tcpd %>%
  filter(Year >= 2013, Year <= 2023) %>%
  transmute(state_key = norm_state(State_Name),
            tcpd_raw  = District_Name,
            tcpd_key  = norm_dist(District_Name)) %>%
  filter(!is.na(tcpd_raw), tcpd_key != "") %>%
  distinct()

side_by_side_1323 <- side_by_side_full %>%
  semi_join(tcpd_1323, by = c("state_key","tcpd_key"))   # keep only districts in the 2013-23 window

write.csv(side_by_side_1323, "side_by_side_2013_2023.csv", row.names = FALSE)
cat("\n2013-2023 side-by-side written. Status counts:\n")
print(table(side_by_side_1323$status))

# show the review-tier ones (the borderline calls you decide)
cat("\n--- REVIEW tier (borderline, decide keep/drop) ---\n")
print(as.data.frame(side_by_side_1323 %>% filter(status == "review") %>%
                      select(state_key, tcpd_raw, onion_raw, jw)))


########### FINAL MERGE
###############

# =============================================================
# FINAL: build JW district crosswalk (with corrections) and merge
#        onion YoY onto TCPD.  Match requires:
#        state  +  district  +  election YEAR  +  election MONTH
# =============================================================
library(dplyr); library(stringr); library(stringdist); library(tidyr)

norm_state <- function(x) x %>% str_replace_all("_"," ") %>% str_squish() %>% str_to_lower()
norm_dist  <- function(x) x %>% str_squish() %>% str_to_lower() %>%
  str_replace_all("\\(.*\\)","") %>% str_replace_all("[^a-z ]","") %>% str_squish()
dir_word   <- function(x) str_extract(x, "east|west|north|south")

# ---- distinct district keys, each side (one row per district) ----
onion_keys <- yoy %>%
  filter(!is.na(yoy_price_pct)) %>%
  transmute(state_key = norm_state(state_key), onion_key = norm_dist(District)) %>%
  distinct(state_key, onion_key)

tcpd_keys <- tcpd %>%
  transmute(state_key = norm_state(State_Name), tcpd_key = norm_dist(District_Name)) %>%
  filter(!is.na(tcpd_key), tcpd_key != "") %>%
  distinct(state_key, tcpd_key) %>%
  semi_join(distinct(onion_keys, state_key), by = "state_key")

# ---- nearest onion district within state, by Jaro-Winkler ----
nearest <- function(st, key) {
  cand <- onion_keys$onion_key[onion_keys$state_key == st]
  if (!length(cand)) return(tibble(onion_key = NA_character_, jw = NA_real_))
  d <- stringdist(key, cand, method = "jw"); i <- which.min(d)
  tibble(onion_key = cand[i], jw = d[i])
}

matches <- tcpd_keys %>%
  rowwise() %>%
  mutate(m = list(nearest(state_key, tcpd_key))) %>%
  ungroup() %>% unnest(m)

# ---- CORRECTIONS ---------------------------------------------
# (a) direction-conflict rule: if TCPD and onion names carry DIFFERENT
#     direction words (east/west/north/south), it's a false match -> reject
matches <- matches %>%
  mutate(dir_conflict = !is.na(dir_word(tcpd_key)) & !is.na(dir_word(onion_key)) &
           dir_word(tcpd_key) != dir_word(onion_key))

dir_word  <- function(x) str_extract(x, "east|west|north|south")
core_word <- function(x) str_extract(str_squish(str_remove_all(x, "east|west|north|south|hills|district")), "^\\S+")

nearest <- function(st, key) {
  cand <- onion_keys$onion_key[onion_keys$state_key == st]
  if (!length(cand)) return(tibble(onion_key = NA_character_, jw = NA_real_))
  if (!is.na(dir_word(key))) {                        # directional district: match dir + core
    keep <- dir_word(cand) %in% dir_word(key) & core_word(cand) %in% core_word(key)
    if (!any(keep)) return(tibble(onion_key = NA_character_, jw = NA_real_))
    cand <- cand[keep]
  }
  d <- stringdist(key, cand, method = "jw"); i <- which.min(d)
  tibble(onion_key = cand[i], jw = d[i])
}

# rebuild matches with the new function
matches <- tcpd_keys %>%
  rowwise() %>% mutate(m = list(nearest(state_key, tcpd_key))) %>%
  ungroup() %>% unnest(m)

# CHECK TABLE — worst matches first
matches %>% arrange(desc(jw)) %>% as.data.frame() %>% print()

onion_monthly %>%
  filter(str_to_lower(State) == "meghalaya") %>%
  distinct(District) %>%
  arrange(District) %>%
  print()
matches %>% filter(state_key == "meghalaya") %>% arrange(tcpd_key) %>% as.data.frame()

# (b) confirmed manual drops (verified: no real onion counterpart)
manual_drops <- tribble(
  ~state_key,   ~tcpd_key,
  "rajasthan",  "dholpur",
  "assam",      "gossaigaon",
  "karnataka",  "ramanagara"
  # add more here if you confirm others
)

# ---- accept rule: jw <= 0.18, not a direction conflict, not a manual drop
crosswalk <- matches %>%
  anti_join(manual_drops, by = c("state_key","tcpd_key")) %>%
  filter(jw <= 0.18) %>%
  select(state_key, tcpd_key, onion_key) %>%
  distinct()

cat("Accepted crosswalk pairs:", nrow(crosswalk), "\n")

# ---- relabel TCPD district -> onion equivalent ----
tcpd2 <- tcpd %>%
  mutate(state_key = norm_state(State_Name),
         tcpd_key  = norm_dist(District_Name)) %>%
  left_join(crosswalk, by = c("state_key","tcpd_key")) %>%
  mutate(match_key = coalesce(onion_key, tcpd_key))   # crosswalked where matched, else self

# ---- onion side for the join ----
onion_join <- yoy %>%
  filter(!is.na(yoy_price_pct)) %>%
  mutate(state_key = norm_state(state_key),
         match_key = norm_dist(District)) %>%
  select(state_key, match_key, elec_year, elec_month,
         yoy_price_pct, price_pre, price_prior, windows_complete)

# ---- THE MERGE: state + district + YEAR + MONTH all must match ----
final <- tcpd2 %>%
  filter(Year >= 2013, Year <= 2023) %>%
  left_join(onion_join,
            by = c("state_key" = "state_key",
                   "match_key" = "match_key",
                   "Year"      = "elec_year",
                   "month"     = "elec_month")) %>%
  relocate(State_Name, District_Name, tcpd_key, match_key,
           Year, month, yoy_price_pct, .after = 1)

cat("2013-2023 TCPD rows:", nrow(final),
    "| with YoY attached:", sum(!is.na(final$yoy_price_pct)), "\n")

write.csv(final, "tcpd_with_onion_yoy_FINAL.csv", row.names = FALSE)


## false positive check?
crosswalk %>%
  left_join(matches %>% select(state_key, tcpd_key, jw), by = c("state_key","tcpd_key")) %>%
  filter(jw > 0.02) %>%              # skip near-exact; those are safe
  arrange(desc(jw)) %>%
  as.data.frame() %>% print()


## false negative ?
onion_join %>%
  distinct(state_key, match_key) %>%
  anti_join(crosswalk, by = c("state_key", "match_key" = "onion_key")) %>%
  arrange(state_key, match_key) %>%
  as.data.frame() %>% print()

## 3rd check
final_check <- final%>% filter(!is.na(yoy_price_pct)) %>%
  distinct(State_Name, District_Name, Year, month) %>%
  count(State_Name, sort = TRUE) %>% as.data.frame() %>% print()

library(stringr)
onion_monthly %>%
  filter(!is.na(District),
         str_detect(str_to_lower(District), "kanpur|bardhaman")) %>%
  distinct(District) %>% print()
tcpd %>% filter(str_detect(str_to_lower(District_Name), "kanpur")) %>%
  mutate(k = norm_dist(District_Name)) %>% distinct(District_Name, k)
yoy %>% mutate(k = norm_dist(District)) %>% distinct(District, k) %>%
  filter(str_detect(k, "medinipur|mangalore|garhwal"))

exists("matches"); exists("yoy"); exists("tcpd"); exists("norm_dist"); exists("norm_state")



####### final merge hopefully!!

library(dplyr); library(stringr); library(tidyr)

# ---- JW crosswalk ----
crosswalk_jw <- matches %>%
  filter(jw <= 0.18) %>%
  select(state_key, tcpd_key, onion_key) %>%
  distinct()

# ---- hand-audited corrections (override JW) ----
manual_matches <- tribble(
  ~state_key,      ~tcpd_key,                          ~onion_key,
  "karnataka",     "dakshina kannada",                 "mangalore",
  "punjab",        "rupnagar",                         "ropar",
  "uttar pradesh", "chhatrapathi shahuji maharaj gar", "amethi",
  "uttar pradesh", "faizabad",                         "ayodhya",
  "uttar pradesh", "sant ravidas nagar",               "bhadohi",
  "uttar pradesh", "mahamaya nagar",                   "hathras",
  "uttar pradesh", "kanpur nagar",                     "kanpur",
  "uttar pradesh", "kanpur grameen",                   "kanpur dehat",
  "uttar pradesh", "kanshiram nagar",                  "kasganj",
  "uttar pradesh", "allahabad",                        "prayagraj",
  "uttar pradesh", "bheem nagar",                      "sambhal",
  "uttar pradesh", "prabuddha nagar",                  "shamli",
  "uttarakhand",   "pauri garhwal",                    "garhwal",
  # Medinipur: map to the direction-preserving keys we create below
  "west bengal",   "purba medinipur",                  "medinipur e",
  "west bengal",   "paschim medinipur",                "medinipur w"
)

manual_drops <- tribble(
  ~state_key,      ~tcpd_key,
  "uttar pradesh", "sultanpur",
  "uttar pradesh", "ghazipur",
  "chhattisgarh",  "bijapur",
  "gujarat",       "sabarkantha",
  "rajasthan",     "dholpur",
  "assam",         "gossaigaon",
  "karnataka",     "ramanagara"
)

crosswalk <- crosswalk_jw %>%
  anti_join(manual_drops,   by = c("state_key","tcpd_key")) %>%
  anti_join(manual_matches, by = c("state_key","tcpd_key")) %>%
  bind_rows(manual_matches) %>%
  distinct()

cat("Final crosswalk pairs:", nrow(crosswalk), "\n")

# ---- TCPD side ----
tcpd2 <- tcpd %>%
  mutate(state_key = norm_state(State_Name),
         tcpd_key  = norm_dist(District_Name)) %>%
  left_join(crosswalk, by = c("state_key","tcpd_key")) %>%
  mutate(match_key = coalesce(onion_key, tcpd_key))

# ---- onion side, WITH Medinipur E/W preserved before norm_dist flattens them ----
onion_join <- yoy %>%
  filter(!is.na(yoy_price_pct)) %>%
  mutate(
    state_key = norm_state(state_key),
    match_key = norm_dist(District),
    # preserve E/W that norm_dist would otherwise collapse to "medinipur"
    match_key = case_when(
      str_detect(str_to_lower(District), "medinipur\\(e") ~ "medinipur e",
      str_detect(str_to_lower(District), "medinipur\\(w") ~ "medinipur w",
      TRUE ~ match_key
    )
  ) %>%
  select(state_key, match_key, elec_year, elec_month,
         yoy_price_pct, price_pre, price_prior, windows_complete)

# ---- merge: state + district + YEAR + MONTH ----

### fixed version, ignore the next version.
final <- tcpd2 %>%
  filter(Year <= 2023) %>%                     # keep the upper bound only; pre-2013 stays for lags
  left_join(onion_join,
            by = c("state_key" = "state_key",
                   "match_key" = "match_key",
                   "Year"      = "elec_year",
                   "month"     = "elec_month")) %>%
  relocate(State_Name, District_Name, tcpd_key, match_key,
           Year, month, yoy_price_pct, .after = 1)
#### 
final <- tcpd2 %>%
  filter(Year >= 2013, Year <= 2023) %>%
  left_join(onion_join,
            by = c("state_key" = "state_key",
                   "match_key" = "match_key",
                   "Year"      = "elec_year",
                   "month"     = "elec_month")) %>%
  relocate(State_Name, District_Name, tcpd_key, match_key,
           Year, month, yoy_price_pct, .after = 1)

cat("with YoY attached:", sum(!is.na(final$yoy_price_pct)), "\n")
write.csv(final, "tcpd_with_onion_yoy_FINAL.csv", row.names = FALSE)

dim(onion)                            # should be your ~38K monthly rows
c("year","month","oidx","state_key","District","modal_price_avg") %in% names(onion)
nrow(tcpd)                            # unchanged from load

##### SIMPLE REGRESSION 1 OLS
library(fixest)
library(dplyr)

# ============================================================
# constituency identifier = State + Constituency_Name + Constituency_No
# election                = Year   (main elections only: Poll_No == 0)
# incumbent party         = winner (Position==1) of the PREVIOUS election
# DV                      = that party's vote share THIS election (0 if it didn't recontest)
# ============================================================

main <- final %>% filter(Poll_No == 0)   # drop by-elections

# ---- winner (incumbent-defining) per constituency-election ----
winners <- main %>%
  filter(Position == 1) %>%
  transmute(State_Name, Constituency_Name, Constituency_No, Year,
            winner_party = Party,
            winner_vs    = Vote_Share_Percentage,
            turnout      = Turnout_Percentage,
            margin       = Margin_Percentage) %>%
  distinct()

# in the winners block, ALSO pull ENOP for that election:
winners <- main %>%
  filter(Position == 1) %>%
  transmute(State_Name, Constituency_Name, Constituency_No, Year,
            winner_party = Party,
            winner_vs    = Vote_Share_Percentage,
            turnout      = Turnout_Percentage,
            margin       = Margin_Percentage,
            enop         = ENOP) %>%          # <-- add this
  distinct()



# ---- total vote share of EACH party per constituency-election ----
# (sum across a party's candidates so IND/multi-candidate parties aggregate correctly)
party_vs <- main %>%
  group_by(State_Name, Constituency_Name, Constituency_No, Year, Party) %>%
  summarise(party_vs = sum(Vote_Share_Percentage, na.rm = TRUE), .groups = "drop")

# ---- constituency-election level frame with election-level attributes ----
ce <- main %>%
  distinct(State_Name, Constituency_Name, Constituency_No, Year, month,
           District_Name, Constituency_Type, Electors, yoy_price_pct) %>%
  # collapse any within-key duplication of these attributes to one row
  group_by(State_Name, Constituency_Name, Constituency_No, Year) %>%
  summarise(month = first(month), District_Name = first(District_Name),
            reserved = as.integer(first(Constituency_Type) %in% c("SC","ST")),
            Electors = first(Electors),
            yoy_price_pct = first(yoy_price_pct), .groups = "drop")

# ---- attach THIS election's winner (needed to define next election's incumbent) ----
ce <- ce %>%
  left_join(winners, by = c("State_Name","Constituency_Name","Constituency_No","Year"))

# ---- lag within constituency (ordered by Year) to get PREVIOUS election ----
ce <- ce %>%
  arrange(State_Name, Constituency_Name, Constituency_No, Year) %>%
  group_by(State_Name, Constituency_Name, Constituency_No) %>%
  mutate(incumbent_party  = lag(winner_party),   # who won last time
         lag_incumbent_vs = lag(winner_vs),      # their vs last time  (t-1 control)
         lag_turnout      = lag(turnout),        # turnout last time   (t-1 control)
         lag_margin       = lag(margin)) %>%     # margin last time    (t-1 control)
  ungroup()

# in the lag step, ALSO lag enop:
ce <- ce %>%
  arrange(State_Name, Constituency_Name, Constituency_No, Year) %>%
  group_by(State_Name, Constituency_Name, Constituency_No) %>%
  mutate(incumbent_party  = lag(winner_party),   ## who won last time
         lag_incumbent_vs = lag(winner_vs),     ## vs last time
         lag_turnout      = lag(turnout),       ## turnout last time
         lag_margin       = lag(margin),        ## margin last time
         lag_enop         = lag(enop)) %>%      # enop last time
  ungroup()


# ---- DV: incumbent party's vote share THIS election (0 if didn't recontest) ----
ce <- ce %>%
  left_join(party_vs,
            by = c("State_Name","Constituency_Name","Constituency_No","Year",
                   "incumbent_party" = "Party")) %>%
  mutate(incumbent_voteshare = ifelse(is.na(party_vs) & !is.na(incumbent_party),
                                      0, party_vs))

# ---- regression: J&S Model 4 analogue ----
reg <- ce %>%
  filter(!is.na(yoy_price_pct), !is.na(incumbent_voteshare), !is.na(lag_incumbent_vs)) %>%
  mutate(state = factor(State_Name))
reg <- ce %>%
  filter(!is.na(yoy_price_pct),        # analysis = elections WITH onion data (2013+)
         !is.na(lag_incumbent_vs)) %>% # must have a valid t-1 lag
  mutate(state = factor(State_Name))
cat("N constituency-elections in regression:", nrow(reg), "\n")

m4 <- feols(
  incumbent_voteshare ~ yoy_price_pct +
    lag_incumbent_vs + Electors + lag_turnout + lag_margin
  | state^Year + reserved,
  cluster = ~ District_Name,
  data = reg
)
summary(m4)
library(fixest)
etable(m4)                          # console output
etable(m4, tex = TRUE)              # LaTeX for your thesis

# margin as moderator (smaller margin = more competitive)
m_margin <- feols(
  incumbent_voteshare ~ yoy_price_pct * lag_margin +
    lag_incumbent_vs + Electors + lag_turnout
  | state^Year + reserved,
  cluster = ~ District_Name, data = reg)

# ENOP as alternative moderator
m_enop <- feols(
  incumbent_voteshare ~ yoy_price_pct * lag_enop +
    lag_incumbent_vs + Electors + lag_turnout
  | state^Year + reserved,
  cluster = ~ District_Name, data = reg)

etable(m_margin, m_enop)

sort(unique(tcpd$Year))    # the raw source
sort(unique(tcpd2$Year))   # after the crosswalk relabel step

nobs(m4)                              # total N
summary(reg$lag_margin)               # distribution of margin — how many close races?
sum(abs(reg$lag_margin) < 5, na.rm=TRUE)  # roughly how many seats within 5pp margin

library(fixest); library(marginaleffects)

library(dplyr); library(fixest)

# ---- centre-state alignment (on the rebuilt reg) ----
reg <- reg %>%
  mutate(
    centre_party = ifelse(Year < 2014 | (Year == 2014 & month <= 5), "INC", "BJP"),
    aligned = case_when(
      is.na(incumbent_party)          ~ NA_real_,
      incumbent_party == centre_party ~ 1,
      TRUE                            ~ 0
    )
  )

# ---- VERIFY before trusting it ----
table(reg$Year, reg$centre_party)          # should now show INC for 2013/early-2014, BJP after
table(reg$aligned, useNA = "ifany")        # should be a mix of 0s and 1s, not all one value

# alignment main + interaction with price
m_align <- feols(
  incumbent_voteshare ~ yoy_price_pct * aligned +
    lag_incumbent_vs + Electors + lag_turnout + lag_margin
  | state^Year + reserved,
  cluster = ~ District_Name, data = reg)

# alignment AND margin both as moderators
m_align_margin <- feols(
  incumbent_voteshare ~ yoy_price_pct * aligned + yoy_price_pct * lag_margin +
    lag_incumbent_vs + Electors + lag_turnout
  | state^Year + reserved,
  cluster = ~ District_Name, data = reg)

etable(m_align, m_align_margin)


library(fixest)

# make sure alignment is coded on the current reg first (if not already):
reg <- reg %>%
  mutate(
    centre_party = ifelse(Year < 2014 | (Year == 2014 & month <= 5), "INC", "BJP"),
    aligned = case_when(
      is.na(incumbent_party)          ~ NA_real_,
      incumbent_party == centre_party ~ 1,
      TRUE                            ~ 0
    )
  )

# margin interaction, alignment as CONTROL
m_margin <- feols(
  incumbent_voteshare ~ yoy_price_pct * lag_margin +                              # <-- control, not interacted
    lag_incumbent_vs + Electors + lag_turnout
  | state^Year + reserved + aligned,
  cluster = ~ District_Name, data = reg)

# ENOP interaction, alignment as control
m_enop <- feols(
  incumbent_voteshare ~ yoy_price_pct * lag_enop +
    lag_incumbent_vs + Electors + lag_turnout
  | state^Year + reserved + aligned,
  cluster = ~ District_Name, data = reg)

etable(m_margin, m_enop)

m_int <- feols(
  incumbent_voteshare ~ yoy_price_pct * lag_margin +
    lag_incumbent_vs + Electors + lag_turnout
  | state^Year + reserved,
  cluster = ~ District_Name, data = reg)
install.packages("marginaleffects")   # only once
library(marginaleffects)

# marginal effect of price at different margin levels (competitive -> safe)
slopes(m_add, variables = "yoy_price_pct",
       newdata = datagrid(lag_margin = c(2, 5, 10, 20, 40)))


b  <- coef(m_add)
V  <- vcov(m_add)   # already district-clustered, since the model was

b_price <- b["yoy_price_pct"]
b_int   <- b["yoy_price_pct:lag_margin"]

margins <- c(2, 5, 10, 20, 40)
me   <- b_price + b_int * margins                         # marginal effect of price at each margin
se   <- sqrt(V["yoy_price_pct","yoy_price_pct"] +
               margins^2 * V["yoy_price_pct:lag_margin","yoy_price_pct:lag_margin"] +
               2 * margins * V["yoy_price_pct","yoy_price_pct:lag_margin"])
t    <- me / se

data.frame(lag_margin = margins,
           effect = round(me, 4),
           se     = round(se, 4),
           t      = round(t, 2),
           p      = round(2 * pnorm(-abs(t)), 3))

# 1. less aggressive FE — does anything emerge without state^Year absorbing everything?
m_add <- feols(incumbent_voteshare ~ yoy_price_pct * lag_margin +
                 lag_incumbent_vs + Electors + lag_turnout | state + Year + reserved,
               cluster = ~ District_Name, data = reg)
summary(m_add)

# price effect estimated ONLY within genuinely close races
reg_close <- reg %>% filter(abs(lag_margin) < 5)   # 571 seats
m_close <- feols(incumbent_voteshare ~ yoy_price_pct +
                   lag_incumbent_vs + Electors + lag_turnout | state + Year + reserved,
                 cluster = ~ District_Name, data = reg_close)
etable(m_close)

##### CENTRE STATE ALIGNMENT 

library(dplyr); library(fixest)

# ---- centre-state alignment ----
# centre party: INC up to May 2014, BJP from May 2014 onward.
# aligned = 1 if the constituency's incumbent party (previous winner) == centre party.
reg <- reg %>%
  mutate(
    centre_party = ifelse(Year < 2014 | (Year == 2014 & month <= 5), "INC", "BJP"),
    aligned = case_when(
      is.na(incumbent_party)              ~ NA_real_,          # no prev winner -> undefined
      incumbent_party == centre_party     ~ 1,
      TRUE                                ~ 0
    )
  )

# quick check it coded sensibly
cat("alignment distribution:\n"); print(table(reg$aligned, useNA = "ifany"))
cat("\ncentre_party by year:\n"); print(table(reg$Year, reg$centre_party))


### STANDARDISING THE PRICE VARIABLE

library(dplyr); library(fixest)

# ---- standardize the price variable (per-SD units) ----
reg <- reg %>%
  mutate(yoy_z = as.numeric(scale(yoy_price_pct)))   # (x - mean)/sd

# ---- main effect (standardized) ----
m_main_z <- feols(
  incumbent_voteshare ~ yoy_z +
    aligned + lag_incumbent_vs + Electors + lag_turnout + lag_margin
  | state^Year + reserved,
  cluster = ~ District_Name, data = reg)

# ---- margin interaction (standardized) ----
m_margin_z <- feols(
  incumbent_voteshare ~ yoy_z * lag_margin +
    aligned + lag_incumbent_vs + Electors + lag_turnout
  | state^Year + reserved,
  cluster = ~ District_Name, data = reg)

# ---- ENOP interaction (standardized) ----
m_enop_z <- feols(
  incumbent_voteshare ~ yoy_z * lag_enop +
    aligned + lag_incumbent_vs + Electors + lag_turnout
  | state^Year + reserved,
  cluster = ~ District_Name, data = reg)

etable(m_main_z, m_margin_z, m_enop_z)

### MERGING DATA FOR YOY 3 AND 12 MONTHS

# ---- 3-month ----
onion_join_3 <- yoy %>%
  filter(!is.na(yoy_price_pct_3m)) %>%
  mutate(
    state_key = norm_state(state_key),
    match_key = norm_dist(District),
    match_key = case_when(
      str_detect(str_to_lower(District), "medinipur\\(e") ~ "medinipur e",
      str_detect(str_to_lower(District), "medinipur\\(w") ~ "medinipur w",
      TRUE ~ match_key
    )
  ) %>%
  select(state_key, match_key, elec_year, elec_month,
         yoy_price_pct_3m, price_pre, price_prior, windows_complete)

final_3 <- tcpd2 %>%
  filter(Year <= 2023) %>%
  left_join(onion_join_3,
            by = c("state_key" = "state_key",
                   "match_key" = "match_key",
                   "Year"      = "elec_year",
                   "month"     = "elec_month")) %>%
  relocate(State_Name, District_Name, tcpd_key, match_key,
           Year, month, yoy_price_pct_3m, .after = 1)

# ---- 12-month ----
onion_join_12 <- yoy %>%
  filter(!is.na(yoy_price_pct_12m)) %>%
  mutate(
    state_key = norm_state(state_key),
    match_key = norm_dist(District),
    match_key = case_when(
      str_detect(str_to_lower(District), "medinipur\\(e") ~ "medinipur e",
      str_detect(str_to_lower(District), "medinipur\\(w") ~ "medinipur w",
      TRUE ~ match_key
    )
  ) %>%
  select(state_key, match_key, elec_year, elec_month,
         yoy_price_pct_12m, price_pre, price_prior, windows_complete)

final_12 <- tcpd2 %>%
  filter(Year <= 2023) %>%
  left_join(onion_join_12,
            by = c("state_key" = "state_key",
                   "match_key" = "match_key",
                   "Year"      = "elec_year",
                   "month"     = "elec_month")) %>%
  relocate(State_Name, District_Name, tcpd_key, match_key,
           Year, month, yoy_price_pct_12m, .after = 1)

cat("3m  YoY attached:", sum(!is.na(final_3$yoy_price_pct_3m)),  "\n")
cat("12m YoY attached:", sum(!is.na(final_12$yoy_price_pct_12m)), "\n")

library(dplyr); library(fixest); library(stringr)

build_reg <- function(final_df, price_col) {
  
  main_w <- final_df %>% filter(Poll_No == 0)
  
  winners_w <- main_w %>%
    filter(Position == 1) %>%
    transmute(State_Name, Constituency_Name, Constituency_No, Year,
              winner_party = Party, winner_vs = Vote_Share_Percentage,
              turnout = Turnout_Percentage, margin = Margin_Percentage, enop = ENOP) %>%
    distinct() %>%
    arrange(State_Name, Constituency_Name, Constituency_No, Year)
  
  lags_w <- winners_w %>%
    group_by(State_Name, Constituency_Name, Constituency_No) %>%
    mutate(incumbent_party  = lag(winner_party),
           lag_incumbent_vs = lag(winner_vs),
           lag_turnout      = lag(turnout),
           lag_margin       = lag(margin),
           lag_enop         = lag(enop)) %>%
    ungroup() %>%
    select(State_Name, Constituency_Name, Constituency_No, Year,
           incumbent_party, lag_incumbent_vs, lag_turnout, lag_margin, lag_enop)
  
  partyvs_w <- main_w %>%
    group_by(State_Name, Constituency_Name, Constituency_No, Year, Party) %>%
    summarise(party_vs = sum(Vote_Share_Percentage, na.rm = TRUE), .groups = "drop")
  
  ce_w <- main_w %>%
    group_by(State_Name, Constituency_Name, Constituency_No, Year) %>%
    summarise(month = first(month),
              District_Name = first(District_Name),
              reserved = as.integer(first(Constituency_Type) %in% c("SC","ST")),
              Electors = first(Electors),
              price = first(.data[[price_col]]),
              .groups = "drop") %>%
    left_join(lags_w, by = c("State_Name","Constituency_Name","Constituency_No","Year"))
  
  ce_w <- ce_w %>%
    left_join(partyvs_w,
              by = c("State_Name","Constituency_Name","Constituency_No","Year",
                     "incumbent_party" = "Party")) %>%
    mutate(incumbent_voteshare = ifelse(is.na(party_vs) & !is.na(incumbent_party), 0, party_vs))
  
  ce_w <- ce_w %>%
    mutate(centre_party = ifelse(Year < 2014 | (Year == 2014 & month <= 5), "INC", "BJP"),
           aligned = case_when(is.na(incumbent_party) ~ NA_real_,
                               incumbent_party == centre_party ~ 1,
                               TRUE ~ 0))
  
  ce_w %>%
    filter(!is.na(price), !is.na(lag_incumbent_vs)) %>%
    mutate(state = factor(State_Name))
}

# build the three frames
reg_6  <- build_reg(final,    "yoy_price_pct")
reg_3  <- build_reg(final_3,  "yoy_price_pct_3m")
reg_12 <- build_reg(final_12, "yoy_price_pct_12m")

cat("N: 6m", nrow(reg_6), "| 3m", nrow(reg_3), "| 12m", nrow(reg_12), "\n")
table(reg_6$Year)   # should now show 2013,2014,2015,2016,2017... not starting at 2018


run_models <- function(d) {
  list(
    margin = feols(incumbent_voteshare ~ price * lag_margin + aligned +
                     lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved,
                   cluster = ~ District_Name, data = d),
    enop = feols(incumbent_voteshare ~ price * lag_enop + aligned +
                   lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved,
                 cluster = ~ District_Name, data = d)
  )
}

m6  <- run_models(reg_6)
m3  <- run_models(reg_3)
m12 <- run_models(reg_12)

etable(m6$margin, m3$margin, m12$margin, headers = c("6-month","3-month","12-month"))
etable(m6$enop,   m3$enop,   m12$enop,   headers = c("6-month","3-month","12-month"))

# does onion_monthly have Bihar at all, and for which years?
onion_monthly %>%
  filter(str_to_lower(State) == "bihar") %>%
  count(year) %>% print(n = Inf)

# specifically the months the 2020 window needs: 2019 and 2020
onion_monthly %>%
  filter(str_to_lower(State) == "bihar", year %in% c(2019, 2020)) %>%
  count(year, month) %>% print(n = Inf)
library(modelsummary)

library(modelsummary)
install.packages('flextable')
library(flextable)

cm <- c(
  "price"            = "Onion price change (YoY)",
  "lag_margin"       = "Margin (t-1)",
  "lag_enop"         = "ENOP (t-1)",
  "price:lag_margin" = "Price × Margin (t-1)",
  "price:lag_enop"   = "Price × ENOP (t-1)",
  "aligned"          = "Centre-state aligned",
  "lag_incumbent_vs" = "Incumbent vote share (t-1)",
  "lag_turnout"      = "Turnout (t-1)",
  "Electors"         = "Electors"
)
gof <- tibble::tribble(
  ~raw, ~clean, ~fmt,
  "nobs", "N", 0,
  "r.squared", "R2", 3,
  "within.r.squared", "Within R2", 3)

models <- list(
  "6m Margin"  = m6$margin,  "6m ENOP"  = m6$enop,
  "3m Margin"  = m3$margin,  "3m ENOP"  = m3$enop,
  "12m Margin" = m12$margin, "12m ENOP" = m12$enop
)

# build as a flextable
tab <- modelsummary(
  models,
  coef_map = cm, gof_map = gof, stars = TRUE,
  output = "flextable",
  title = "Effect of onion price change on incumbent vote share",
  notes = "State×Year and reservation FE. SEs clustered by district."
)

# add the dependent-variable spanning header across the model columns
tab <- add_header_row(
  tab,
  values = c("", "Dependent variable: Incumbent Vote Share (%)"),
  colwidths = c(1, length(models))    # 1 col for the label column, rest span the models
)

# save as image
save_as_image(tab, "robustness_table.png")
# or Word:
# save_as_docx(tab, path = "robustness_table.docx")

library(modelsummary)
library(kableExtra)

cm <- c(
  "price"            = "Onion price change (YoY)",
  "lag_margin"       = "Margin (t-1)",
  "lag_enop"         = "ENOP (t-1)",
  "price:lag_margin" = "Price × Margin (t-1)",
  "price:lag_enop"   = "Price × ENOP (t-1)",
  "aligned"          = "Centre-state aligned",
  "lag_incumbent_vs" = "Incumbent vote share (t-1)",
  "lag_turnout"      = "Turnout (t-1)",
  "Electors"         = "Electors"
)
gof <- tibble::tribble(
  ~raw, ~clean, ~fmt,
  "nobs", "N", 0,
  "r.squared", "R2", 3,
  "within.r.squared", "Within R2", 3)

make_table <- function(m_margin, m_enop, window_label, file) {
  modelsummary(
    list("Margin" = m_margin, "ENOP" = m_enop),
    coef_map = cm, gof_map = gof, stars = TRUE,
    output = "kableExtra",
    title = paste0("Onion price and incumbent vote share — ", window_label)
  ) %>%
    add_header_above(c(" " = 1, "Incumbent Vote Share (%)" = 2)) %>%
    kable_styling(full_width = FALSE, latex_options = "hold_position",
                  bootstrap_options = c("striped", "condensed")) %>%
    save_kable(file)
}

# one-time setup
install.packages(c("tinytex","magick"))
tinytex::install_tinytex()   # installs a lightweight LaTeX distribution

library(modelsummary); library(magrittr)

make_latex_png <- function(m_margin, m_enop, window_label, stub) {
  # 1. get LaTeX code with booktabs styling
  tex_body <- modelsummary(
    list("Margin" = m_margin, "ENOP" = m_enop),
    coef_map = cm, gof_map = gof, stars = TRUE,
    output = "modelsummary",
    title = paste0("Onion price and incumbent vote share — ", window_label)
  ) %>%
    kableExtra::add_header_above(c(" " = 1, "Incumbent Vote Share (%)" = 2))
  
  # 2. wrap in a minimal standalone LaTeX doc
  doc <- paste0(
    "\\documentclass[border=10pt]{standalone}\n",
    "\\usepackage{booktabs,amsmath,graphicx,caption}\n",
    "\\begin{document}\n",
    tex_body, "\n",
    "\\end{document}\n"
  )
  writeLines(doc, paste0(stub, ".tex"))
  
  # 3. compile to PDF then convert to PNG
  tinytex::pdflatex(paste0(stub, ".tex"))
  img <- magick::image_read_pdf(paste0(stub, ".pdf"), density = 300)
  magick::image_write(img, paste0(stub, ".png"))
}

make_latex_png(m6$margin,  m6$enop,  "6-month window",  "table_6m")
make_latex_png(m3$margin,  m3$enop,  "3-month window",  "table_3m")
make_latex_png(m12$margin, m12$enop, "12-month window", "table_12m")




library(modelsummary)
library(kableExtra)

cm <- c(
  "price"            = "Onion price change (YoY)",
  "lag_margin"       = "Margin (t-1)",
  "lag_enop"         = "ENOP (t-1)",
  "price:lag_margin" = "Price × Margin (t-1)",
  "price:lag_enop"   = "Price × ENOP (t-1)",
  "aligned"          = "Centre-state aligned",
  "lag_incumbent_vs" = "Incumbent vote share (t-1)",
  "lag_turnout"      = "Turnout (t-1)",
  "Electors"         = "Electors"
)
gof <- tibble::tribble(
  ~raw, ~clean, ~fmt,
  "nobs", "N", 0,
  "r.squared", "R2", 3,
  "within.r.squared", "Within R2", 3)

make_table <- function(m_margin, m_enop, window_label, file) {
  modelsummary(
    list("Margin" = m_margin, "ENOP" = m_enop),
    coef_map = cm, gof_map = gof, stars = TRUE,
    output = "kableExtra",
    title = paste0("Onion price and incumbent vote share — ", window_label)
  ) %>%
    add_header_above(c(" " = 1, "Incumbent Vote Share (%)" = 2)) %>%
    kable_classic(full_width = FALSE, html_font = "Cambria") %>%   # clean LaTeX-like look
    save_kable(file, zoom = 2)                                     # zoom=2 for crisp image
}

make_table(m6$margin,  m6$enop,  "6-month window",  "table_6m.png")
make_table(m3$margin,  m3$enop,  "3-month window",  "table_3m.png")
make_table(m12$margin, m12$enop, "12-month window", "table_12m.png")



make_table <- function(m_margin, m_enop, window_label, file) {
  modelsummary(
    list("Margin" = m_margin, "ENOP" = m_enop),
    coef_map = cm, gof_map = gof, stars = TRUE,
    estimate = "{estimate}{stars}",
    statistic = "({std.error})",
    output = "kableExtra",
    title = paste0("Onion price and incumbent vote share — ", window_label)
  ) %>%
    add_header_above(c(" " = 1, "Incumbent Vote Share (%)" = 2)) %>%
    kable_classic(full_width = FALSE, html_font = "Cambria") %>%
    save_kable(file, zoom = 2)
}
# ONE wide table: all windows × both moderators as columns
models_wide <- list(
  "Margin"  = m6$margin,  "ENOP"  = m6$enop,     # 6m
  "Margin " = m3$margin,  "ENOP " = m3$enop,     # 3m (trailing space = unique name)
  "Margin  "= m12$margin, "ENOP  "= m12$enop     # 12m
)

modelsummary(
  models_wide,
  coef_map = cm, gof_map = gof, stars = TRUE,
  output = "kableExtra",
  title = "Onion price and incumbent vote share"
) %>%
  add_header_above(c(" " = 1, "6-month" = 2, "3-month" = 2, "12-month" = 2)) %>%
  add_header_above(c(" " = 1, "Incumbent Vote Share (%)" = 6)) %>%
  kable_classic(full_width = FALSE, html_font = "Cambria") %>%
  save_kable("table_all_wide.png", zoom = 2)


library(modelsummary)
library(kableExtra)

cm <- c(
  "price"            = "Onion price change (YoY)",
  "lag_margin"       = "Margin (t-1)",
  "lag_enop"         = "ENOP (t-1)",
  "price:lag_margin" = "Price × Margin (t-1)",
  "price:lag_enop"   = "Price × ENOP (t-1)",
  "aligned"          = "Centre-state aligned",
  "lag_incumbent_vs" = "Incumbent vote share (t-1)",
  "lag_turnout"      = "Turnout (t-1)",
  "Electors"         = "Electors"
)
gof <- tibble::tribble(
  ~raw, ~clean, ~fmt,
  "nobs", "N", 0,
  "r.squared", "R2", 3,
  "within.r.squared", "Within R2", 3)

make_table <- function(m_margin, m_enop, title_txt, file) {
  modelsummary(
    list("Margin" = m_margin, "ENOP" = m_enop),
    coef_map = cm, gof_map = gof, stars = TRUE,
    output = "kableExtra",
    title = title_txt
  ) %>%
    add_header_above(c(" " = 1, "Incumbent Vote Share (%)" = 2)) %>%
    kable_classic(full_width = FALSE, html_font = "Times New Roman") %>%
    save_kable(file, zoom = 3)
}

# (1) MAIN — 6-month
make_table(m6$margin, m6$enop,
           "Onion price change and incumbent vote share (6-month window)",
           "table_6m.png")

# (2) robustness — 3-month
make_table(m3$margin, m3$enop,
           "Robustness: 3-month price window",
           "table_3m.png")

# (3) robustness — 12-month
make_table(m12$margin, m12$enop,
           "Robustness: 12-month price window",
           "table_12m.png")

###### REGRESSION TABLES TO SAVE

library(fixest)
library(modelsummary)
library(kableExtra)

# ===== NESTED MODELS: MARGIN =====
mg1 <- feols(incumbent_voteshare ~ price | state^Year + reserved,
             cluster = ~District_Name, data = reg_6)
mg2 <- feols(incumbent_voteshare ~ price + lag_margin + aligned | state^Year + reserved,
             cluster = ~District_Name, data = reg_6)
mg3 <- feols(incumbent_voteshare ~ price*lag_margin + aligned | state^Year + reserved,
             cluster = ~District_Name, data = reg_6)
mg4 <- feols(incumbent_voteshare ~ price*lag_margin + aligned + lag_incumbent_vs +
               lag_turnout + Electors | state^Year + reserved,
             cluster = ~District_Name, data = reg_6)

# ===== NESTED MODELS: ENOP =====
me1 <- feols(incumbent_voteshare ~ price | state^Year + reserved,
             cluster = ~District_Name, data = reg_6)
me2 <- feols(incumbent_voteshare ~ price + lag_enop + aligned | state^Year + reserved,
             cluster = ~District_Name, data = reg_6)
me3 <- feols(incumbent_voteshare ~ price*lag_enop + aligned | state^Year + reserved,
             cluster = ~District_Name, data = reg_6)
me4 <- feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs +
               lag_turnout + Electors | state^Year + reserved,
             cluster = ~District_Name, data = reg_6)

# show ONLY the key coefficients; controls hidden but flagged via a row
cm_margin <- c("price" = "Onion price change (YoY)",
               "lag_margin" = "Margin (t-1)",
               "price:lag_margin" = "Price × Margin (t-1)",
               "aligned" = "Centre-state aligned")
cm_enop   <- c("price" = "Onion price change (YoY)",
               "lag_enop" = "ENOP (t-1)",
               "price:lag_enop" = "Price × ENOP (t-1)",
               "aligned" = "Centre-state aligned")

gof <- tibble::tribble(
  ~raw, ~clean, ~fmt,
  "nobs", "N", 0,
  "r.squared", "R2", 3)

# rows flagging what's included per model
add_rows_margin <- tibble::tribble(
  ~term,               ~M1,  ~M2,  ~M3,  ~M4,
  "Constituency controls", "No","No","No","Yes",
  "State×Year FE",     "Yes","Yes","Yes","Yes",
  "Reservation FE",    "Yes","Yes","Yes","Yes"
)
attr(add_rows_margin, "position") <- c(9,10,11)

make_nested <- function(models, cmap, addrows, title_txt, file) {
  modelsummary(
    models, coef_map = cmap, gof_map = gof, stars = TRUE,
    add_rows = addrows, output = "kableExtra", title = title_txt
  ) %>%
    add_header_above(c(" " = 1, "Incumbent Vote Share (%)" = 4)) %>%
    kable_classic(full_width = FALSE, html_font = "Times New Roman") %>%
    save_kable(file, zoom = 3)
}

make_nested(list("(1)"=mg1,"(2)"=mg2,"(3)"=mg3,"(4)"=mg4), cm_margin, add_rows_margin,
            "Onion price and incumbent vote share: competitiveness (margin)",
            "table_margin.png")

add_rows_enop <- add_rows_margin
make_nested(list("(1)"=me1,"(2)"=me2,"(3)"=me3,"(4)"=me4), cm_enop, add_rows_enop,
            "Onion price and incumbent vote share: competitiveness (ENOP)",
            "table_enop.png")
