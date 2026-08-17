library(dplyr); library(fixest); library(lubridate)
getwd()

onion_new_monthly<- read.csv('onion_new_monthly_district_2012_2023.csv')
potato_monthly<- read.csv("potato_monthly_district_2012_2023.csv")
tomato_monthly<- read.csv("tomato_monthly_district_2012_2023.csv")

onion_checkk<- read.csv('onion_new_monthly_district_2012_2023.csv')
library(dplyr)


####### CREATING LOG YOY
midx <- function(year, month) year * 12 + (month - 1)

add_window_yoy <- function(df, windows = c(3, 6, 12), min_frac = 0.5) {
  df <- df %>% mutate(oidx = midx(year, month))
  df$.grp <- paste(df$State, df$District, sep = "||")
  df <- df[order(df$.grp, df$oidx), ]
  
  lut <- Map(function(p, o) setNames(p, as.character(o)),
             split(df$modal_price_avg, df$.grp),
             split(df$oidx,            df$.grp))
  
  for (w in windows) {
    pre_mean <- prior_mean <- rep(NA_real_, nrow(df))
    n_pre <- n_prior <- integer(nrow(df))
    
    for (i in seq_len(nrow(df))) {
      v <- lut[[df$.grp[i]]]; t <- df$oidx[i]
      pv  <- v[as.character((t - w):(t - 1))]              # <-- window ends at t-1 (excludes own month)
      prv <- v[as.character((t - w - 12):(t - 1 - 12))]    # <-- same, shifted back 12
      pv <- pv[!is.na(pv)]; prv <- prv[!is.na(prv)]
      n_pre[i] <- length(pv); n_prior[i] <- length(prv)
      if (length(pv))  pre_mean[i]   <- mean(pv)
      if (length(prv)) prior_mean[i] <- mean(prv)
    }
    
    need <- ceiling(w * min_frac)
    ok <- n_pre >= need & n_prior >= need &
      !is.na(pre_mean) & !is.na(prior_mean) & pre_mean > 0 & prior_mean > 0
    
    df[[paste0("yoy_prop_w", w)]] <- ifelse(ok, (pre_mean - prior_mean) / prior_mean, NA_real_)
    df[[paste0("yoy_log_w",  w)]] <- ifelse(ok, log(pre_mean) - log(prior_mean),      NA_real_)
    df[[paste0("n_pre_w",    w)]] <- n_pre
    df[[paste0("n_prior_w",  w)]] <- n_prior
  }
  df$.grp <- NULL
  df
}

onion_new_monthly <- add_window_yoy(onion_new_monthly)
tomato_monthly    <- add_window_yoy(tomato_monthly)
potato_monthly    <- add_window_yoy(potato_monthly)

write.csv(onion_new_monthly, "onion_new_monthly_yoy.csv", row.names = FALSE)
write.csv(tomato_monthly,    "tomato_monthly_yoy.csv",    row.names = FALSE)
write.csv(potato_monthly,    "potato_monthly_yoy.csv",    row.names = FALSE)
# check
summary(onion_new_monthly$yoy_log_w6)
summary(potato_monthly$yoy_log_w6)
summary(tomato_monthly$yoy_log_w6)
colMeans(!is.na(onion_new_monthly[c("yoy_log_w3","yoy_log_w6","yoy_log_w12")]))
summary(onion_new_monthly$yoy_prop_w6)

table(onion_new_monthly$year[is.na(onion_new_monthly$yoy_log_w6)])


#### LOAD TCPD DATA

tcpd<- read.csv('tcpd_2009 copy.csv')
tcpd<- tcpd %>% 
  filter(Poll_No == 0)
View(tcpd)
table(tcpd$year)


### CREATING MAJOR PARTY TYPE IN RUNNER UPS

runnerup_info <- tcpd %>%
  filter(Position == 2) %>%
  group_by(State_Name, Assembly_No, Constituency_No, Year) %>%
  slice_max(Vote_Share_Percentage, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(
    State_Name, Assembly_No, Constituency_No, Year,
    runnerup_party      = Party,
    runnerup_party_type = Party_Type_TCPD,
    runnerup_vs         = Vote_Share_Percentage,
    runnerup_major = as.integer(Party_Type_TCPD %in% c("National Party","State-based Party"))
  )

# confirm unique (this MUST be empty):
runnerup_info %>% count(State_Name, Assembly_No, Constituency_No, Year) %>% filter(n > 1)

### JOINING ELECTION YEARS

norm_state <- function(x) {
  x %>% stringr::str_replace_all("[_]", " ") %>% stringr::str_squish() %>% stringr::str_to_lower()
}

state_fix <- c(
  "chattisgarh"        = "chhattisgarh",
  "nct of delhi"       = "delhi",
  "jammu and kashmir"  = "jammu & kashmir",
  "jammu kashmir"      = "jammu & kashmir",   # mandi data sometimes drops "and"
  "uttrakhand"         = "uttarakhand",
  "uttaranchal"        = "uttarakhand",       # old name, appears in older price rows
  "orissa"             = "odisha",            # old name
  "pondicherry"        = "puducherry",
  "delhi"              = "delhi"
)

apply_fix <- function(s) ifelse(s %in% names(state_fix), state_fix[s], s)

onion_new_monthly$state_key <- apply_fix(norm_state(onion_new_monthly$State))
tomato_monthly$state_key    <- apply_fix(norm_state(tomato_monthly$State))
potato_monthly$state_key    <- apply_fix(norm_state(potato_monthly$State))
tcpd$state_key         <- apply_fix(norm_state(tcpd$State_Name))


# unique election time-keys from tcpd (state + year + month), plus a flag
elec_keys <- tcpd %>%
  distinct(state_key, Year, month) %>%
  mutate(is_election_month = TRUE)

# LEFT JOIN tcpd onto the price data — keep ALL price rows
onion_yoy <- onion_new_monthly %>%
  left_join(elec_keys,
            by = c("state_key", "year" = "Year", "month" = "month"))

tomato_yoy <- tomato_monthly %>%
  left_join(elec_keys,
            by = c("state_key", "year" = "Year", "month" = "month"))

potato_yoy <- potato_monthly %>%
  left_join(elec_keys,
            by = c("state_key", "year" = "Year", "month" = "month"))


# 1. TCPD's election calendar: which state-year-months are elections?
tcpd_cal <- tcpd %>%
  distinct(state_key, Year, month) %>%
  arrange(state_key, Year, month)

# option B: don't use n = Inf at all — just view the whole thing
tcpd_cal <- as.data.frame(tcpd %>% distinct(state_key, Year, month) %>% arrange(state_key, Year, month))

print(tcpd_cal)          # prints all rows for a data.frame
# or, cleaner for a long table:
View(tcpd_cal)           # opens the spreadsheet viewer

# 2. Which state-year-months got flagged as election months in onion_yoy?
flagged <- onion_yoy %>%
  filter(is_election_month) %>%
  distinct(state_key, year, month) %>%
  arrange(state_key, year, month)

View(flagged)                    # spreadsheet viewer
# or
print(as.data.frame(flagged))    # base print shows all rows

# 3. Do the two agree? (set comparison)
#    In TCPD but never flagged in onion (no price coverage that state-month):
anti_join(tcpd_cal, flagged, by = c("state_key", "Year" = "year", "month" = "month"))

#    Flagged in onion but not a real TCPD election (should be EMPTY — if not, key is wrong):
anti_join(flagged, tcpd_cal, by = c("state_key" = "state_key", "year" = "Year", "month" = "month"))


#### DECRIPTIVES ON ELECTION YEARS

### 1. ONION

# price coverage flag per election (does this state-month have a usable YoY?)
price_cov <- onion_yoy %>%
  filter(is_election_month) %>%
  group_by(state_key, year, month) %>%
  summarise(has_price = any(!is.na(yoy_log_w6)), .groups = "drop")

# assemble election-level table: is it t-1 eligible? does it have price?
elec_tab <- tcpd_cal %>%
  left_join(price_cov, by = c("state_key", "Year" = "year", "month" = "month")) %>%
  mutate(has_price = tidyr::replace_na(has_price, FALSE)) %>%
  group_by(state_key) %>%
  arrange(Year, month, .by_group = TRUE) %>%
  mutate(elec_seq   = row_number(),
         t1_eligible = elec_seq > 1) %>%          # first election per state has no t-1
  ungroup()

# per-state coverage summary
coverage_by_state <- elec_tab %>%
  group_by(state_key) %>%
  summarise(
    elections_total   = n(),
    first_year        = min(Year),
    last_year         = max(Year),
    t1_eligible       = sum(t1_eligible),                          # excludes each state's first
    analyzable        = sum(t1_eligible & has_price),              # t-1 AND price
    pct_covered       = round(100 * analyzable / pmax(t1_eligible, 1)),
    .groups = "drop"
  ) %>%
  arrange(desc(analyzable))

print(as.data.frame(coverage_by_state))

# headline totals for the text
elec_tab %>% summarise(
  states            = n_distinct(state_key),
  elections_total   = n(),
  t1_eligible       = sum(t1_eligible),
  analyzable        = sum(t1_eligible & has_price)
)

library(ggplot2)

elec_tab %>%
  mutate(status = case_when(
    !t1_eligible              ~ "No t-1 (first election)",
    t1_eligible & has_price   ~ "Analyzable",
    TRUE                      ~ "No price coverage"
  )) %>%
  ggplot(aes(x = factor(Year), y = state_key, fill = status)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = c("Analyzable" = "#2c7fb8",
                               "No price coverage" = "#d95f0e",
                               "No t-1 (first election)" = "grey80")) +
  labs(title = "Election coverage by state and year",
       x = NULL, y = NULL, fill = NULL) +
  theme_minimal() + theme(axis.text.x = element_text(angle = 90, vjust = .5),
                          legend.position = "top")

 
##### 2. TOMATO coverage

# price coverage flag per election
price_cov <- tomato_yoy %>%
  filter(is_election_month) %>%
  group_by(state_key, year, month) %>%
  summarise(has_price = any(!is.na(yoy_log_w6)), .groups = "drop")

elec_tab <- tcpd_cal %>%
  left_join(price_cov, by = c("state_key", "Year" = "year", "month" = "month")) %>%
  mutate(has_price = tidyr::replace_na(has_price, FALSE)) %>%
  group_by(state_key) %>%
  arrange(Year, month, .by_group = TRUE) %>%
  mutate(elec_seq = row_number(), t1_eligible = elec_seq > 1) %>%
  ungroup()

coverage_by_state <- elec_tab %>%
  group_by(state_key) %>%
  summarise(
    elections_total = n(),
    first_year      = min(Year),
    last_year       = max(Year),
    t1_eligible     = sum(t1_eligible),
    analyzable      = sum(t1_eligible & has_price),
    pct_covered     = round(100 * analyzable / pmax(t1_eligible, 1)),
    .groups = "drop"
  ) %>% arrange(desc(analyzable))
print(as.data.frame(coverage_by_state))

elec_tab %>% summarise(
  states          = n_distinct(state_key),
  elections_total = n(),
  t1_eligible     = sum(t1_eligible),
  analyzable      = sum(t1_eligible & has_price)
)

library(ggplot2)
elec_tab %>%
  mutate(status = case_when(
    !t1_eligible            ~ "No t-1 (first election)",
    t1_eligible & has_price ~ "Analyzable",
    TRUE                    ~ "No price coverage"
  )) %>%
  ggplot(aes(x = factor(Year), y = state_key, fill = status)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = c("Analyzable" = "#2c7fb8",
                               "No price coverage" = "#d95f0e",
                               "No t-1 (first election)" = "grey80")) +
  labs(title = "Election coverage by state and year: Tomato",
       x = NULL, y = NULL, fill = NULL) +
  theme_minimal() + theme(axis.text.x = element_text(angle = 90, vjust = .5),
                          legend.position = "top")


##### 3. POTATO coverage

# price coverage flag per election
price_cov <- potato_yoy %>%
  filter(is_election_month) %>%
  group_by(state_key, year, month) %>%
  summarise(has_price = any(!is.na(yoy_log_w6)), .groups = "drop")

elec_tab <- tcpd_cal %>%
  left_join(price_cov, by = c("state_key", "Year" = "year", "month" = "month")) %>%
  mutate(has_price = tidyr::replace_na(has_price, FALSE)) %>%
  group_by(state_key) %>%
  arrange(Year, month, .by_group = TRUE) %>%
  mutate(elec_seq = row_number(), t1_eligible = elec_seq > 1) %>%
  ungroup()

coverage_by_state <- elec_tab %>%
  group_by(state_key) %>%
  summarise(
    elections_total = n(),
    first_year      = min(Year),
    last_year       = max(Year),
    t1_eligible     = sum(t1_eligible),
    analyzable      = sum(t1_eligible & has_price),
    pct_covered     = round(100 * analyzable / pmax(t1_eligible, 1)),
    .groups = "drop"
  ) %>% arrange(desc(analyzable))
print(as.data.frame(coverage_by_state))

elec_tab %>% summarise(
  states          = n_distinct(state_key),
  elections_total = n(),
  t1_eligible     = sum(t1_eligible),
  analyzable      = sum(t1_eligible & has_price)
)

library(ggplot2)
elec_tab %>%
  mutate(status = case_when(
    !t1_eligible            ~ "No t-1 (first election)",
    t1_eligible & has_price ~ "Analyzable",
    TRUE                    ~ "No price coverage"
  )) %>%
  ggplot(aes(x = factor(Year), y = state_key, fill = status)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  scale_fill_manual(values = c("Analyzable" = "#2c7fb8",
                               "No price coverage" = "#d95f0e",
                               "No t-1 (first election)" = "grey80")) +
  labs(title = "Election coverage by state and year: Potato",
       x = NULL, y = NULL, fill = NULL) +
  theme_minimal() + theme(axis.text.x = element_text(angle = 90, vjust = .5),
                          legend.position = "top")
 
##### COVERAGE

library(dplyr)

coverage_for <- function(yoy_df, tcpd_cal, commodity) {
  price_cov <- yoy_df %>%
    filter(is_election_month) %>%
    group_by(state_key, year, month) %>%
    summarise(
      has_price   = any(!is.na(yoy_log_w6)),
      robust      = any(!is.na(yoy_log_w6) & n_pre_w6 >= 5 & n_prior_w6 >= 5),
      .groups = "drop"
    )
  
  tcpd_cal %>%
    left_join(price_cov, by = c("state_key", "Year" = "year", "month" = "month")) %>%
    mutate(has_price = tidyr::replace_na(has_price, FALSE),
           robust    = tidyr::replace_na(robust,    FALSE)) %>%
    group_by(state_key) %>% arrange(Year, month, .by_group = TRUE) %>%
    mutate(t1_eligible = row_number() > 1) %>% ungroup() %>%
    summarise(
      commodity        = commodity,
      elections_total  = n(),
      t1_eligible      = sum(t1_eligible),
      analyzable       = sum(t1_eligible & has_price),      # HEADLINE N
      analyzable_robust= sum(t1_eligible & robust),         # dropping thin windows
      pct_of_eligible  = round(100 * sum(t1_eligible & has_price) / sum(t1_eligible))
    )
}

top_coverage <- bind_rows(
  coverage_for(onion_yoy,  tcpd_cal, "Onion"),
  coverage_for(tomato_yoy, tcpd_cal, "Tomato"),
  coverage_for(potato_yoy, tcpd_cal, "Potato")
)

print(as.data.frame(top_coverage))
write.csv(top_coverage, "top_coverage_summary.csv", row.names = FALSE)


library(gridExtra); library(grid)   # install.packages("gridExtra") if needed

write.csv(top_coverage, "top_coverage_summary.csv", row.names = FALSE)

png("top_coverage_table.png", width = 1100, height = 300, res = 150)
grid.table(top_coverage, rows = NULL)
dev.off()

#### 46 Indian State Elections analyzable

#### MERGE

### 1. JW check

library(dplyr); library(stringr); library(stringdist); library(tidyr)

norm_state <- function(x) x %>% str_replace_all("_"," ") %>% str_squish() %>% str_to_lower()
norm_dist  <- function(x) x %>% str_squish() %>% str_to_lower() %>%
  str_replace_all("\\(.*\\)","") %>% str_replace_all("[^a-z ]","") %>% str_squish()
dir_word   <- function(x) str_extract(x, "east|west|north|south")
core_word  <- function(x) str_extract(str_squish(str_remove_all(x, "east|west|north|south|hills|district")), "^\\S+")

norm_state <- function(x) {
  s <- x %>% str_replace_all("_"," ") %>% str_squish() %>% str_to_lower()
  fix <- c(
    "chattisgarh"        = "chhattisgarh",
    "nct of delhi"       = "delhi",
    "jammu and kashmir"  = "jammu & kashmir",
    "jammu kashmir"      = "jammu & kashmir",
    "uttrakhand"         = "uttarakhand",
    "uttaranchal"        = "uttarakhand",
    "orissa"             = "odisha",
    "pondicherry"        = "puducherry"
  )
  ifelse(s %in% names(fix), fix[s], s)
}

norm_dist  <- function(x) x %>% str_squish() %>% str_to_lower() %>%
  str_replace_all("\\(.*\\)","") %>% str_replace_all("[^a-z ]","") %>% str_squish()
dir_word   <- function(x) str_extract(x, "east|west|north|south")
core_word  <- function(x) str_extract(str_squish(str_remove_all(x, "east|west|north|south|hills|district")), "^\\S+")

setdiff(unique(norm_state(tcpd$State_Name)), unique(norm_state(onion_yoy$State)))
# ---- distinct district keys, each side ----
# ONION: use the panel, only rows that actually carry a w6 YoY (mirrors old !is.na filter)
onion_keys <- onion_yoy %>%
  filter(!is.na(yoy_log_w6)) %>%
  transmute(state_key = norm_state(State), onion_key = norm_dist(District)) %>%
  distinct(state_key, onion_key)

# TCPD: all districts, but only in states onion actually covers
tcpd_keys <- tcpd %>%
  transmute(state_key = norm_state(State_Name),
            tcpd_raw  = District_Name,
            tcpd_key  = norm_dist(District_Name)) %>%
  filter(!is.na(tcpd_key), tcpd_key != "") %>%
  distinct(state_key, tcpd_raw, tcpd_key) %>%
  semi_join(distinct(onion_keys, state_key), by = "state_key")

# ---- direction-aware nearest (your final version) ----
nearest <- function(st, key) {
  cand <- onion_keys$onion_key[onion_keys$state_key == st]
  if (!length(cand)) return(tibble(onion_key = NA_character_, jw = NA_real_))
  if (!is.na(dir_word(key))) {
    keep <- dir_word(cand) %in% dir_word(key) & core_word(cand) %in% core_word(key)
    if (!any(keep)) return(tibble(onion_key = NA_character_, jw = NA_real_))
    cand <- cand[keep]
  }
  d <- stringdist(key, cand, method = "jw"); i <- which.min(d)
  tibble(onion_key = cand[i], jw = d[i])
}

matches <- tcpd_keys %>%
  rowwise() %>% mutate(m = list(nearest(state_key, tcpd_key))) %>%
  ungroup() %>% unnest(m) %>%
  mutate(status = case_when(
    jw == 0    ~ "exact",
    jw <= 0.10 ~ "strong",
    jw <= 0.18 ~ "review",
    TRUE       ~ "no_match"))

# ---- INSPECT (this is the whole point of chunk 1) ----
cat("status counts:\n"); print(table(matches$status))

cat("\n--- REVIEW tier (borderline) ---\n")
matches %>% filter(status == "review") %>%
  arrange(desc(jw)) %>% select(state_key, tcpd_key, onion_key, jw) %>% as.data.frame() %>% print()

cat("\n--- NO_MATCH tier (TCPD districts with no onion counterpart) ---\n")
matches %>% filter(status == "no_match") %>%
  arrange(state_key, tcpd_key) %>% select(state_key, tcpd_key, onion_key, jw) %>% as.data.frame() %>% print()

write.csv(matches, "matches_new_onion.csv", row.names = FALSE)


#### matching and dropping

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

crosswalk_jw <- matches %>%
  filter(jw <= 0.18) %>%
  select(state_key, tcpd_key, onion_key) %>%
  distinct()

crosswalk <- crosswalk_jw %>%
  anti_join(manual_drops,   by = c("state_key","tcpd_key")) %>%
  anti_join(manual_matches, by = c("state_key","tcpd_key")) %>%
  bind_rows(manual_matches) %>%
  distinct()

cat("Final crosswalk pairs:", nrow(crosswalk), "\n")
manual_matches %>% anti_join(crosswalk, by = c("state_key","tcpd_key","onion_key")) %>% as.data.frame()


### ONION MERGE
library(dplyr); library(stringr)

# ---- TCPD side: attach crosswalk, build match_key ----
tcpd2 <- tcpd %>%
  mutate(state_key = norm_state(State_Name),
         tcpd_key  = norm_dist(District_Name)) %>%
  left_join(crosswalk, by = c("state_key","tcpd_key")) %>%
  mutate(match_key = coalesce(onion_key, tcpd_key))   # crosswalked where matched, else self

# ---- ONION side: from the panel, preserve Medinipur E/W before norm_dist flattens it ----
onion_join <- onion_yoy %>%
  filter(!is.na(yoy_log_w6)) %>%
  mutate(
    state_key = norm_state(State),
    match_key = norm_dist(District),
    match_key = case_when(
      str_detect(str_to_lower(District), "medinipur\\(e") ~ "medinipur e",
      str_detect(str_to_lower(District), "medinipur\\(w") ~ "medinipur w",
      TRUE ~ match_key
    )
  ) %>%
  select(state_key, match_key, year, month,
         yoy_log_w6, yoy_prop_w6, yoy_log_w3, yoy_log_w12,
         n_pre_w6, n_prior_w6, modal_price_avg)

# ---- THE MERGE: state + district + YEAR + MONTH ----
# keep pre-2013 rows (needed as lag sources); filter to 2013+ AFTER lags, later
final_onion <- tcpd2 %>%
  filter(Year <= 2023) %>%
  left_join(onion_join,
            by = c("state_key" = "state_key",
                   "match_key" = "match_key",
                   "Year"      = "year",
                   "month"     = "month")) %>%
  relocate(State_Name, District_Name, tcpd_key, match_key,
           Year, month, yoy_log_w6, .after = 1)

cat("TCPD rows (<=2023):", nrow(final_onion),
    "| with YoY attached:", sum(!is.na(final_onion$yoy_log_w6)), "\n")

write.csv(final_onion, "final_onion_merge_new.csv", row.names = FALSE)
getwd()
setwd('~/Documents/Thesis LSE')
final_onion<- read.csv('final_onion_merge_new.csv')

## few checks
# pre-2013 rows present? (should be > 0, mostly NA price — the lag sources)
final_onion %>% filter(Year < 2013) %>%
  summarise(rows = n(), with_price = sum(!is.na(yoy_log_w6)))

# how many rows have onion YoY attached (your real coverage)
final_onion %>%
  summarise(total_rows   = n(),
            with_yoy_log = sum(!is.na(yoy_log_w6)),
            with_yoy_pct = sum(!is.na(yoy_prop_w6)),   # the % version
            distinct_elections = n_distinct(paste(state_key, Year, month)[!is.na(yoy_log_w6)]))
## some sanity checks
nrow(final_onion); nrow(tcpd %>% filter(Year <= 2023))   # should be equal
onion_join %>% count(state_key, match_key, year, month) %>% filter(n > 1)   # should be 0 rows
### okay same number, and no repeats

##how many elections with price attached
final_onion %>% filter(!is.na(yoy_log_w6)) %>%
  distinct(state_key, Year, month) %>% nrow()   # distinct elections with price

final_onion %>% filter(state_key == "uttar pradesh", tcpd_key == "allahabad", !is.na(yoy_log_w6)) %>%
  distinct(District_Name, Year, month, match_key, yoy_log_w6, modal_price_avg)

## pre 2013 present but without price 
final_onion %>% filter(Year < 2013) %>%
  summarise(rows = n(), with_price = sum(!is.na(yoy_log_w6)))

# state-months that HAD onion price (the 40) but lost it at the district merge
cov_states <- onion_yoy %>% filter(!is.na(yoy_log_w6), is_election_month) %>%
  distinct(state_key = norm_state(State), Year = year, month)

merged_states <- final_onion %>% filter(!is.na(yoy_log_w6)) %>%
  distinct(state_key, Year, month)

anti_join(cov_states, merged_states, by = c("state_key","Year","month")) %>%
  arrange(state_key, Year) %>% as.data.frame()

getwd()
setwd('~/Documents/Thesis LSE')
final_onion<- read.csv('final_onion_merge_new.csv')

######## REGRESSION TIME

library(dplyr); library(fixest)

# main = drop by-elections (final_onion is candidate-level)
main <- final_onion %>% filter(Poll_No == 0)

# ---- winner per constituency-election (defines next election's incumbent) ----
winners <- main %>%
  filter(Position == 1) %>%
  transmute(State_Name, Constituency_Name, Constituency_No, Year,
            winner_party = Party,
            winner_vs    = Vote_Share_Percentage,
            turnout      = Turnout_Percentage,
            margin       = Margin_Percentage,
            enop         = ENOP) %>%
  distinct()

# ---- each party's total VS per constituency-election (aggregate multi-candidate parties) ----
party_vs <- main %>%
  group_by(State_Name, Constituency_Name, Constituency_No, Year, Party) %>%
  summarise(party_vs = sum(Vote_Share_Percentage, na.rm = TRUE), .groups = "drop")

# ---- constituency-election frame with attributes + price ----
ce <- main %>%
  distinct(State_Name, Constituency_Name, Constituency_No, Year, month,
           District_Name, Constituency_Type, Electors, yoy_log_w6) %>%
  group_by(State_Name, Constituency_Name, Constituency_No, Year) %>%
  summarise(month         = first(month),
            District_Name = first(District_Name),
            reserved      = as.integer(first(Constituency_Type) %in% c("SC","ST")),
            Electors      = first(Electors),
            yoy_log_w6    = first(yoy_log_w6),
            .groups = "drop")
## rebuilding runner up 
table(final_onion$Position)   # do you still have Position == 2 rows?

runnerup_info <- final_onion %>%
  filter(Position == 2) %>%
  group_by(State_Name, Assembly_No, Constituency_No, Year) %>%
  slice_max(Vote_Share_Percentage, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(
    State_Name, Assembly_No, Constituency_No, Year,
    runnerup_party      = Party,
    runnerup_party_type = Party_Type_TCPD,
    runnerup_vs         = Vote_Share_Percentage,
    runnerup_major = as.integer(Party_Type_TCPD %in% c("National Party","State-based Party"))
  )

runnerup_info %>% count(State_Name, Assembly_No, Constituency_No, Year) %>% filter(n > 1)

# attach this election's winner
ce <- ce %>%
  left_join(winners,
            by = c("State_Name","Constituency_Name","Constituency_No","Year"))

# attach runner-up info (the credibility vars) — one-to-one, runnerup_info is unique
ce <- ce %>%
  left_join(runnerup_info,
            by = c("State_Name","Constituency_No","Year"))

# ---- LAGS within constituency, WITHIN DelimID (never cross the 2008 boundary) ----
ce <- ce %>%
  arrange(State_Name, Constituency_Name, Constituency_No, Year) %>%
  group_by(State_Name, Constituency_Name, Constituency_No) %>%
  mutate(incumbent_party   = lag(winner_party),   # who won LAST election = this election's incumbent
         lag_incumbent_vs  = lag(winner_vs),
         lag_turnout       = lag(turnout),
         lag_margin        = lag(margin),
         lag_enop          = lag(enop),
         lag_runnerup_vs   = lag(runnerup_vs),    # t-1 challenger strength
         lag_runnerup_major= lag(runnerup_major)) %>%  # t-1 challenger credibility
  ungroup()

# ---- DV: incumbent party's VS THIS election (0 if it didn't recontest) ----
ce <- ce %>%
  left_join(party_vs,
            by = c("State_Name","Constituency_Name","Constituency_No","Year",
                   "incumbent_party" = "Party")) %>%
  mutate(incumbent_voteshare = ifelse(is.na(party_vs) & !is.na(incumbent_party),
                                      0, party_vs))
# ---- STATE GOVERNMENT (plurality party per state-election), then join onto ce ----
state_ruling <- final_onion %>%          # or tcpd, if final_onion isn't the full panel
  filter(Poll_No == 0, Position == 1) %>%
  count(State_Name, Year, Party, name = "seats") %>%
  group_by(State_Name, Year) %>%
  slice_max(seats, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(State_Name, Year, state_ruling_party = Party)

ce <- ce %>%
  left_join(state_ruling, by = c("State_Name", "Year"))
####
## new reg w centre state aligned
# ---- analysis frame + alignment variables ----
reg_onion <- ce %>%
  filter(!is.na(yoy_log_w6),          # elections with onion price (2013+)
         !is.na(lag_incumbent_vs)) %>%  # must have a real t-1 (drops each seat's first, DelimID-safe)
  mutate(state = factor(State_Name),
         centre_party = ifelse(Year < 2014 | (Year == 2014 & month <= 5), "INC", "BJP"),
         # existing SEAT-level alignment (incumbent party = centre) — kept
         aligned = case_when(
           is.na(incumbent_party)          ~ NA_real_,
           incumbent_party == centre_party ~ 1,
           TRUE                            ~ 0),
         # NEW: GOVERNMENTAL centre-state alignment (state ruling party = centre)
         aligned_state_centre = case_when(
           is.na(state_ruling_party)          ~ NA_real_,
           state_ruling_party == centre_party ~ 1,
           TRUE                               ~ 0))



##### ignore?
reg_onion <- ce %>%
  filter(!is.na(yoy_log_w6),          # elections with onion price (2013+)
         !is.na(lag_incumbent_vs)) %>%  # must have a real t-1 (drops each seat's first, DelimID-safe)
  mutate(state = factor(State_Name),
         centre_party = ifelse(Year < 2014 | (Year == 2014 & month <= 5), "INC", "BJP"),
         aligned = case_when(
           is.na(incumbent_party)          ~ NA_real_,
           incumbent_party == centre_party ~ 1,
           TRUE                            ~ 0))

cat("N constituency-elections (onion, w6):", nrow(reg_onion), "\n")

###checks

summary(reg_onion$yoy_log_w6)                     # centred near 0, sane range
table(reg_onion$aligned, useNA = "ifany")         # mix of 0/1, not all one value
mean(reg_onion$incumbent_voteshare == 0, na.rm=TRUE)  # share of non-recontest zeros — sanity
nrow(reg_onion) 
summary(reg_onion$yoy_log_w6)

### REG 1 - YOY 6 ONION 

library(fixest)

d <- reg_onion
d$state_dist <- interaction(d$State_Name, d$District_Name, drop = TRUE)
# then cluster = ~ state_dist
d$price <- d$yoy_log_w6   # alias for cleaner labels


# ensure the categorical moderators exist
d <- transform(d,
               marginal_5 = as.integer(lag_margin <= 5),
               switchable = as.integer(lag_margin <= 5 & lag_runnerup_major == 1))

# 1. Baseline
m1 <- feols(incumbent_voteshare ~ price + aligned +
              lag_incumbent_vs + Electors + lag_turnout
            | state^Year + reserved, cluster = ~District_Name, data = d)
etable(m1)
m0 <- feols(incumbent_voteshare ~ price
            | state^Year + reserved, cluster = ~District_Name, data = d)
etable(m0)
# 2. Competitiveness (marginal ≤5 dummy)
m_marg <- feols(incumbent_voteshare ~ price * marginal_5 + aligned +
                  lag_incumbent_vs + Electors + lag_turnout
                | state^Year , cluster = ~District_Name, data = d)
etable(m_marg)
# 3. ENOP
m_enop <- feols(incumbent_voteshare ~ price * lag_enop + aligned +
                  lag_incumbent_vs + Electors + lag_turnout
                | state^Year + reserved, cluster = ~District_Name, data = d)

# 4. Switchable (competitive AND credible alternative)
m_switch <- feols(incumbent_voteshare ~ price * switchable + aligned +
                    lag_incumbent_vs + Electors + lag_turnout
                  | state^Year + reserved, cluster = ~District_Name, data = d)

etable(m1, m_marg, m_enop, m_switch)   # quick console check
### fixed regressions
library(fixest); library(dplyr)
d <- reg_onion_w6

library(fixest); library(dplyr)
d <- reg_onion_w6 %>%
  mutate(reserved     = as.integer(reserved),                        # ensure 0/1
         state_dist   = interaction(State_Name, District_Name, drop = TRUE))

m0 <- feols(incumbent_voteshare ~ price | cluster=~state_dist, data=d)
m1 <- feols(incumbent_voteshare ~ price + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
m_marg   <- feols(incumbent_voteshare ~ price*marginal_5 + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
m_enop   <- feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
m_switch <- feols(incumbent_voteshare ~ price*switchable + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)

m_check   <- feols(incumbent_voteshare ~ price*marginal_5  | state^Year, cluster=~state_dist, data=d)
etable(m_check)

etable(m0, m1, m_marg, m_enop, m_switch, headers=c("Price only","+ Controls","Marginal","ENOP","Switchable"))
etable(m0, m1, m_marg, m_enop, m_switch,
       headers = c("Price only","+ Controls","Marginal","ENOP","Switchable"))

### SAVING AS TABLE 
library(modelsummary); library(kableExtra)

cm <- c(
  "price"                = "Onion price shock (log YoY, 6mo)",
  "price:marginal_5"     = "Shock × Marginal seat (≤5pp)",
  "price:lag_enop"       = "Shock × ENOP (t-1)",
  "price:switchable"     = "Shock × Switchable (competitive & credible)",
  "marginal_5"           = "Marginal seat (≤5pp)",
  "lag_enop"             = "ENOP (t-1)",
  "switchable"           = "Switchable",
  "aligned"              = "Centre-state aligned",
  "lag_incumbent_vs"     = "Incumbent VS (t-1)",
  "lag_turnout"          = "Turnout (t-1)",
  "Electors"             = "Electors")

gof <- list(
  list("raw"="nobs","clean"="N","fmt"=0),
  list("raw"="r.squared","clean"="R²","fmt"=3))

# FE indicator rows
fe_rows <- tibble::tribble(
  ~term,                    ~m1,   ~m2,   ~m3,   ~m4,
  "State × Year FE",        "Yes", "Yes", "Yes", "Yes",
  "Reservation FE",         "Yes", "Yes", "Yes", "Yes")
attr(fe_rows, "position") <- c(21, 22)   # push FE rows near the bottom; adjust if needed

tbl <- modelsummary(
  list("Baseline"=m1, "Marginal"=m_marg, "ENOP"=m_enop, "Switchable"=m_switch),
  coef_map = cm, gof_map = gof, add_rows = fe_rows,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Onion price shocks and incumbent vote share (6-month window)",
  notes = "OLS. SEs clustered by district in parentheses. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "kableExtra") %>%
  add_header_above(c(" " = 1, "Onion (6 months)" = 4)) %>%
  kable_classic(full_width = FALSE, html_font = "Times New Roman")

tbl   # renders in Viewer → Export → Save as Image
save_kable(tbl, "final_onion_reg_6yoy.png", zoom = 3)

library(modelsummary)
modelsummary(
  list("Baseline"=m1,"Marginal"=m_marg,"ENOP"=m_enop,"Switchable"=m_switch),
  coef_map = cm, gof_map = gof, add_rows = fe_rows,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Onion price shocks and incumbent vote share (6-month window)",
  notes = "OLS. SEs clustered by district in parentheses. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "final_onion_reg_6yoy.docx")

###

tbl <- modelsummary(
  list("Baseline"=m1, "Marginal"=m_marg, "ENOP"=m_enop, "Switchable"=m_switch),
  coef_map = cm, gof_map = gof, add_rows = fe_rows,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Onion price shocks and incumbent vote share (6-month window)",
  notes = "OLS. SEs clustered by district in parentheses. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "kableExtra") %>%
  add_header_above(c(" " = 1, "Onion (6 months)" = 4)) %>%
  kable_classic(full_width = FALSE, html_font = "Times New Roman") %>%
  row_spec(0, extra_css = "border-bottom: 1px solid black;") %>%   # rule under headers
  kable_styling(font_size = 11)                                     # tighter

save_kable(tbl, "final_onion_reg_6yoy.png", zoom = 3)

cm_short <- c(
  "price"            = "Onion price shock (log YoY, 6mo)",
  "price:marginal_5" = "Shock × Marginal seat (≤5pp)",
  "price:lag_enop"   = "Shock × ENOP (t-1)",
  "price:switchable" = "Shock × Switchable",
  "marginal_5"       = "Marginal seat (≤5pp)",
  "lag_enop"         = "ENOP (t-1)",
  "switchable"       = "Switchable",
  "aligned"          = "Centre-state aligned")     # kept visible — it's a finding

ctrl_row <- tibble::tribble(
  ~term,                       ~m1,   ~m2,   ~m3,   ~m4,
  "Lagged controls",           "Yes", "Yes", "Yes", "Yes",   # turnout, electors, incumbent VS(t-1)
  "State × Year FE",           "Yes", "Yes", "Yes", "Yes",
  "Reservation FE",            "Yes", "Yes", "Yes", "Yes")

tbl <- modelsummary(
  list("Baseline"=m1,"Marginal"=m_marg,"ENOP"=m_enop,"Switchable"=m_switch),
  coef_map = cm_short, gof_map = gof, add_rows = ctrl_row,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Onion price shocks and incumbent vote share (6-month window)",
  notes = "OLS. Lagged controls: incumbent vote share, turnout, and margin (t-1), and number of electors. SEs clustered by district in parentheses. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "kableExtra") %>%
  add_header_above(c(" " = 1, "Onion (6 months)" = 4)) %>%
  kable_classic(full_width = FALSE, html_font = "Times New Roman")

save_kable(tbl, "final_onion_reg_6yoy.png", zoom = 3)

### YOY 3 AND 12 MONTHS 

# winners, party_vs, runnerup_info: ALREADY BUILT — leave alone

# rebuild ONLY ce, carrying all three windows
ce_all <- main %>%
  distinct(State_Name, Constituency_Name, Constituency_No, Year, month,
           District_Name, Constituency_Type, Electors,
           yoy_log_w3, yoy_log_w6, yoy_log_w12) %>%
  group_by(State_Name, Constituency_Name, Constituency_No, Year) %>%
  summarise(month=first(month), District_Name=first(District_Name),
            reserved=as.integer(first(Constituency_Type) %in% c("SC","ST")),
            Electors=first(Electors),
            yoy_log_w3=first(yoy_log_w3), yoy_log_w6=first(yoy_log_w6),
            yoy_log_w12=first(yoy_log_w12), .groups="drop") %>%
  left_join(winners,       by=c("State_Name","Constituency_Name","Constituency_No","Year")) %>%
  left_join(runnerup_info, by=c("State_Name","Constituency_No","Year")) %>%
  arrange(State_Name, Constituency_Name, Constituency_No, Year) %>%
  group_by(State_Name, Constituency_Name, Constituency_No) %>%
  mutate(incumbent_party=lag(winner_party), lag_incumbent_vs=lag(winner_vs),
         lag_turnout=lag(turnout), lag_margin=lag(margin), lag_enop=lag(enop),
         lag_runnerup_vs=lag(runnerup_vs), lag_runnerup_major=lag(runnerup_major)) %>%
  ungroup()

library(dplyr); library(fixest); library(modelsummary)

# ---- reg builder: filter to a window, join DV, build vars ----
make_reg <- function(ce, treat) {
  ce %>%
    filter(!is.na(.data[[treat]]), !is.na(lag_incumbent_vs)) %>%
    distinct(State_Name, Constituency_Name, Constituency_No, Year, .keep_all = TRUE) %>%
    left_join(party_vs,
              by = c("State_Name","Constituency_Name","Constituency_No","Year",
                     "incumbent_party" = "Party"),
              relationship = "many-to-one") %>%
    mutate(incumbent_voteshare = ifelse(is.na(party_vs) & !is.na(incumbent_party), 0, party_vs),
           state        = factor(State_Name),
           price        = .data[[treat]],
           marginal_5   = as.integer(lag_margin <= 5),
           switchable   = as.integer(lag_margin <= 5 & lag_runnerup_major == 1),
           centre_party = ifelse(Year < 2014 | (Year == 2014 & month <= 5), "INC", "BJP"),
           aligned = case_when(is.na(incumbent_party) ~ NA_real_,
                               incumbent_party == centre_party ~ 1, TRUE ~ 0))
}

reg_onion_w3  <- make_reg(ce_all, "yoy_log_w3")
reg_onion_w6  <- make_reg(ce_all, "yoy_log_w6")     # sanity check
reg_onion_w12 <- make_reg(ce_all, "yoy_log_w12")

cat("w3:", nrow(reg_onion_w3), " w6:", nrow(reg_onion_w6),
    " w12:", nrow(reg_onion_w12), "\n")   # w6 should be 3532

# ---- models (same four for any window) ----
run_models <- function(d) list(
  "Baseline"   = feols(incumbent_voteshare ~ price + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d),
  "Marginal"   = feols(incumbent_voteshare ~ price*marginal_5 + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d),
  "ENOP"       = feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d),
  "Switchable" = feols(incumbent_voteshare ~ price*switchable + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d))

# ---- compact table: shock + interactions + alignment only ----
cm_short <- c(
  "price"            = "Onion price shock (log YoY)",
  "price:marginal_5" = "Shock × Marginal (≤5pp)",
  "price:lag_enop"   = "Shock × ENOP (t-1)",
  "price:switchable" = "Shock × Switchable",
  "aligned"          = "Centre-state aligned")

gof <- list(list("raw"="nobs","clean"="N","fmt"=0),
            list("raw"="r.squared","clean"="R²","fmt"=3))

ctrl_row <- tibble::tribble(~term, ~`Baseline`,~`Marginal`,~`ENOP`,~`Switchable`,
                            "Controls & moderator terms","Yes","Yes","Yes","Yes",
                            "State × Year FE","Yes","Yes","Yes","Yes",
                            "Reservation FE","Yes","Yes","Yes","Yes")

save_tbl <- function(d, span, file) {
  modelsummary(run_models(d), coef_map = cm_short, gof_map = gof, add_rows = ctrl_row,
               stars = c('*'=.05,'**'=.01,'***'=.001),
               title = paste0("Onion price shocks and incumbent vote share (", span, ")"),
               notes = "OLS. Controls: incumbent VS, turnout, margin (t-1), electors; moderator main effects included. SEs clustered by district. * p<0.05, ** p<0.01, *** p<0.001.",
               output = file)
}

save_tbl(reg_onion_w3,  "3-month window",  "final_onion_reg_3yoy.docx")
save_tbl(reg_onion_w12, "12-month window", "final_onion_reg_12yoy.docx")


### checking the 12 month regression

library(fixest)

m_enop_w12 <- feols(
  incumbent_voteshare ~ price * lag_enop + aligned +
    lag_incumbent_vs + Electors + lag_turnout
  | state^Year + reserved,
  cluster = ~ District_Name, data = reg_onion_w12)

summary(m_enop_w12)

# the price×enop coefficient at each window
sapply(list(w3=reg_onion_w3, w6=reg_onion_w6, w12=reg_onion_w12), function(d){
  m <- feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d)
  c(coef = coef(m)["price:lag_enop"], p = fixest::pvalue(m)["price:lag_enop"])
})

# margin's main effect WITHOUT lagged VS in the model — should get bigger/significant
feols(incumbent_voteshare ~ marginal_5 + aligned + lag_turnout | state^Year + reserved,
      cluster=~District_Name, data=reg_onion_w6) |> summary()


####### LOWKEY NEED TO RUN ALL THIS AGAIN - FINAL
library(fixest); library(dplyr); library(modelsummary)

d <- reg_onion_w6 %>%
  mutate(reserved   = as.integer(reserved),
         state_dist = interaction(State_Name, District_Name, drop = TRUE))

# ---------- TABLE 1: competitiveness build-up (price ±controls, margin ±controls) ----------
t1_price_nc   <- feols(incumbent_voteshare ~ price | state^Year, cluster=~state_dist, data=d)
t1_price_c    <- feols(incumbent_voteshare ~ price + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
t1_marg_nc    <- feols(incumbent_voteshare ~ price*marginal_5 | state^Year, cluster=~state_dist, data=d)
t1_marg_c     <- feols(incumbent_voteshare ~ price*marginal_5 + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
etable(t1_price_nc)

t1_marg_c     <- feols(incumbent_voteshare ~ price*marginal_5 + aligned_state_centre +lag_incumbent_vs + Electors + lag_turnout + reserved | state+Year, cluster=~state_dist, data=d)
etable(t1_marg_c)

cm1 <- c(
  "price"            = "Onion price shock (log YoY, 6mo)",
  "price:marginal_5" = "Shock × Marginal seat (≤5pp)",
  "marginal_5"       = "Marginal seat (≤5pp)",
  "aligned"          = "Centre-state aligned",
  "lag_incumbent_vs" = "Incumbent VS (t-1)",
  "lag_turnout"      = "Turnout (t-1)",
  "Electors"         = "Electors",
  "reserved"         = "Reserved seat")

gof <- list(list("raw"="nobs","clean"="N","fmt"=0),
            list("raw"="r.squared","clean"="R²","fmt"=3))

ctrl_row1 <- tibble::tribble(
  ~term,             ~m1,  ~m2,  ~m3,  ~m4,
  "Controls",        "No", "Yes","No", "Yes",
  "State × Year FE", "Yes","Yes","Yes","Yes")

modelsummary(
  list("Baseline"=t1_price_nc, "Baseline + controls"=t1_price_c, "Margin Interaction"=t1_marg_nc, "Margin + controls"=t1_marg_c),
  coef_map = cm1, gof_map = gof, add_rows = ctrl_row1,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Onion price shocks and incumbent vote share: competitiveness (6-month window)",
  notes = "OLS. Columns 1–2 = price main effect; 3–4 = price × marginal-seat interaction; with and without controls. SEs clustered by state-district. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "final_onion_competitiveness_6yoy.docx")

# ---------- TABLE 2: ENOP and Switchable (with controls) ----------
t2_enop   <- feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
t2_switch <- feols(incumbent_voteshare ~ price*switchable + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)

cm2 <- c(
  "price"            = "Onion price shock (log YoY, 6mo)",
  "price:lag_enop"   = "Shock × ENOP (t-1)",
  "price:switchable" = "Shock × Switchable",
  "lag_enop"         = "ENOP (t-1)",
  "switchable"       = "Switchable",
  "aligned"          = "Centre alignment")     # keep visible; renamed (see below)

ctrl_row2 <- tibble::tribble(
  ~term,             ~m1,   ~m2,
  "Controls",        "Yes", "Yes",
  "State × Year FE", "Yes", "Yes")

modelsummary(
  list("ENOP"=t2_enop, "Switchable"=t2_switch),
  coef_map = cm2, gof_map = gof, add_rows = ctrl_row2,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Onion price shocks and incumbent vote share: fragmentation and switchability (6-month window)",
  notes = "OLS. Controls: incumbent VS, turnout (t-1), alignment, electors, reservation. SEs clustered by state-district. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "final_onion_enop_switch_6yoy.docx")

#### 12 and 3 month new final regressions

library(fixest); library(dplyr); library(modelsummary)

# helper: build the 5 models for any window's data
run5 <- function(df) {
  df <- df %>% mutate(reserved = as.integer(reserved),
                      state_dist = interaction(State_Name, District_Name, drop=TRUE))
  list(
    "Price"      = feols(incumbent_voteshare ~ price | state^Year, cluster=~state_dist, data=df),
    "Price+ctrl" = feols(incumbent_voteshare ~ price + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=df),
    "Marginal"   = feols(incumbent_voteshare ~ price*marginal_5 + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=df),
    "ENOP"       = feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=df),
    "Switchable" = feols(incumbent_voteshare ~ price*switchable + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=df))
}

cm <- c(
  "price"            = "Onion price shock (log YoY)",
  "price:marginal_5" = "Shock × Marginal (≤5pp)",
  "price:lag_enop"   = "Shock × ENOP (t-1)",
  "price:switchable" = "Shock × Switchable",
  "aligned"          = "Incumbent aligned with Centre")   # renamed

gof <- list(list("raw"="nobs","clean"="N","fmt"=0),
            list("raw"="r.squared","clean"="R²","fmt"=3))

ctrl_row <- tibble::tribble(
  ~term,             ~m1,  ~m2,  ~m3,  ~m4,  ~m5,
  "Controls",        "No", "Yes","Yes","Yes","Yes",
  "State × Year FE", "Yes","Yes","Yes","Yes","Yes")

save5 <- function(df, span, file) {
  modelsummary(run5(df), coef_map=cm, gof_map=gof, add_rows=ctrl_row,
               stars=c('*'=.05,'**'=.01,'***'=.001),
               title=paste0("Onion price shocks and incumbent vote share (", span, ")"),
               notes="OLS. Column 1 = price without controls; 2–5 add controls (incumbent VS, turnout (t-1), electors, reservation). SEs clustered by state-district. * p<0.05, ** p<0.01, *** p<0.001.",
               output=file)
}

save5(reg_onion_w3,  "3-month window",  "final_onion_reg_3yoy.docx")
save5(reg_onion_w12, "12-month window", "final_onion_reg_12yoy.docx")



#### new alignment 
library(fixest); library(dplyr); library(modelsummary)

d <- reg_onion_w6 %>%
  mutate(reserved = as.integer(reserved),
         state_dist = interaction(State_Name, District_Name, drop=TRUE))

n_dist <- n_distinct(paste(d$State_Name, d$District_Name))   # districts in this sample

# ---------- TABLE 1: competitiveness build-up ----------
t1_price_nc <- feols(incumbent_voteshare ~ price | state^Year, cluster=~state_dist, data=d)
t1_price_c  <- feols(incumbent_voteshare ~ price + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
t1_marg_nc  <- feols(incumbent_voteshare ~ price*marginal_5 | state^Year, cluster=~state_dist, data=d)
t1_marg_c   <- feols(incumbent_voteshare ~ price*marginal_5 + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)

cm1 <- c(
  "price"            = "Onion price shock (log YoY, 6mo)",
  "price:marginal_5" = "Shock × Marginal seat (≤5pp)",
  "marginal_5"       = "Marginal seat (≤5pp)",
  "aligned"          = "Incumbent aligned with Centre")

gof <- list(list("raw"="nobs","clean"="N","fmt"=0),
            list("raw"="r.squared","clean"="R²","fmt"=3))


# Table 1 — put Districts row immediately after N
ctrl_row1 <- tibble::tribble(
  ~term,             ~m1,  ~m2,  ~m3,  ~m4,
  "Districts",       as.character(n_dist), as.character(n_dist), as.character(n_dist), as.character(n_dist),
  "Controls",        "No", "Yes","No", "Yes",
  "State × Year FE", "Yes","Yes","Yes","Yes")

modelsummary(
  list("Price"=t1_price_nc, "Price"=t1_price_c, "Margin"=t1_marg_nc, "Margin"=t1_marg_c),
  coef_map = cm1, gof_map = gof, add_rows = ctrl_row1,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Onion price shocks and incumbent vote share: competitiveness (6-month window)",
  notes = "Notes: OLS. The dependent variable is the incumbent party's constituency vote share, coded zero where the incumbent did not recontest. The onion price shock is the log year-on-year change in wholesale prices over the six months preceding the election. Columns 1–2 report the price main effect; columns 3–4 add its interaction with a marginal-seat indicator (previous margin ≤5 pp). Even-numbered columns include controls for lagged incumbent vote share, lagged turnout, electorate size, and reservation status. All models include state-by-year fixed effects; standard errors are clustered by district. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "final_onion_competitiveness_6yoy.docx")

# ---------- TABLE 2: ENOP & Switchable (ALL controls hidden, incl. incumbent VS) ----------
t2_enop   <- feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
t2_switch <- feols(incumbent_voteshare ~ price*switchable + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)

cm2 <- c(
  "price"            = "Onion price shock (log YoY, 6mo)",
  "price:lag_enop"   = "Shock × ENOP (t-1)",
  "price:switchable" = "Shock × Switchable",
  "lag_enop"         = "ENOP (t-1)",
  "switchable"       = "Switchable")

ctrl_row2 <- tibble::tribble(
  ~term,             ~m1,   ~m2,
  "Districts",       as.character(n_dist), as.character(n_dist),
  "Controls",        "Yes", "Yes",
  "State × Year FE", "Yes", "Yes")

modelsummary(
  list("ENOP"=t2_enop, "Switchable"=t2_switch),
  coef_map = cm2, gof_map = gof, add_rows = ctrl_row2,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Onion price shocks and incumbent vote share: fragmentation and switchability (6-month window)",
  notes = "OLS. DV: incumbent party's constituency vote share (0 if not recontesting). All models include controls (lagged incumbent VS, turnout, electorate, reservation, incumbent party aligned with centre) and state-by-year FE; SEs clustered by state-district. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "final_onion_enop_switch_6yoy.docx")

#### 3 and 12 final

library(fixest); library(dplyr); library(modelsummary)

run5 <- function(df) {
  df <- df %>% mutate(reserved = as.integer(reserved),
                      state_dist = interaction(State_Name, District_Name, drop=TRUE))
  list(
    "Price"      = feols(incumbent_voteshare ~ price | state^Year, cluster=~state_dist, data=df),
    "Price+ctrl" = feols(incumbent_voteshare ~ price + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=df),
    "Marginal"   = feols(incumbent_voteshare ~ price*marginal_5 + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=df),
    "ENOP"       = feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=df),
    "Switchable" = feols(incumbent_voteshare ~ price*switchable + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=df))
}

# only shock + interactions + moderator main effects shown; ALL controls (incl. aligned) hidden
cm <- c(
  "price"            = "Onion price shock (log YoY)",
  "price:marginal_5" = "Shock × Marginal (≤5pp)",
  "price:lag_enop"   = "Shock × ENOP (t-1)",
  "price:switchable" = "Shock × Switchable",
  "marginal_5"       = "Marginal seat (≤5pp)",
  "lag_enop"         = "ENOP (t-1)",
  "switchable"       = "Switchable")

gof <- list(list("raw"="nobs","clean"="N","fmt"=0),
            list("raw"="r.squared","clean"="R²","fmt"=3))

save5 <- function(df, span, file) {
  nd <- n_distinct(paste(df$State_Name, df$District_Name))
  ctrl_row <- tibble::tribble(
    ~term,             ~m1,  ~m2,  ~m3,  ~m4,  ~m5,
    "Districts",       as.character(nd),as.character(nd),as.character(nd),as.character(nd),as.character(nd),
    "Controls",        "No", "Yes","Yes","Yes","Yes",
    "State × Year FE", "Yes","Yes","Yes","Yes","Yes")
  modelsummary(run5(df), coef_map=cm, gof_map=gof, add_rows=ctrl_row,
               stars=c('*'=.05,'**'=.01,'***'=.001),
               title=paste0("Onion price shocks and incumbent vote share (", span, ")"),
               notes="OLS regressions. The dependent variable is the incumbent party's constituency vote share (coded 0 if the incumbent did not recontest). Column 1 excludes controls; columns 2–5 include controls (lagged incumbent vote share, lagged turnout, electorate size, reservation status, and centre alignment). All models include state-by-year fixed effects, with standard errors clustered by state-district. * p<0.05, ** p<0.01, *** p<0.001.",
               output=file)
}

save5(reg_onion_w3,  "3-month window",  "final_onion_reg_3yoy.docx")
save5(reg_onion_w12, "12-month window", "final_onion_reg_12yoy.docx")


loadhistory()
load('TOP_analysis.R')

##### doing reg again for centre state aligned - 6 months
library(fixest); library(dplyr); library(modelsummary)
library(fixest); library(dplyr)
d <- reg_onion

d <- reg_onion_w6 %>%
  mutate(reserved = as.integer(reserved),
         state_dist = interaction(State_Name, District_Name, drop=TRUE))
n_dist <- n_distinct(paste(d$State_Name, d$District_Name))

# ---------- TABLE 1: competitiveness build-up ----------
o_price_nc <- feols(incumbent_voteshare ~ price | state+Year + reserved, cluster=~state_dist, data=d)
o_price_c  <- feols(incumbent_voteshare ~ price + aligned_state_centre + lag_incumbent_vs + Electors + lag_turnout | state + Year + reserved, cluster=~state_dist, data=d)
o_marg_nc  <- feols(incumbent_voteshare ~ price*marginal_5 | state+Year + reserved, cluster=~state_dist, data=d)
o_marg_c   <- feols(incumbent_voteshare ~ price*marginal_5 + aligned_state_centre + lag_incumbent_vs + Electors + lag_turnout | state+Year + reserved, cluster=~state_dist, data=d)

etable(o_price_nc)
etable(o_marg_c)

cm1 <- c(
  "price"                 = "Onion price shock (log YoY, 6mo)",
  "price:marginal_5"      = "Shock × Marginal seat (≤5pp)",
  "marginal_5"            = "Marginal seat (≤5pp)",
  "aligned_state_centre"  = "State–Centre aligned")
gof <- list(list("raw"="nobs","clean"="N","fmt"=0),
            list("raw"="r.squared","clean"="R²","fmt"=3))

ctrl_row1 <- tibble::tribble(
  ~term,             ~m1,  ~m2,  ~m3,  ~m4,
  "Districts",       as.character(n_dist), as.character(n_dist), as.character(n_dist), as.character(n_dist),
  "Controls",        "No", "Yes","No", "Yes",
  "State × Year FE", "Yes","Yes","Yes","Yes",
  "Reservation FE",  "Yes","Yes","Yes","Yes")

modelsummary(
  list("Price"=o_price_nc, "Price"=o_price_c, "Margin"=o_marg_nc, "Margin"=o_marg_c),
  coef_map = cm1, gof_map = gof, add_rows = ctrl_row1,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Onion price shocks and incumbent vote share: competitiveness (6-month window)",
  notes = "Notes: OLS. The dependent variable is the incumbent party's constituency vote share, coded zero where the incumbent did not recontest. The onion price shock is the log year-on-year change in wholesale prices over the six months preceding the election. Columns 1–2 report the price main effect; columns 3–4 add its interaction with a marginal-seat indicator (previous margin ≤5 pp). Even-numbered columns include controls for lagged incumbent vote share, lagged turnout, and electorate size. All models include state-by-year and reservation fixed effects; standard errors are clustered by district. State–Centre aligned = state governing party matches the party at the centre. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "onion_competitiveness_6yoy_statealign.docx")

# ---------- TABLE 2: ENOP & Switchable ----------
o_enop   <- feols(incumbent_voteshare ~ price*lag_enop + aligned_state_centre + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~state_dist, data=d)
o_switch <- feols(incumbent_voteshare ~ price*switchable + aligned_state_centre + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~state_dist, data=d)

cm2 <- c(
  "price"            = "Onion price shock (log YoY, 6mo)",
  "price:lag_enop"   = "Shock × ENOP (t-1)",
  "price:switchable" = "Shock × Switchable",
  "lag_enop"         = "ENOP (t-1)",
  "switchable"       = "Switchable")

ctrl_row2 <- tibble::tribble(
  ~term,             ~m1,   ~m2,
  "Districts",       as.character(n_dist), as.character(n_dist),
  "Controls",        "Yes", "Yes",
  "State × Year FE", "Yes", "Yes",
  "Reservation FE",  "Yes", "Yes")

modelsummary(
  list("ENOP"=o_enop, "Switchable"=o_switch),
  coef_map = cm2, gof_map = gof, add_rows = ctrl_row2,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Onion price shocks and incumbent vote share: fragmentation and switchability (6-month window)",
  notes = "OLS. DV: incumbent party's constituency vote share (0 if not recontesting). All models include controls (lagged incumbent VS, turnout, electorate) and state-by-year and reservation fixed effects; SEs clustered by state-district. State–Centre aligned = state governing party matches the party at the centre. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "onion_enop_switch_6yoy_statealign.docx")

# how much does price vary WITHIN state-year? (the variation your design uses)
summary(feols(yoy_log_w6 ~ 1 | state^Year, data = reg_onion))  # residual = within-state-year price variation
# and R2 of that: how much of price is between vs within state-year

library(dplyr)
cov <- function(d, name) d %>% summarise(
  commodity = name,
  states    = n_distinct(State_Name),
  districts = n_distinct(paste(State_Name, District_Name)),
  elections = n_distinct(paste(State_Name, Year)),
  N         = n())

bind_rows(cov(reg_onion, "Onion"),
          cov(reg_potato_w6, "Potato"),
          cov(reg_tomato_w6, "Tomato")) %>% as.data.frame()
library(fixest)

# residualize price on state^Year — what's left is the within-state-year variation your design uses
reg_onion$price_resid <- resid(feols(yoy_log_w6 ~ 1 | state^Year, data = reg_onion))

sd(reg_onion$yoy_log_w6)        # total price variation (log YoY)
sd(reg_onion$price_resid)       # within-state-year variation (what state^Year leaves you)
# ratio: how much of the price spread survives the FE
sd(reg_onion$price_resid) / sd(reg_onion$yoy_log_w6)
