gov_api<- '579b464db66ec23bdd0000010469058a130e4d167c1ea4af5a81e794'

library(httr); library(jsonlite); library(dplyr); library(lubridate)

api_key <- "579b464db66ec23bdd0000010469058a130e4d167c1ea4af5a81e794"

fetch_day_potato <- function(date_str) {
  tryCatch({
    resp <- GET(
      "https://api.data.gov.in/resource/35985678-0d79-46b4-9ed6-6f13308a1d24",
      query = list(
        `api-key` = api_key,
        format = "json",
        limit = 5000,
        `filters[Commodity]` = "Potato",       # <-- the only change from onion
        `filters[Arrival_Date]` = date_str
      )
    )
    txt  <- content(resp, "text", encoding = "UTF-8")
    data <- fromJSON(txt, flatten = TRUE)
    
    if (!is.null(data$records) && nrow(data$records) > 0) {
      x <- data$records
      x$Commodity_Code <- as.character(x$Commodity_Code)
      x$Arrival_Date   <- as.character(x$Arrival_Date)
      x$Min_Price      <- suppressWarnings(as.numeric(x$Min_Price))
      x$Max_Price      <- suppressWarnings(as.numeric(x$Max_Price))
      x$Modal_Price    <- suppressWarnings(as.numeric(x$Modal_Price))
      x$State          <- as.character(x$State)
      x$District       <- as.character(x$District)
      x$Market         <- as.character(x$Market)
      return(x)
    }
    return(NULL)
  }, error = function(e) { cat("Error on:", date_str, "\n"); NULL })
}

# does potato data exist for old dates? test a few years
for (d in c("15/06/2014","15/06/2016","15/06/2018","15/06/2020")) {
  r <- fetch_day_potato(d)
  cat(d, "->", if (is.null(r)) "EMPTY" else paste(nrow(r), "rows"), "\n")
}
# confirm early years are CONSISTENTLY populated across months, not just June
for (d in c("12/02/2011","18/05/2011","22/09/2011","08/12/2011",
            "14/03/2012","20/08/2012","11/01/2013","25/10/2013")) {
  r <- fetch_day_potato(d)
  cat(d, "->", if (is.null(r)) "EMPTY" else paste(nrow(r), "rows"), "\n")
}

library(dplyr); library(lubridate)

years <- 2011:2023
all_potato <- list()
counter <- 0

for (y in years) {
  for (m in 1:12) {
    dim <- days_in_month(ymd(paste0(y,"-",m,"-01")))
    for (d in 1:dim) {
      ds <- sprintf("%02d/%02d/%d", d, m, y)
      cat("Fetching:", ds, "\n")
      tmp <- fetch_day_potato(ds)
      if (!is.null(tmp)) all_potato[[length(all_potato)+1]] <- tmp
      counter <- counter + 1
      if (counter %% 50 == 0) {
        tryCatch(write.csv(bind_rows(all_potato), "potato_backup.csv", row.names = FALSE),
                 error = function(e) cat("backup skip\n"))
      }
      Sys.sleep(0.5)
    }
  }
}
potato_daily <- bind_rows(all_potato)
write.csv(potato_daily, "potato_daily_2011_2023.csv", row.names = FALSE)
cat("total rows:", nrow(potato_daily), "\n")

##### just 2011

library(httr); library(jsonlite); library(dplyr); library(lubridate); library(stringr)

api_key <- "579b464db66ec23bdd0000010469058a130e4d167c1ea4af5a81e794"

fetch_day_potato <- function(date_str) {
  tryCatch({
    resp <- GET("https://api.data.gov.in/resource/35985678-0d79-46b4-9ed6-6f13308a1d24",
                query = list(`api-key`=api_key, format="json", limit=5000,
                             `filters[Commodity]`="Potato", `filters[Arrival_Date]`=date_str))
    data <- fromJSON(content(resp,"text",encoding="UTF-8"), flatten=TRUE)
    if (!is.null(data$records) && nrow(data$records) > 0) {
      x <- data$records
      x$Modal_Price <- suppressWarnings(as.numeric(x$Modal_Price))
      x$State <- as.character(x$State); x$District <- as.character(x$District)
      x[, c("State","District","Modal_Price")]
    } else NULL
  }, error = function(e) NULL)
}

scrape_month_potato <- function(year, month) {
  ndays <- days_in_month(ymd(sprintf("%d-%02d-01", year, month)))
  day_list <- list()
  for (d in 1:ndays) {
    ds <- sprintf("%02d/%02d/%d", d, month, year)
    tmp <- fetch_day_potato(ds)
    if (!is.null(tmp)) day_list[[length(day_list)+1]] <- tmp
    Sys.sleep(0.4)
  }
  if (length(day_list) == 0) return(NULL)
  bind_rows(day_list) %>%
    filter(!is.na(Modal_Price), Modal_Price > 0) %>%
    mutate(State = str_to_title(str_trim(State)),
           District = str_to_title(str_trim(District))) %>%
    group_by(State, District) %>%
    summarise(modal_price_avg = mean(Modal_Price), n_obs = n(), .groups="drop") %>%
    mutate(year = year, month = month)
}

# ---- TEST: just 2011 ----
potato_test <- list()
for (m in 1:12) {
  cat("Month: 2011", m, "... ")
  mres <- scrape_month_potato(2011, m)
  if (!is.null(mres)) {
    potato_test[[length(potato_test)+1]] <- mres
    cat(nrow(mres), "districts\n")
  } else cat("empty\n")
  saveRDS(bind_rows(potato_test), "potato_2011_test.rds")
}

potato_2011 <- bind_rows(potato_test)
cat("\n2011 total district-months:", nrow(potato_2011), "\n")
print(head(potato_2011))
print(summary(potato_2011$modal_price_avg))

# test specific mid-2011 dates DIRECTLY (bypass the loop), with pauses between
Sys.sleep(5)
r1 <- fetch_day_potato("15/06/2011"); cat("Jun 2011:", if(is.null(r1)) "EMPTY" else nrow(r1), "\n")
Sys.sleep(5)
r2 <- fetch_day_potato("15/09/2011"); cat("Sep 2011:", if(is.null(r2)) "EMPTY" else nrow(r2), "\n")
Sys.sleep(5)
r3 <- fetch_day_potato("15/06/2016"); cat("Jun 2016:", if(is.null(r3)) "EMPTY" else nrow(r3), "\n")

library(httr); library(jsonlite); library(dplyr); library(lubridate); library(stringr)

api_key <- "579b464db66ec23bdd0000010469058a130e4d167c1ea4af5a81e794"

fetch_day_potato <- function(date_str) {
  tryCatch({
    resp <- GET("https://api.data.gov.in/resource/35985678-0d79-46b4-9ed6-6f13308a1d24",
                query = list(`api-key`=api_key, format="json", limit=5000,
                             `filters[Commodity]`="Potato", `filters[Arrival_Date]`=date_str))
    data <- fromJSON(content(resp,"text",encoding="UTF-8"), flatten=TRUE)
    if (!is.null(data$records) && nrow(data$records) > 0) {
      x <- data$records
      x$Modal_Price <- suppressWarnings(as.numeric(x$Modal_Price))
      x$State <- as.character(x$State); x$District <- as.character(x$District)
      x[, c("State","District","Modal_Price")]
    } else NULL
  }, error = function(e) NULL)
}

scrape_month_potato <- function(year, month) {
  ndays <- days_in_month(ymd(sprintf("%d-%02d-01", year, month)))
  day_list <- list()
  for (d in 1:ndays) {
    ds <- sprintf("%02d/%02d/%d", d, month, year)
    tmp <- fetch_day_potato(ds)
    if (is.null(tmp)) { Sys.sleep(3); tmp <- fetch_day_potato(ds) }   # retry on empty
    if (!is.null(tmp)) day_list[[length(day_list)+1]] <- tmp
    Sys.sleep(1.2)
  }
  if (length(day_list) == 0) return(NULL)
  bind_rows(day_list) %>%
    filter(!is.na(Modal_Price), Modal_Price > 0) %>%
    mutate(State = str_to_title(str_trim(State)),
           District = str_to_title(str_trim(District))) %>%
    group_by(State, District) %>%
    summarise(modal_price_avg = mean(Modal_Price), n_obs = n(), .groups="drop") %>%
    mutate(year = year, month = month)
}

# ---- CHUNK 1: 2012-2014 ----
potato_chunk <- list()
for (y in 2012:2014) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_potato(y, m)
    if (!is.null(mres)) {
      potato_chunk[[length(potato_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(potato_chunk), "potato_2012_2014.rds")   # save after every month
  }
}
cat("Chunk 2012-2014 done. Rows:", nrow(bind_rows(potato_chunk)), "\n")


# create the data freadRDS()# create the data frame object in your environment
potato_2012_2014 <- bind_rows(potato_chunk)
cat("Chunk 2012-2014 done. Rows:", nrow(potato_2012_2014), "\n")
print(head(potato_2012_2014))

setwd('~/Documents/Thesis LSE')

# read the .rds back into R
potato_2012_2014 <- readRDS("potato_2012_2014.rds")

# check it's intact
nrow(potato_2012_2014)
head(potato_2012_2014)
table(potato_2012_2014$year)   # should show 2012, 2013, 2014

# save as CSV
write.csv(potato_2012_2014, "potato_2012_2014.csv", row.names = FALSE)

# ---- CHUNK 2: 2015-2017 ----
potato_chunk <- list()   # fresh list for this chunk
for (y in 2015:2017) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_potato(y, m)
    if (!is.null(mres)) {
      potato_chunk[[length(potato_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(potato_chunk), "potato_2015_2017.rds")   # save after every month
  }
}

# create the data frame object
potato_2015_2017 <- bind_rows(potato_chunk)
cat("Chunk 2015-2017 done. Rows:", nrow(potato_2015_2017), "\n")
print(head(potato_2015_2017))

write.csv(potato_2015_2017, "potato_2015_2017.csv", row.names = FALSE)

# ---- CHUNK 3: 2018-2020 ----
potato_chunk <- list()   # fresh list for this chunk
for (y in 2018:2020) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_potato(y, m)
    if (!is.null(mres)) {
      potato_chunk[[length(potato_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(potato_chunk), "potato_2018_2020.rds")   # save after every month
  }
}

# create the data frame object
potato_2018_2020 <- bind_rows(potato_chunk)
cat("Chunk 2018-2020 done. Rows:", nrow(potato_2018_2020), "\n")
print(head(potato_2018_2020))
write.csv(potato_2018_2020, "potato_2018_2020.csv", row.names = FALSE)


# ---- CHUNK 4: 2021-2023 (potato) ----
potato_chunk <- list()   # fresh list
for (y in 2021:2023) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_potato(y, m)
    if (!is.null(mres)) {
      potato_chunk[[length(potato_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(potato_chunk), "potato_2021_2023.rds")
  }
}
potato_2021_2023 <- bind_rows(potato_chunk)
cat("Chunk 2021-2023 done. Rows:", nrow(potato_2021_2023), "\n")
write.csv(potato_2021_2023, "potato_2021_2023.csv", row.names = FALSE)

potato_monthly <- bind_rows(potato_2012_2014, potato_2015_2017,
                            potato_2018_2020, potato_2021_2023) %>% distinct()
write.csv(potato_monthly, "potato_monthly_district_2012_2023.csv", row.names = FALSE)

### NEW FINAL
potato_monthly<- read.csv('potato_monthly_yoy.csv')

#### MERGE 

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

# does potato surface any state that onion didn't (or vice versa)?
setdiff(unique(norm_state(tcpd$State_Name)), unique(norm_state(potato_monthly$State)))
# ^ TCPD states with NO potato match — compare to onion's list; new entries = investigate


library(dplyr); library(stringr); library(stringdist); library(tidyr)

# norm_state already carries state_fix from earlier; norm_dist/dir_word/core_word too.
# potato district keys (only rows with a valid w6 YoY)
potato_keys <- potato_monthly %>%
  filter(!is.na(yoy_log_w6)) %>%
  transmute(state_key = norm_state(State), potato_key = norm_dist(District)) %>%
  distinct()

tcpd_keys <- tcpd %>%
  transmute(state_key = norm_state(State_Name),
            tcpd_raw  = District_Name, tcpd_key = norm_dist(District_Name)) %>%
  filter(!is.na(tcpd_key), tcpd_key != "") %>%
  distinct() %>%
  semi_join(distinct(potato_keys, state_key), by = "state_key")

nearest <- function(st, key) {
  cand <- potato_keys$potato_key[potato_keys$state_key == st]
  if (!length(cand)) return(tibble(potato_key = NA_character_, jw = NA_real_))
  if (!is.na(dir_word(key))) {
    keep <- dir_word(cand) %in% dir_word(key) & core_word(cand) %in% core_word(key)
    if (!any(keep)) return(tibble(potato_key = NA_character_, jw = NA_real_))
    cand <- cand[keep]
  }
  dd <- stringdist(key, cand, method = "jw"); i <- which.min(dd)
  tibble(potato_key = cand[i], jw = dd[i])
}

matches_potato <- tcpd_keys %>%
  rowwise() %>% mutate(m = list(nearest(state_key, tcpd_key))) %>%
  ungroup() %>% unnest(m) %>%
  mutate(status = case_when(jw == 0 ~ "exact", jw <= 0.10 ~ "strong",
                            jw <= 0.18 ~ "review", TRUE ~ "no_match"))

table(matches_potato$status)
matches_potato %>% filter(status == "review") %>% arrange(desc(jw)) %>%
  select(state_key, tcpd_key, potato_key, jw) %>% as.data.frame()
matches_potato %>% filter(status == "no_match") %>%
  select(state_key, tcpd_key) %>% as.data.frame()

library(dplyr)

side_by_side_potato <- matches_potato %>%
  select(state_key, tcpd_key, potato_key, jw, status) %>%
  arrange(state_key, status, desc(jw))

# view the whole thing
as.data.frame(side_by_side_potato)
# or open it
View(side_by_side_potato)

# Gujarat — see EXACT normalised strings on both sides
tcpd %>% filter(norm_state(State_Name)=="gujarat") %>%
  transmute(tcpd_key = norm_dist(District_Name)) %>% distinct() %>% arrange(tcpd_key) %>% as.data.frame()

potato_monthly %>% filter(norm_state(State)=="gujarat", !is.na(yoy_log_w6)) %>%
  transmute(potato_key = norm_dist(District)) %>% distinct() %>% arrange(potato_key) %>% as.data.frame()


library(dplyr)

manual_matches <- tibble::tribble(
  ~state_key,      ~tcpd_key,                          ~potato_key,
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

# potato's available district keys
potato_avail <- potato_monthly %>% filter(!is.na(yoy_log_w6)) %>%
  transmute(state_key = norm_state(State), potato_key = norm_dist(District)) %>% distinct()

# which manual_matches point to a potato_key that DOESN'T exist in potato?
manual_matches %>%
  anti_join(potato_avail, by = c("state_key","potato_key")) %>%
  as.data.frame()

# what does norm_dist turn potato's Garhwal into?
potato_monthly %>% filter(grepl("garhwal", tolower(District))) %>%
  distinct(District) %>%
  mutate(key = norm_dist(District))


######### putting MEDINUPUR BACK?

manual_matches_p <- manual_matches   # keep all 15, including the two medinipur rows

potato_join <- potato_monthly %>%
  filter(!is.na(yoy_log_w6)) %>%
  mutate(state_key = norm_state(State),
         match_key = norm_dist(District),
         match_key = case_when(
           str_detect(str_to_lower(District), "medinipur\\(e") ~ "medinipur e",
           str_detect(str_to_lower(District), "medinipur\\(w") ~ "medinipur w",
           TRUE ~ match_key)) %>%
  select(state_key, match_key, year, month,
         yoy_log_w3, yoy_log_w6, yoy_log_w12, yoy_prop_w6,
         n_pre_w6, n_prior_w6, modal_price_avg)

# did the case_when produce medinipur e / medinipur w keys?
potato_join %>%
  filter(state_key == "west bengal", grepl("medinipur", match_key)) %>%
  distinct(match_key)

####

library(dplyr)

manual_matches_p <- manual_matches   # all 15 — Medinipur E/W confirmed present

# your potato drops (sabarkantha NOT dropped; review false-positives added)
# (using manual_drops_p you already built)

crosswalk_potato <- matches_potato %>%
  filter(jw <= 0.18) %>%
  select(state_key, tcpd_key, potato_key) %>%
  distinct() %>%
  anti_join(manual_drops_p,   by = c("state_key","tcpd_key")) %>%
  anti_join(manual_matches_p, by = c("state_key","tcpd_key")) %>%
  bind_rows(manual_matches_p) %>%
  distinct()


library(dplyr); library(stringr)

# ---- manual matches: all 15 (Medinipur E/W confirmed in potato) ----
manual_matches_p <- manual_matches   # your tribble, unchanged

# ---- manual drops for potato ----
# onion's drops MINUS sabarkantha (exists in potato) PLUS potato review false-positives
manual_drops_p <- tibble::tribble(
  ~state_key,      ~tcpd_key,
  "uttar pradesh", "sultanpur",
  "uttar pradesh", "ghazipur",
  "chhattisgarh",  "bijapur",
  "rajasthan",     "dholpur",
  "assam",         "gossaigaon",
  "karnataka",     "ramanagara",
  "bihar",         "jahanabad",
  "uttar pradesh", "hapur",
  "assam",         "n c hills"
)

# ---- crosswalk ----
crosswalk_potato <- matches_potato %>%
  filter(jw <= 0.18) %>%
  select(state_key, tcpd_key, potato_key) %>%
  distinct() %>%
  anti_join(manual_drops_p,   by = c("state_key","tcpd_key")) %>%
  anti_join(manual_matches_p, by = c("state_key","tcpd_key")) %>%
  bind_rows(manual_matches_p) %>%
  distinct()

cat("crosswalk pairs:", nrow(crosswalk_potato), "\n")

# check all manual matches landed (must be empty)
manual_matches_p %>% anti_join(crosswalk_potato, by = c("state_key","tcpd_key","potato_key"))

# ---- merge ----
tcpd2_p <- tcpd %>%
  mutate(state_key = norm_state(State_Name), tcpd_key = norm_dist(District_Name)) %>%
  left_join(crosswalk_potato, by = c("state_key","tcpd_key")) %>%
  mutate(match_key = coalesce(potato_key, tcpd_key))

potato_join <- potato_monthly %>%
  filter(!is.na(yoy_log_w6)) %>%
  mutate(state_key = norm_state(State),
         match_key = norm_dist(District),
         match_key = case_when(
           str_detect(str_to_lower(District), "medinipur\\(e") ~ "medinipur e",
           str_detect(str_to_lower(District), "medinipur\\(w") ~ "medinipur w",
           TRUE ~ match_key)) %>%
  select(state_key, match_key, year, month,
         yoy_log_w3, yoy_log_w6, yoy_log_w12, yoy_prop_w6,
         n_pre_w6, n_prior_w6, modal_price_avg)

final_potato <- tcpd2_p %>%
  filter(Year <= 2023) %>%
  left_join(potato_join, by = c("state_key","match_key","Year"="year","month"="month"))

cat("potato rows:", nrow(final_potato),
    "| with YoY:", sum(!is.na(final_potato$yoy_log_w6)), "\n")

# checks
potato_join %>% count(state_key, match_key, year, month) %>% filter(n > 1)   # fan-out: want 0
nrow(final_potato) == nrow(tcpd %>% filter(Year <= 2023))                    # want TRUE

# check all 15 landed (must be empty)
manual_matches_p %>% anti_join(crosswalk_potato, by = c("state_key","tcpd_key","potato_key"))

write.csv(final_potato, "final_potato_merge_new.csv", row.names = FALSE)

###
#### FIX FOR SABARKANTHA AND BLR RURAL
manual_drops_p <- bind_rows(manual_drops_p, tibble::tribble(
  ~state_key,   ~tcpd_key,
  "gujarat",    "sabarkantha",
  "karnataka",  "bangalore rural"
))

# rebuild crosswalk + merge (same block as before)
crosswalk_potato <- matches_potato %>%
  filter(jw <= 0.18) %>%
  select(state_key, tcpd_key, potato_key) %>% distinct() %>%
  anti_join(manual_drops_p,   by = c("state_key","tcpd_key")) %>%
  anti_join(manual_matches_p, by = c("state_key","tcpd_key")) %>%
  bind_rows(manual_matches_p) %>% distinct()

tcpd2_p <- tcpd %>%
  mutate(state_key = norm_state(State_Name), tcpd_key = norm_dist(District_Name)) %>%
  left_join(crosswalk_potato, by = c("state_key","tcpd_key")) %>%
  mutate(match_key = coalesce(potato_key, tcpd_key))

final_potato <- tcpd2_p %>%
  filter(Year <= 2023) %>%
  left_join(potato_join, by = c("state_key","match_key","Year"="year","month"="month"))

cat("potato rows:", nrow(final_potato),
    "| with YoY:", sum(!is.na(final_potato$yoy_log_w6)), "\n")

write.csv(final_potato, "final_potato_merge_new.csv", row.names = FALSE)

manual_drops_p    # print it — should show sultanpur, ghazipur, bijapur, dholpur,
# gossaigaon, ramanagara, jahanabad, hapur, n c hills, THEN
# + gujarat/sabarkantha, karnataka/bangalore rural = 11 rows
nrow(manual_drops_p)   # expect 11

### SOME CHECKS
# 1. no fan-out — final_potato shouldn't be bigger than TCPD
nrow(final_potato) == nrow(tcpd %>% filter(Year <= 2023))     # want TRUE
potato_join %>% count(state_key, match_key, year, month) %>% filter(n > 1)   # want 0 rows

# 2. coverage sane
sum(!is.na(final_potato$yoy_log_w6))                          # rows with potato price
final_potato %>% filter(!is.na(yoy_log_w6)) %>%
  distinct(state_key, Year, month) %>% nrow()                 # distinct elections with price

# 3. Medinipur flowed through (the thing we fought for)
final_potato %>% filter(state_key=="west bengal", grepl("medinipur", tcpd_key), !is.na(yoy_log_w6)) %>%
  distinct(District_Name, Year, match_key, yoy_log_w6)

##### REGRESSION FOR POTATO 6 MONTH

main_p <- final_potato %>% filter(Poll_No == 0)

winners_p <- main_p %>% filter(Position==1) %>%
  transmute(State_Name, Constituency_Name, Constituency_No, Year,
            winner_party=Party, winner_vs=Vote_Share_Percentage,
            turnout=Turnout_Percentage, margin=Margin_Percentage, enop=ENOP) %>% distinct()

party_vs_p <- main_p %>%
  group_by(State_Name, Constituency_Name, Constituency_No, Year, Party) %>%
  summarise(party_vs = sum(Vote_Share_Percentage, na.rm=TRUE), .groups="drop")

ce_all_p <- main_p %>%
  distinct(State_Name, Constituency_Name, Constituency_No, Year, month,
           District_Name, Constituency_Type, Electors,
           yoy_log_w3, yoy_log_w6, yoy_log_w12) %>%
  group_by(State_Name, Constituency_Name, Constituency_No, Year) %>%
  summarise(month=first(month), District_Name=first(District_Name),
            reserved=as.integer(first(Constituency_Type) %in% c("SC","ST")),
            Electors=first(Electors),
            yoy_log_w3=first(yoy_log_w3), yoy_log_w6=first(yoy_log_w6),
            yoy_log_w12=first(yoy_log_w12), .groups="drop") %>%
  left_join(winners_p,     by=c("State_Name","Constituency_Name","Constituency_No","Year")) %>%
  left_join(runnerup_info, by=c("State_Name","Constituency_No","Year")) %>%
  arrange(State_Name, Constituency_Name, Constituency_No, Year) %>%
  group_by(State_Name, Constituency_Name, Constituency_No) %>%
  mutate(incumbent_party=lag(winner_party), lag_incumbent_vs=lag(winner_vs),
         lag_turnout=lag(turnout), lag_margin=lag(margin), lag_enop=lag(enop),
         lag_runnerup_vs=lag(runnerup_vs), lag_runnerup_major=lag(runnerup_major)) %>%
  ungroup()


### RUN MAKE_REG FROM TOP ANALYSIS 
party_vs <- party_vs_p     # point make_reg at potato's party_vs
reg_potato_w6  <- make_reg(ce_all_p, "yoy_log_w6")
reg_potato_w3  <- make_reg(ce_all_p, "yoy_log_w3")
reg_potato_w12 <- make_reg(ce_all_p, "yoy_log_w12")

cat("potato N — w3:",nrow(reg_potato_w3)," w6:",nrow(reg_potato_w6)," w12:",nrow(reg_potato_w12),"\n")

### potato 6 month
library(fixest)
d <- reg_potato_w6

m1_p     <- feols(incumbent_voteshare ~ price + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d)
m_marg_p <- feols(incumbent_voteshare ~ price*marginal_5 + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d)
m_enop_p <- feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d)
m_switch_p <- feols(incumbent_voteshare ~ price*switchable + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d)

etable(m1_p, m_marg_p, m_enop_p, m_switch_p,
       headers=c("Baseline","Marginal","ENOP","Switchable"))


library(modelsummary); library(kableExtra)

cm_short <- c(
  "price"            = "Potato price shock (log YoY, 6mo)",
  "price:marginal_5" = "Shock × Marginal seat (≤5pp)",
  "price:lag_enop"   = "Shock × ENOP (t-1)",
  "price:switchable" = "Shock × Switchable",
  "marginal_5"       = "Marginal seat (≤5pp)",
  "lag_enop"         = "ENOP (t-1)",
  "switchable"       = "Switchable",
  "aligned"          = "Centre-state aligned")

gof <- list(list("raw"="nobs","clean"="N","fmt"=0),
            list("raw"="r.squared","clean"="R²","fmt"=3))

ctrl_row <- tibble::tribble(
  ~term,               ~m1,   ~m2,   ~m3,   ~m4,
  "Lagged controls",   "Yes", "Yes", "Yes", "Yes",
  "State × Year FE",   "Yes", "Yes", "Yes", "Yes",
  "Reservation FE",    "Yes", "Yes", "Yes", "Yes")

modelsummary(
  list("Baseline"=m1_p,"Marginal"=m_marg_p,"ENOP"=m_enop_p,"Switchable"=m_switch_p),
  coef_map = cm_short, gof_map = gof, add_rows = ctrl_row,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Potato price shocks and incumbent vote share (6-month window)",
  notes = "OLS. Lagged controls: incumbent vote share, turnout, margin (t-1), electors. SEs clustered by district. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "final_potato_reg_6yoy.docx")

# potato reg's DV should be built from potato's party_vs
# quick integrity check: is party_vs currently potato's?
identical(party_vs, party_vs_p)     # want TRUE — confirms it's pointed at potato

# and the reg looks sane
nrow(reg_potato_w6)                 # 3363
summary(reg_potato_w6$incumbent_voteshare)   # 0 to ~70, no weirdness

## 3 and 12 month yoys
library(modelsummary)

cm_short <- c(
  "price"            = "Potato price shock (log YoY)",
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
run_models <- function(d) list(
  "Baseline"   = feols(incumbent_voteshare ~ price + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d),
  "Marginal"   = feols(incumbent_voteshare ~ price*marginal_5 + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d),
  "ENOP"       = feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d),
  "Switchable" = feols(incumbent_voteshare ~ price*switchable + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d))

nrow(reg_potato_w3); nrow(reg_potato_w12)   # ~3312, ~3333

save_tbl <- function(d, span, file) {
  modelsummary(run_models(d), coef_map = cm_short, gof_map = gof, add_rows = ctrl_row,
               stars = c('*'=.05,'**'=.01,'***'=.001),
               title = paste0("Potato price shocks and incumbent vote share (", span, ")"),
               notes = "OLS. Controls: incumbent VS, turnout, margin (t-1), electors; moderator main effects included. SEs clustered by district. * p<0.05, ** p<0.01, *** p<0.001.",
               output = file)
}

save_tbl(reg_potato_w3,  "3-month window",  "final_potato_reg_3yoy.docx")
save_tbl(reg_potato_w12, "12-month window", "final_potato_reg_12yoy.docx")

### NEW FINAL REGRESSIONS 6 MONTH

library(fixest); library(dplyr); library(modelsummary)

d <- reg_potato_w6 %>%
  mutate(reserved = as.integer(reserved),
         state_dist = interaction(State_Name, District_Name, drop=TRUE))
nd <- n_distinct(paste(d$State_Name, d$District_Name))

# ---------- TABLE 1: competitiveness build-up ----------
p1_price_nc <- feols(incumbent_voteshare ~ price | state^Year, cluster=~state_dist, data=d)
p1_price_c  <- feols(incumbent_voteshare ~ price + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
p1_marg_nc  <- feols(incumbent_voteshare ~ price*marginal_5 | state^Year, cluster=~state_dist, data=d)
p1_marg_c   <- feols(incumbent_voteshare ~ price*marginal_5 + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)

cm1 <- c(
  "price"            = "Potato price shock (log YoY, 6mo)",
  "price:marginal_5" = "Shock × Marginal seat (≤5pp)",
  "marginal_5"       = "Marginal seat (≤5pp)")

gof <- list(list("raw"="nobs","clean"="N","fmt"=0),
            list("raw"="r.squared","clean"="R²","fmt"=3))

ctrl_row1 <- tibble::tribble(
  ~term,             ~m1,  ~m2,  ~m3,  ~m4,
  "Districts",       as.character(nd),as.character(nd),as.character(nd),as.character(nd),
  "Controls",        "No", "Yes","No", "Yes",
  "State × Year FE", "Yes","Yes","Yes","Yes")

modelsummary(
  list("Price"=p1_price_nc, "Price"=p1_price_c, "Margin"=p1_marg_nc, "Margin"=p1_marg_c),
  coef_map = cm1, gof_map = gof, add_rows = ctrl_row1,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Potato price shocks and incumbent vote share: competitiveness (6-month window)",
  notes = "OLS regressions. The dependent variable is the incumbent party's constituency vote share (coded 0 if the incumbent did not recontest). Columns 1 and 3 exclude controls; columns 2 and 4 include controls (lagged incumbent vote share, lagged turnout, electorate size, reservation status, and centre alignment). All models include state-by-year fixed effects, with standard errors clustered by state-district. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "final_potato_competitiveness_6yoy.docx")

# ---------- TABLE 2: ENOP & Switchable ----------
p2_enop   <- feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
p2_switch <- feols(incumbent_voteshare ~ price*switchable + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)

cm2 <- c(
  "price"            = "Potato price shock (log YoY, 6mo)",
  "price:lag_enop"   = "Shock × ENOP (t-1)",
  "price:switchable" = "Shock × Switchable",
  "lag_enop"         = "ENOP (t-1)",
  "switchable"       = "Switchable")

ctrl_row2 <- tibble::tribble(
  ~term,             ~m1,   ~m2,
  "Districts",       as.character(nd), as.character(nd),
  "Controls",        "Yes", "Yes",
  "State × Year FE", "Yes", "Yes")

modelsummary(
  list("ENOP"=p2_enop, "Switchable"=p2_switch),
  coef_map = cm2, gof_map = gof, add_rows = ctrl_row2,
  stars = c('*'=.05,'**'=.01,'***'=.001),
  title = "Potato price shocks and incumbent vote share: fragmentation and switchability (6-month window)",
  notes = "OLS regressions. The dependent variable is the incumbent party's constituency vote share (coded 0 if the incumbent did not recontest). All models include controls (lagged incumbent vote share, lagged turnout, electorate size, reservation status, centre alignment) and state-by-year fixed effects, with standard errors clustered by state-district. * p<0.05, ** p<0.01, *** p<0.001.",
  output = "final_potato_enop_switch_6yoy.docx")

### 3 and 12 month final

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

cm <- c(
  "price"            = "Potato price shock (log YoY)",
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
               title=paste0("Potato price shocks and incumbent vote share (", span, ")"),
               notes="OLS regressions. The dependent variable is the incumbent party's constituency vote share (coded 0 if the incumbent did not recontest). Column 1 excludes controls; columns 2–5 include controls (lagged incumbent vote share, lagged turnout, electorate size, reservation status, and centre alignment). All models include state-by-year fixed effects, with standard errors clustered by state-district. * p<0.05, ** p<0.01, *** p<0.001.",
               output=file)
}

save5(reg_potato_w3,  "3-month window",  "final_potato_reg_3yoy.docx")
save5(reg_potato_w12, "12-month window", "final_potato_reg_12yoy.docx")

