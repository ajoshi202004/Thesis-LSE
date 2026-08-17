library(httr); library(jsonlite); library(dplyr); library(lubridate); library(stringr)

api_key <- "579b464db66ec23bdd0000010469058a130e4d167c1ea4af5a81e794"

fetch_day_tomato <- function(date_str) {
  tryCatch({
    resp <- GET("https://api.data.gov.in/resource/35985678-0d79-46b4-9ed6-6f13308a1d24",
                query = list(`api-key`=api_key, format="json", limit=5000,
                             `filters[Commodity]`="Tomato", `filters[Arrival_Date]`=date_str))
    data <- fromJSON(content(resp,"text",encoding="UTF-8"), flatten=TRUE)
    if (!is.null(data$records) && nrow(data$records) > 0) {
      x <- data$records
      x$Modal_Price <- suppressWarnings(as.numeric(x$Modal_Price))
      x$State <- as.character(x$State); x$District <- as.character(x$District)
      x[, c("State","District","Modal_Price")]
    } else NULL
  }, error = function(e) NULL)
}

scrape_month_tomato <- function(year, month) {
  ndays <- days_in_month(ymd(sprintf("%d-%02d-01", year, month)))
  day_list <- list()
  for (d in 1:ndays) {
    ds <- sprintf("%02d/%02d/%d", d, month, year)
    tmp <- fetch_day_tomato(ds)
    if (is.null(tmp)) { Sys.sleep(3); tmp <- fetch_day_tomato(ds) }   # retry on empty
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
tomato_chunk <- list()
for (y in 2012:2014) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_tomato(y, m)
    if (!is.null(mres)) {
      tomato_chunk[[length(tomato_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(tomato_chunk), "tomato_2012_2014.rds")   # save after every month
  }
}
tomato_2012_2014 <- bind_rows(tomato_chunk)
cat("Chunk 2012-2014 done. Rows:", nrow(tomato_2012_2014), "\n")
print(head(tomato_2012_2014))
write.csv(tomato_2012_2014, "tomato_2012_2014.csv", row.names = FALSE)

# ---- CHUNK 2: 2015-2017 ----
tomato_chunk <- list()   # fresh list
for (y in 2015:2017) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_tomato(y, m)
    if (!is.null(mres)) {
      tomato_chunk[[length(tomato_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(tomato_chunk), "tomato_2015_2017.rds")   # save after every month
  }
}
tomato_2015_2017 <- bind_rows(tomato_chunk)
cat("Chunk 2015-2017 done. Rows:", nrow(tomato_2015_2017), "\n")
print(head(tomato_2015_2017))
write.csv(tomato_2015_2017, "tomato_2015_2017.csv", row.names = FALSE)

# ---- CHUNK 3: 2018-2020 (tomato) ----
tomato_chunk <- list()   # fresh list
for (y in 2018:2020) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_tomato(y, m)
    if (!is.null(mres)) {
      tomato_chunk[[length(tomato_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(tomato_chunk), "tomato_2018_2020.rds")
  }
}
tomato_2018_2020 <- bind_rows(tomato_chunk)
cat("Chunk 2018-2020 done. Rows:", nrow(tomato_2018_2020), "\n")
write.csv(tomato_2018_2020, "tomato_2018_2020.csv", row.names = FALSE)

# ---- CHUNK 4: 2021-2023 (tomato) ----
tomato_chunk <- list()   # fresh list
for (y in 2021:2023) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_tomato(y, m)
    if (!is.null(mres)) {
      tomato_chunk[[length(tomato_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(tomato_chunk), "tomato_2021_2023.rds")   # save after every month
  }
}
tomato_2021_2023 <- bind_rows(tomato_chunk)
cat("Chunk 2021-2023 done. Rows:", nrow(tomato_2021_2023), "\n")
print(head(tomato_2021_2023))
write.csv(tomato_2021_2023, "tomato_2021_2023.csv", row.names = FALSE)


tomato_monthly <- bind_rows(tomato_2012_2014, tomato_2015_2017,
                            tomato_2018_2020, tomato_2021_2023) %>% distinct()
write.csv(tomato_monthly, "tomato_monthly_district_2012_2023.csv", row.names = FALSE)

############
tcpd<- read.csv('~/Documents/Thesis LSE/tcpd_2009 copy.csv')
agmarknet<- read.csv('potato_agmarknet.csv')


library(dplyr)

# rename the messy columns to clean names matching your onion/potato structure
agmarknet <- agmarknet %>%     # your loaded df
  rename(
    State    = X,
    District = X.1,
    Commodity_Group = X.2,
    Commodity = X.3,
    month_raw = 5,             # the long "All.Type.of.Report..." column = month
    Arrival_Qty = X.4,
    Arrival_Unit = X.5,
    Modal_Price = X.6,
    Price_Unit = X.7
  )
agmarknet <- agmarknet[-1, ]   # drop the leaked-header first row
# check it worked
names(agmarknet)
head(agmarknet)

# how many rows per district-month? 1 = already aggregated; >1 = market-level
agmarknet %>%
  count(State, District, year, month) %>%   # adjust column names to the CSV's
  count(n)
colnames(agmarknet_csv)

agmarknet %>% count(State, District, month_raw) %>% count(n)
agmarknet %>%
  count(State, District, month_raw) %>%
  count(n)

# what fields does the API actually return? (fetch one day, see ALL columns)
resp <- GET("https://api.data.gov.in/resource/35985678-0d79-46b4-9ed6-6f13308a1d24",
            query = list(`api-key`=api_key, format="json", limit=5,
                         `filters[Commodity]`="Potato", `filters[Arrival_Date]`="15/06/2018"))
data <- fromJSON(content(resp,"text",encoding="UTF-8"), flatten=TRUE)
names(data$records)


###### Merge for tomato and tcpd

tomato_monthly<- read.csv('tomato_monthly_yoy.csv')

library(dplyr); library(stringr); library(stringdist); library(tidyr)

# confirm shared machinery is loaded (all should be TRUE)
sapply(c("norm_state","norm_dist","dir_word","core_word","runnerup_info",
         "make_reg","manual_matches","manual_drops"), exists)

# --- state overlap: any TCPD state with no tomato match? ---
setdiff(unique(norm_state(tcpd$State_Name)), unique(norm_state(tomato_monthly$State)))

# --- JW match table for tomato ---
tomato_keys <- tomato_monthly %>%
  filter(!is.na(yoy_log_w6)) %>%
  transmute(state_key = norm_state(State), tomato_key = norm_dist(District)) %>%
  distinct()

tcpd_keys <- tcpd %>%
  transmute(state_key = norm_state(State_Name),
            tcpd_raw  = District_Name, tcpd_key = norm_dist(District_Name)) %>%
  filter(!is.na(tcpd_key), tcpd_key != "") %>%
  distinct() %>%
  semi_join(distinct(tomato_keys, state_key), by = "state_key")

nearest <- function(st, key) {
  cand <- tomato_keys$tomato_key[tomato_keys$state_key == st]
  if (!length(cand)) return(tibble(tomato_key = NA_character_, jw = NA_real_))
  if (!is.na(dir_word(key))) {
    keep <- dir_word(cand) %in% dir_word(key) & core_word(cand) %in% core_word(key)
    if (!any(keep)) return(tibble(tomato_key = NA_character_, jw = NA_real_))
    cand <- cand[keep]
  }
  dd <- stringdist(key, cand, method = "jw"); i <- which.min(dd)
  tibble(tomato_key = cand[i], jw = dd[i])
}

matches_tomato <- tcpd_keys %>%
  rowwise() %>% mutate(m = list(nearest(state_key, tcpd_key))) %>%
  ungroup() %>% unnest(m) %>%
  mutate(status = case_when(jw == 0 ~ "exact", jw <= 0.10 ~ "strong",
                            jw <= 0.18 ~ "review", TRUE ~ "no_match"))

table(matches_tomato$status)
 
tomato_monthly %>% filter(grepl("singhbhum|garo|khasi|champaran|chambaran", tolower(District))) %>%
  distinct(District) %>% arrange(District)
#####

### BUILDING CROSSWALK + MANUAL MATCHES AND DROPS 
library(dplyr); library(stringr)

manual_matches_t <- tibble::tribble(
  ~state_key,      ~tcpd_key,                          ~tomato_key,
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
  "west bengal",   "paschim medinipur",                "medinipur w",
  "bihar",         "west champaran",                   "west chambaran"   # spelling fix
)
manual_drops_t <- tibble::tribble(
  ~state_key,      ~tcpd_key,
  "uttar pradesh", "sultanpur",
  "uttar pradesh", "ghazipur",
  "chhattisgarh",  "bijapur",
  "rajasthan",     "dholpur",          # not in tomato; was matching jodhpur
  "assam",         "gossaigaon",
  "karnataka",     "ramanagara",
  "karnataka",     "bangalore rural",  # was matching bangalore (urban)
  "bihar",         "jahanabad",
  "uttar pradesh", "hapur",
  "assam",         "n c hills"
)

tcpd_keys <- tcpd %>%
  transmute(state_key = norm_state(State_Name),
            tcpd_raw  = District_Name,
            tcpd_key  = case_when(
              str_detect(str_to_lower(District_Name), "\\(east\\) singhbhum") ~ "east singhbhum",
              str_detect(str_to_lower(District_Name), "\\(west\\) singhbhum") ~ "west singhbhum",
              TRUE ~ norm_dist(District_Name))) %>%
  filter(!is.na(tcpd_key), tcpd_key != "") %>%
  distinct() %>%
  semi_join(distinct(tomato_keys, state_key), by = "state_key")

matches_tomato <- tcpd_keys %>%
  rowwise() %>% mutate(m = list(nearest(state_key, tcpd_key))) %>%
  ungroup() %>% unnest(m) %>%
  mutate(status = case_when(jw == 0 ~ "exact", jw <= 0.10 ~ "strong",
                            jw <= 0.18 ~ "review", TRUE ~ "no_match"))

crosswalk_tomato <- matches_tomato %>%
  filter(jw <= 0.18) %>% select(state_key, tcpd_key, tomato_key) %>% distinct() %>%
  anti_join(manual_drops_t,   by = c("state_key","tcpd_key")) %>%
  anti_join(manual_matches_t, by = c("state_key","tcpd_key")) %>%
  bind_rows(manual_matches_t) %>% distinct()

# must be empty:
manual_matches_t %>% anti_join(crosswalk_tomato, by=c("state_key","tcpd_key","tomato_key"))

tcpd2_t <- tcpd %>%
  mutate(state_key = norm_state(State_Name),
         tcpd_key  = case_when(
           str_detect(str_to_lower(District_Name), "\\(east\\) singhbhum")  ~ "east singhbhum",
           str_detect(str_to_lower(District_Name), "\\(west\\) singhbhum")  ~ "west singhbhum",
           TRUE ~ norm_dist(District_Name))) %>%
  left_join(crosswalk_tomato, by = c("state_key","tcpd_key")) %>%
  mutate(match_key = coalesce(tomato_key, tcpd_key))

### JOIN
# tomato side: Medinipur E/W hack
tomato_join <- tomato_monthly %>%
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

# merge
final_tomato <- tcpd2_t %>%
  filter(Year <= 2023) %>%
  left_join(tomato_join, by = c("state_key","match_key","Year"="year","month"="month"))

cat("tomato rows:", nrow(final_tomato),
    "| with YoY:", sum(!is.na(final_tomato$yoy_log_w6)), "\n")

## SAVING FINAL MERGE
write.csv(final_tomato,"final_tomato_merge_new", row.names = FALSE)

### did state_fix beacuse it was built into function - no need to have run separately

#### REGRESSION 6 MONTH YOY LOG TOMATO

main_t <- final_tomato %>% filter(Poll_No == 0)

winners_t <- main_t %>% filter(Position==1) %>%
  transmute(State_Name, Constituency_Name, Constituency_No, Year,
            winner_party=Party, winner_vs=Vote_Share_Percentage,
            turnout=Turnout_Percentage, margin=Margin_Percentage, enop=ENOP) %>% distinct()

party_vs_t <- main_t %>%
  group_by(State_Name, Constituency_Name, Constituency_No, Year, Party) %>%
  summarise(party_vs = sum(Vote_Share_Percentage, na.rm=TRUE), .groups="drop")

ce_all_t <- main_t %>%
  distinct(State_Name, Constituency_Name, Constituency_No, Year, month,
           District_Name, Constituency_Type, Electors,
           yoy_log_w3, yoy_log_w6, yoy_log_w12) %>%
  group_by(State_Name, Constituency_Name, Constituency_No, Year) %>%
  summarise(month=first(month), District_Name=first(District_Name),
            reserved=as.integer(first(Constituency_Type) %in% c("SC","ST")),
            Electors=first(Electors),
            yoy_log_w3=first(yoy_log_w3), yoy_log_w6=first(yoy_log_w6),
            yoy_log_w12=first(yoy_log_w12), .groups="drop") %>%
  left_join(winners_t,     by=c("State_Name","Constituency_Name","Constituency_No","Year")) %>%
  left_join(runnerup_info, by=c("State_Name","Constituency_No","Year")) %>%
  arrange(State_Name, Constituency_Name, Constituency_No, Year) %>%
  group_by(State_Name, Constituency_Name, Constituency_No) %>%
  mutate(incumbent_party=lag(winner_party), lag_incumbent_vs=lag(winner_vs),
         lag_turnout=lag(turnout), lag_margin=lag(margin), lag_enop=lag(enop),
         lag_runnerup_vs=lag(runnerup_vs), lag_runnerup_major=lag(runnerup_major)) %>%
  ungroup()

party_vs <- party_vs_t     # point make_reg at TOMATO's party_vs
reg_tomato_w6  <- make_reg(ce_all_t, "yoy_log_w6")
reg_tomato_w3  <- make_reg(ce_all_t, "yoy_log_w3")
reg_tomato_w12 <- make_reg(ce_all_t, "yoy_log_w12")

cat("tomato N — w3:",nrow(reg_tomato_w3)," w6:",nrow(reg_tomato_w6)," w12:",nrow(reg_tomato_w12),"\n")

## 6 month models
library(fixest); library(modelsummary); library(kableExtra)
d <- reg_tomato_w6

m1_t       <- feols(incumbent_voteshare ~ price + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d)
m_marg_t   <- feols(incumbent_voteshare ~ price*marginal_5 + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d)
m_enop_t   <- feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d)
m_switch_t <- feols(incumbent_voteshare ~ price*switchable + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=d)

etable(m1_t, m_marg_t, m_enop_t, m_switch_t, headers=c("Baseline","Marginal","ENOP","Switchable"))

cm <- c(
  "price"                = "Tomato price shock (log YoY, 6mo)",
  "price:marginal_5"     = "Shock × Marginal seat (≤5pp)",
  "price:lag_enop"       = "Shock × ENOP (t-1)",
  "price:switchable"     = "Shock × Switchable",
  "marginal_5"           = "Marginal seat (≤5pp)",
  "lag_enop"             = "ENOP (t-1)",
  "switchable"           = "Switchable",
  "aligned"              = "Centre-state aligned",
  "lag_incumbent_vs"     = "Incumbent VS (t-1)",
  "lag_turnout"          = "Turnout (t-1)",
  "Electors"             = "Electors")
gof <- list(list("raw"="nobs","clean"="N","fmt"=0), list("raw"="r.squared","clean"="R²","fmt"=3))
fe_rows <- tibble::tribble(~term, ~m1, ~m2, ~m3, ~m4,
                           "State × Year FE","Yes","Yes","Yes","Yes",
                           "Reservation FE","Yes","Yes","Yes","Yes")

modelsummary(
  list("Baseline"=m1_t,"Marginal"=m_marg_t,"ENOP"=m_enop_t,"Switchable"=m_switch_t),
  coef_map=cm, gof_map=gof, add_rows=fe_rows, stars=c('*'=.05,'**'=.01,'***'=.001),
  title="Tomato price shocks and incumbent vote share (6-month window)",
  notes="OLS. SEs clustered by district in parentheses. * p<0.05, ** p<0.01, *** p<0.001.",
  output="final_tomato_reg_6yoy.docx")


### 3 and 12 month models 
cm_short <- c(
  "price"            = "Tomato price shock (log YoY)",
  "price:marginal_5" = "Shock × Marginal (≤5pp)",
  "price:lag_enop"   = "Shock × ENOP (t-1)",
  "price:switchable" = "Shock × Switchable",
  "aligned"          = "Centre-state aligned")
ctrl_row <- tibble::tribble(~term, ~`Baseline`,~`Marginal`,~`ENOP`,~`Switchable`,
                            "Controls & moderator terms","Yes","Yes","Yes","Yes",
                            "State × Year FE","Yes","Yes","Yes","Yes",
                            "Reservation FE","Yes","Yes","Yes","Yes")

save_tbl <- function(d, span, file) {
  modelsummary(run_models(d), coef_map=cm_short, gof_map=gof, add_rows=ctrl_row,
               stars=c('*'=.05,'**'=.01,'***'=.001),
               title=paste0("Tomato price shocks and incumbent vote share (", span, ")"),
               notes="OLS. Controls: incumbent VS, turnout, margin (t-1), electors; moderator main effects included. SEs clustered by district. * p<0.05, ** p<0.01, *** p<0.001.",
               output=file)
}
save_tbl(reg_tomato_w3,  "3-month window",  "final_tomato_reg_3yoy.docx")
save_tbl(reg_tomato_w12, "12-month window", "final_tomato_reg_12yoy.docx")

## extra checks
library(fixest)

m_cont_potato <- feols(incumbent_voteshare ~ price*lag_margin + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=reg_potato_w6)
m_cont_tomato <- feols(incumbent_voteshare ~ price*lag_margin + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=reg_tomato_w6)

etable( m_cont_potato, m_cont_tomato,
       headers=c("Potato","Tomato"),
       dict=c(price="Price shock (log YoY, 6mo)", lag_margin="Margin (t-1)",
              "price:lag_margin"="Shock × Margin (t-1)", aligned="Centre-state aligned"))


library(fixest)

m_cont_onion  <- feols(incumbent_voteshare ~ price*lag_margin + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=reg_onion_w6)
m_cont_potato <- feols(incumbent_voteshare ~ price*lag_margin + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=reg_potato_w6)
m_cont_tomato <- feols(incumbent_voteshare ~ price*lag_margin + aligned + lag_incumbent_vs + Electors + lag_turnout | state^Year + reserved, cluster=~District_Name, data=reg_tomato_w6)

etable(m_cont_onion, m_cont_potato, m_cont_tomato,
       headers=c("Onion","Potato","Tomato"),
       dict=c(price="Price shock (log YoY, 6mo)", lag_margin="Margin (t-1)",
              "price:lag_margin"="Shock × Margin (t-1)", aligned="Centre-state aligned"))


### final regressions : 6 month
d <- reg_tomato_w6 %>% mutate(reserved=as.integer(reserved),
                              state_dist=interaction(State_Name, District_Name, drop=TRUE))
nd <- n_distinct(paste(d$State_Name, d$District_Name))
gof <- list(list("raw"="nobs","clean"="N","fmt"=0), list("raw"="r.squared","clean"="R²","fmt"=3))

# TABLE 1
t1_price_nc <- feols(incumbent_voteshare ~ price | state^Year, cluster=~state_dist, data=d)
t1_price_c  <- feols(incumbent_voteshare ~ price + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
t1_marg_nc  <- feols(incumbent_voteshare ~ price*marginal_5 | state^Year, cluster=~state_dist, data=d)
t1_marg_c   <- feols(incumbent_voteshare ~ price*marginal_5 + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)

cm1 <- c("price"="Tomato price shock (log YoY, 6mo)",
         "price:marginal_5"="Shock × Marginal seat (≤5pp)", "marginal_5"="Marginal seat (≤5pp)")
ctrl1 <- tibble::tribble(~term,~m1,~m2,~m3,~m4,
                         "Districts",as.character(nd),as.character(nd),as.character(nd),as.character(nd),
                         "Controls","No","Yes","No","Yes","State × Year FE","Yes","Yes","Yes","Yes")
modelsummary(list("Price"=t1_price_nc,"Price"=t1_price_c,"Margin"=t1_marg_nc,"Margin"=t1_marg_c),
             coef_map=cm1, gof_map=gof, add_rows=ctrl1, stars=c('*'=.05,'**'=.01,'***'=.001),
             title="Tomato price shocks and incumbent vote share: competitiveness (6-month window)",
             notes="OLS regressions. The dependent variable is the incumbent party's constituency vote share (coded 0 if the incumbent did not recontest). Columns 1 and 3 exclude controls; columns 2 and 4 include controls (lagged incumbent vote share, lagged turnout, electorate size, reservation status, centre alignment). All models include state-by-year fixed effects, with standard errors clustered by state-district. * p<0.05, ** p<0.01, *** p<0.001.",
             output="final_tomato_competitiveness_6yoy.docx")

# TABLE 2
t2_enop   <- feols(incumbent_voteshare ~ price*lag_enop + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
t2_switch <- feols(incumbent_voteshare ~ price*switchable + aligned + lag_incumbent_vs + Electors + lag_turnout + reserved | state^Year, cluster=~state_dist, data=d)
cm2 <- c("price"="Tomato price shock (log YoY, 6mo)",
         "price:lag_enop"="Shock × ENOP (t-1)","price:switchable"="Shock × Switchable",
         "lag_enop"="ENOP (t-1)","switchable"="Switchable")
ctrl2 <- tibble::tribble(~term,~m1,~m2,
                         "Districts",as.character(nd),as.character(nd),"Controls","Yes","Yes","State × Year FE","Yes","Yes")
modelsummary(list("ENOP"=t2_enop,"Switchable"=t2_switch),
             coef_map=cm2, gof_map=gof, add_rows=ctrl2, stars=c('*'=.05,'**'=.01,'***'=.001),
             title="Tomato price shocks and incumbent vote share: fragmentation and switchability (6-month window)",
             notes="OLS regressions. The dependent variable is the incumbent party's constituency vote share (coded 0 if the incumbent did not recontest). All models include controls (lagged incumbent vote share, lagged turnout, electorate size, reservation status, centre alignment) and state-by-year fixed effects, with standard errors clustered by state-district. * p<0.05, ** p<0.01, *** p<0.001.",
             output="final_tomato_enop_switch_6yoy.docx")

### 3 and 12 month final

run5 <- function(df) {
  df <- df %>% mutate(reserved=as.integer(reserved), state_dist=interaction(State_Name,District_Name,drop=TRUE))
  list("Price"=feols(incumbent_voteshare~price|state^Year,cluster=~state_dist,data=df),
       "Price+ctrl"=feols(incumbent_voteshare~price+aligned+lag_incumbent_vs+Electors+lag_turnout+reserved|state^Year,cluster=~state_dist,data=df),
       "Marginal"=feols(incumbent_voteshare~price*marginal_5+aligned+lag_incumbent_vs+Electors+lag_turnout+reserved|state^Year,cluster=~state_dist,data=df),
       "ENOP"=feols(incumbent_voteshare~price*lag_enop+aligned+lag_incumbent_vs+Electors+lag_turnout+reserved|state^Year,cluster=~state_dist,data=df),
       "Switchable"=feols(incumbent_voteshare~price*switchable+aligned+lag_incumbent_vs+Electors+lag_turnout+reserved|state^Year,cluster=~state_dist,data=df))
}
cm <- c("price"="Tomato price shock (log YoY)","price:marginal_5"="Shock × Marginal (≤5pp)",
        "price:lag_enop"="Shock × ENOP (t-1)","price:switchable"="Shock × Switchable",
        "marginal_5"="Marginal seat (≤5pp)","lag_enop"="ENOP (t-1)","switchable"="Switchable")
save5 <- function(df, span, file) {
  nd <- n_distinct(paste(df$State_Name, df$District_Name))
  ctrl <- tibble::tribble(~term,~m1,~m2,~m3,~m4,~m5,
                          "Districts",as.character(nd),as.character(nd),as.character(nd),as.character(nd),as.character(nd),
                          "Controls","No","Yes","Yes","Yes","Yes","State × Year FE","Yes","Yes","Yes","Yes","Yes")
  modelsummary(run5(df), coef_map=cm, gof_map=gof, add_rows=ctrl, stars=c('*'=.05,'**'=.01,'***'=.001),
               title=paste0("Tomato price shocks and incumbent vote share (", span, ")"),
               notes="OLS regressions. The dependent variable is the incumbent party's constituency vote share (coded 0 if the incumbent did not recontest). Column 1 excludes controls; columns 2–5 include controls (lagged incumbent vote share, lagged turnout, electorate size, reservation status, centre alignment). All models include state-by-year fixed effects, with standard errors clustered by state-district. * p<0.05, ** p<0.01, *** p<0.001.",
               output=file)
}
save5(reg_tomato_w3,  "3-month window",  "final_tomato_reg_3yoy.docx")
save5(reg_tomato_w12, "12-month window", "final_tomato_reg_12yoy.docx")
