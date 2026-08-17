##### ONION NEW MERGE

api_key <- "579b464db66ec23bdd0000010469058a130e4d167c1ea4af5a81e794"

fetch_day_onion <- function(date_str) {
  tryCatch({
    resp <- GET("https://api.data.gov.in/resource/35985678-0d79-46b4-9ed6-6f13308a1d24",
                query = list(`api-key`=api_key, format="json", limit=5000,
                             `filters[Commodity]`="Onion", `filters[Arrival_Date]`=date_str))
    data <- fromJSON(content(resp,"text",encoding="UTF-8"), flatten=TRUE)
    if (!is.null(data$records) && nrow(data$records) > 0) {
      x <- data$records
      x$Modal_Price <- suppressWarnings(as.numeric(x$Modal_Price))
      x$State <- as.character(x$State); x$District <- as.character(x$District)
      x[, c("State","District","Modal_Price")]
    } else NULL
  }, error = function(e) NULL)
}

scrape_month_onion <- function(year, month) {
  ndays <- days_in_month(ymd(sprintf("%d-%02d-01", year, month)))
  day_list <- list()
  for (d in 1:ndays) {
    ds <- sprintf("%02d/%02d/%d", d, month, year)
    tmp <- fetch_day_onion(ds)
    if (is.null(tmp)) { Sys.sleep(3); tmp <- fetch_day_onion(ds) }   # retry on empty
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
onion_chunk <- list()
for (y in 2012:2014) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_onion(y, m)
    if (!is.null(mres)) {
      onion_chunk[[length(onion_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(onion_chunk), "onion_2012_2014.rds")   # save after every month
  }
}
onion_new_2012_2014 <- bind_rows(onion_chunk)
cat("Chunk 2012-2014 done. Rows:", nrow(onion_new_2012_2014), "\n")
print(head(onion_new_2012_2014))
write.csv(onion_new_2012_2014, "onion_new_2012_2014.csv", row.names = FALSE)

# ---- CHUNK 2: 2015-2017 (onion) ----
onion_chunk <- list()   # fresh list
for (y in 2015:2017) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_onion(y, m)
    if (!is.null(mres)) {
      onion_chunk[[length(onion_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(onion_chunk), "onion_new_2015_2017.rds")   # save after every month
  }
}
onion_new_2015_2017 <- bind_rows(onion_chunk)
cat("Chunk 2015-2017 done. Rows:", nrow(onion_new_2015_2017), "\n")
print(head(onion_new_2015_2017))
write.csv(onion_new_2015_2017, "onion_new_2015_2017.csv", row.names = FALSE)

# ---- CHUNK 3: 2018-2020 (onion) ----
onion_chunk <- list()   # fresh list
for (y in 2018:2020) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_onion(y, m)
    if (!is.null(mres)) {
      onion_chunk[[length(onion_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(onion_chunk), "onion_new_2018_2020.rds")   # save after every month
  }
}
onion_new_2018_2020 <- bind_rows(onion_chunk)
cat("Chunk 2018-2020 done. Rows:", nrow(onion_new_2018_2020), "\n")
print(head(onion_new_2018_2020))
write.csv(onion_new_2018_2020, "onion_new_2018_2020.csv", row.names = FALSE)


# ---- CHUNK 4: 2021-2023 (onion) ----
onion_chunk <- list()   # fresh list
for (y in 2021:2023) {
  for (m in 1:12) {
    cat("Month:", y, m, "... ")
    mres <- scrape_month_onion(y, m)
    if (!is.null(mres)) {
      onion_chunk[[length(onion_chunk)+1]] <- mres
      cat(nrow(mres), "districts\n")
    } else cat("empty\n")
    saveRDS(bind_rows(onion_chunk), "onion_new_2021_2023.rds")   # save after every month
  }
}
onion_new_2021_2023 <- bind_rows(onion_chunk)
cat("Chunk 2021-2023 done. Rows:", nrow(onion_new_2021_2023), "\n")
print(head(onion_new_2021_2023))
write.csv(onion_new_2021_2023, "onion_new_2021_2023.csv", row.names = FALSE)

onion_new_monthly <- bind_rows(onion_new_2012_2014, onion_new_2015_2017,
                               onion_new_2018_2020, onion_new_2021_2023) %>% distinct()
write.csv(onion_new_monthly, "onion_new_monthly_district_2012_2023.csv", row.names = FALSE)

table(onion_new_monthly$year)  
sapply(list(onion_new_2012_2014, onion_new_2015_2017, onion_new_2018_2020, onion_new_2021_2023), nrow)


library(dplyr); library(ggplot2); library(lubridate)

allindia <- onion_new_monthly %>%           # swap in tomato/potato too
  mutate(date = make_date(year, month, 1)) %>%
  group_by(date) %>%
  summarise(price = mean(modal_price_avg, na.rm = TRUE),
            n_districts = n(), .groups = "drop")

ggplot(allindia, aes(date, price)) +
  geom_line(linewidth = 0.7) +
  labs(title = "All-India mean onion mandi price (district avg)",
       x = NULL, y = "Modal price (Rs/quintal)") +
  theme_minimal()

# coverage over time
ggplot(allindia, aes(date, n_districts)) +
  geom_col() +
  labs(title = "Districts reporting per month", x = NULL, y = "n districts") +
  theme_minimal()


library(dplyr); library(ggplot2); library(lubridate)

plot_commodity <- function(df, name) {
  df %>%
    mutate(date = make_date(year, month, 1)) %>%
    group_by(date) %>%
    summarise(price = mean(modal_price_avg, na.rm = TRUE), .groups = "drop") %>%
    ggplot(aes(date, price)) +
    geom_line(linewidth = 0.7) +
    labs(title = paste0("All-India mean ", name, " mandi price (district avg)"),
         x = NULL, y = "Modal price (Rs/quintal)") +
    theme_minimal()
}

plot_commodity(tomato_monthly, "tomato")
plot_commodity(potato_monthly, "potato")


library(dplyr); library(ggplot2); library(lubridate)

top_combined <- bind_rows(
  onion_new_monthly  %>% mutate(commodity = "Onion"),
  tomato_monthly %>% mutate(commodity = "Tomato"),
  potato_monthly %>% mutate(commodity = "Potato")
) %>%
  mutate(date = make_date(year, month, 1)) %>%
  group_by(commodity, date) %>%
  summarise(price = mean(modal_price_avg, na.rm = TRUE), .groups = "drop")

# Linear scale — shows true relative levels (potato sits low and flat)
ggplot(top_combined, aes(date, price, colour = commodity)) +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = c(Onion = "darkred", Tomato = "#E67E22", Potato = "#8E44AD")) +
  labs(title = "All-India mean mandi prices: onion, tomato, potato",
       x = NULL, y = "Modal price (Rs/quintal)", colour = NULL) +
  theme_minimal() + theme(legend.position = "top")

# Log scale — compare timing/shape of shocks across commodities
ggplot(top_combined, aes(date, price, colour = commodity)) +
  geom_line(linewidth = 0.7) +
  scale_y_log10() +
  scale_colour_manual(values = c(Onion = "black", Tomato = "#E33E22", Potato = "#8E44AD")) +
  labs(title = "All-India mean mandi prices (log scale)",
       x = NULL, y = "Modal price (Rs/quintal, log)", colour = NULL) +
  theme_minimal() + theme(legend.position = "top") + scale_x_date(date_breaks = "1 year", date_labels = "%Y")

library(dplyr); library(ggplot2)

### BALANCE TABLE?

library(fixest); library(dplyr); library(broom)

# reg is your constituency-election frame with the shock + lagged covariates
covars <- c("lag_incumbent_vs", "lag_margin", "lag_turnout",
            "lag_enop", "reserved")   # all pre-determined

# --- one covariate at a time, each with state x year FE ---
bal_uni <- lapply(covars, function(v) {
  f <- as.formula(paste0("yoy_price_log ~ ", v, " | state^Year"))
  m <- feols(f, data = reg, cluster = ~District_Name)
  tidy(m) %>% filter(term == v) %>%
    transmute(covariate = v, coef = estimate, se = std.error,
              t = statistic, p = p.value)
}) %>% bind_rows()

print(bal_uni)

# --- all together: is the shock jointly predictable? ---
f_all <- as.formula(
  paste0("yoy_price_log ~ ", paste(covars, collapse = " + "), " | state^Year"))
m_all <- feols(f_all, data = reg, cluster = ~District_Name)

summary(m_all)                          # look at individual coefs
r2(m_all)                               # how much variation is explained
wald(m_all, keep = covars)              # joint test: are they jointly 0?