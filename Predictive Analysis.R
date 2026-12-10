# ============================================================
# Predictive Analysis - Data Preparation
# Task: Build the final corrected modeling table.
#   Training period : 2025 (Jan-Dec)
#   Test period     : 2026 (Jan-Jul)
# Includes the corrections from the descriptive feedback:
#   - zero-filled zone x hour grid with a gap flag
#   - true time-based lags (1 hour, 24 hours, 168 hours)
#   - trip duration from trips completed BEFORE each hour (no leakage)

# ============================================================

# ------------------------------------------------------------
# 0. Packages (installs only what is missing)
# ------------------------------------------------------------
pkgs <- c("arrow", "dplyr", "tidyr", "lubridate", "ggplot2", "flextable",
          "ranger", "xgboost", "car", "glmnet", "scales", "officer")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
print(sapply(pkgs, requireNamespace, quietly = TRUE))   # all should be TRUE

library(arrow)
library(dplyr)
library(tidyr)
library(lubridate)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"

# ------------------------------------------------------------
# 1. File list: 12 months of 2025 and January-July 2026
# ------------------------------------------------------------
files_2025 <- file.path(data_dir, sprintf("yellow_tripdata_2025-%02d.parquet", 1:12))
files_2026 <- file.path(data_dir, sprintf("yellow_tripdata_2026-%02d.parquet", 1:7))
all_files  <- c(files_2025, files_2026)

missing_files <- all_files[!file.exists(all_files)]
if (length(missing_files) > 0) {
  stop("These files are missing:\n", paste(missing_files, collapse = "\n"))
}
length(all_files)

# ------------------------------------------------------------
# 2. Read one file at a time; keep only the aggregated counts
#    (a) pickups per zone and pickup hour  -> response variable
#    (b) completed trips and total duration per zone and DROP-OFF hour
#        -> used for the leak-free trip duration predictor
# ------------------------------------------------------------
counts_list <- vector("list", length(all_files))
done_list   <- vector("list", length(all_files))
tz_used     <- NULL
n_trips_by_file <- integer(length(all_files))

for (i in seq_along(all_files)) {
  cat("Reading file", i, "of", length(all_files), ":", basename(all_files[i]), "\n")
  
  x <- open_dataset(all_files[i]) %>%
    select(tpep_pickup_datetime, tpep_dropoff_datetime, PULocationID) %>%
    collect()
  
  if (is.null(tz_used)) {
    tz_used <- attr(x$tpep_pickup_datetime, "tzone")
    if (is.null(tz_used) || tz_used == "") tz_used <- "UTC"
  }
  n_trips_by_file[i] <- nrow(x)
  
  # Real zones only (IDs 1-263); placeholders 264 and 265 are excluded
  x <- x %>% filter(PULocationID %in% 1:263)
  
  counts_list[[i]] <- x %>%
    mutate(pickup_hour_block = floor_date(tpep_pickup_datetime, "hour")) %>%
    count(PULocationID, pickup_hour_block, name = "pickup_count")
  
  done_list[[i]] <- x %>%
    mutate(trip_duration_min = as.numeric(difftime(tpep_dropoff_datetime,
                                                   tpep_pickup_datetime,
                                                   units = "mins"))) %>%
    filter(trip_duration_min > 0, trip_duration_min <= 180) %>%
    mutate(pickup_hour_block = floor_date(tpep_dropoff_datetime, "hour")) %>%
    group_by(PULocationID, pickup_hour_block) %>%
    summarise(n_done = n(), dur_sum = sum(trip_duration_min), .groups = "drop")
  
  rm(x); invisible(gc())
}

sum(n_trips_by_file)  

# Combine the monthly pieces (an hour can appear in two files, so add them up)
hourly_counts <- bind_rows(counts_list) %>%
  group_by(PULocationID, pickup_hour_block) %>%
  summarise(pickup_count = sum(pickup_count), .groups = "drop")

done_hr <- bind_rows(done_list) %>%
  group_by(PULocationID, pickup_hour_block) %>%
  summarise(n_done = sum(n_done), dur_sum = sum(dur_sum), .groups = "drop")

rm(counts_list, done_list); invisible(gc())

# ------------------------------------------------------------
# 3. Complete zone x hour grid, zero-filled
# ------------------------------------------------------------
start_hour <- ymd_hm("2025-01-01 00:00", tz = tz_used)
end_hour   <- ymd_hm("2026-07-31 23:00", tz = tz_used)
test_start <- ymd_hm("2026-01-01 00:00", tz = tz_used)

all_hours <- seq(start_hour, end_hour, by = "hour")
length(all_hours)    

# Zones in the analysis = real zones with at least one pickup in 2025
active_zones <- hourly_counts %>%
  filter(pickup_hour_block < test_start) %>%
  pull(PULocationID) %>% unique() %>% sort()
length(active_zones)

grid <- expand_grid(PULocationID = active_zones, pickup_hour_block = all_hours) %>%
  left_join(hourly_counts, by = c("PULocationID", "pickup_hour_block")) %>%
  mutate(pickup_count = coalesce(pickup_count, 0L)) %>%
  arrange(PULocationID, pickup_hour_block)

nrow(grid)           # should be 260 x 13,848 = 3,600,480

# ------------------------------------------------------------
# 4. Flag genuine zeros and possible gaps
#    possible_gap = zero trips in the WHOLE city in that hour
# ------------------------------------------------------------
city_hour <- grid %>%
  group_by(pickup_hour_block) %>%
  summarise(city_total = sum(pickup_count), .groups = "drop")

grid <- grid %>%
  left_join(city_hour, by = "pickup_hour_block") %>%
  mutate(zone_hour_status = case_when(
    pickup_count > 0 ~ "observed",
    city_total  > 0  ~ "genuine_zero",
    TRUE             ~ "possible_gap"
  )) %>%
  select(-city_total)

# ------------------------------------------------------------
# 5. Time-based lags (1 hour, 24 hours, 168 hours = 1 week)
#    Possible-gap hours are treated as missing, never as zero.
# ------------------------------------------------------------
lag_src <- grid %>%
  transmute(PULocationID, pickup_hour_block,
            src_count = replace(pickup_count, zone_hour_status == "possible_gap", NA))

make_lag_tbl <- function(hours_back, new_name) {
  out <- lag_src %>%
    mutate(pickup_hour_block = pickup_hour_block + dhours(hours_back))
  names(out)[names(out) == "src_count"] <- new_name
  out
}

grid <- grid %>%
  left_join(make_lag_tbl(1,   "lag_1hr"),   by = c("PULocationID", "pickup_hour_block")) %>%
  left_join(make_lag_tbl(24,  "lag_24hr"),  by = c("PULocationID", "pickup_hour_block")) %>%
  left_join(make_lag_tbl(168, "lag_168hr"), by = c("PULocationID", "pickup_hour_block"))

# ------------------------------------------------------------
# 6. Trailing 24-hour variables (hours t-24 ... t-1, never hour t)
#    - roll_mean_24h            : average pickups in the previous 24 hours
#    - avg_trip_duration_prev24h: average duration of trips COMPLETED
#                                 in the previous 24 hours (no leakage)
#    - trips_completed_prev24h  : number of trips behind that average
#    These use row positions; section 8 checks that every zone has
#    consecutive hourly rows, so 24 rows back = 24 hours back.
# ------------------------------------------------------------
grid <- grid %>%
  left_join(done_hr, by = c("PULocationID", "pickup_hour_block")) %>%
  mutate(n_done  = coalesce(n_done, 0L),
         dur_sum = coalesce(dur_sum, 0)) %>%
  group_by(PULocationID) %>%
  mutate(
    x_clean = replace(pickup_count, zone_hour_status == "possible_gap", NA),
    cs_v = cumsum(coalesce(x_clean, 0L)),
    cs_k = cumsum(!is.na(x_clean)),
    sum_prev = lag(cs_v, 1, default = 0) - lag(cs_v, 25, default = 0),
    k_prev   = lag(cs_k, 1, default = 0) - lag(cs_k, 25, default = 0),
    roll_mean_24h = if_else(k_prev > 0, sum_prev / k_prev, NA_real_),
    
    cs_n = cumsum(n_done),
    cs_s = cumsum(dur_sum),
    trips_completed_prev24h = lag(cs_n, 1, default = 0) - lag(cs_n, 25, default = 0),
    dur_prev24h             = lag(cs_s, 1, default = 0) - lag(cs_s, 25, default = 0)
  ) %>%
  ungroup() %>%
  mutate(avg_trip_duration_prev24h = if_else(trips_completed_prev24h > 0,
                                             pmax(dur_prev24h, 0) / trips_completed_prev24h,
                                             NA_real_)) %>%
  select(-n_done, -dur_sum, -x_clean, -cs_v, -cs_k, -sum_prev, -k_prev,
         -cs_n, -cs_s, -dur_prev24h)

# ------------------------------------------------------------
# 7. Time features, holiday flag, period, and zone information
# ------------------------------------------------------------
us_holidays <- as.Date(c(
  # 2025
  "2025-01-01", "2025-01-20", "2025-02-17", "2025-05-26", "2025-06-19",
  "2025-07-04", "2025-09-01", "2025-10-13", "2025-11-11", "2025-11-27", "2025-12-25",
  # 2026
  "2026-01-01", "2026-01-19", "2026-02-16", "2026-05-25", "2026-06-19",
  "2026-07-03", "2026-07-04"
))

modeling_table <- grid %>%
  mutate(
    hour_of_day = hour(pickup_hour_block),
    day_of_week = wday(pickup_hour_block, week_start = 1),   # 1 = Monday ... 7 = Sunday
    is_weekend  = as.integer(day_of_week >= 6),
    month       = month(pickup_hour_block),
    is_holiday  = as.integer(as_date(pickup_hour_block) %in% us_holidays),
    period      = if_else(pickup_hour_block < test_start, "train_2025", "test_2026")
  )

# Borough and zone name from the TLC lookup table (if the file is found)
lookup_path <- list.files(data_dir, pattern = "taxi_zone_lookup", full.names = TRUE, recursive = TRUE)[1]
if (!is.na(lookup_path)) {
  lk <- read.csv(lookup_path, stringsAsFactors = FALSE)
  if (all(c("LocationID", "Borough", "Zone", "service_zone") %in% names(lk))) {
    lk <- lk %>% transmute(PULocationID = LocationID, Borough, Zone, service_zone)
    modeling_table <- modeling_table %>% left_join(lk, by = "PULocationID")
  } else {
    warning("Lookup file found, but its column names are different. Borough and Zone were not added.")
  }
} else {
  warning("taxi_zone_lookup file not found in the dataset folder. Borough and Zone were not added.")
}

# ------------------------------------------------------------
# 8. Checks
# ------------------------------------------------------------
# 8a. Size
nrow(modeling_table)                       # 3,600,480
n_distinct(modeling_table$PULocationID)    # 260

# 8b. Every zone has consecutive hourly rows
consec <- modeling_table %>%
  group_by(PULocationID) %>%
  summarise(ok = all(as.numeric(diff(pickup_hour_block), units = "hours") == 1), .groups = "drop")
all(consec$ok)                             # TRUE

# 8c. No trips lost or added: grid total equals the counted total
sum(modeling_table$pickup_count)
hourly_counts %>%
  filter(PULocationID %in% active_zones,
         pickup_hour_block >= start_hour, pickup_hour_block <= end_hour) %>%
  summarise(total = sum(pickup_count))

# 8d. Status counts by period
modeling_table %>% count(period, zone_hour_status)

# 8e. City-wide hours with no trips (possible gaps)
modeling_table %>%
  filter(zone_hour_status == "possible_gap") %>%
  distinct(pickup_hour_block)

# 8f. Missing values by period (2025 should be close to Corrections 2 and 3:
#     lag_1hr 2,080; lag_24hr 8,060; trip duration 171,354 missing)
modeling_table %>%
  group_by(period) %>%
  summarise(rows = n(),
            na_lag_1hr   = sum(is.na(lag_1hr)),
            na_lag_24hr  = sum(is.na(lag_24hr)),
            na_lag_168hr = sum(is.na(lag_168hr)),
            na_roll_mean = sum(is.na(roll_mean_24h)),
            na_duration  = sum(is.na(avg_trip_duration_prev24h)))

colnames(modeling_table)

# ------------------------------------------------------------
# 9. Save the final table
# ------------------------------------------------------------
saveRDS(modeling_table, file.path(data_dir, "modeling_table.rds"))
file.exists(file.path(data_dir, "modeling_table.rds"))





# ============================================================
# Predictive Analysis - Step 1
# Task: Load the modeling table; define training, validation and
#       test data; apply transformations; list the candidate
#       predictors; show trend and seasonality.
# ============================================================

library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(flextable)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"

fmt <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

make_ft <- function(df) {
  flextable(df) %>%
    theme_vanilla() %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>%
    bold(part = "header") %>%
    autofit()
}

modeling_table <- readRDS(file.path(data_dir, "modeling_table.rds"))

# ------------------------------------------------------------
# A. Rows used for modeling
#    - remove possible-gap hours (the daylight saving hours)
#    - remove rows without lag values (first week of 2025 and the
#      hours that follow a gap hour)
#    Trip duration may be missing; it is handled in section C.
# ------------------------------------------------------------
n_all <- nrow(modeling_table)
n_gap <- sum(modeling_table$zone_hour_status == "possible_gap")

model_data <- modeling_table %>%
  filter(zone_hour_status != "possible_gap") %>%
  filter(!is.na(lag_1hr), !is.na(lag_24hr), !is.na(lag_168hr), !is.na(roll_mean_24h))

n_used <- nrow(model_data)
c(all_rows = n_all, gap_rows_removed = n_gap,
  no_lag_rows_removed = n_all - n_gap - n_used, rows_used = n_used)

# ------------------------------------------------------------
# B. Data splits (chronological, never random)
#    Final test      : January-July 2026 (new data)
#    Training        : 2025
#    Cross-validation: rolling origin inside 2025
#      fold 1: train Jan-Aug, validate Sep
#      fold 2: train Jan-Sep, validate Oct
#      fold 3: train Jan-Oct, validate Nov
# ------------------------------------------------------------
model_data <- model_data %>% mutate(year = year(pickup_hour_block))

n_train <- sum(model_data$period == "train_2025")
n_test  <- sum(model_data$period == "test_2026")

cv_design <- data.frame(fold = 1:3, val_month = 9:11)
cv_counts <- lapply(1:3, function(k) {
  vm <- cv_design$val_month[k]
  tr <- model_data %>% filter(period == "train_2025", month < vm)
  va <- model_data %>% filter(period == "train_2025", month == vm)
  data.frame(Fold = k,
             `Training months` = paste0("Jan-", month.abb[vm - 1], " 2025"),
             `Validation month` = paste0(month.abb[vm], " 2025"),
             `Training rows` = fmt(nrow(tr)),
             `Validation rows` = fmt(nrow(va)),
             check.names = FALSE)
}) %>% bind_rows()

table_split <- bind_rows(
  data.frame(Data = "Final training", Period = "Jan-Dec 2025", `Zone-hours` = fmt(n_train),
             Use = "Fit the final models", check.names = FALSE),
  data.frame(Data = "Final test", Period = "Jan-Jul 2026", `Zone-hours` = fmt(n_test),
             Use = "Judge the final models on new data", check.names = FALSE)
)
ft_split <- make_ft(table_split)
ft_cv    <- make_ft(cv_counts)

# ------------------------------------------------------------
# C. Transformations
#    - log(1 + count) for the response and the count predictors
#      (counts are strongly right-skewed and include zeros)
#    - missing trip duration: filled with the TRAINING median,
#      plus an indicator for "was missing"
#    - hour of day as sine and cosine (for linear regression)
# ------------------------------------------------------------
train_median_dur <- median(model_data$avg_trip_duration_prev24h[model_data$period == "train_2025"],
                           na.rm = TRUE)
train_median_dur

model_data <- model_data %>%
  mutate(
    y_log = log1p(pickup_count),
    lag_1hr_log        = log1p(lag_1hr),
    lag_24hr_log       = log1p(lag_24hr),
    lag_168hr_log      = log1p(lag_168hr),
    roll_mean_24h_log  = log1p(roll_mean_24h),
    trips_completed_log = log1p(trips_completed_prev24h),
    duration_missing   = as.integer(is.na(avg_trip_duration_prev24h)),
    avg_trip_duration_filled = coalesce(avg_trip_duration_prev24h, train_median_dur),
    hour_sin = sin(2 * pi * hour_of_day / 24),
    hour_cos = cos(2 * pi * hour_of_day / 24),
    Borough  = factor(Borough)
  )

# ------------------------------------------------------------
# D. Candidate predictors (collinearity is checked in Step 2)
# ------------------------------------------------------------
table_pred <- data.frame(
  Variable = c("hour_of_day", "day_of_week", "is_weekend", "month", "is_holiday",
               "lag_1hr", "lag_24hr", "lag_168hr", "roll_mean_24h",
               "avg_trip_duration_prev24h", "trips_completed_prev24h", "Borough",
               "Same-hour trip duration, trip distance, drop-off zone",
               "Zone ID as a number"),
  Type = c("Time", "Time", "Time", "Time", "Synthetic",
           "Lag", "Lag", "Lag, synthetic", "Synthetic",
           "Trip duration", "Trip duration", "Location",
           "Not used", "Not used"),
  Reason = c("Daily demand cycle", "Weekly demand cycle", "Weekend pattern",
             "Seasonality across the year", "Holiday demand differs from normal days",
             "Demand one hour earlier", "Demand at the same hour yesterday",
             "Demand at the same hour last week",
             "Average demand over the previous 24 hours",
             "Occupancy time of taxis, from completed trips only",
             "Number of trips behind the duration average",
             "Area of the city",
             "Known only after the hour ends (data leakage)",
             "A label, not a quantity; zone level is carried by the lags")
)
ft_pred <- make_ft(table_pred)

# ------------------------------------------------------------
# E. Trend and seasonality
# ------------------------------------------------------------
monthly <- modeling_table %>%
  mutate(year = year(pickup_hour_block), mo = month(pickup_hour_block),
         day = as_date(pickup_hour_block)) %>%
  group_by(year, mo) %>%
  summarise(total = sum(pickup_count), days = n_distinct(day), .groups = "drop") %>%
  mutate(avg_daily = total / days) %>%
  as.data.frame()

trend_table <- monthly %>%
  filter(mo <= 7) %>%
  group_by(year) %>%
  summarise(`Average daily pickups, Jan-Jul` = round(sum(total) / sum(days)), .groups = "drop") %>%
  mutate(`Change from 2025` = c("", sprintf("%+.1f%%", 100 * (`Average daily pickups, Jan-Jul`[2] /
                                                                `Average daily pickups, Jan-Jul`[1] - 1)))) %>%
  mutate(`Average daily pickups, Jan-Jul` = fmt(`Average daily pickups, Jan-Jul`)) %>%
  rename(Year = year)
trend_table
ft_trend <- make_ft(as.data.frame(trend_table))

p_month <- ggplot(monthly, aes(x = mo, y = avg_daily / 1000, color = factor(year), group = year)) +
  geom_line(linewidth = 1) + geom_point(size = 2) +
  scale_x_continuous(breaks = 1:12, labels = month.abb) +
  labs(title = "Average Daily Pickups by Month (All Zones)",
       x = "Month", y = "Average daily pickups (thousands)", color = "Year") +
  theme_minimal()
print(p_month)
ggsave(file.path(data_dir, "pred_fig_monthly_trend.png"), p_month, width = 8, height = 5, dpi = 300)

hourly_profile <- modeling_table %>%
  mutate(Day = if_else(is_weekend == 1, "Weekend", "Weekday")) %>%
  group_by(Day, hour_of_day) %>%
  summarise(avg_pickups = mean(pickup_count), .groups = "drop") %>%
  as.data.frame()

p_hour <- ggplot(hourly_profile, aes(x = hour_of_day, y = avg_pickups, color = Day)) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  labs(title = "Average Pickups per Zone-Hour by Hour of Day",
       x = "Hour of day", y = "Average pickups per zone-hour", color = "") +
  theme_minimal()
print(p_hour)
ggsave(file.path(data_dir, "pred_fig_hourly_profile.png"), p_hour, width = 8, height = 5, dpi = 300)

# ------------------------------------------------------------
# F. Show tables, save the Word file and the prepared data
# ------------------------------------------------------------
ft_split; ft_cv; ft_pred; ft_trend

save_as_docx(
  values = list(
    "Table 1. Training and test data"                        = ft_split,
    "Table 2. Rolling cross-validation folds"                = ft_cv,
    "Table 3. Candidate predictors"                          = ft_pred,
    "Table 4. Average daily pickups, January to July"        = ft_trend
  ),
  path = file.path(data_dir, "Predictive_Step1_Tables.docx")
)

saveRDS(model_data, file.path(data_dir, "model_data.rds"))
saveRDS(train_median_dur, file.path(data_dir, "train_median_dur.rds"))
file.exists(file.path(data_dir, "model_data.rds"))




# ============================================================
# Predictive Analysis - Step 2
# Task: Check collinearity. Pairwise Spearman correlations (used for
#       the tree models) and VIF (used for linear regression).
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(flextable)
library(car)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"

make_ft <- function(df) {
  flextable(df) %>%
    theme_vanilla() %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>%
    bold(part = "header") %>%
    autofit()
}

model_data <- readRDS(file.path(data_dir, "model_data.rds"))
train <- model_data %>%
  filter(period == "train_2025") %>%
  mutate(is_holiday = as.numeric(is_holiday),
         is_weekend = as.numeric(is_weekend))

# Random sample of the training data (the full table is too large for VIF)
set.seed(726)
samp <- train %>% slice_sample(n = 300000)

# ------------------------------------------------------------
# A. Pairwise Spearman correlations among numeric predictors
# ------------------------------------------------------------
num_vars <- c("lag_1hr_log", "lag_24hr_log", "lag_168hr_log", "roll_mean_24h_log",
              "avg_trip_duration_filled", "trips_completed_log",
              "hour_sin", "hour_cos", "is_weekend", "is_holiday")

cor_mat <- cor(samp[, num_vars], method = "spearman")
round(cor_mat, 2)

cor_long <- as.data.frame(as.table(cor_mat))
names(cor_long) <- c("Var1", "Var2", "Correlation")

p_cor <- ggplot(cor_long, aes(Var1, Var2, fill = Correlation)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", Correlation)), size = 3) +
  scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(title = "Spearman Correlation Among Candidate Predictors", x = "", y = "") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p_cor)
ggsave(file.path(data_dir, "pred_fig_correlation.png"), p_cor, width = 9, height = 7, dpi = 300)

# Pairs with an absolute correlation of 0.70 or more
high_pairs <- cor_long %>%
  filter(as.character(Var1) < as.character(Var2), abs(Correlation) >= 0.70) %>%
  arrange(desc(abs(Correlation))) %>%
  mutate(Correlation = round(Correlation, 2)) %>%
  rename(`Variable 1` = Var1, `Variable 2` = Var2)
high_pairs

# ------------------------------------------------------------
# B. VIF for the linear regression (full candidate model)
#    Response: log(1 + pickups)
# ------------------------------------------------------------
fit_full <- lm(y_log ~ lag_1hr_log + lag_24hr_log + lag_168hr_log + roll_mean_24h_log +
                 avg_trip_duration_filled + duration_missing + trips_completed_log +
                 hour_sin + hour_cos + is_weekend + factor(month) + is_holiday + Borough,
               data = samp)

vif_to_table <- function(fit) {
  v <- car::vif(fit)
  if (is.matrix(v)) {
    out <- data.frame(Variable = rownames(v), GVIF = round(v[, "GVIF"], 2),
                      `Adjusted GVIF` = round(v[, "GVIF^(1/(2*Df))"]^2, 2),
                      check.names = FALSE)
  } else {
    out <- data.frame(Variable = names(v), GVIF = round(v, 2),
                      `Adjusted GVIF` = round(v, 2), check.names = FALSE)
  }
  rownames(out) <- NULL
  out %>% arrange(desc(`Adjusted GVIF`))
}

vif_full <- vif_to_table(fit_full)
vif_full

# ------------------------------------------------------------
# C. Tables to Word
# ------------------------------------------------------------
ft_high <- make_ft(as.data.frame(high_pairs))
ft_vif  <- make_ft(vif_full)
ft_high; ft_vif

save_as_docx(
  values = list(
    "Table 5. Predictor pairs with absolute Spearman correlation of 0.70 or more" = ft_high,
    "Table 6. Variance inflation factors, full linear regression"                = ft_vif
  ),
  path = file.path(data_dir, "Predictive_Step2_Tables.docx")
)


# ============================================================
# Predictive Analysis - Step 2b
# Task: Compare VIF after removing collinear predictors.
# ============================================================

# Model A: remove trips_completed_log (duplicate of the rolling mean)
fit_A <- lm(y_log ~ lag_1hr_log + lag_24hr_log + lag_168hr_log + roll_mean_24h_log +
              avg_trip_duration_filled + duration_missing +
              hour_sin + hour_cos + is_weekend + factor(month) + is_holiday + Borough,
            data = samp)

# Model B: remove trips_completed_log and roll_mean_24h_log
fit_B <- lm(y_log ~ lag_1hr_log + lag_24hr_log + lag_168hr_log +
              avg_trip_duration_filled + duration_missing +
              hour_sin + hour_cos + is_weekend + factor(month) + is_holiday + Borough,
            data = samp)

v_full <- vif_full %>% select(Variable, `Full model` = `Adjusted GVIF`)
v_A    <- vif_to_table(fit_A) %>% select(Variable, `Model A` = `Adjusted GVIF`)
v_B    <- vif_to_table(fit_B) %>% select(Variable, `Model B` = `Adjusted GVIF`)

vif_compare <- v_full %>%
  full_join(v_A, by = "Variable") %>%
  full_join(v_B, by = "Variable") %>%
  arrange(desc(`Full model`)) %>%
  mutate(across(-Variable, ~ ifelse(is.na(.x), "removed", sprintf("%.2f", .x))))
vif_compare

fit_table <- data.frame(
  Model = c("Full model", "Model A (no trips completed)",
            "Model B (no trips completed, no rolling mean)"),
  `Adjusted R-squared` = round(c(summary(fit_full)$adj.r.squared,
                                 summary(fit_A)$adj.r.squared,
                                 summary(fit_B)$adj.r.squared), 4),
  check.names = FALSE
)
fit_table

ft_vif_compare <- make_ft(vif_compare)
ft_fit         <- make_ft(fit_table)
ft_vif_compare; ft_fit

save_as_docx(
  values = list(
    "Table 7. Variance inflation factors after removing predictors" = ft_vif_compare,
    "Table 8. Fit of the three linear regression models"            = ft_fit
  ),
  path = file.path(data_dir, "Predictive_Step2b_Tables.docx")
)


# ============================================================
# Predictive Analysis - Step 2c
# Task: Rebuild Table 4 with the years shown as 2025 and 2026.
# ============================================================

library(dplyr)
library(lubridate)
library(flextable)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"

fmt <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

make_ft <- function(df) {
  flextable(df) %>%
    theme_vanilla() %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>%
    bold(part = "header") %>%
    autofit()
}

modeling_table <- readRDS(file.path(data_dir, "modeling_table.rds"))

trend_raw <- modeling_table %>%
  mutate(year = year(pickup_hour_block),
         mo   = month(pickup_hour_block),
         day  = as_date(pickup_hour_block)) %>%
  filter(mo <= 7) %>%
  group_by(year) %>%
  summarise(total = sum(pickup_count), days = n_distinct(day), .groups = "drop") %>%
  mutate(avg_daily = round(total / days))

trend_table <- data.frame(
  Year = as.character(trend_raw$year),
  `Average daily pickups, Jan-Jul` = fmt(trend_raw$avg_daily),
  `Change from 2025` = c("", sprintf("%+.1f%%", 100 * (trend_raw$avg_daily[2] /
                                                         trend_raw$avg_daily[1] - 1))),
  check.names = FALSE
)
trend_table      

ft_trend <- make_ft(trend_table)
ft_trend

save_as_docx(
  values = list("Table 4: Average daily pickups, January to July" = ft_trend),
  path = file.path(data_dir, "Predictive_Table4_Fixed.docx")
)



# ============================================================
# Predictive Analysis - Step 3
# Task: Baselines and linear regression. Rolling cross-validation
#       (Sep, Oct, Nov 2025) and the final test (Jan-Jul 2026).
#       Errors are in pickups per zone-hour (original scale).
# ============================================================

library(dplyr)
library(flextable)
library(car)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"

make_ft <- function(df) {
  flextable(df) %>%
    theme_vanilla() %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>%
    bold(part = "header") %>%
    autofit()
}

model_data <- readRDS(file.path(data_dir, "model_data.rds"))

# Month as a sine and a cosine; flags as numbers
model_data <- model_data %>%
  mutate(month_sin  = sin(2 * pi * month / 12),
         month_cos  = cos(2 * pi * month / 12),
         is_weekend = as.numeric(is_weekend),
         is_holiday = as.numeric(is_holiday))
saveRDS(model_data, file.path(data_dir, "model_data.rds"))

keep <- c("PULocationID", "pickup_hour_block", "period", "month", "pickup_count",
          "y_log", "lag_1hr", "lag_24hr", "lag_168hr",
          "lag_1hr_log", "lag_24hr_log", "lag_168hr_log",
          "avg_trip_duration_filled", "duration_missing",
          "hour_sin", "hour_cos", "is_weekend", "month_sin", "month_cos",
          "is_holiday", "Borough")
md <- model_data %>% select(all_of(keep))
rm(model_data); invisible(gc())

train_all <- md %>% filter(period == "train_2025")
test_all  <- md %>% filter(period == "test_2026")

# Linear regression: Model B predictors
lr_formula <- y_log ~ lag_1hr_log + lag_24hr_log + lag_168hr_log +
  avg_trip_duration_filled + duration_missing +
  hour_sin + hour_cos + is_weekend + month_sin + month_cos +
  is_holiday + Borough

# ------------------------------------------------------------
# A. VIF check for this version of the linear regression
# ------------------------------------------------------------
set.seed(726)
fit_vif <- lm(lr_formula, data = train_all %>% slice_sample(n = 300000), model = FALSE)
vif_check <- car::vif(fit_vif)
vif_check <- if (is.matrix(vif_check)) vif_check[, "GVIF^(1/(2*Df))"]^2 else vif_check
round(sort(vif_check, decreasing = TRUE), 2)

# ------------------------------------------------------------
# B. Scoring function (original scale: pickups per zone-hour)
# ------------------------------------------------------------
metr <- function(actual, pred) {
  c(RMSE = sqrt(mean((actual - pred)^2)),
    MAE  = mean(abs(actual - pred)),
    Bias = mean(pred - actual))
}

score_models <- function(d, lr_pred) {
  bind_rows(
    data.frame(Model = "Baseline: last hour",           t(metr(d$pickup_count, d$lag_1hr))),
    data.frame(Model = "Baseline: same hour yesterday",  t(metr(d$pickup_count, d$lag_24hr))),
    data.frame(Model = "Baseline: same hour last week",  t(metr(d$pickup_count, d$lag_168hr))),
    data.frame(Model = "Linear regression",              t(metr(d$pickup_count, lr_pred)))
  )
}

# ------------------------------------------------------------
# C. Rolling-origin cross-validation inside 2025
# ------------------------------------------------------------
cv_scores <- list()
for (vm in 9:11) {
  cat("Fold", vm - 8, ": validate on month", vm, "\n")
  tr <- train_all %>% filter(month < vm)
  va <- train_all %>% filter(month == vm)
  fit_cv  <- lm(lr_formula, data = tr, model = FALSE)
  pred_cv <- pmax(expm1(predict(fit_cv, newdata = va)), 0)
  cv_scores[[as.character(vm)]] <- score_models(va, pred_cv) %>% mutate(Fold = vm - 8)
  rm(fit_cv, tr, va, pred_cv); invisible(gc())
}
cv_all <- bind_rows(cv_scores)
cv_all

cv_summary <- cv_all %>%
  group_by(Model) %>%
  summarise(`CV RMSE` = mean(RMSE), `CV MAE` = mean(MAE), .groups = "drop")
cv_summary

# ------------------------------------------------------------
# D. Final fit on all of 2025, score on the 2026 test data
# ------------------------------------------------------------
fit_lr    <- lm(lr_formula, data = train_all, model = FALSE)
pred_test <- pmax(expm1(predict(fit_lr, newdata = test_all)), 0)

test_scores <- score_models(test_all, pred_test) %>%
  rename(`Test RMSE` = RMSE, `Test MAE` = MAE, `Test bias` = Bias)
test_scores

mean(test_all$pickup_count)   # average pickups per zone-hour in the test data

# ------------------------------------------------------------
# E. Results table and coefficient table
# ------------------------------------------------------------
results_table <- cv_summary %>%
  left_join(test_scores, by = "Model") %>%
  mutate(across(-Model, ~ round(.x, 2)))
results_table

coef_table <- as.data.frame(summary(fit_lr)$coefficients) %>%
  mutate(Variable = rownames(.)) %>%
  transmute(Variable, Estimate = round(Estimate, 4), `Std. Error` = round(`Std. Error`, 4))
rownames(coef_table) <- NULL
coef_table

ft_results <- make_ft(results_table)
ft_coef    <- make_ft(coef_table)
ft_results; ft_coef

save_as_docx(
  values = list(
    "Table 9: Baselines and linear regression, errors in pickups per zone-hour" = ft_results,
    "Table 10: Linear regression coefficients (log scale)"                      = ft_coef
  ),
  path = file.path(data_dir, "Predictive_Step3_Tables.docx")
)

# Save test predictions for the evaluation step and the fleet allocation stage
test_pred <- test_all %>%
  select(PULocationID, pickup_hour_block, pickup_count, lag_1hr, lag_24hr, lag_168hr) %>%
  mutate(pred_lr = pred_test)
saveRDS(test_pred, file.path(data_dir, "test_predictions_lr.rds"))



# ============================================================
# Predictive Analysis - Step 3 charts
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"

# ---- Figure 4: RMSE and MAE by model on the 2026 test data ----
plot_models <- results_table %>%
  select(Model, `Test RMSE`, `Test MAE`) %>%
  pivot_longer(-Model, names_to = "Metric", values_to = "Error") %>%
  mutate(Metric = sub("Test ", "", Metric),
         Model = factor(Model, levels = c("Baseline: same hour yesterday",
                                          "Baseline: same hour last week",
                                          "Baseline: last hour",
                                          "Linear regression")))

p_models <- ggplot(plot_models, aes(x = Model, y = Error, fill = Metric)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", Error)),
            position = position_dodge(width = 0.8), hjust = -0.15, size = 3.5) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Test Errors by Model (January to July 2026)",
       x = "", y = "Error (pickups per zone-hour)", fill = "") +
  theme_minimal()
print(p_models)
ggsave(file.path(data_dir, "pred_fig_lr_errors.png"), p_models, width = 9, height = 5, dpi = 300)

# ---- Figure 5: average actual vs predicted by hour of day (test data) ----
test_pred <- readRDS(file.path(data_dir, "test_predictions_lr.rds"))

by_hour <- test_pred %>%
  mutate(hour = hour(pickup_hour_block)) %>%
  group_by(hour) %>%
  summarise(Actual = mean(pickup_count),
            `Linear regression` = mean(pred_lr),
            .groups = "drop") %>%
  pivot_longer(-hour, names_to = "Series", values_to = "Pickups")

p_hour_pred <- ggplot(by_hour, aes(x = hour, y = Pickups, color = Series)) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  labs(title = "Average Actual and Predicted Pickups by Hour of Day (Test Data)",
       x = "Hour of day", y = "Average pickups per zone-hour", color = "") +
  theme_minimal()
print(p_hour_pred)
ggsave(file.path(data_dir, "pred_fig_lr_by_hour.png"), p_hour_pred, width = 9, height = 5, dpi = 300)



# ============================================================
# Predictive Analysis - Step 3c
# Task: VIF table for the linear regression used in Step 3.
# ============================================================

library(dplyr)
library(flextable)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"

vif_table <- data.frame(Variable = names(vif_check),
                        VIF = round(as.numeric(vif_check), 2)) %>%
  arrange(desc(VIF))
vif_table

ft_vif_lr <- flextable(vif_table) %>%
  theme_vanilla() %>%
  font(fontname = "Times New Roman", part = "all") %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  autofit()
ft_vif_lr

save_as_docx(
  values = list("Table 11: Variance inflation factors of the linear regression predictors" = ft_vif_lr),
  path = file.path(data_dir, "Predictive_Step3c_Table.docx")
)


# ============================================================
# Predictive Analysis - Step 3d
# Task: Bias correction (smearing factor) for the linear regression.
# ============================================================

library(dplyr)
library(flextable)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"

# ------------------------------------------------------------
# A. Final model: smearing factor from the 2025 training residuals
# ------------------------------------------------------------
smear_final <- mean(exp(residuals(fit_lr)))
smear_final

pred_test_c <- pmax(exp(predict(fit_lr, newdata = test_all)) * smear_final - 1, 0)
m_test_c <- metr(test_all$pickup_count, pred_test_c)
m_test_c

# ------------------------------------------------------------
# B. Cross-validation: smearing factor from each fold's training data
# ------------------------------------------------------------
cv_c <- list()
for (vm in 9:11) {
  cat("Fold", vm - 8, "\n")
  tr <- train_all %>% filter(month < vm)
  va <- train_all %>% filter(month == vm)
  fit_cv <- lm(lr_formula, data = tr, model = FALSE)
  sm <- mean(exp(residuals(fit_cv)))
  pr <- pmax(exp(predict(fit_cv, newdata = va)) * sm - 1, 0)
  cv_c[[as.character(vm)]] <- data.frame(Fold = vm - 8, Smear = sm,
                                         t(metr(va$pickup_count, pr)))
  rm(fit_cv, tr, va, pr); invisible(gc())
}
cv_c_all <- bind_rows(cv_c)
cv_c_all

# ------------------------------------------------------------
# C. Comparison table: before and after the correction
# ------------------------------------------------------------
lr_row     <- results_table %>% filter(Model == "Linear regression")
lr_cv_bias <- mean(cv_all$Bias[cv_all$Model == "Linear regression"])

cmp <- data.frame(
  Model = c("Linear regression", "Linear regression, bias corrected"),
  `CV RMSE`   = c(lr_row$`CV RMSE`, mean(cv_c_all$RMSE)),
  `CV MAE`    = c(lr_row$`CV MAE`,  mean(cv_c_all$MAE)),
  `CV bias`   = c(lr_cv_bias,       mean(cv_c_all$Bias)),
  `Test RMSE` = c(lr_row$`Test RMSE`, as.numeric(m_test_c["RMSE"])),
  `Test MAE`  = c(lr_row$`Test MAE`,  as.numeric(m_test_c["MAE"])),
  `Test bias` = c(lr_row$`Test bias`, as.numeric(m_test_c["Bias"])),
  check.names = FALSE
) %>%
  mutate(across(-Model, ~ round(.x, 2)))
cmp

ft_cmp <- flextable(cmp) %>%
  theme_vanilla() %>%
  font(fontname = "Times New Roman", part = "all") %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  autofit()
ft_cmp

save_as_docx(
  values = list("Table 12: Linear regression before and after the bias correction" = ft_cmp),
  path = file.path(data_dir, "Predictive_Step3d_Table.docx")
)

# Save the corrected test predictions next to the earlier ones
test_pred <- readRDS(file.path(data_dir, "test_predictions_lr.rds"))
test_pred$pred_lr_corrected <- pred_test_c
saveRDS(test_pred, file.path(data_dir, "test_predictions_lr.rds"))
saveRDS(smear_final, file.path(data_dir, "smear_final.rds"))





# ============================================================
# Predictive Analysis - Step 3e
# actual, linear regression and bias-corrected by hour
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)
library(lubridate)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"

test_pred <- readRDS(file.path(data_dir, "test_predictions_lr.rds"))

by_hour2 <- test_pred %>%
  mutate(hour = hour(pickup_hour_block)) %>%
  group_by(hour) %>%
  summarise(Actual = mean(pickup_count),
            `Linear regression` = mean(pred_lr),
            `Linear regression, bias corrected` = mean(pred_lr_corrected),
            .groups = "drop") %>%
  pivot_longer(-hour, names_to = "Series", values_to = "Pickups")

p_hour2 <- ggplot(by_hour2, aes(x = hour, y = Pickups, color = Series)) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  labs(title = "Actual and Predicted Pickups by Hour of Day, Before and After Bias Correction",
       x = "Hour of day", y = "Average pickups per zone-hour", color = "") +
  theme_minimal() +
  theme(legend.position = "bottom")
print(p_hour2)
ggsave(file.path(data_dir, "pred_fig_lr_bias_corrected.png"), p_hour2, width = 9, height = 5, dpi = 300)






# ============================================================
# STEP 4: RANDOM FOREST (ranger), memory-safe version
# ============================================================
library(dplyr)
library(ranger)
library(ggplot2)
library(flextable)
library(officer)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"
setwd(data_dir)

rf_vars <- c("lag_1hr", "lag_24hr", "lag_168hr", "roll_mean_24h",
             "avg_trip_duration_filled", "duration_missing",
             "hour_of_day", "day_of_week", "is_weekend", "month",
             "is_holiday", "Borough")

# Keep only the columns this step needs (saves memory)
model_data <- readRDS("model_data.rds")
keep_ids <- intersect(c("zone_id", "PULocationID", "hour_ts", "pickup_hour"),
                      names(model_data))
model_data <- model_data %>%
  select(all_of(c("pickup_count", "year", rf_vars, keep_ids)))
gc()

train <- model_data %>% filter(year == 2025)
test  <- model_data %>% filter(year == 2026)
rm(model_data); gc()

folds <- list(
  list(train_months = 1:8,  val_month = 9),
  list(train_months = 1:9,  val_month = 10),
  list(train_months = 1:10, val_month = 11)
)

rmse <- function(a, p) sqrt(mean((a - p)^2))
mae  <- function(a, p) mean(abs(a - p))
bias <- function(a, p) mean(p - a)

fit_rf <- function(dat, mtry, min_node, trees, frac, imp = "none") {
  ranger(
    formula = as.formula(paste("pickup_count ~", paste(rf_vars, collapse = " + "))),
    data = dat,
    num.trees = trees,
    mtry = mtry,
    min.node.size = min_node,
    sample.fraction = frac,
    importance = imp,
    seed = 726,
    num.threads = 2,
    verbose = FALSE
  )
}

# ---- Cross-validation (saved to disk when done) -----------------------
grid <- expand.grid(mtry = c(4, 8), min_node = c(50, 200))
cv_rows <- list()

for (g in seq_len(nrow(grid))) {
  for (f in seq_along(folds)) {
    t0 <- Sys.time()
    tr <- train %>% filter(month %in% folds[[f]]$train_months)
    va <- train %>% filter(month == folds[[f]]$val_month)
    m  <- fit_rf(tr, grid$mtry[g], grid$min_node[g], trees = 60, frac = 0.2)
    p  <- predict(m, data = va, num.threads = 2)$predictions
    cv_rows[[length(cv_rows) + 1]] <- data.frame(
      mtry = grid$mtry[g], min_node = grid$min_node[g], fold = f,
      RMSE = rmse(va$pickup_count, p),
      MAE  = mae(va$pickup_count, p),
      Bias = bias(va$pickup_count, p)
    )
    rm(m, p, tr, va); gc()
    cat("mtry", grid$mtry[g], "min.node", grid$min_node[g], "fold", f,
        "done in", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
  }
}

cv_rf <- bind_rows(cv_rows)
cv_rf_summary <- cv_rf %>%
  group_by(mtry, min_node) %>%
  summarise(CV_RMSE = mean(RMSE), CV_MAE = mean(MAE), CV_Bias = mean(Bias),
            .groups = "drop") %>%
  arrange(CV_RMSE)
saveRDS(cv_rf, "cv_rf_folds.rds")
saveRDS(cv_rf_summary, "cv_rf_summary.rds")
print(as.data.frame(cv_rf_summary), digits = 5)

best <- cv_rf_summary[1, ]
print(as.data.frame(best), digits = 5)

# ---- Final model: all of 2025, 200 trees -------------------------------
gc()
t0 <- Sys.time()
rf_final <- fit_rf(train, best$mtry, best$min_node, trees = 200, frac = 0.2,
                   imp = "impurity")
cat("Final model done in", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")

imp <- data.frame(Variable = names(rf_final$variable.importance),
                  Importance = as.numeric(rf_final$variable.importance)) %>%
  mutate(Share = Importance / sum(Importance)) %>%
  arrange(desc(Importance))
saveRDS(imp, "rf_importance.rds")

# ---- Score the 2026 test data in chunks --------------------------------
idx <- split(seq_len(nrow(test)), ceiling(seq_len(nrow(test)) / 200000))
test$pred_rf <- NA_real_
for (i in seq_along(idx)) {
  test$pred_rf[idx[[i]]] <- predict(rf_final, data = test[idx[[i]], ],
                                    num.threads = 2)$predictions
}
rm(rf_final); gc()

m_test_rf <- data.frame(
  Model = "Random forest",
  `Test RMSE` = rmse(test$pickup_count, test$pred_rf),
  `Test MAE`  = mae(test$pickup_count, test$pred_rf),
  `Test bias` = bias(test$pickup_count, test$pred_rf),
  check.names = FALSE
)
print(m_test_rf, digits = 5)

rf_result <- data.frame(
  Model = "Random forest",
  `CV RMSE` = best$CV_RMSE, `CV MAE` = best$CV_MAE, `CV bias` = best$CV_Bias,
  `Test RMSE` = m_test_rf$`Test RMSE`, `Test MAE` = m_test_rf$`Test MAE`,
  `Test bias` = m_test_rf$`Test bias`,
  check.names = FALSE
)
print(rf_result, digits = 5)
print(imp)

saveRDS(test %>% select(any_of(c(keep_ids, "pickup_count", "pred_rf"))),
        "test_predictions_rf.rds")

# ---- Chart ---------------------------------------------------------------
p_imp <- ggplot(imp, aes(x = reorder(Variable, Share), y = Share * 100)) +
  geom_col(fill = "#2C7FB8") +
  coord_flip() +
  labs(title = "Random Forest Variable Importance",
       x = NULL, y = "Share of total importance (%)") +
  theme_minimal(base_size = 12)
ggsave("pred_fig_rf_importance.png", p_imp, width = 8, height = 5, dpi = 300)

# ---- Tables for Word -----------------------------------------------------
tab13 <- cv_rf_summary %>%
  mutate(across(c(CV_RMSE, CV_MAE, CV_Bias), ~ round(.x, 2))) %>%
  rename(`Variables tried per split` = mtry, `Minimum node size` = min_node,
         `CV RMSE` = CV_RMSE, `CV MAE` = CV_MAE, `CV bias` = CV_Bias)
tab14 <- rf_result %>% mutate(across(where(is.numeric), ~ round(.x, 2)))

ft <- function(df) {
  flextable(df) %>% theme_booktabs() %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>% autofit()
}

read_docx() %>%
  body_add_par("Table 13: Random forest settings and cross-validation errors") %>%
  body_add_flextable(ft(tab13)) %>%
  body_add_par("") %>%
  body_add_par("Table 14: Random forest errors") %>%
  body_add_flextable(ft(tab14)) %>%
  print(target = "Predictive_Step4_Tables.docx")







# ============================================================
# STEP 4b: POISSON REGRESSION
# ============================================================
library(dplyr)
library(ggplot2)
library(flextable)
library(officer)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"
setwd(data_dir)

pois_vars <- c("lag_1hr_log", "lag_24hr_log", "lag_168hr_log",
               "avg_trip_duration_filled", "duration_missing",
               "hour_sin", "hour_cos", "is_weekend", "is_holiday",
               "month_sin", "month_cos", "Borough")

model_data <- readRDS("model_data.rds")
missing_cols <- setdiff(c("pickup_count", "year", "month", pois_vars), names(model_data))
if (length(missing_cols) > 0) stop("Missing columns: ", paste(missing_cols, collapse = ", "))

keep_ids <- intersect(c("zone_id", "PULocationID", "hour_ts", "pickup_hour"),
                      names(model_data))
model_data <- model_data %>%
  select(all_of(c("pickup_count", "year", "month", pois_vars, keep_ids)))
train <- model_data %>% filter(year == 2025)
test  <- model_data %>% filter(year == 2026)
rm(model_data); gc()

rmse <- function(a, p) sqrt(mean((a - p)^2))
mae  <- function(a, p) mean(abs(a - p))
bias <- function(a, p) mean(p - a)

pois_formula <- as.formula(paste("pickup_count ~", paste(pois_vars, collapse = " + ")))

fit_pois <- function(dat) {
  glm(pois_formula, data = dat, family = poisson(link = "log"),
      model = FALSE, y = FALSE)
}

folds <- list(
  list(train_months = 1:8,  val_month = 9),
  list(train_months = 1:9,  val_month = 10),
  list(train_months = 1:10, val_month = 11)
)

# ---- Rolling cross-validation -------------------------------------------
cv_rows <- list()
for (f in seq_along(folds)) {
  t0 <- Sys.time()
  tr <- train %>% filter(month %in% folds[[f]]$train_months)
  va <- train %>% filter(month == folds[[f]]$val_month)
  m  <- fit_pois(tr)
  p  <- predict(m, newdata = va, type = "response")
  cv_rows[[f]] <- data.frame(Fold = f,
                             RMSE = rmse(va$pickup_count, p),
                             MAE  = mae(va$pickup_count, p),
                             Bias = bias(va$pickup_count, p))
  rm(m, p, tr, va); gc()
  cat("Fold", f, "done in", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
}
cv_pois <- bind_rows(cv_rows)
print(cv_pois, digits = 5)
cv_pois_mean <- cv_pois %>%
  summarise(CV_RMSE = mean(RMSE), CV_MAE = mean(MAE), CV_Bias = mean(Bias))
print(cv_pois_mean, digits = 5)

# ---- Final model: all of 2025, scored on the 2026 test data -------------
t0 <- Sys.time()
pois_final <- fit_pois(train)
cat("Final model done in", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")

# Dispersion check (Pearson chi-square divided by residual degrees of freedom)
disp <- sum(residuals(pois_final, type = "pearson")^2) / pois_final$df.residual
cat("Dispersion ratio:", round(disp, 2), "\n")

coef_tab <- as.data.frame(summary(pois_final)$coefficients)
coef_tab$Variable <- rownames(coef_tab)
print(coef_tab[, c("Variable", "Estimate", "Std. Error")], digits = 4, row.names = FALSE)

test$pred_pois <- predict(pois_final, newdata = test, type = "response")
saveRDS(pois_final$coefficients, "poisson_coefficients.rds")
rm(pois_final); gc()

m_test_pois <- data.frame(
  `Test RMSE` = rmse(test$pickup_count, test$pred_pois),
  `Test MAE`  = mae(test$pickup_count, test$pred_pois),
  `Test bias` = bias(test$pickup_count, test$pred_pois),
  check.names = FALSE
)
print(m_test_pois, digits = 5)

pois_result <- data.frame(
  Model = "Poisson regression",
  `CV RMSE` = cv_pois_mean$CV_RMSE, `CV MAE` = cv_pois_mean$CV_MAE,
  `CV bias` = cv_pois_mean$CV_Bias,
  `Test RMSE` = m_test_pois$`Test RMSE`, `Test MAE` = m_test_pois$`Test MAE`,
  `Test bias` = m_test_pois$`Test bias`,
  check.names = FALSE
)
print(pois_result, digits = 5)

saveRDS(test %>% select(any_of(c(keep_ids, "pickup_count", "pred_pois"))),
        "test_predictions_poisson.rds")
saveRDS(pois_result, "poisson_result.rds")

# ---- Chart: average actual and predicted by hour of day (test data) -----
hour_of_day_calc <- (round(atan2(test$hour_sin, test$hour_cos) / (2 * pi) * 24) + 24) %% 24
by_hour <- data.frame(hour = hour_of_day_calc,
                      Actual = test$pickup_count,
                      `Poisson regression` = test$pred_pois,
                      check.names = FALSE) %>%
  group_by(hour) %>%
  summarise(across(c(Actual, `Poisson regression`), mean), .groups = "drop") %>%
  tidyr::pivot_longer(-hour, names_to = "Series", values_to = "Pickups")

p_hr <- ggplot(by_hour, aes(hour, Pickups, colour = Series)) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  labs(title = "Average Actual and Predicted Pickups by Hour of Day (Poisson Regression, Test Data)",
       x = "Hour of day", y = "Average pickups per zone-hour", colour = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave("pred_fig_poisson_by_hour.png", p_hr, width = 8, height = 5, dpi = 300)

# ---- Table for Word ------------------------------------------------------
tab15 <- pois_result %>% mutate(across(where(is.numeric), ~ round(.x, 2)))
ft15 <- flextable(tab15) %>% theme_booktabs() %>%
  font(fontname = "Times New Roman", part = "all") %>%
  fontsize(size = 10, part = "all") %>% autofit()

read_docx() %>%
  body_add_par("Table 15: Poisson regression errors") %>%
  body_add_flextable(ft15) %>%
  print(target = "Predictive_Step4b_Table.docx")




# ============================================================
# STEP 5: GRADIENT BOOSTING (XGBoost)
# ============================================================
if (!requireNamespace("xgboost", quietly = TRUE)) install.packages("xgboost")
library(xgboost)
library(dplyr)
library(ggplot2)
library(flextable)
library(officer)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"
setwd(data_dir)

xgb_vars <- c("lag_1hr", "lag_24hr", "lag_168hr", "roll_mean_24h",
              "avg_trip_duration_filled", "duration_missing",
              "hour_of_day", "day_of_week", "is_weekend", "month",
              "is_holiday", "Borough")

model_data <- readRDS("model_data.rds")
keep_ids <- intersect(c("zone_id", "PULocationID", "hour_ts", "pickup_hour"),
                      names(model_data))
model_data <- model_data %>%
  select(all_of(c("pickup_count", "year", xgb_vars, keep_ids)))

# Make factor and text predictors plain (unordered) factors with fixed levels
factor_vars <- xgb_vars[sapply(model_data[xgb_vars], function(x) is.factor(x) || is.character(x))]
for (v in factor_vars) model_data[[v]] <- factor(as.character(model_data[[v]]), ordered = FALSE)
cat("Factor predictors:", paste(factor_vars, collapse = ", "), "\n")

train <- model_data %>% filter(year == 2025)
test  <- model_data %>% filter(year == 2026)
rm(model_data); gc()

to_matrix <- function(df) {
  m <- model.matrix(~ . - 1, data = df[xgb_vars])
  storage.mode(m) <- "double"
  m
}
X_train <- to_matrix(train); y_train <- train$pickup_count
X_test  <- to_matrix(test);  y_test  <- test$pickup_count
months_train <- train$month
cat("Matrix columns:", ncol(X_train), "\n")

rmse <- function(a, p) sqrt(mean((a - p)^2))
mae  <- function(a, p) mean(abs(a - p))
bias <- function(a, p) mean(p - a)

make_params <- function(depth, eta) {
  list(objective = "reg:squarederror", eta = eta, max_depth = depth,
       min_child_weight = 50, subsample = 0.8, colsample_bytree = 0.8,
       tree_method = "hist", nthread = 2, seed = 726)
}
nrounds <- 300

folds <- list(
  list(train_months = 1:8,  val_month = 9),
  list(train_months = 1:9,  val_month = 10),
  list(train_months = 1:10, val_month = 11)
)

# ---- Rolling cross-validation --------------------------------------------
grid <- expand.grid(max_depth = c(4, 6), eta = c(0.05, 0.1))
cv_rows <- list()
for (g in seq_len(nrow(grid))) {
  for (f in seq_along(folds)) {
    t0 <- Sys.time()
    tr_idx <- which(months_train %in% folds[[f]]$train_months)
    va_idx <- which(months_train == folds[[f]]$val_month)
    dtr <- xgb.DMatrix(X_train[tr_idx, , drop = FALSE], label = y_train[tr_idx])
    m <- xgb.train(params = make_params(grid$max_depth[g], grid$eta[g]),
                   data = dtr, nrounds = nrounds, verbose = 0)
    p <- predict(m, X_train[va_idx, , drop = FALSE])
    cv_rows[[length(cv_rows) + 1]] <- data.frame(
      max_depth = grid$max_depth[g], eta = grid$eta[g], fold = f,
      RMSE = rmse(y_train[va_idx], p), MAE = mae(y_train[va_idx], p),
      Bias = bias(y_train[va_idx], p))
    rm(m, dtr, p); gc()
    cat("depth", grid$max_depth[g], "eta", grid$eta[g], "fold", f,
        "done in", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
  }
}
cv_xgb <- bind_rows(cv_rows)
cv_xgb_summary <- cv_xgb %>%
  group_by(max_depth, eta) %>%
  summarise(CV_RMSE = mean(RMSE), CV_MAE = mean(MAE), CV_Bias = mean(Bias),
            .groups = "drop") %>%
  arrange(CV_RMSE)
saveRDS(cv_xgb, "cv_xgb_folds.rds")
saveRDS(cv_xgb_summary, "cv_xgb_summary.rds")
print(as.data.frame(cv_xgb_summary), digits = 5)
best <- cv_xgb_summary[1, ]
print(as.data.frame(best), digits = 5)

# ---- Final model on all of 2025, scored on the 2026 test data ------------
t0 <- Sys.time()
dtrain <- xgb.DMatrix(X_train, label = y_train)
xgb_final <- xgb.train(params = make_params(best$max_depth, best$eta),
                       data = dtrain, nrounds = nrounds, verbose = 0)
cat("Final model done in", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")

pred_xgb <- predict(xgb_final, X_test)
m_test_xgb <- data.frame(`Test RMSE` = rmse(y_test, pred_xgb),
                         `Test MAE` = mae(y_test, pred_xgb),
                         `Test bias` = bias(y_test, pred_xgb), check.names = FALSE)
print(m_test_xgb, digits = 5)

xgb_result <- data.frame(Model = "Gradient boosting",
                         `CV RMSE` = best$CV_RMSE, `CV MAE` = best$CV_MAE, `CV bias` = best$CV_Bias,
                         `Test RMSE` = m_test_xgb$`Test RMSE`, `Test MAE` = m_test_xgb$`Test MAE`,
                         `Test bias` = m_test_xgb$`Test bias`, check.names = FALSE)
print(xgb_result, digits = 5)
saveRDS(xgb_result, "xgb_result.rds")

# ---- Variable importance (gain), added up by original variable -----------
imp_raw <- xgb.importance(model = xgb_final)
agg <- sapply(xgb_vars, function(v) {
  hit <- if (v %in% factor_vars) startsWith(imp_raw$Feature, v) else imp_raw$Feature == v
  sum(imp_raw$Gain[hit])
})
imp <- data.frame(Variable = names(agg), Share = as.numeric(agg)) %>%
  arrange(desc(Share))
print(imp, digits = 4)
saveRDS(imp, "xgb_importance.rds")

saveRDS(data.frame(test[, intersect(keep_ids, names(test)), drop = FALSE],
                   pickup_count = y_test, pred_xgb = pred_xgb),
        "test_predictions_xgb.rds")

p_imp <- ggplot(imp, aes(x = reorder(Variable, Share), y = Share * 100)) +
  geom_col(fill = "#2C7FB8") + coord_flip() +
  labs(title = "Gradient Boosting Variable Importance",
       x = NULL, y = "Share of total gain (%)") +
  theme_minimal(base_size = 12)
ggsave("pred_fig_xgb_importance.png", p_imp, width = 8, height = 5, dpi = 300)

# ---- Tables for Word ------------------------------------------------------
tab16 <- cv_xgb_summary %>%
  mutate(across(c(CV_RMSE, CV_MAE, CV_Bias), ~ round(.x, 2))) %>%
  rename(`Maximum tree depth` = max_depth, `Learning rate` = eta,
         `CV RMSE` = CV_RMSE, `CV MAE` = CV_MAE, `CV bias` = CV_Bias)
tab17 <- xgb_result %>% mutate(across(where(is.numeric), ~ round(.x, 2)))
ft <- function(df) {
  flextable(df) %>% theme_booktabs() %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>% autofit()
}
read_docx() %>%
  body_add_par("Table 16: Gradient boosting settings and cross-validation errors") %>%
  body_add_flextable(ft(tab16)) %>%
  body_add_par("") %>%
  body_add_par("Table 17: Gradient boosting errors") %>%
  body_add_flextable(ft(tab17)) %>%
  print(target = "Predictive_Step5_Tables.docx")







# ============================================================
# STEP 6: FINAL MODEL COMPARISON
# ============================================================
library(dplyr)
library(tidyr)
library(ggplot2)
library(flextable)
library(officer)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"
setwd(data_dir)

md <- readRDS("model_data.rds")
keep_ids <- intersect(c("zone_id", "PULocationID", "hour_ts", "pickup_hour"), names(md))
test <- md %>%
  filter(year == 2026) %>%
  select(all_of(c("pickup_count", "lag_1hr", "lag_24hr", "lag_168hr",
                  "hour_of_day", "Borough", keep_ids)))
rm(md); gc()
test$hour_of_day <- as.numeric(as.character(test$hour_of_day))

lr <- readRDS("test_predictions_lr.rds")
po <- readRDS("test_predictions_poisson.rds")
rf <- readRDS("test_predictions_rf.rds")
xg <- readRDS("test_predictions_xgb.rds")

# ---- Check that every file has the same rows in the same order ----------
need <- list(lr = "pred_lr_corrected", po = "pred_pois", rf = "pred_rf", xg = "pred_xgb")
for (nm in names(need)) {
  d <- get(nm)
  if (!need[[nm]] %in% names(d)) stop("Column ", need[[nm]], " is missing in file ", nm)
  if (nrow(d) != nrow(test)) stop("Row count differs in file ", nm)
  if ("pickup_count" %in% names(d) && !isTRUE(all.equal(d$pickup_count, test$pickup_count)))
    stop("Actual pickups differ in file ", nm)
}
cat("All prediction files line up with the test data:", nrow(test), "rows\n")

test$pred_lr   <- lr$pred_lr_corrected
test$pred_pois <- po$pred_pois
test$pred_rf   <- rf$pred_rf
test$pred_xgb  <- xg$pred_xgb
rm(lr, po, rf, xg); gc()

rmse <- function(a, p) sqrt(mean((a - p)^2))
mae  <- function(a, p) mean(abs(a - p))
bias <- function(a, p) mean(p - a)

models <- list(
  "Baseline: last hour"            = test$lag_1hr,
  "Baseline: same hour yesterday"  = test$lag_24hr,
  "Baseline: same hour last week"  = test$lag_168hr,
  "Linear regression"              = test$pred_lr,
  "Poisson regression"             = test$pred_pois,
  "Random forest"                  = test$pred_rf,
  "Gradient boosting"              = test$pred_xgb
)

# Cross-validation errors: baselines and linear regression from Tables 9 and 12,
# the other three from the saved results of Steps 4, 4b and 5
cv_rf  <- readRDS("cv_rf_summary.rds")[1, ]
cv_po  <- readRDS("poisson_result.rds")
cv_xg  <- readRDS("xgb_result.rds")
cv_tab <- data.frame(
  Model = names(models),
  `CV RMSE` = c(17.82, 24.27, 17.23, 13.11, cv_po$`CV RMSE`, cv_rf$CV_RMSE, cv_xg$`CV RMSE`),
  `CV MAE`  = c(5.98, 7.01, 5.38, 4.45, cv_po$`CV MAE`, cv_rf$CV_MAE, cv_xg$`CV MAE`),
  check.names = FALSE
)

comp <- data.frame(
  Model = names(models),
  `Test RMSE` = sapply(models, function(p) rmse(test$pickup_count, p)),
  `Test MAE`  = sapply(models, function(p) mae(test$pickup_count, p)),
  `Test bias` = sapply(models, function(p) bias(test$pickup_count, p)),
  check.names = FALSE, row.names = NULL
) %>%
  left_join(cv_tab, by = "Model") %>%
  select(Model, `CV RMSE`, `CV MAE`, `Test RMSE`, `Test MAE`, `Test bias`) %>%
  arrange(`Test RMSE`)
print(comp, digits = 4)
saveRDS(comp, "final_comparison.rds")

best_name <- comp$Model[1]
cat("Best model by test RMSE:", best_name, "\n")

pal <- c("Gradient boosting" = "#0072B2", "Random forest" = "#009E73",
         "Poisson regression" = "#E69F00", "Linear regression" = "#CC79A7",
         "Actual" = "#000000")

# ---- Figure 10: test errors by model --------------------------------------
fig10 <- comp %>%
  select(Model, `Test RMSE`, `Test MAE`) %>%
  pivot_longer(-Model, names_to = "Error", values_to = "Value") %>%
  mutate(Model = factor(Model, levels = rev(comp$Model)))
p10 <- ggplot(fig10, aes(Model, Value, fill = Error)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", Value)),
            position = position_dodge(width = 0.8), hjust = -0.15, size = 3) +
  coord_flip() +
  scale_fill_manual(values = c("Test RMSE" = "#0072B2", "Test MAE" = "#E69F00")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Test Errors by Model", x = NULL,
       y = "Error (pickups per zone-hour)", fill = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave("pred_fig_model_comparison.png", p10, width = 8, height = 5, dpi = 300)

# ---- Figure 11: actual and predicted by hour of day -----------------------
by_hour <- test %>%
  group_by(hour_of_day) %>%
  summarise(Actual = mean(pickup_count),
            `Linear regression` = mean(pred_lr),
            `Poisson regression` = mean(pred_pois),
            `Random forest` = mean(pred_rf),
            `Gradient boosting` = mean(pred_xgb), .groups = "drop") %>%
  pivot_longer(-hour_of_day, names_to = "Series", values_to = "Pickups")
p11 <- ggplot(by_hour, aes(hour_of_day, Pickups, colour = Series)) +
  geom_line(aes(linewidth = Series == "Actual")) +
  scale_linewidth_manual(values = c(`TRUE` = 1.4, `FALSE` = 0.8), guide = "none") +
  scale_colour_manual(values = pal) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  labs(title = "Average Actual and Predicted Pickups by Hour of Day",
       x = "Hour of day", y = "Average pickups per zone-hour", colour = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave("pred_fig_final_by_hour.png", p11, width = 8, height = 5, dpi = 300)

# ---- Figure 12: error of the best model by hour of day --------------------
best_col <- c("Gradient boosting" = "pred_xgb", "Random forest" = "pred_rf",
              "Poisson regression" = "pred_pois", "Linear regression" = "pred_lr")[best_name]
test$best_pred <- test[[best_col]]
err_hour <- test %>%
  group_by(hour_of_day) %>%
  summarise(RMSE = rmse(pickup_count, best_pred), MAE = mae(pickup_count, best_pred),
            .groups = "drop") %>%
  pivot_longer(-hour_of_day, names_to = "Error", values_to = "Value")
print(err_hour %>% pivot_wider(names_from = Error, values_from = Value), n = 24, digits = 3)
p12 <- ggplot(err_hour, aes(hour_of_day, Value, colour = Error)) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = c(RMSE = "#0072B2", MAE = "#E69F00")) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  labs(title = paste("Test Error by Hour of Day:", best_name),
       x = "Hour of day", y = "Error (pickups per zone-hour)", colour = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave("pred_fig_best_error_by_hour.png", p12, width = 8, height = 5, dpi = 300)

# ---- Figure 13 and Table 19: error of the best model by borough -----------
err_boro <- test %>%
  group_by(Borough) %>%
  summarise(`Zone-hours` = n(), `Average pickups` = mean(pickup_count),
            RMSE = rmse(pickup_count, best_pred), MAE = mae(pickup_count, best_pred),
            Bias = bias(pickup_count, best_pred), .groups = "drop") %>%
  arrange(desc(`Average pickups`))
print(as.data.frame(err_boro), digits = 4)
saveRDS(err_boro, "final_error_by_borough.rds")
p13 <- err_boro %>%
  select(Borough, RMSE, MAE) %>%
  pivot_longer(-Borough, names_to = "Error", values_to = "Value") %>%
  mutate(Borough = factor(Borough, levels = rev(err_boro$Borough))) %>%
  ggplot(aes(Borough, Value, fill = Error)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = sprintf("%.2f", Value)),
            position = position_dodge(width = 0.8), hjust = -0.15, size = 3) +
  coord_flip() +
  scale_fill_manual(values = c(RMSE = "#0072B2", MAE = "#E69F00")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = paste("Test Error by Borough:", best_name), x = NULL,
       y = "Error (pickups per zone-hour)", fill = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave("pred_fig_best_by_borough.png", p13, width = 8, height = 5, dpi = 300)

# ---- Predictions of the best model for the prescriptive stage ------------
final_pred <- test %>%
  select(any_of(keep_ids), hour_of_day, Borough, pickup_count, best_pred) %>%
  rename(predicted_pickups = best_pred) %>%
  mutate(predicted_pickups = pmax(predicted_pickups, 0))
saveRDS(final_pred, "final_predictions_best_model.rds")
write.csv(final_pred, "final_predictions_best_model.csv", row.names = FALSE)
cat("Saved", nrow(final_pred), "predictions for the prescriptive stage\n")

# ---- Tables for Word --------------------------------------------------------
tab18 <- comp %>% mutate(across(where(is.numeric), ~ round(.x, 2)))
tab19 <- err_boro %>% mutate(across(where(is.numeric), ~ round(.x, 2)))
tab19$`Zone-hours` <- format(err_boro$`Zone-hours`, big.mark = ",")
ft <- function(df) {
  flextable(df) %>% theme_booktabs() %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>% autofit()
}
read_docx() %>%
  body_add_par("Table 18: Model comparison") %>%
  body_add_flextable(ft(tab18)) %>%
  body_add_par("") %>%
  body_add_par("Table 19: Test errors of the best model by borough") %>%
  body_add_flextable(ft(tab19)) %>%
  print(target = "Predictive_Step6_Tables.docx")











