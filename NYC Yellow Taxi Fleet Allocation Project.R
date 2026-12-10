# ============================================================
# NYC Yellow Taxi Fleet Allocation Project
# DSCI 726 - Operational Analytics
# Descriptive Analysis - Step 1
# Task: Load full-year 2025 Yellow Taxi Parquet files
#       and combine them into one working dataset
# The descriptive is organized in steps 1 to step 9 
# ============================================================

# Load required packages step 1
library(arrow)   # for reading Parquet files efficiently
library(dplyr)   # for data manipulation (select, filter, etc.)

# ------------------------------------------------------------
# Set the folder where the 12 monthly Parquet files are stored
# ------------------------------------------------------------
data_folder <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/"

# ------------------------------------------------------------
# Build the file paths for all 12 months (January to December)
# sprintf("%02d", 1:12) turns 1,2,...,12 into "01","02",...,"12"
# so the file names match exactly how they are saved on my computer
# ------------------------------------------------------------
months <- sprintf("%02d", 1:12)
file_paths <- paste0(data_folder, "yellow_tripdata_2025-", months, ".parquet")

# ------------------------------------------------------------
# Confirm all 12 files exist before trying to load them
# This should return 12 TRUE values one per month
# ------------------------------------------------------------
file.exists(file_paths)



# ------------------------------------------------------------
# Load and combine all 12 months into one dataset
# open_dataset() reads the Parquet files lazily (efficient for
# large data), and we select only the columns needed for this
# project before pulling the data into memory with collect()
# ------------------------------------------------------------
taxi_2025 <- open_dataset(file_paths) %>%
  select(
    tpep_pickup_datetime,    # needed to build hour, day of week, month
    tpep_dropoff_datetime,   # needed to calculate trip duration
    PULocationID,            # needed to identify pickup zone
    DOLocationID,            # dropoff zone (for reference/context)
    trip_distance            # potential predictor
  ) %>%
  collect()

# ------------------------------------------------------------
# Check the size of the combined dataset
# ------------------------------------------------------------
dim(taxi_2025)
# this give us around 48722602 million of rows across all 12 months

# ------------------------------------------------------------
# Check the column names to confirm we have the 5 fields we selected
# ------------------------------------------------------------
names(taxi_2025)


# ============================================================
# Descriptive Analysis - Step 2
# Task: Build the response variable — hourly pickup count by zone
# ============================================================

install.packages("lubridate")
# Load lubridate for easy date/time handling
library(lubridate)

# ------------------------------------------------------------
# Extract the pickup hour block from the pickup datetime
# floor_date() rounds each pickup time down to the nearest hour,
# so every trip is assigned to a clean "hour bucket"
# (e.g., 8:03 AM and 8:47 AM both become 8:00 AM)
# ------------------------------------------------------------
taxi_2025 <- taxi_2025 %>%
  mutate(
    pickup_hour_block = floor_date(tpep_pickup_datetime, unit = "hour")
  )

# ------------------------------------------------------------
# Aggregate individual trips into hourly pickup counts by zone
# Group by zone (PULocationID) and hour block, then count trips
# This creates the RESPONSE VARIABLE: pickup_count
# ------------------------------------------------------------
hourly_demand <- taxi_2025 %>%
  group_by(PULocationID, pickup_hour_block) %>%
  summarise(pickup_count = n(), .groups = "drop")

# ------------------------------------------------------------
# Check the result: how many zone-hour combinations were created,
# and preview the first few rows
# ------------------------------------------------------------
dim(hourly_demand)
head(hourly_demand)


# ------------------------------------------------------------
# Install and load flextable for producing a clean, Word-ready
# table of the hourly demand results
# ------------------------------------------------------------
install.packages("flextable") 
library(flextable)

# ------------------------------------------------------------
# Preview the first 10 rows of the hourly demand dataset
# ------------------------------------------------------------
preview_table <- head(hourly_demand, 10)

ft <- flextable(preview_table)
ft <- set_header_labels(ft,
                        PULocationID = "Taxi Zone",
                        pickup_hour_block = "Pickup Hour",
                        pickup_count = "Pickup Count"
)
ft <- autofit(ft)

ft

## note the flextable just outputs the taxi zone as a number,
## I added the name of the taxi zone for ease of understanding

# ------------------------------------------------------------
# Zones: Check how many unique taxi zones appear in the dataset
# ------------------------------------------------------------
n_distinct(taxi_2025$PULocationID)

# ------------------------------------------------------------
# Load the TLC Taxi Zone Lookup Table
# This maps each LocationID to a Borough(Manhattan, Brooklyn, Queens, The Bronx, and Staten Island) and Zone name
# (e.g., LocationID 1 = "Newark Airport")
# ------------------------------------------------------------
zone_lookup <- read.csv("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/taxi_zone_lookup.csv")

# Preview the lookup table
head(zone_lookup)



# ------------------------------------------------------------
# Join the zone lookup table to the hourly demand data
# This attaches Borough and Zone name to each PULocationID,
# so results are readable (e.g., "Newark Airport") instead of
# just showing a numeric zone ID
# ------------------------------------------------------------
hourly_demand <- hourly_demand %>%
  left_join(zone_lookup, by = c("PULocationID" = "LocationID"))

# ------------------------------------------------------------
# Preview the result to confirm the join worked correctly
# ------------------------------------------------------------
head(hourly_demand)


# ------------------------------------------------------------
# Preview the joined hourly demand data as a flextable
# ------------------------------------------------------------
library(flextable)

preview_table <- head(hourly_demand, 5)


ft <- flextable(preview_table)
ft <- set_header_labels(ft,
                        PULocationID = "Taxi Zone ID",
                        pickup_hour_block = "Pickup Hour",
                        pickup_count = "Pickup Count",
                        Borough = "Borough",
                        Zone = "Zone Name",
                        service_zone = "Service Zone"
)
ft <- autofit(ft)

ft
# ------------------------------------------------------------
# Preview ONE row per unique taxi zone (all 262 zones)
# ------------------------------------------------------------
zone_preview <- hourly_demand %>%
  group_by(PULocationID) %>%
  slice(1) %>%
  ungroup()

dim(zone_preview)

## ------------------------------------------------------------
# Preview ONE row per unique taxi zone (all 262 zones),
# instead of just the first 10 rows overall
# ------------------------------------------------------------
library(officer)
library(flextable)

# Create the flextable
ft <- flextable(zone_preview)

ft <- set_header_labels(
  ft,
  PULocationID = "Taxi Zone ID",
  pickup_hour_block = "Pickup Hour",
  pickup_count = "Pickup Count",
  Borough = "Borough",
  Zone = "Zone Name",
  service_zone = "Service Zone"
)

# Make text a little smaller
ft <- fontsize(ft, size = 9, part = "all")

# Fit columns to their contents
ft <- autofit(ft)

# Create Word document
doc <- read_docx()

# Make the section LANDSCAPE before adding the table
doc <- body_end_section_landscape(doc)

# Add title and table
doc <- doc %>%
  body_add_par(
    "Preview of Hourly Pickup Demand by Taxi Zone",
    style = "heading 1"
  ) %>%
  body_add_flextable(ft)

# Save
print(
  doc,
  target = "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/zone_preview.docx"
)

# ------------------------------------------------------------
# Check current column names in hourly_demand
# ------------------------------------------------------------
names(hourly_demand)

# ------------------------------------------------------------
# Fix duplicate columns from the join being run twice:
# keep only one set of Borough/Zone/service_zone columns
# ------------------------------------------------------------
hourly_demand <- hourly_demand %>%
  select(-Borough.y, -Zone.y, -service_zone.y) %>%
  rename(
    Borough = Borough.x,
    Zone = Zone.x,
    service_zone = service_zone.x
  )

# Confirm the fix - should now show clean single columns
names(hourly_demand)

# ------------------------------------------------------------
# Rebuild zone_preview now that hourly_demand is fixed
# ------------------------------------------------------------
zone_preview <- hourly_demand %>%
  group_by(PULocationID) %>%
  slice(1) %>%
  ungroup()

dim(zone_preview)
# ------------------------------------------------------------
# Calculate TOTAL pickups per zone across all of 2025
# ------------------------------------------------------------
zone_totals <- hourly_demand %>%
  group_by(PULocationID, Zone, Borough) %>%
  summarise(total_pickups = sum(pickup_count), .groups = "drop") %>%
  arrange(desc(total_pickups))

head(zone_totals, 10)


# ------------------------------------------------------------
# Calculate TOTAL pickups per zone across all of 2025
# ------------------------------------------------------------
zone_totals <- hourly_demand %>%
  group_by(PULocationID, Zone, Borough) %>%
  summarise(total_pickups = sum(pickup_count), .groups = "drop") %>%
  arrange(desc(total_pickups))

# Preview the busiest zones
head(zone_totals, 10)

# ------------------------------------------------------------
# Visualize the top 15 busiest zones as a bar chart,
# ordered from busiest to least busy
# ------------------------------------------------------------
install.packages("ggplot2")
install.packages("scales")

library(ggplot2)
library(scales)

top15 <- head(zone_totals, 15)

ggplot(top15, aes(x = reorder(Zone, total_pickups), y = total_pickups, fill = total_pickups)) +
  geom_col() +
  geom_text(
    aes(label = comma(total_pickups)),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +   # fade effect
  labs(
    title = "Top 15 Busiest Taxi Zones by Total Pickups (2025)",
    x = "Taxi Zone",
    y = "Total Pickups"
  ) +
  theme_minimal() +
  theme(legend.position = "none")   # hide legend since bar order already shows ranking



# ------------------------------------------------------------
# Save the busiest-zones chart into a Word document
# ------------------------------------------------------------
library(officer)
library(rvg)   # allows saving a ggplot as an editable image in Word

chart <- ggplot(top15, aes(x = reorder(Zone, total_pickups), y = total_pickups, fill = total_pickups)) +
  geom_col() +
  geom_text(
    aes(label = comma(total_pickups)),
    hjust = -0.1,
    size = 3.5
  ) +
  coord_flip() +
  scale_y_continuous(
    labels = comma,
    expand = expansion(mult = c(0, 0.15))
  ) +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  labs(
    title = "Top 15 Busiest Taxi Zones by Total Pickups (2025)",
    x = "Taxi Zone",
    y = "Total Pickups"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# Save chart as an image file first
ggsave("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/busiest_zones_chart.png",
       plot = chart, width = 10, height = 6, dpi = 300)



# ============================================================
# Descriptive Analysis - Step 3
# Task: Engineer predictors hour, day of week, weekend
#       indicator, month, lagged demand, trip duration
# ============================================================

# ------------------------------------------------------------
# First, remove placeholder zone codes (264 = "Unknown",
# 265 = "Outside of NYC") since these are not real taxi zones
# and should not be treated as locations in the analysis
# ------------------------------------------------------------

library(dplyr)
library(lubridate)

hourly_demand <- hourly_demand %>%
  filter(PULocationID <= 263)

# Confirm the filter worked
dim(hourly_demand)
n_distinct(hourly_demand$PULocationID)

##why I did this step
## 60 unique zones remain (263 real zones minus the 3 that had zero pickups: 
## 103, 104, 110), and the row count dropped slightly from 1,430,300 to 1,415,038 
##after removing the placeholder codes.


# ------------------------------------------------------------
# Engineer time-based predictors from the pickup hour block
# ------------------------------------------------------------
hourly_demand <- hourly_demand %>%
  mutate(
    hour_of_day   = hour(pickup_hour_block),                       # 0-23
    day_of_week   = wday(pickup_hour_block, label = TRUE),          # Mon, Tue, ...
    is_weekend    = ifelse(day_of_week %in% c("Sat", "Sun"), 1, 0), # 1 = weekend
    month         = month(pickup_hour_block, label = TRUE)          # Jan, Feb, ...
  )

# ------------------------------------------------------------
# Engineer lagged demand: previous hour's pickup count,
# and previous day's pickup count (same hour, 24 hours earlier),
# calculated separately WITHIN each zone
# ------------------------------------------------------------
hourly_demand <- hourly_demand %>%
  arrange(PULocationID, pickup_hour_block) %>%
  group_by(PULocationID) %>%
  mutate(
    lag_1hr  = lag(pickup_count, 1),    # previous hour, same zone
    lag_24hr = lag(pickup_count, 24)    # same hour, previous day, same zone
  ) %>%
  ungroup()

# ------------------------------------------------------------
# Preview the result
# ------------------------------------------------------------
head(hourly_demand, 10)


names(hourly_demand)



# ------------------------------------------------------------
# Calculate trip duration for each individual trip
# (dropoff time minus pickup time, in minutes)
# ------------------------------------------------------------
taxi_2025 <- taxi_2025 %>%
  mutate(
    trip_duration_min = as.numeric(
      difftime(tpep_dropoff_datetime, tpep_pickup_datetime, units = "mins")
    )
  )

# ------------------------------------------------------------
# Summarize average trip duration per zone, per hour block
# (same grouping used to build pickup_count earlier)
# ------------------------------------------------------------
avg_duration <- taxi_2025 %>%
  group_by(PULocationID, pickup_hour_block) %>%
  summarise(avg_trip_duration_min = mean(trip_duration_min, na.rm = TRUE), .groups = "drop")

# ------------------------------------------------------------
# Join average trip duration into hourly_demand
# ------------------------------------------------------------
hourly_demand <- hourly_demand %>%
  left_join(avg_duration, by = c("PULocationID", "pickup_hour_block"))

# ------------------------------------------------------------
# Preview the result
# ------------------------------------------------------------
head(hourly_demand, 10)






# ------------------------------------------------------------
# Check both duration columns are identical (expected, since
# the same join was run twice)
# ------------------------------------------------------------
identical(hourly_demand$avg_trip_duration_min.x, hourly_demand$avg_trip_duration_min.y)

# ------------------------------------------------------------
# Keep only one copy, renamed back to avg_trip_duration_min
# ------------------------------------------------------------
hourly_demand <- hourly_demand %>%
  select(-avg_trip_duration_min.y) %>%
  rename(avg_trip_duration_min = avg_trip_duration_min.x)

# Confirm the fix
names(hourly_demand)





# ============================================================
# Descriptive Analysis - Step 4
# Task: Descriptive statistics for response and predictors
# ============================================================

library(tidyr)   # needed for pivot_longer / pivot_wider

# ------------------------------------------------------------
# Descriptive statistics for continuous variables:
# min, Q1, median, Q3, max, mean, standard deviation
# (na.rm = TRUE ignores missing values from lag calculations)
# ------------------------------------------------------------
continuous_stats <- hourly_demand %>%
  summarise(
    across(
      c(pickup_count, hour_of_day, lag_1hr, lag_24hr, avg_trip_duration_min),
      list(
        Min    = ~min(.x, na.rm = TRUE),
        Q1     = ~quantile(.x, 0.25, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE),
        Q3     = ~quantile(.x, 0.75, na.rm = TRUE),
        Max    = ~max(.x, na.rm = TRUE),
        Mean   = ~mean(.x, na.rm = TRUE),
        SD     = ~sd(.x, na.rm = TRUE)
      )
    )
  )

# ------------------------------------------------------------
# Reshape into a readable table: one row per variable,
# columns for each statistic
# ------------------------------------------------------------
continuous_stats_long <- continuous_stats %>%
  pivot_longer(
    everything(),
    names_to = c("Variable", "Statistic"),
    names_sep = "_(?=[^_]+$)"
  ) %>%
  pivot_wider(names_from = Statistic, values_from = value)

continuous_stats_long


# ------------------------------------------------------------
# Confirm both duration columns are identical (expected, since
# the same join was accidentally run twice)
# ------------------------------------------------------------
identical(hourly_demand$avg_trip_duration_min.x, hourly_demand$avg_trip_duration_min.y)


# ------------------------------------------------------------
# Check current column names in hourly_demand
# ------------------------------------------------------------
names(hourly_demand)


## after running the above code:
# ------------------------------------------------------------

# The trip duration statistics revealed values that are not
# just statistical outliers but physically impossible records:
#   - Minimum: -4276 minutes (a negative trip duration, meaning
#     the recorded drop-off time was BEFORE the pickup time)
#   - Maximum: 7582 minutes (about 126 hours / 5+ days for a
#     single taxi trip)
# These are not extreme-but-valid data points to evaluate later
# with z-score or IQR methods. They are data entry
# errors, since a negative duration is impossible and a 5-day
# trip is not realistic for a metered taxi ride. Leaving these
# records in would distort avg_trip_duration_min for every
# zone-hour they touch, so they must be removed before any
# further descriptive statistics are calculated.
# ------------------------------------------------------------


## we need to clean the data
# ------------------------------------------------------------
# Clean taxi_2025: remove trips with impossible durations
# - Negative duration (dropoff before pickup) = data error
# - Duration over 180 minutes (3 hours) = unrealistic for a
#   single metered taxi trip, likely a recording error
# ------------------------------------------------------------
taxi_2025_clean <- taxi_2025 %>%
  filter(trip_duration_min > 0 & trip_duration_min <= 180)

# Check how many rows were removed
nrow(taxi_2025) - nrow(taxi_2025_clean)

# ------------------------------------------------------------
# Recalculate average trip duration per zone-hour using the
# cleaned trip-level data
# ------------------------------------------------------------
avg_duration_clean <- taxi_2025_clean %>%
  group_by(PULocationID, pickup_hour_block) %>%
  summarise(avg_trip_duration_min = mean(trip_duration_min, na.rm = TRUE), .groups = "drop")

# ------------------------------------------------------------
# Replace the old (uncleaned) duration column in hourly_demand
# with the corrected version
# ------------------------------------------------------------
hourly_demand <- hourly_demand %>%
  select(-avg_trip_duration_min) %>%
  left_join(avg_duration_clean, by = c("PULocationID", "pickup_hour_block"))

# Confirm the fix
names(hourly_demand)



# ------------------------------------------------------------
# Re-run descriptive statistics for continuous variables,
# now using the corrected avg_trip_duration_min
# ------------------------------------------------------------
continuous_stats <- hourly_demand %>%
  summarise(
    across(
      c(pickup_count, hour_of_day, lag_1hr, lag_24hr, avg_trip_duration_min),
      list(
        Min    = ~min(.x, na.rm = TRUE),
        Q1     = ~quantile(.x, 0.25, na.rm = TRUE),
        Median = ~median(.x, na.rm = TRUE),
        Q3     = ~quantile(.x, 0.75, na.rm = TRUE),
        Max    = ~max(.x, na.rm = TRUE),
        Mean   = ~mean(.x, na.rm = TRUE),
        SD     = ~sd(.x, na.rm = TRUE)
      )
    )
  )

continuous_stats_long <- continuous_stats %>%
  pivot_longer(
    everything(),
    names_to = c("Variable", "Statistic"),
    names_sep = "_(?=[^_]+$)"
  ) %>%
  pivot_wider(names_from = Statistic, values_from = value)

continuous_stats_long
# Save the cleaned and corrected hourly_demand
saveRDS(hourly_demand, "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/hourly_demand.rds")


# ------------------------------------------------------------
# Display continuous_stats_long as a formatted flextable
# ------------------------------------------------------------
library(flextable)

# Round numeric columns to 2 decimal places for readability
continuous_stats_display <- continuous_stats_long %>%
  mutate(across(where(is.numeric), ~round(.x, 2)))

ft_stats <- flextable(continuous_stats_display)
ft_stats <- set_header_labels(ft_stats,
                              Variable = "Variable",
                              Min      = "Min",
                              Q1       = "Q1",
                              Median   = "Median",
                              Q3       = "Q3",
                              Max      = "Max",
                              Mean     = "Mean",
                              SD       = "Std. Dev."
)
ft_stats <- autofit(ft_stats)

ft_stats




# ------------------------------------------------------------
# Frequency counts for categorical variables:
# day_of_week, month, is_weekend
# ------------------------------------------------------------

# Day of week
day_of_week_freq <- hourly_demand %>%
  count(day_of_week) %>%
  arrange(day_of_week)

day_of_week_freq

# Month
month_freq <- hourly_demand %>%
  count(month) %>%
  arrange(month)

month_freq

# Weekend indicator (0 = weekday, 1 = weekend)
weekend_freq <- hourly_demand %>%
  count(is_weekend)

weekend_freq




# ------------------------------------------------------------
# Display day_of_week, month, and weekend frequency counts
# as formatted flextables
# ------------------------------------------------------------
library(flextable)

# Day of week
ft_day <- flextable(day_of_week_freq)
ft_day <- set_header_labels(ft_day, day_of_week = "Day of Week", n = "Number of Zone-Hours")
ft_day <- autofit(ft_day)
ft_day

# Month
ft_month <- flextable(month_freq)
ft_month <- set_header_labels(ft_month, month = "Month", n = "Number of Zone-Hours")
ft_month <- autofit(ft_month)
ft_month

# Weekend indicator
weekend_freq_labeled <- weekend_freq %>%
  mutate(is_weekend = ifelse(is_weekend == 1, "Weekend", "Weekday"))

ft_weekend <- flextable(weekend_freq_labeled)
ft_weekend <- set_header_labels(ft_weekend, is_weekend = "Day Type", n = "Number of Zone-Hours")
ft_weekend <- autofit(ft_weekend)
ft_weekend



# ============================================================
# Descriptive Analysis - Step 5
# Task: Distribution charts for the response variable
#       (pickup_count) — histogram, cumulative frequency, box plot
# ============================================================

library(ggplot2)
library(scales)

# ------------------------------------------------------------
# Histogram: shows how pickup_count values are distributed
# ------------------------------------------------------------
ggplot(hourly_demand, aes(x = pickup_count)) +
  geom_histogram(binwidth = 20, fill = "steelblue", color = "white") +
  labs(
    title = "Histogram of Hourly Pickup Count by Zone",
    x = "Pickup Count",
    y = "Frequency"
  ) +
  theme_minimal()

# ------------------------------------------------------------
# Cumulative frequency chart: shows what proportion of
# zone-hours fall at or below a given pickup count
# ------------------------------------------------------------
ggplot(hourly_demand, aes(x = pickup_count)) +
  stat_ecdf(geom = "step", color = "steelblue", linewidth = 1) +
  labs(
    title = "Cumulative Frequency of Hourly Pickup Count",
    x = "Pickup Count",
    y = "Cumulative Proportion"
  ) +
  theme_minimal()

# ------------------------------------------------------------
# Box plot: shows the median, quartiles, and outliers
# for pickup_count
# ------------------------------------------------------------
ggplot(hourly_demand, aes(y = pickup_count)) +
  geom_boxplot(fill = "steelblue") +
  labs(
    title = "Box Plot of Hourly Pickup Count",
    y = "Pickup Count"
  ) +
  theme_minimal()

## the box plot above gave me an error: in `method(update_ggplot, list(class_any, ggplot2::ggplot))`:
##! Can't add `ggplot(hourly_demand, aes(y = pickup_count))` to a <ggplot> object.
##Run `rlang::last_trace()` to see where the error occurred.

##This happens when ggplot2's boxplot function gets confused by how the data object
## is structured (often due to how dplyr/arrow objects carry extra "grouping" 
## attributes behind the scenes, even after you think you've ungrouped them).

## fixing the error with the code below
# ------------------------------------------------------------
# Box plot: shows the median, quartiles, and outliers
# for pickup_count
# Fix: extract pickup_count into a clean, plain data frame
# first, to avoid a known ggplot2/dplyr attribute conflict
# ------------------------------------------------------------
pickup_df <- data.frame(pickup_count = as.numeric(hourly_demand$pickup_count))

ggplot(pickup_df, aes(y = pickup_count)) +
  geom_boxplot(fill = "steelblue") +
  labs(
    title = "Box Plot of Hourly Pickup Count",
    y = "Pickup Count"
  ) +
  theme_minimal()




# Clear any locked/leftover graphics devices
while (dev.cur() != 1) dev.off()

library(arrow)
library(dplyr)
library(lubridate)
library(ggplot2)
library(scales)

hourly_demand <- readRDS("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/hourly_demand.rds")

dim(hourly_demand)

## plotting the box plot again
# ------------------------------------------------------------
# Box plot: shows the median, quartiles, and outliers
# for pickup_count
# ------------------------------------------------------------
pickup_df <- data.frame(pickup_count = as.numeric(hourly_demand$pickup_count))

ggplot(pickup_df, aes(y = pickup_count)) +
  geom_boxplot(fill = "steelblue") +
  labs(
    title = "Box Plot of Hourly Pickup Count",
    y = "Pickup Count"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# Box plot with a log10 y-axis, to make the skewed distribution
# readable (standard approach for heavily right-skewed count data)
# ------------------------------------------------------------
ggplot(pickup_df, aes(y = pickup_count)) +
  geom_boxplot(fill = "steelblue") +
  scale_y_log10() +
  labs(
    title = "Box Plot of Hourly Pickup Count (Log Scale)",
    y = "Pickup Count (log10 scale)"
  ) +
  theme_minimal()



# ------------------------------------------------------------
# Create and save the ORIGINAL (linear scale) box plot
# ------------------------------------------------------------
plot_original <- ggplot(pickup_df, aes(y = pickup_count)) +
  geom_boxplot(fill = "steelblue") +
  labs(
    title = "Box Plot of Hourly Pickup Count",
    y = "Pickup Count"
  ) +
  theme_minimal()

ggsave("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/boxplot_pickup_count.png",
       plot = plot_original, width = 7, height = 5, dpi = 300)

# ------------------------------------------------------------
# Create and save the LOG-SCALE box plot
# ------------------------------------------------------------
plot_log <- ggplot(pickup_df, aes(y = pickup_count)) +
  geom_boxplot(fill = "steelblue") +
  scale_y_log10() +
  labs(
    title = "Box Plot of Hourly Pickup Count (Log Scale)",
    y = "Pickup Count (log10 scale)"
  ) +
  theme_minimal()

ggsave("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/boxplot_pickup_count_log.png",
       plot = plot_log, width = 7, height = 5, dpi = 300)

# Confirm both files were created
file.exists("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/boxplot_pickup_count.png")
file.exists("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/boxplot_pickup_count_log.png")






# ============================================================
# Descriptive Analysis - Step 6
# Task: Geographic map showing average pickup demand by zone
# ============================================================
install.packages("sf")
library(sf)
library(dplyr)
library(ggplot2)

# ------------------------------------------------------------
# Load the taxi zone shapefile (reads the .shp file directly;
# the .dbf, .shx, .prj, .cpg files must stay in the same folder)
# ------------------------------------------------------------
zone_shapes <- st_read("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/taxi_zones/taxi_zones/taxi_zones.shp")

# ------------------------------------------------------------
# Check the structure of the shapefile: column names and
# number of zones it contains
# ------------------------------------------------------------
names(zone_shapes)
dim(zone_shapes)


# ------------------------------------------------------------
# Join total pickup counts (zone_totals) to the shapefile,
# matching LocationID to PULocationID
# ------------------------------------------------------------
zone_map_data <- zone_shapes %>%
  left_join(zone_totals, by = c("LocationID" = "PULocationID"))

# ------------------------------------------------------------
# Check the join worked (look for total_pickups column,
# and check for any zones with no match, which would show NA)
# ------------------------------------------------------------
names(zone_map_data)
sum(is.na(zone_map_data$total_pickups))


# ------------------------------------------------------------
# Build the geographic map: color each zone by total pickups
# ------------------------------------------------------------
ggplot(zone_map_data) +
  geom_sf(aes(fill = total_pickups), color = "white", linewidth = 0.1) +
  scale_fill_gradient(
    low = "lightblue",
    high = "darkblue",
    na.value = "grey90",
    labels = scales::comma
  ) +
  labs(
    title = "Total Yellow Taxi Pickups by Zone (2025)",
    fill = "Total Pickups"
  ) +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  )


# ------------------------------------------------------------
# Build and save the geographic map as a PNG image
# ------------------------------------------------------------
zone_map <- ggplot(zone_map_data) +
  geom_sf(aes(fill = total_pickups), color = "white", linewidth = 0.1) +
  scale_fill_gradient(
    low = "lightblue",
    high = "darkblue",
    na.value = "grey90",
    labels = scales::comma
  ) +
  labs(
    title = "Total Yellow Taxi Pickups by Zone (2025)",
    fill = "Total Pickups"
  ) +
  theme_minimal() +
  theme(
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  )

ggsave(
  filename = "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/zone_demand_map.png",
  plot = zone_map,
  width = 10,
  height = 8,
  dpi = 300
)

file.exists("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/zone_demand_map.png")






# ============================================================
# Descriptive Analysis - Step 7
# Task: Correlation analysis and charts (predictors vs. hourly demand)
# ============================================================

library(dplyr)
library(tidyr)
library(ggplot2)

# ------------------------------------------------------------
# Select the numeric predictors to correlate against pickup_count
# Categorical variables (day_of_week, month) are excluded here,
# since correlation coefficients apply to numeric relationships;
# is_weekend is already coded as 0/1, so it can be included
# ------------------------------------------------------------
correlation_data <- hourly_demand %>%
  select(pickup_count, hour_of_day, is_weekend, lag_1hr, lag_24hr, avg_trip_duration_min) %>%
  na.omit()   # remove rows with missing lag values, so correlation can be calculated

# ------------------------------------------------------------
# Calculate Spearman correlation (chosen over Pearson because
# pickup_count is heavily right-skewed, not normally distributed)
# ------------------------------------------------------------
cor_matrix <- cor(correlation_data, method = "spearman")

# Round for readability
round(cor_matrix, 2)




# ------------------------------------------------------------
# Display the correlation matrix as a flextable
# ------------------------------------------------------------
library(flextable)

cor_df <- as.data.frame(round(cor_matrix, 2))
cor_df <- cbind(Variable = rownames(cor_df), cor_df)
rownames(cor_df) <- NULL

ft_cor <- flextable(cor_df)
ft_cor <- autofit(ft_cor)
ft_cor


# ------------------------------------------------------------
# Correlation heatmap: visualizes the strength and direction
# of correlation between pickup_count and each predictor
# ------------------------------------------------------------
install.packages("reshape2")
library(reshape2)   # for reshaping the matrix into long format

cor_long <- melt(cor_matrix)

ggplot(cor_long, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(value, 2)), size = 3.5) +
  scale_fill_gradient2(
    low = "firebrick", mid = "white", high = "steelblue",
    midpoint = 0, limit = c(-1, 1)
  ) +
  labs(
    title = "Correlation Heatmap: Predictors vs. Hourly Pickup Demand",
    x = "", y = "", fill = "Correlation"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# ------------------------------------------------------------
# Build and save the correlation heatmap as a PNG image
# ------------------------------------------------------------
heatmap_plot <- ggplot(cor_long, aes(x = Var1, y = Var2, fill = value)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(value, 2)), size = 3.5) +
  scale_fill_gradient2(
    low = "firebrick", mid = "white", high = "steelblue",
    midpoint = 0, limit = c(-1, 1)
  ) +
  labs(
    title = "Correlation Heatmap: Predictors vs. Hourly Pickup Demand",
    x = "", y = "", fill = "Correlation"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(
  filename = "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/correlation_heatmap.png",
  plot = heatmap_plot,
  width = 8,
  height = 6,
  dpi = 300
)

file.exists("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/correlation_heatmap.png")



# ============================================================
# Descriptive Analysis - Step 8
# Task: Outlier / high-leverage analysis (z-score and 1.5xIQR),
#       decide keep/remove
# ============================================================

library(dplyr)

# ------------------------------------------------------------
# OUTLIERS: unusual values of the RESPONSE variable (pickup_count)
# Method 1: Z-score (values more than 3 standard deviations
# from the mean are flagged as outliers)
# ------------------------------------------------------------
pickup_mean <- mean(hourly_demand$pickup_count, na.rm = TRUE)
pickup_sd   <- sd(hourly_demand$pickup_count, na.rm = TRUE)

hourly_demand <- hourly_demand %>%
  mutate(
    z_score = (pickup_count - pickup_mean) / pickup_sd,
    outlier_zscore = ifelse(abs(z_score) > 3, TRUE, FALSE)
  )

# Count how many outliers the z-score method flags
sum(hourly_demand$outlier_zscore, na.rm = TRUE)

# ------------------------------------------------------------
# OUTLIERS: Method 2: 1.5 x IQR rule
# ------------------------------------------------------------
Q1 <- quantile(hourly_demand$pickup_count, 0.25, na.rm = TRUE)
Q3 <- quantile(hourly_demand$pickup_count, 0.75, na.rm = TRUE)
IQR_val <- Q3 - Q1

lower_bound <- Q1 - 1.5 * IQR_val
upper_bound <- Q3 + 1.5 * IQR_val

hourly_demand <- hourly_demand %>%
  mutate(
    outlier_iqr = ifelse(pickup_count < lower_bound | pickup_count > upper_bound, TRUE, FALSE)
  )

# Count how many outliers the IQR method flags
sum(hourly_demand$outlier_iqr, na.rm = TRUE)

# Show the actual bounds used
lower_bound
upper_bound




# ------------------------------------------------------------
# Visualize outliers from BOTH methods on the same distribution,
# using a histogram with outlier points overlaid
# ------------------------------------------------------------
library(ggplot2)

# Create a labeled column showing outlier status under each method
outlier_summary <- hourly_demand %>%
  mutate(
    outlier_status = case_when(
      outlier_zscore & outlier_iqr ~ "Flagged by Both",
      outlier_zscore & !outlier_iqr ~ "Z-score Only",
      !outlier_zscore & outlier_iqr ~ "IQR Only",
      TRUE ~ "Not an Outlier"
    )
  )

# ------------------------------------------------------------
# Bar chart: count of zone-hours under each outlier category
# ------------------------------------------------------------
outlier_counts <- outlier_summary %>%
  count(outlier_status)

outlier_chart <- ggplot(outlier_counts, aes(x = reorder(outlier_status, n), y = n, fill = outlier_status)) +
  geom_col() +
  geom_text(aes(label = scales::comma(n)), hjust = -0.1) +
  coord_flip() +
  scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Outlier Detection: Z-score vs. 1.5xIQR Method",
    x = "",
    y = "Number of Zone-Hours"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggsave(
  filename = "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/outlier_comparison_chart.png",
  plot = outlier_chart,
  width = 8,
  height = 5,
  dpi = 300
)

file.exists("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/outlier_comparison_chart.png")




# ------------------------------------------------------------
# Box plot (log scale) with the IQR bounds marked as reference lines
# ------------------------------------------------------------
boxplot_with_bounds <- ggplot(pickup_df, aes(y = pickup_count)) +
  geom_boxplot(fill = "steelblue") +
  geom_hline(yintercept = upper_bound, color = "red", linetype = "dashed") +
  scale_y_log10() +
  labs(
    title = "Box Plot with 1.5xIQR Upper Bound (Log Scale)",
    subtitle = paste0("Upper bound = ", upper_bound, " pickups"),
    y = "Pickup Count (log10 scale)"
  ) +
  theme_minimal()

ggsave(
  filename = "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/boxplot_with_iqr_bound.png",
  plot = boxplot_with_bounds,
  width = 7,
  height = 5,
  dpi = 300
)

file.exists("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset/boxplot_with_iqr_bound.png")




# ------------------------------------------------------------
# HIGH-LEVERAGE POINTS: unusual values of the PREDICTORS
# Checked using both z-score and 1.5xIQR, for each numeric
# predictor: lag_1hr, lag_24hr, avg_trip_duration_min
# (hour_of_day is bounded 0-23 by definition, so it cannot
# have high-leverage points in the usual sense)
# ------------------------------------------------------------

check_leverage <- function(data, varname) {
  x <- data[[varname]]
  
  # Z-score method
  x_mean <- mean(x, na.rm = TRUE)
  x_sd   <- sd(x, na.rm = TRUE)
  z_flag <- abs((x - x_mean) / x_sd) > 3
  
  # 1.5 x IQR method
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR_val <- Q3 - Q1
  lower <- Q1 - 1.5 * IQR_val
  upper <- Q3 + 1.5 * IQR_val
  iqr_flag <- x < lower | x > upper
  
  data.frame(
    Variable = varname,
    Z_Score_Flagged = sum(z_flag, na.rm = TRUE),
    IQR_Flagged = sum(iqr_flag, na.rm = TRUE),
    IQR_Lower = round(lower, 2),
    IQR_Upper = round(upper, 2)
  )
}

# ------------------------------------------------------------
# Run the check for each predictor and combine into one table
# ------------------------------------------------------------
leverage_results <- bind_rows(
  check_leverage(hourly_demand, "lag_1hr"),
  check_leverage(hourly_demand, "lag_24hr"),
  check_leverage(hourly_demand, "avg_trip_duration_min")
)

leverage_results



# ------------------------------------------------------------
# Display leverage_results as a formatted flextable
# ------------------------------------------------------------
library(flextable)

ft_leverage <- flextable(leverage_results)
ft_leverage <- set_header_labels(ft_leverage,
                                 Variable        = "Variable",
                                 Z_Score_Flagged = "Z-score Flagged",
                                 IQR_Flagged     = "IQR Flagged",
                                 IQR_Lower       = "IQR Lower Bound",
                                 IQR_Upper       = "IQR Upper Bound"
)
ft_leverage <- autofit(ft_leverage)
ft_leverage




# ============================================================
# Descriptive Analysis - Step 9
# Task: Missing data check and remedy
# ============================================================

library(dplyr)

# ------------------------------------------------------------
# Check for missing values across every column in hourly_demand
# ------------------------------------------------------------
missing_summary <- hourly_demand %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  tidyr::pivot_longer(everything(), names_to = "Variable", values_to = "Missing_Count") %>%
  mutate(Missing_Percent = round(100 * Missing_Count / nrow(hourly_demand), 2)) %>%
  filter(Missing_Count > 0) %>%
  arrange(desc(Missing_Count))

missing_summary



# ------------------------------------------------------------
# Display missing_summary as a formatted flextable
# ------------------------------------------------------------
library(flextable)

ft_missing <- flextable(missing_summary)
ft_missing <- set_header_labels(ft_missing,
                                Variable         = "Variable",
                                Missing_Count    = "Missing Count",
                                Missing_Percent  = "Missing (%)"
)
ft_missing <- autofit(ft_missing)
ft_missing






# ===================================================================================================================
# Descriptive Analysis (Corrections) - Correction 1 (complete script)
# Task: Include genuine zero-pickup zone-hours and separate them
#       from missing records. Output tables are flextables that
#       are also saved together in one Word file.
# Steps:
#   A. Load pickup data
#   B. Diagnostics (years, placeholder codes, unused zones)
#   C. Build the full zone x hour grid (zero-filled)
#   D. Flag observed / genuine_zero / possible_gap
#   E. Build the flextables and save them to Word
# ==========================================================================================================================

# Install any missing packages (only installs if needed)
for (pkg in c("arrow", "dplyr", "tidyr", "lubridate", "flextable")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

library(arrow)
library(dplyr)
library(tidyr)
library(lubridate)
library(flextable)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"

# ------------------------------------------------------------
# A. Load data (uses file_paths from your original Step 1 if it
#    exists; otherwise finds the 2025 parquet files in the folder)
# ------------------------------------------------------------
if (!exists("file_paths")) {
  file_paths <- list.files(data_dir, pattern = "2025.*\\.parquet$",
                           full.names = TRUE, recursive = TRUE)
}
length(file_paths)   # should be 12 monthly files

trips_raw <- open_dataset(file_paths) %>%
  select(tpep_pickup_datetime, PULocationID) %>%
  collect()

# ------------------------------------------------------------
# B. Diagnostics
# ------------------------------------------------------------
n_trips_files   <- nrow(trips_raw)
pickup_year     <- year(trips_raw$tpep_pickup_datetime)
n_outside_2025  <- sum(pickup_year != 2025, na.rm = TRUE)
n_year_2024     <- sum(pickup_year == 2024, na.rm = TRUE)
n_year_other    <- n_outside_2025 - n_year_2024
rm(pickup_year)

trips_2025   <- trips_raw %>% filter(year(tpep_pickup_datetime) == 2025)
n_trips_2025 <- nrow(trips_2025)

n_code_264 <- sum(trips_2025$PULocationID == 264, na.rm = TRUE)
n_code_265 <- sum(trips_2025$PULocationID == 265, na.rm = TRUE)

zones_no_pickups <- setdiff(1:263, unique(trips_2025$PULocationID))

# ------------------------------------------------------------
# C. Build the full zone x hour grid
# ------------------------------------------------------------
# Sparse counts: only zone-hours that had at least one pickup
hourly_counts <- trips_2025 %>%
  filter(PULocationID %in% 1:263) %>%
  mutate(pickup_hour_block = floor_date(tpep_pickup_datetime, "hour")) %>%
  count(PULocationID, pickup_hour_block, name = "pickup_count")

# Every hour of 2025, in the same timezone as the data
tz_used <- attr(trips_raw$tpep_pickup_datetime, "tzone")
if (is.null(tz_used) || tz_used == "") tz_used <- "UTC"

all_hours <- seq(ymd_hm("2025-01-01 00:00", tz = tz_used),
                 ymd_hm("2025-12-31 23:00", tz = tz_used),
                 by = "hour")

# Zones in the final analysis = real zones that had pickups
active_zones <- sort(unique(hourly_counts$PULocationID))

# Full grid: one row for every zone and every hour; empty = 0
hourly_demand_full <- expand_grid(PULocationID = active_zones,
                                  pickup_hour_block = all_hours) %>%
  left_join(hourly_counts, by = c("PULocationID", "pickup_hour_block")) %>%
  mutate(pickup_count = coalesce(pickup_count, 0L))

# ------------------------------------------------------------
# D. Separate genuine zeros from possible missing records
#    - observed      : pickup_count > 0
#    - genuine_zero  : zero in this zone, but the city had trips
#                      that hour (data feed was working)
#    - possible_gap  : zero trips in the WHOLE city that hour
# ------------------------------------------------------------
city_hour <- hourly_demand_full %>%
  group_by(pickup_hour_block) %>%
  summarise(city_total = sum(pickup_count), .groups = "drop")

hourly_demand_full <- hourly_demand_full %>%
  left_join(city_hour, by = "pickup_hour_block") %>%
  mutate(zone_hour_status = case_when(
    pickup_count > 0 ~ "observed",
    city_total  > 0  ~ "genuine_zero",
    TRUE             ~ "possible_gap"
  )) %>%
  select(-city_total)

# Quick console checks (should match your earlier output)
nrow(hourly_demand_full)                                             # 2,277,600
min(hourly_demand_full$pickup_count)                                 # 0
sum(hourly_demand_full$pickup_count) == sum(hourly_counts$pickup_count)  # TRUE
colSums(is.na(hourly_demand_full))                                   # all 0

# ------------------------------------------------------------
# E. Flextables for the Word report
# ------------------------------------------------------------
fmt <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

make_ft <- function(df) {
  flextable(df) %>%
    theme_vanilla() %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>%
    bold(part = "header") %>%
    autofit()
}

# ---- Table 1: Data cleaning and zone coverage ----
table1 <- data.frame(
  Item = c(
    "Trips in the monthly files",
    "Trips with a pickup date outside 2025",
    "Trips in 2025",
    "Trips with placeholder code 264 (Unknown)",
    "Trips with placeholder code 265 (Outside of NYC)",
    "Real taxi zones (IDs 1-263)",
    "Real zones with no pickups in 2025",
    "Zones in the final analysis",
    "Hours in 2025",
    "Zone-hour rows in the full grid",
    "Total pickups unchanged after zero-filling"
  ),
  Value = c(
    fmt(n_trips_files),
    fmt(n_outside_2025),
    fmt(n_trips_2025),
    fmt(n_code_264),
    fmt(n_code_265),
    "263",
    paste0(length(zones_no_pickups), " (IDs ", paste(zones_no_pickups, collapse = ", "), ")"),
    fmt(length(active_zones)),
    fmt(length(all_hours)),
    fmt(nrow(hourly_demand_full)),
    ifelse(sum(hourly_demand_full$pickup_count) == sum(hourly_counts$pickup_count), "Yes", "No")
  ),
  Handling = c(
    "Starting point",
    paste0("Removed (", fmt(n_year_2024), " from 2024; ", fmt(n_year_other), " with years 2007-2009)"),
    "Kept",
    "Excluded from the analysis",
    "Excluded from the analysis",
    "Zone universe",
    "Excluded (nothing to predict)",
    "Zones x hours below",
    "8,760 = 365 days x 24 hours",
    paste0(fmt(length(active_zones)), " zones x ", fmt(length(all_hours)), " hours"),
    "No trips lost or added"
  )
)
ft1 <- make_ft(table1)

# ---- Table 2: Zone-hour status counts ----
status_labels <- c(
  observed     = "Observed (at least one pickup)",
  genuine_zero = "Genuine zero (no pickups; the city had trips that hour)",
  possible_gap = "Possible gap (no trips anywhere in the city that hour)"
)

status_counts <- hourly_demand_full %>%
  count(zone_hour_status, name = "n") %>%
  mutate(zone_hour_status = factor(zone_hour_status, levels = names(status_labels))) %>%
  arrange(zone_hour_status)

table2 <- data.frame(
  Status = c(unname(status_labels[as.character(status_counts$zone_hour_status)]), "Total"),
  `Zone-hours` = c(fmt(status_counts$n), fmt(sum(status_counts$n))),
  Percent = c(sprintf("%.2f%%", 100 * status_counts$n / sum(status_counts$n)), "100.00%"),
  check.names = FALSE
)
ft2 <- make_ft(table2)

# ---- Table 3: Summary statistics of pickup_count (possible_gap rows left out) ----
pc <- hourly_demand_full %>%
  filter(zone_hour_status != "possible_gap") %>%
  pull(pickup_count)

table3 <- data.frame(
  Statistic = c("Zone-hours used", "Minimum", "1st quartile", "Median", "Mean",
                "3rd quartile", "Maximum", "Standard deviation", "Share of zone-hours with zero pickups"),
  Value = c(fmt(length(pc)), fmt(min(pc)), fmt(quantile(pc, 0.25, names = FALSE)),
            fmt(median(pc)), sprintf("%.2f", mean(pc)),
            fmt(quantile(pc, 0.75, names = FALSE)), fmt(max(pc)),
            sprintf("%.2f", sd(pc)), sprintf("%.2f%%", 100 * mean(pc == 0)))
)
ft3 <- make_ft(table3)

# ---- Table 4: City-wide hours with no trips ----
gap_hours <- city_hour %>%
  filter(city_total == 0) %>%
  mutate(
    Hour = format(pickup_hour_block, "%Y-%m-%d %H:%M"),
    `City-wide trips` = city_total,
    `Zone-hour rows affected` = length(active_zones),
    `Likely cause` = if_else(format(pickup_hour_block, "%m-%d %H") == "03-09 02",
                             "Daylight saving change: this hour does not exist in local time",
                             "No trips recorded in the whole city: possible missing data")
  ) %>%
  select(Hour, `City-wide trips`, `Zone-hour rows affected`, `Likely cause`)
ft4 <- make_ft(as.data.frame(gap_hours))

# ---- Table 5: Zones with the highest share of zero hours ----
table5 <- hourly_demand_full %>%
  filter(zone_hour_status != "possible_gap") %>%
  group_by(PULocationID) %>%
  summarise(`Zero-pickup hours (%)` = round(100 * mean(pickup_count == 0), 1),
            `Total pickups in 2025` = sum(pickup_count), .groups = "drop") %>%
  arrange(desc(`Zero-pickup hours (%)`)) %>%
  head(10) %>%
  rename(`Zone ID` = PULocationID) %>%
  mutate(`Zone ID` = as.character(`Zone ID`),
         `Total pickups in 2025` = fmt(`Total pickups in 2025`))
ft5 <- make_ft(as.data.frame(table5))

# ---- Table 6: Zones excluded from the analysis ----
table6 <- data.frame(
  `Zone ID` = c(as.character(zones_no_pickups), "264", "265"),
  Reason = c(rep("Real zone with no pickups in 2025", length(zones_no_pickups)),
             "Placeholder code: Unknown", "Placeholder code: Outside of NYC"),
  `Trips in 2025` = c(rep("0", length(zones_no_pickups)), fmt(n_code_264), fmt(n_code_265)),
  check.names = FALSE
)
ft6 <- make_ft(table6)

# ---- Show the tables in the Viewer ----
ft1; ft2; ft3; ft4; ft5; ft6

# ---- Save all six tables into one Word file (close the file in Word before re-running) ----
save_as_docx(
  values = list(
    "Table 1. Data cleaning and zone coverage"                   = ft1,
    "Table 2. Zone-hour status after zero-filling"               = ft2,
    "Table 3. Summary statistics of hourly pickup count"         = ft3,
    "Table 4. City-wide hours with no recorded trips"            = ft4,
    "Table 5. Zones with the highest share of zero-pickup hours" = ft5,
    "Table 6. Zones excluded from the analysis"                  = ft6
  ),
  path = file.path(data_dir, "Correction1_Tables.docx")
)
file.exists(file.path(data_dir, "Correction1_Tables.docx"))

# ============================================================
# Descriptive Analysis (Corrections) - Correction 2
# Task: Make lag_1hr and lag_24hr true 1-hour and 24-hour
#       time lags (looked up by timestamp, not by row position).
# Steps:
#   A. Show why the original row-based lags were wrong
#   B. Build time-based lags with a timestamp join
#   C. Verify the lags
#   D. Build the flextables and save them to Word
# Needs: hourly_demand_full and hourly_counts from Correction 1
#        (run the Correction 1 script first, in the same session)
# ============================================================

if (!exists("hourly_demand_full") || !exists("hourly_counts")) {
  stop("Run the Correction 1 script first (same R session).")
}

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

# ------------------------------------------------------------
# A. Why the original (row-based) lags were wrong
#    Uses the original sparse table (zone-hours with pickups only).
#    For each row we measure how many hours the lag really looked back.
# ------------------------------------------------------------
old_check <- hourly_counts %>%
  arrange(PULocationID, pickup_hour_block) %>%
  group_by(PULocationID) %>%
  mutate(
    gap1  = as.numeric(difftime(pickup_hour_block, lag(pickup_hour_block, 1),  units = "hours")),
    gap24 = as.numeric(difftime(pickup_hour_block, lag(pickup_hour_block, 24), units = "hours"))
  ) %>%
  ungroup()

n1  <- sum(!is.na(old_check$gap1))
w1  <- sum(old_check$gap1  != 1,  na.rm = TRUE)
n24 <- sum(!is.na(old_check$gap24))
w24 <- sum(old_check$gap24 != 24, na.rm = TRUE)

table_old <- data.frame(
  Variable = c("lag_1hr (looks back 1 row)", "lag_24hr (looks back 24 rows)"),
  `Intended look-back (hours)` = c("1", "24"),
  `Rows with a lag value` = c(fmt(n1), fmt(n24)),
  `Rows that looked back the wrong time` = c(fmt(w1), fmt(w24)),
  `Percent wrong` = sprintf("%.1f%%", 100 * c(w1 / n1, w24 / n24)),
  `Median hours actually looked back` = c(median(old_check$gap1, na.rm = TRUE),
                                          median(old_check$gap24, na.rm = TRUE)),
  check.names = FALSE
)
ft_old <- make_ft(table_old)

# ------------------------------------------------------------
# B. Time-based lags: look up the count at (hour - 1) and (hour - 24)
#    using the timestamp. Possible-gap hours count as missing (NA),
#    so a lag never copies a fake zero.
# ------------------------------------------------------------
lag_source <- hourly_demand_full %>%
  transmute(
    PULocationID,
    src_hour  = pickup_hour_block,
    src_count = replace(pickup_count, zone_hour_status == "possible_gap", NA)
  )

lag1_tbl <- lag_source %>%
  transmute(PULocationID,
            pickup_hour_block = src_hour + dhours(1),
            lag_1hr  = src_count,
            lag1_src = src_hour)

lag24_tbl <- lag_source %>%
  transmute(PULocationID,
            pickup_hour_block = src_hour + dhours(24),
            lag_24hr  = src_count,
            lag24_src = src_hour)

hourly_demand_lag <- hourly_demand_full %>%
  arrange(PULocationID, pickup_hour_block) %>%
  left_join(lag1_tbl,  by = c("PULocationID", "pickup_hour_block")) %>%
  left_join(lag24_tbl, by = c("PULocationID", "pickup_hour_block"))

nrow(hourly_demand_lag)   # should still be 2,277,600

# ------------------------------------------------------------
# C. Verification
# ------------------------------------------------------------
# C1. Every lag value must come from exactly 1 / 24 hours earlier
d1  <- as.numeric(difftime(hourly_demand_lag$pickup_hour_block, hourly_demand_lag$lag1_src,  units = "hours"))
d24 <- as.numeric(difftime(hourly_demand_lag$pickup_hour_block, hourly_demand_lag$lag24_src, units = "hours"))
pass_1hr  <- all(d1  == 1,  na.rm = TRUE) && any(!is.na(d1))
pass_24hr <- all(d24 == 24, na.rm = TRUE) && any(!is.na(d24))

# C2. Cross-check against a row shift (valid only because the grid is complete)
cross <- hourly_demand_lag %>%
  group_by(PULocationID) %>%
  mutate(r1  = lag(replace(pickup_count, zone_hour_status == "possible_gap", NA), 1),
         r24 = lag(replace(pickup_count, zone_hour_status == "possible_gap", NA), 24)) %>%
  ungroup()
pass_cross <- isTRUE(all.equal(as.numeric(cross$lag_1hr),  as.numeric(cross$r1))) &&
  isTRUE(all.equal(as.numeric(cross$lag_24hr), as.numeric(cross$r24)))

# C3. First hour of the year has no lag
first_hour <- min(hourly_demand_lag$pickup_hour_block)
pass_first <- all(is.na(hourly_demand_lag$lag_1hr[hourly_demand_lag$pickup_hour_block == first_hour]))

# C4. Missing lag values: observed vs expected
#     Expected missing = hours with no earlier hour, plus hours whose
#     look-back hour is a possible-gap hour.
n_zones   <- n_distinct(hourly_demand_lag$PULocationID)
all_hrs   <- sort(unique(hourly_demand_lag$pickup_hour_block))
gap_hours <- unique(hourly_demand_lag$pickup_hour_block[hourly_demand_lag$zone_hour_status == "possible_gap"])

t1  <- unique(c(first_hour, gap_hours + dhours(1)))
t1  <- t1[as.numeric(t1) %in% as.numeric(all_hrs)]
t24 <- unique(c(first_hour + dhours(0:23), gap_hours + dhours(24)))
t24 <- t24[as.numeric(t24) %in% as.numeric(all_hrs)]

exp_na1  <- length(t1)  * n_zones
exp_na24 <- length(t24) * n_zones
obs_na1  <- sum(is.na(hourly_demand_lag$lag_1hr))
obs_na24 <- sum(is.na(hourly_demand_lag$lag_24hr))

# ------------------------------------------------------------
# D. Flextables
# ------------------------------------------------------------
# Table: definitions
table_def <- data.frame(
  Variable = c("lag_1hr", "lag_24hr"),
  Definition = c("Pickup count of the same zone exactly 1 hour earlier",
                 "Pickup count of the same zone exactly 24 hours earlier (same hour, previous day)"),
  `How it is calculated` = c("Timestamp lookup: hour minus 1 hour",
                             "Timestamp lookup: hour minus 24 hours"),
  `Missing when` = c("The hour is the first hour of 2025, or the earlier hour is a possible-gap hour",
                     "The hour is in the first 24 hours of 2025, or the earlier hour is a possible-gap hour"),
  check.names = FALSE
)
ft_def <- make_ft(table_def)

# Table: missing lag values
table_na <- data.frame(
  Variable = c("lag_1hr", "lag_24hr"),
  `Missing values found` = c(fmt(obs_na1), fmt(obs_na24)),
  `Missing values expected` = c(fmt(exp_na1), fmt(exp_na24)),
  Explanation = c(
    paste0(length(t1), " hours x ", n_zones, " zones: the first hour of 2025 and the hours after a possible-gap hour"),
    paste0(length(t24), " hours x ", n_zones, " zones: the first 24 hours of 2025 and the hours 24 hours after a possible-gap hour")
  ),
  check.names = FALSE
)
ft_na <- make_ft(table_na)

# Table: verification checks
table_checks <- data.frame(
  Check = c("Every lag_1hr value comes from exactly 1 hour earlier",
            "Every lag_24hr value comes from exactly 24 hours earlier",
            "Lag values agree with a row shift in the complete grid (cross-check)",
            "No lag_1hr value for the first hour of 2025",
            "Missing lag_1hr values equal the expected number",
            "Missing lag_24hr values equal the expected number"),
  Result = ifelse(c(pass_1hr, pass_24hr, pass_cross, pass_first,
                    obs_na1 == exp_na1, obs_na24 == exp_na24), "Pass", "FAIL")
)
ft_checks <- make_ft(table_checks)

# Table: worked example for the busiest zone
top_zone <- hourly_demand_lag %>%
  group_by(PULocationID) %>%
  summarise(total = sum(pickup_count), .groups = "drop") %>%
  slice_max(total, n = 1, with_ties = FALSE) %>%
  pull(PULocationID)

tz_data <- tz(hourly_demand_lag$pickup_hour_block)
start_ex <- ymd_hms("2025-06-11 08:00:00", tz = tz_data)

table_example <- hourly_demand_lag %>%
  filter(PULocationID == top_zone,
         pickup_hour_block >= start_ex,
         pickup_hour_block <= start_ex + dhours(5)) %>%
  transmute(
    Hour = format(pickup_hour_block, "%Y-%m-%d %H:%M"),
    `Pickups` = pickup_count,
    `lag_1hr` = lag_1hr,
    `Hour used for lag_1hr` = format(lag1_src, "%Y-%m-%d %H:%M"),
    `lag_24hr` = lag_24hr,
    `Hour used for lag_24hr` = format(lag24_src, "%Y-%m-%d %H:%M")
  )
ft_example <- make_ft(as.data.frame(table_example))

# Drop the helper columns from the final table
hourly_demand_lag <- hourly_demand_lag %>% select(-lag1_src, -lag24_src)

# Show in the Viewer
ft_old; ft_def; ft_na; ft_checks; ft_example

# Console check
top_zone
colnames(hourly_demand_lag)

# Save all tables into one Word file (close the file in Word before re-running)
save_as_docx(
  values = list(
    "Table 1. Why the original row-based lags were wrong"        = ft_old,
    "Table 2. Definition of the time-based lag variables"        = ft_def,
    "Table 3. Missing lag values: found and expected"            = ft_na,
    "Table 4. Verification checks for the lag variables"         = ft_checks,
    "Table 5. Worked example of the lags (busiest zone)"         = ft_example
  ),
  path = file.path(data_dir, "Correction2_Tables.docx")
)
file.exists(file.path(data_dir, "Correction2_Tables.docx"))

# ============================================================
# Descriptive Analysis (Corrections) - Correction 3
# Task: Replace the same-hour average trip duration (leakage) with
#       a historical average from trips completed BEFORE the hour
#       starts (previous 24 hours).
# Steps:
#   A. Load pickup and drop-off times, compute trip durations
#   B. Count trips completed in each zone and drop-off hour
#   C. Trailing 24-hour window (hours t-24 to t-1) for each zone-hour
#   D. Verify against the raw trips
#   E. Build the flextables and save them to Word
# Needs: hourly_demand_lag from Correction 2 (same R session)
# ============================================================

if (!exists("hourly_demand_lag")) {
  stop("Run the Correction 1 and Correction 2 scripts first (same R session).")
}

library(arrow)
library(dplyr)
library(lubridate)
library(flextable)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"

if (!exists("file_paths")) {
  file_paths <- list.files(data_dir, pattern = "2025.*\\.parquet$",
                           full.names = TRUE, recursive = TRUE)
}

fmt <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

make_ft <- function(df) {
  flextable(df) %>%
    theme_vanilla() %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>%
    bold(part = "header") %>%
    autofit()
}

# Free memory from the earlier large objects
for (obj in c("trips_raw", "trips_2025")) if (exists(obj)) rm(list = obj)
invisible(gc())

# ------------------------------------------------------------
# A. Load trips with drop-off time; compute duration in minutes
# ------------------------------------------------------------
trips_dur <- open_dataset(file_paths) %>%
  select(tpep_pickup_datetime, tpep_dropoff_datetime, PULocationID) %>%
  collect()

n_all <- nrow(trips_dur)

trips_dur <- trips_dur %>%
  mutate(trip_duration_min = as.numeric(difftime(tpep_dropoff_datetime,
                                                 tpep_pickup_datetime,
                                                 units = "mins"))) %>%
  filter(PULocationID %in% 1:263,
         trip_duration_min > 0, trip_duration_min <= 180)

n_valid <- nrow(trips_dur)
n_all
n_valid

# ------------------------------------------------------------
# B. Trips completed in each zone and each drop-off hour
# ------------------------------------------------------------
done_hr <- trips_dur %>%
  mutate(pickup_hour_block = floor_date(tpep_dropoff_datetime, "hour")) %>%
  group_by(PULocationID, pickup_hour_block) %>%
  summarise(n_done = n(), dur_sum = sum(trip_duration_min), .groups = "drop")

# ------------------------------------------------------------
# C. Trailing 24-hour window: hours t-24 ... t-1 (never hour t)
#    Works on the complete, hourly grid (checked in Section D).
# ------------------------------------------------------------
hourly_demand_lag <- hourly_demand_lag %>%
  arrange(PULocationID, pickup_hour_block) %>%
  left_join(done_hr, by = c("PULocationID", "pickup_hour_block")) %>%
  mutate(n_done  = coalesce(n_done, 0L),
         dur_sum = coalesce(dur_sum, 0)) %>%
  group_by(PULocationID) %>%
  mutate(cs_n = cumsum(n_done),
         cs_s = cumsum(dur_sum),
         trips_completed_prev24h = lag(cs_n, 1, default = 0) - lag(cs_n, 25, default = 0),
         dur_prev24h             = lag(cs_s, 1, default = 0) - lag(cs_s, 25, default = 0)) %>%
  ungroup() %>%
  mutate(avg_trip_duration_prev24h = if_else(trips_completed_prev24h > 0,
                                             pmax(dur_prev24h, 0) / trips_completed_prev24h,
                                             NA_real_)) %>%
  select(-n_done, -dur_sum, -cs_n, -cs_s, -dur_prev24h)

nrow(hourly_demand_lag)   # still 2,277,600

# ------------------------------------------------------------
# D. Verification
# ------------------------------------------------------------
# D1. Every zone has consecutive hourly rows (so the 24-row window = 24 hours)
consec <- hourly_demand_lag %>%
  group_by(PULocationID) %>%
  summarise(ok = all(as.numeric(diff(pickup_hour_block), units = "hours") == 1),
            .groups = "drop")
pass_consec <- all(consec$ok)

# D2. Recompute 20 random zone-hours directly from the raw trips
#     (15 with a value, 5 without), using drop-off in [hour - 24h, hour)
set.seed(726)
ok_rows <- which(!is.na(hourly_demand_lag$avg_trip_duration_prev24h))
na_rows <- which(is.na(hourly_demand_lag$avg_trip_duration_prev24h))
idx <- c(sample(ok_rows, 15), sample(na_rows, 5))

check <- bind_rows(lapply(idx, function(i) {
  z  <- hourly_demand_lag$PULocationID[i]
  t0 <- hourly_demand_lag$pickup_hour_block[i]
  tr <- trips_dur %>%
    filter(PULocationID == z,
           tpep_dropoff_datetime >= t0 - dhours(24),
           tpep_dropoff_datetime <  t0)
  tibble(n_direct   = nrow(tr),
         avg_direct = if (nrow(tr) > 0) mean(tr$trip_duration_min) else NA_real_,
         n_col      = hourly_demand_lag$trips_completed_prev24h[i],
         avg_col    = hourly_demand_lag$avg_trip_duration_prev24h[i])
}))

same_n   <- all(check$n_direct == check$n_col)
same_avg <- all((is.na(check$avg_direct) & is.na(check$avg_col)) |
                  (!is.na(check$avg_direct) & !is.na(check$avg_col) &
                     abs(check$avg_direct - check$avg_col) < 1e-6))
max_diff <- suppressWarnings(max(abs(check$avg_direct - check$avg_col), na.rm = TRUE))

# ------------------------------------------------------------
# E. Flextables
# ------------------------------------------------------------
n_grid    <- nrow(hourly_demand_lag)
n_new     <- sum(!is.na(hourly_demand_lag$avg_trip_duration_prev24h))
n_old     <- nrow(hourly_counts)   # old measure exists only where a zone-hour had pickups

# Table 1: original vs corrected variable
table_cmp <- data.frame(
  Item = c("Trips used for the average",
           "Timing compared with the allocation decision",
           "Known when the fleet is allocated?",
           "Zone-hours with a value",
           "Trip duration cleaning"),
  `Original (same hour)` = c(
    "Trips picked up in the same zone and the same hour that is being predicted",
    "Includes trips that happen after the hour starts",
    "No (information leakage)",
    paste0(fmt(n_old), " (", sprintf("%.1f%%", 100 * n_old / n_grid),
           "); undefined when the hour has no pickups"),
    "Duration over 0 and up to 180 minutes"),
  `Corrected (previous 24 hours)` = c(
    "Trips picked up in the zone that were completed (dropped off) in the previous 24 hours",
    "Only trips completed before the hour starts",
    "Yes",
    paste0(fmt(n_new), " (", sprintf("%.1f%%", 100 * n_new / n_grid),
           "); missing only when no trip was completed in the previous 24 hours"),
    "Same rule: over 0 and up to 180 minutes"),
  check.names = FALSE
)
ft_cmp <- make_ft(table_cmp)

# Table 2: worked example for the busiest zone
top_zone <- hourly_demand_lag %>%
  group_by(PULocationID) %>%
  summarise(total = sum(pickup_count), .groups = "drop") %>%
  slice_max(total, n = 1, with_ties = FALSE) %>%
  pull(PULocationID)

old_ex <- trips_dur %>%
  filter(PULocationID == top_zone) %>%
  mutate(pickup_hour_block = floor_date(tpep_pickup_datetime, "hour")) %>%
  group_by(pickup_hour_block) %>%
  summarise(old_avg = mean(trip_duration_min), .groups = "drop")

start_ex <- ymd_hms("2025-06-11 08:00:00", tz = tz(hourly_demand_lag$pickup_hour_block))

table_example <- hourly_demand_lag %>%
  filter(PULocationID == top_zone,
         pickup_hour_block >= start_ex,
         pickup_hour_block <= start_ex + dhours(5)) %>%
  left_join(old_ex, by = "pickup_hour_block") %>%
  transmute(
    Hour = format(pickup_hour_block, "%Y-%m-%d %H:%M"),
    Pickups = pickup_count,
    `Trips completed in previous 24 h` = fmt(trips_completed_prev24h),
    `Corrected average duration (min)` = sprintf("%.1f", avg_trip_duration_prev24h),
    `Original same-hour average (min)` = sprintf("%.1f", old_avg)
  )
ft_example <- make_ft(as.data.frame(table_example))

# Table 3: summary of the corrected variable
v <- hourly_demand_lag$avg_trip_duration_prev24h
table_sum <- data.frame(
  Statistic = c("Zone-hours with a value", "Zone-hours missing (no trip completed in previous 24 hours)",
                "Minimum average duration (min)", "Median average duration (min)",
                "Mean average duration (min)", "Maximum average duration (min)",
                "Median trips completed in previous 24 hours"),
  Value = c(paste0(fmt(n_new), " (", sprintf("%.1f%%", 100 * n_new / n_grid), ")"),
            paste0(fmt(n_grid - n_new), " (", sprintf("%.1f%%", 100 * (n_grid - n_new) / n_grid), ")"),
            sprintf("%.1f", min(v, na.rm = TRUE)), sprintf("%.1f", median(v, na.rm = TRUE)),
            sprintf("%.1f", mean(v, na.rm = TRUE)), sprintf("%.1f", max(v, na.rm = TRUE)),
            fmt(median(hourly_demand_lag$trips_completed_prev24h)))
)
ft_sum <- make_ft(table_sum)

# Table 4: verification checks
table_checks <- data.frame(
  Check = c("Every zone has consecutive hourly rows, so 24 rows back equals 24 hours back",
            "20 random zone-hours recomputed from the raw trips: number of trips matches",
            "20 random zone-hours recomputed from the raw trips: average duration matches",
            "Largest difference in average duration in the sample (minutes)"),
  Result = c(ifelse(pass_consec, "Pass", "FAIL"),
             ifelse(same_n, "Pass", "FAIL"),
             ifelse(same_avg, "Pass", "FAIL"),
             sprintf("%.6f", max_diff))
)
ft_checks <- make_ft(table_checks)

# Show in the Viewer
ft_cmp; ft_example; ft_sum; ft_checks

top_zone
colnames(hourly_demand_lag)

# Save all tables into one Word file (close the file in Word before re-running)
save_as_docx(
  values = list(
    "Table 1. Original and corrected trip duration variable"         = ft_cmp,
    "Table 2. Worked example of the corrected variable (busiest zone)" = ft_example,
    "Table 3. Summary of the corrected trip duration variable"        = ft_sum,
    "Table 4. Verification checks for the corrected variable"         = ft_checks
  ),
  path = file.path(data_dir, "Correction3_Tables.docx")
)
file.exists(file.path(data_dir, "Correction3_Tables.docx"))

# Free memory
rm(trips_dur, done_hr); invisible(gc())




# ============================================================
# Descriptive Analysis (Corrections) - Corrections 4 and 5
# Correction 4: consistent zone counts (zone accounting table)
# Correction 5: scatterplots of pickup_count vs lag_1hr and lag_24hr
# Needs: hourly_demand_lag from Corrections 1-3 (same R session)
# ============================================================

if (!exists("hourly_demand_lag")) {
  stop("Run the Correction 1, 2 and 3 scripts first (same R session).")
}

library(dplyr)
library(tidyr)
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

# ------------------------------------------------------------
# CORRECTION 4: zone accounting
# ------------------------------------------------------------
active_zones     <- sort(unique(hourly_demand_lag$PULocationID))
zones_no_pickups <- setdiff(1:263, active_zones)

length(active_zones)                                
length(zones_no_pickups)                               
stopifnot(length(active_zones) + length(zones_no_pickups) == 263)

table_zones <- data.frame(
  Step = c("Location IDs in the TLC taxi zone lookup table",
           "Placeholder codes removed",
           "Real taxi zones",
           "Real zones with no pickups in 2025, removed",
           "Zones in the final analysis"),
  Zones = c("265", "2", "263",
            as.character(length(zones_no_pickups)),
            as.character(length(active_zones))),
  Detail = c("IDs 1 to 265",
             "264 (Unknown) and 265 (Outside of NYC)",
             "IDs 1 to 263",
             paste0("IDs ", paste(zones_no_pickups, collapse = ", ")),
             "Used in all tables, charts and models")
)
ft_zones <- make_ft(table_zones)

# ------------------------------------------------------------
# CORRECTION 5: scatterplots with the lagged counts
# Possible-gap hours and rows without a lag value are left out.
# ------------------------------------------------------------
complete <- hourly_demand_lag %>%
  filter(zone_hour_status != "possible_gap",
         !is.na(lag_1hr), !is.na(lag_24hr)) %>%
  select(pickup_count, lag_1hr, lag_24hr) %>%
  as.data.frame()

nrow(complete)

# Spearman correlations on all complete rows
rho_1  <- cor(complete$pickup_count, complete$lag_1hr,  method = "spearman")
rho_24 <- cor(complete$pickup_count, complete$lag_24hr, method = "spearman")

table_cor <- data.frame(
  Variable = c("lag_1hr", "lag_24hr"),
  `Spearman correlation with pickup_count` = sprintf("%.3f", c(rho_1, rho_24)),
  `Zone-hours used` = fmt(nrow(complete)),
  check.names = FALSE
)
ft_cor <- make_ft(table_cor)

# Random sample of 100,000 zone-hours for the plot (2.2 million points would not be readable)
set.seed(726)
plot_df <- complete %>%
  slice_sample(n = 100000) %>%
  pivot_longer(cols = c(lag_1hr, lag_24hr),
               names_to = "lag_type", values_to = "lag_value") %>%
  mutate(lag_label = ifelse(lag_type == "lag_1hr",
                            paste0("lag_1hr (Spearman = ", sprintf("%.2f", rho_1), ")"),
                            paste0("lag_24hr (Spearman = ", sprintf("%.2f", rho_24), ")"))) %>%
  as.data.frame()

p_scatter <- ggplot(plot_df, aes(x = log1p(lag_value), y = log1p(pickup_count))) +
  geom_point(alpha = 0.05, size = 0.4, color = "steelblue") +
  geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
  facet_wrap(~ lag_label) +
  labs(title = "Hourly Pickup Count vs Lagged Pickup Count",
       subtitle = "Random sample of 100,000 zone-hours; red dashed line = equal values",
       x = "Lagged pickup count, log(1 + count)",
       y = "Pickup count, log(1 + count)") +
  theme_minimal()

print(p_scatter)

ggsave(file.path(data_dir, "scatter_pickup_vs_lags.png"),
       plot = p_scatter, width = 10, height = 5, dpi = 300)
file.exists(file.path(data_dir, "scatter_pickup_vs_lags.png"))

# ------------------------------------------------------------
# Show the tables and save them to Word
# ------------------------------------------------------------
ft_zones; ft_cor

save_as_docx(
  values = list(
    "Table 1. Zone accounting for the final analysis"        = ft_zones,
    "Table 2. Spearman correlation of pickup count with lags" = ft_cor
  ),
  path = file.path(data_dir, "Correction4_5_Tables.docx")
)
file.exists(file.path(data_dir, "Correction4_5_Tables.docx"))

