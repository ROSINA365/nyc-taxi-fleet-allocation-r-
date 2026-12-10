# Prescriptive analysis, Step 1: demand for one typical weekday
# Sharon Wamalwa, DSCI 726 Operational Analytics

library(dplyr)
library(lubridate)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"
setwd(data_dir)

# Columns that the prediction file must contain
required_columns <- c("PULocationID", "pickup_hour_block", "hour_of_day",
                      "Borough", "pickup_count", "predicted_pickups")

# US holidays in the test period (same list as the predictive analysis)
us_holidays <- as.Date(c("2026-01-01", "2026-01-19", "2026-02-16", "2026-05-25",
                         "2026-06-19", "2026-07-03", "2026-07-04"))

# Read the predictions, stop if a column is missing, and add the calendar day
load_predictions <- function() {
  predictions <- readRDS("final_predictions_best_model.rds")
  missing_columns <- setdiff(required_columns, names(predictions))
  if (length(missing_columns) > 0) {
    stop("Missing columns: ", paste(missing_columns, collapse = ", "))
  }
  predictions %>%
    mutate(day = as_date(pickup_hour_block, tz = tz(pickup_hour_block)))
}

# Keep complete weekdays that are not holidays (every zone has all 24 hours)
eligible_weekdays <- function(predictions) {
  zones <- n_distinct(predictions$PULocationID)
  complete_days <- predictions %>%
    count(day) %>%
    filter(n == zones * 24) %>%
    pull(day)
  predictions %>%
    filter(day %in% complete_days,
           wday(day, week_start = 1) <= 5,
           !(day %in% us_holidays))
}

# Total predicted and actual pickups of each eligible day
daily_totals <- function(weekdays) {
  weekdays %>%
    group_by(day) %>%
    summarise(total_predicted = sum(predicted_pickups),
              total_actual = sum(pickup_count),
              .groups = "drop")
}

# The day whose predicted total is closest to the median (earliest day if tied)
pick_typical_day <- function(totals) {
  median_total <- median(totals$total_predicted)
  totals %>%
    mutate(gap_to_median = abs(total_predicted - median_total)) %>%
    arrange(gap_to_median, day) %>%
    slice(1)
}

# Demand of the chosen day: one row for each zone and hour
extract_day_demand <- function(weekdays, typical_day) {
  weekdays %>%
    filter(day == typical_day$day) %>%
    transmute(zone = PULocationID, hour = hour_of_day, Borough,
              predicted_pickups, actual_pickups = pickup_count) %>%
    arrange(zone, hour)
}

# Run the step
predictions <- load_predictions()
weekdays <- eligible_weekdays(predictions)
totals <- daily_totals(weekdays)
typical_day <- pick_typical_day(totals)
day_demand <- extract_day_demand(weekdays, typical_day)

# Checks on the chosen day
stopifnot(nrow(day_demand) == n_distinct(day_demand$zone) * 24)
cat("Prediction rows:", nrow(predictions), "\n")
cat("Eligible weekdays:", nrow(totals), "\n")
cat("Median of the daily predicted totals:", round(median(totals$total_predicted)), "\n")
cat("Chosen day:", format(typical_day$day), weekdays(typical_day$day), "\n")
print(as.data.frame(typical_day), row.names = FALSE)
cat("Zones:", n_distinct(day_demand$zone), " Rows:", nrow(day_demand), "\n")

# Citywide demand by hour and by borough on the chosen day
print(day_demand %>% group_by(hour) %>%
        summarise(predicted = round(sum(predicted_pickups)),
                  actual = sum(actual_pickups), .groups = "drop"), n = 24)
print(day_demand %>% group_by(Borough) %>%
        summarise(predicted = round(sum(predicted_pickups)),
                  actual = sum(actual_pickups), .groups = "drop"))

# Save the demand for the next steps
saveRDS(day_demand, "prescriptive_day_demand.rds")
write.csv(day_demand, "prescriptive_day_demand.csv", row.names = FALSE)










#Step 2: assumptions that link predicted pickups to taxis


library(arrow)
library(dplyr)
library(flextable)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"
setwd(data_dir)

# Assumptions that you may change (see the table printed at the end)
active_fleet          <- 10520   # active taxis, TLC Factbook September 2025
on_road_share         <- 0.50    # share of active taxis on the road at one time
pickups_per_taxi_hour <- 1.5     # pickups one taxi can serve in one hour
average_speed_mph     <- 10      # driving speed when a taxi changes zone
move_time_limit_min   <- 20      # longest time allowed for one move
nearest_zones         <- 8       # a taxi can move only to its 8 nearest zones
cost_per_mile         <- 0.70    # dollars per mile of a move
median_trip_min       <- 23.2    # training median trip duration (predictive analysis)

# Total fare and number of trips in one monthly file (fares over 0 and up to 200 dollars)
fare_totals <- function(path) {
  open_dataset(path) %>%
    filter(fare_amount > 0, fare_amount <= 200) %>%
    summarise(total = sum(fare_amount), trips = n()) %>%
    collect()
}

# Average fare of the 2025 Yellow Taxi trips, used as the lost revenue of an unmet pickup
average_fare <- function() {
  paths <- file.path(data_dir, sprintf("yellow_tripdata_2025-%02d.parquet", 1:12))
  totals <- bind_rows(lapply(paths, fare_totals))
  sum(totals$total) / sum(totals$trips)
}

# Table of assumptions with the reason for each and the range tested later
assumption_table <- function(a) {
  data.frame(
    Assumption = c("Active taxis", "Share of active taxis on the road at one time",
                   "Taxis on the road in every hour", "Pickups served per taxi per hour",
                   "Driving speed when a taxi changes zone", "Time allowed for one move",
                   "Longest move", "Zones a taxi can move to",
                   "Lost revenue per unmet pickup", "Cost of moving a taxi",
                   "Demand"),
    Value = c(format(a$active_fleet, big.mark = ","), sprintf("%.0f%%", 100 * a$on_road_share),
              format(a$on_road_fleet, big.mark = ","), a$pickups_per_taxi_hour,
              paste(a$average_speed_mph, "mph"), paste(a$move_time_limit_min, "minutes"),
              sprintf("%.2f miles", a$max_move_miles), paste(a$nearest_zones, "nearest"),
              sprintf("$%.2f", a$fare_per_pickup), sprintf("$%.2f per mile", a$cost_per_mile),
              "Predicted pickups of Tuesday, 20 January 2026"),
    Reason = c("TLC Factbook, September 2025, as reported by AutoMarketplace",
               "Assumption: taxis work in shifts, so about half are on the road at once",
               "Active taxis multiplied by the share on the road",
               sprintf("A pickup takes %.0f minutes: %.1f minutes of trip plus time to find a passenger",
                       60 / a$pickups_per_taxi_hour, a$median_trip_min),
               "Assumption for city traffic", "Assumption",
               "Speed multiplied by the time allowed",
               "Keeps the model small and the moves realistic",
               "Mean fare of 2025 Yellow Taxi trips (fare over 0 and up to 200 dollars)",
               "Assumption: fuel and driver time",
               "Gradient boosting predictions from the predictive analysis"),
    `Range tested` = c("8,000 to 13,587", "40% to 100%", "", "1.0 to 2.0", "", "15 to 30 minutes",
                       "", "", "", "$0.35 to $1.40 per mile",
                       "Base, plus one and two borough RMSE"),
    check.names = FALSE)
}

# Taxis needed in each hour if every pickup is served, against the taxis on the road
fleet_check <- function(day_demand, on_road_fleet, pickups_per_taxi_hour) {
  day_demand %>%
    group_by(hour) %>%
    summarise(predicted = sum(predicted_pickups), .groups = "drop") %>%
    mutate(taxis_needed = predicted / pickups_per_taxi_hour,
           taxis_on_road = on_road_fleet,
           shortage = pmax(taxis_needed - on_road_fleet, 0))
}

# Run the step
day_demand <- readRDS("prescriptive_day_demand.rds")
assumptions <- list(
  active_fleet = active_fleet, on_road_share = on_road_share,
  on_road_fleet = round(active_fleet * on_road_share),
  pickups_per_taxi_hour = pickups_per_taxi_hour,
  median_trip_min = median_trip_min,
  average_speed_mph = average_speed_mph, move_time_limit_min = move_time_limit_min,
  max_move_miles = average_speed_mph * move_time_limit_min / 60,
  nearest_zones = nearest_zones, cost_per_mile = cost_per_mile,
  fare_per_pickup = average_fare())

# Print and save the results
table_of_assumptions <- assumption_table(assumptions)
print(table_of_assumptions, right = FALSE)
cat("Minutes of taxi time per pickup:", 60 / pickups_per_taxi_hour,
    " of which trip:", median_trip_min,
    " other:", round(60 / pickups_per_taxi_hour - median_trip_min, 1), "\n")
check <- fleet_check(day_demand, assumptions$on_road_fleet, pickups_per_taxi_hour)
print(check %>% mutate(across(where(is.numeric), round)), n = 24)
cat("Hours with a citywide shortage:", sum(check$shortage > 0), "\n")
saveRDS(assumptions, "prescriptive_assumptions.rds")
write.csv(table_of_assumptions, "prescriptive_assumptions.csv", row.names = FALSE)
table_of_assumptions %>%
  flextable() %>%
  theme_booktabs() %>%
  font(fontname = "Times New Roman", part = "all") %>%
  fontsize(size = 10, part = "all") %>%
  autofit() %>%
  save_as_docx(path = "Prescriptive_Assumptions.docx")










#Step 3: zone geography and allowed moves


library(dplyr)
library(sf)

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"
setwd(data_dir)

feet_per_mile <- 5280
state_plane_ny_feet <- 2263   # coordinate system in feet, used to measure distances

# Find the zone shapefile and the zone lookup table in the dataset folder
find_file <- function(pattern) {
  path <- list.files(data_dir, pattern = pattern, full.names = TRUE, recursive = TRUE)[1]
  if (is.na(path)) stop("File not found: ", pattern)
  path
}

# Zone shapes for the modeled zones, one shape for each zone ID
read_zone_shapes <- function(zone_ids) {
  st_read(find_file("taxi_zones\\.shp$"), quiet = TRUE) %>%
    st_transform(state_plane_ny_feet) %>%
    filter(LocationID %in% zone_ids) %>%
    group_by(LocationID) %>%
    summarise(.groups = "drop") %>%
    arrange(LocationID)
}

# Zone centers in feet (for distances) and in longitude and latitude (for maps)
zone_centers <- function(shapes) {
  centers <- st_centroid(st_geometry(shapes))
  feet <- st_coordinates(centers)
  degrees <- st_coordinates(st_transform(centers, 4326))
  lookup <- read.csv(find_file("taxi_zone_lookup")) %>%
    transmute(zone = LocationID, Zone, Borough)
  data.frame(zone = shapes$LocationID, x_feet = feet[, 1], y_feet = feet[, 2],
             lon = degrees[, 1], lat = degrees[, 2]) %>%
    left_join(lookup, by = "zone")
}

# Straight-line distance in miles between every pair of zone centers
distance_matrix <- function(centers) {
  miles <- as.matrix(dist(centers[, c("x_feet", "y_feet")])) / feet_per_mile
  dimnames(miles) <- list(centers$zone, centers$zone)
  miles
}

# Moves from each zone to its nearest zones that are within the distance limit
allowed_moves <- function(miles, nearest_zones, max_miles) {
  moves <- lapply(rownames(miles), function(from) {
    others <- miles[from, colnames(miles) != from]
    nearest <- sort(others)[seq_len(nearest_zones)]
    nearest <- nearest[nearest <= max_miles]
    data.frame(from = rep(as.integer(from), length(nearest)),
               to = as.integer(names(nearest)), miles = as.numeric(nearest))
  })
  bind_rows(moves)
}

# The allowed moves of one zone, with the names of the zones it can reach
show_moves <- function(moves, centers, zone_id) {
  cat("\nMoves from zone", zone_id, centers$Zone[centers$zone == zone_id], "\n")
  moves %>%
    filter(from == zone_id) %>%
    left_join(centers %>% select(to = zone, `To zone` = Zone), by = "to") %>%
    mutate(miles = round(miles, 2)) %>%
    print()
}

# Run the step
assumptions <- readRDS("prescriptive_assumptions.rds")
zone_ids <- sort(unique(readRDS("prescriptive_day_demand.rds")$zone))
shapes <- read_zone_shapes(zone_ids)
stopifnot(nrow(shapes) == length(zone_ids))
centers <- zone_centers(shapes)
miles <- distance_matrix(centers)
moves <- allowed_moves(miles, assumptions$nearest_zones, assumptions$max_move_miles)

# Checks and summaries
cat("Modeled zones:", length(zone_ids), " Zone shapes found:", nrow(shapes), "\n")
cat("Distance from zone 230 (Times Sq/Theatre District) to zone 132 (JFK Airport):",
    round(miles["230", "132"], 1), "miles\n")
cat("Allowed moves:", nrow(moves), " Longest allowed move:",
    round(max(moves$miles), 2), "miles\n")
cat("Allowed moves per zone:\n")
print(table(factor(table(factor(moves$from, levels = zone_ids)))))
no_moves <- setdiff(zone_ids, moves$from)
cat("Zones with no allowed move:", length(no_moves), "\n")
print(centers %>% filter(zone %in% no_moves) %>% select(zone, Zone, Borough))
print(summary(moves$miles))
for (id in c(230, 132, 1)) show_moves(moves, centers, id)

# Save the geography for the next steps
saveRDS(centers, "prescriptive_zone_centers.rds")
saveRDS(miles, "prescriptive_distance_miles.rds")
saveRDS(moves, "prescriptive_moves.rds")
write.csv(moves, "prescriptive_moves.csv", row.names = FALSE)







#Step 4: build and solve the taxi allocation model


packages <- c("dplyr", "Matrix", "highs")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
invisible(lapply(packages, library, character.only = TRUE))

data_dir <- "D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset"
setwd(data_dir)

n_hours <- 24
solver_time_limit_sec <- 600   # longest solving time for the integer model
solver_gap <- 0.01             # stop when the integer solution is within 1% of the best bound

# Read the demand, the allowed moves and the assumptions from the earlier steps
load_inputs <- function() {
  day_demand <- readRDS("prescriptive_day_demand.rds")
  zone_ids <- sort(unique(day_demand$zone))
  demand <- matrix(0, length(zone_ids), n_hours)
  demand[cbind(match(day_demand$zone, zone_ids), day_demand$hour + 1)] <-
    day_demand$predicted_pickups
  moves <- readRDS("prescriptive_moves.rds") %>%
    mutate(from_index = match(from, zone_ids), to_index = match(to, zone_ids))
  list(zone_ids = zone_ids, demand = demand, moves = moves,
       assumptions = readRDS("prescriptive_assumptions.rds"))
}

# Taxis spread over the zones in proportion to the average 2025 demand (whole taxis)
start_allocation <- function(zone_ids, fleet) {
  average_demand <- readRDS("modeling_table.rds") %>%
    filter(period == "train_2025", PULocationID %in% zone_ids) %>%
    group_by(PULocationID) %>%
    summarise(demand = mean(pickup_count), .groups = "drop") %>%
    arrange(PULocationID)
  stopifnot(identical(as.integer(average_demand$PULocationID), as.integer(zone_ids)))
  share <- average_demand$demand / sum(average_demand$demand) * fleet
  taxis <- floor(share)
  largest <- order(share - taxis, decreasing = TRUE)[seq_len(fleet - sum(taxis))]
  taxis[largest] <- taxis[largest] + 1
  taxis
}

# Column numbers of the decision variables: x (taxis), u (unmet pickups), m (moves)
variable_index <- function(n_zones, n_edges) {
  list(x = function(z, h) (h - 1) * n_zones + z,
       u = function(z, h) n_zones * n_hours + (h - 1) * n_zones + z,
       m = function(e, h) 2 * n_zones * n_hours + (h - 1) * n_edges + e)
}

# Row numbers of the three groups of constraints
row_index <- function(n_zones) {
  flow_start <- n_zones * n_hours
  outflow_start <- flow_start + n_zones * (n_hours - 1)
  list(service = function(z, h) (h - 1) * n_zones + z,
       flow = function(z, h) flow_start + (h - 1) * n_zones + z,
       outflow = function(z, h) outflow_start + (h - 1) * n_zones + z)
}

# One nonzero entry of the constraint matrix for each row, column and value
entries <- function(i, j, v) data.frame(i = i, j = j, v = v)

# Service constraints: unmet pickups + pickups served per taxi * taxis >= demand
service_entries <- function(idx, rows, n_zones, pickups_per_taxi_hour) {
  grid <- expand.grid(z = seq_len(n_zones), h = seq_len(n_hours))
  rbind(entries(rows$service(grid$z, grid$h), idx$x(grid$z, grid$h), pickups_per_taxi_hour),
        entries(rows$service(grid$z, grid$h), idx$u(grid$z, grid$h), 1))
}

# Flow balance: taxis next hour = taxis now - taxis leaving + taxis arriving
flow_entries <- function(idx, rows, moves, n_zones) {
  grid <- expand.grid(z = seq_len(n_zones), h = seq_len(n_hours - 1))
  edges <- expand.grid(e = seq_len(nrow(moves)), h = seq_len(n_hours - 1))
  rbind(entries(rows$flow(grid$z, grid$h), idx$x(grid$z, grid$h + 1), 1),
        entries(rows$flow(grid$z, grid$h), idx$x(grid$z, grid$h), -1),
        entries(rows$flow(moves$from_index[edges$e], edges$h), idx$m(edges$e, edges$h), 1),
        entries(rows$flow(moves$to_index[edges$e], edges$h), idx$m(edges$e, edges$h), -1))
}

# Departures: taxis now - taxis leaving >= 0
outflow_entries <- function(idx, rows, moves, n_zones) {
  grid <- expand.grid(z = seq_len(n_zones), h = seq_len(n_hours - 1))
  edges <- expand.grid(e = seq_len(nrow(moves)), h = seq_len(n_hours - 1))
  rbind(entries(rows$outflow(grid$z, grid$h), idx$x(grid$z, grid$h), 1),
        entries(rows$outflow(moves$from_index[edges$e], edges$h), idx$m(edges$e, edges$h), -1))
}

# Constraint matrix and the lower and upper limits of every constraint
build_constraints <- function(inputs, idx, n_zones, n_edges) {
  rows <- row_index(n_zones)
  all_entries <- rbind(
    service_entries(idx, rows, n_zones, inputs$assumptions$pickups_per_taxi_hour),
    flow_entries(idx, rows, inputs$moves, n_zones),
    outflow_entries(idx, rows, inputs$moves, n_zones))
  n_rows <- n_zones * n_hours + 2 * n_zones * (n_hours - 1)
  n_cols <- 2 * n_zones * n_hours + n_edges * (n_hours - 1)
  list(A = sparseMatrix(i = all_entries$i, j = all_entries$j, x = all_entries$v,
                        dims = c(n_rows, n_cols)),
       lhs = c(as.vector(inputs$demand), rep(0, 2 * n_zones * (n_hours - 1))),
       rhs = c(rep(Inf, n_zones * n_hours), rep(0, n_zones * (n_hours - 1)),
               rep(Inf, n_zones * (n_hours - 1))))
}

# Objective costs and the bounds of the variables; hour 0 is fixed to the start allocation
build_objective <- function(inputs, idx, n_zones, start_taxis) {
  a <- inputs$assumptions
  n_edges <- nrow(inputs$moves)
  n_cols <- 2 * n_zones * n_hours + n_edges * (n_hours - 1)
  lower <- rep(0, n_cols)
  upper <- rep(Inf, n_cols)
  first_hour <- idx$x(seq_len(n_zones), 1)
  lower[first_hour] <- start_taxis
  upper[first_hour] <- start_taxis
  cost <- c(rep(0, n_zones * n_hours), rep(a$fare_per_pickup, n_zones * n_hours),
            rep(a$cost_per_mile * inputs$moves$miles, n_hours - 1))
  list(cost = cost, lower = lower, upper = upper)
}

# The complete model: objective, bounds, constraints and the data behind them
build_model <- function(inputs, start_taxis) {
  n_zones <- length(inputs$zone_ids)
  n_edges <- nrow(inputs$moves)
  idx <- variable_index(n_zones, n_edges)
  c(build_objective(inputs, idx, n_zones, start_taxis),
    build_constraints(inputs, idx, n_zones, n_edges),
    list(inputs = inputs, n_zones = n_zones, n_edges = n_edges, start = start_taxis))
}

# Variable types: taxis and moves are integers, unmet pickups are real numbers
variable_types <- function(model, use_integers) {
  n_cols <- length(model$cost)
  if (!use_integers) return(rep("C", n_cols))
  c(rep("I", model$n_zones * n_hours), rep("C", model$n_zones * n_hours),
    rep("I", model$n_edges * (n_hours - 1)))
}

# Solve the model and split the answer into taxis x, unmet pickups u and moves m
solve_model <- function(model, use_integers) {
  control <- highs_control(log_to_console = FALSE, time_limit = solver_time_limit_sec,
                           mip_rel_gap = solver_gap)
  seconds <- system.time(
    result <- highs_solve(L = model$cost, lower = model$lower, upper = model$upper,
                          A = model$A, lhs = model$lhs, rhs = model$rhs,
                          types = variable_types(model, use_integers), control = control)
  )[["elapsed"]]
  primal <- result$primal_solution
  if (length(primal) != length(model$cost) || anyNA(primal)) stop(result$status_message)
  n_x <- model$n_zones * n_hours
  list(status = result$status_message, seconds = seconds, objective = result$objective_value,
       x = matrix(primal[seq_len(n_x)], model$n_zones, n_hours),
       u = matrix(primal[n_x + seq_len(n_x)], model$n_zones, n_hours),
       m = matrix(primal[2 * n_x + seq_len(model$n_edges * (n_hours - 1))],
                  model$n_edges, n_hours - 1))
}

# Stop if the solution breaks a constraint (small tolerance for rounding)
check_solution <- function(solution, model) {
  a <- model$inputs$assumptions
  served_ok <- all(solution$u + a$pickups_per_taxi_hour * solution$x >=
                     model$inputs$demand - 1e-6)
  fleet_ok <- all(abs(colSums(solution$x) - a$on_road_fleet) < 1e-6)
  leaving <- rowsum(solution$m, model$inputs$moves$from_index)
  outflow <- matrix(0, model$n_zones, n_hours - 1)
  outflow[as.integer(rownames(leaving)), ] <- leaving
  outflow_ok <- all(solution$x[, -n_hours] - outflow >= -1e-6)
  stopifnot(served_ok, fleet_ok, outflow_ok)
  cat("All constraints hold: service, fleet size, departures\n")
}

# Totals and an hourly table for one solution
summarise_solution <- function(solution, model) {
  a <- model$inputs$assumptions
  taxi_miles <- sum(solution$m * model$inputs$moves$miles)
  floor_unmet <- sum(pmax(colSums(model$inputs$demand) -
                            a$pickups_per_taxi_hour * a$on_road_fleet, 0))
  list(totals = c(objective = solution$objective, unmet = sum(solution$u),
                  unmet_share = sum(solution$u) / sum(model$inputs$demand),
                  floor_unmet = floor_unmet, taxis_moved = sum(solution$m),
                  taxi_miles = taxi_miles,
                  unmet_cost = sum(solution$u) * a$fare_per_pickup,
                  move_cost = taxi_miles * a$cost_per_mile),
       hourly = data.frame(hour = 0:(n_hours - 1), demand = colSums(model$inputs$demand),
                           unmet = colSums(solution$u),
                           taxis_moved = c(colSums(solution$m), 0)))
}

# Print the summary of one solution
report_solution <- function(solution, model, label) {
  cat("\n", label, ": ", solution$status, ", solved in ", round(solution$seconds),
      " seconds\n", sep = "")
  check_solution(solution, model)
  result_summary <- summarise_solution(solution, model)
  print(round(result_summary$totals, 4))
  print(result_summary$hourly %>% mutate(across(-hour, round)), row.names = FALSE)
  result_summary
}

# Print the number of variables and constraints of each type
print_model_size <- function(model) {
  n_x <- model$n_zones * n_hours
  n_flow <- model$n_zones * (n_hours - 1)
  cat("Variables: taxis x", n_x, "(integer), unmet pickups u", n_x, "(real), moves m",
      model$n_edges * (n_hours - 1), "(integer)\n")
  cat("Constraints: service", n_x, "(>=), flow balance", n_flow, "(=), departures",
      n_flow, "(>=)\n")
}

# Run the step only when this file is run directly, not when another script loads it
if (sys.nframe() == 0) {
  inputs <- load_inputs()
  start_taxis <- start_allocation(inputs$zone_ids, inputs$assumptions$on_road_fleet)
  saveRDS(start_taxis, "prescriptive_start_allocation.rds")
  cat("Start allocation: ", sum(start_taxis), " taxis in ", sum(start_taxis > 0),
      " of ", length(start_taxis), " zones; largest zone ", max(start_taxis), "\n", sep = "")
  model <- build_model(inputs, start_taxis)
  print_model_size(model)
  lp <- solve_model(model, use_integers = FALSE)
  lp_summary <- report_solution(lp, model, "Linear program (real-valued taxis and moves)")
  ilp <- solve_model(model, use_integers = TRUE)
  ilp_summary <- report_solution(ilp, model, "Integer program (whole taxis and moves)")
  saveRDS(list(lp = lp, ilp = ilp, lp_summary = lp_summary, ilp_summary = ilp_summary),
          "prescriptive_solutions.rds")
}








#Step 4 tables: model description and first results


packages <- c("dplyr", "flextable", "officer")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
}
invisible(lapply(packages, library, character.only = TRUE))

setwd("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset")
page_width_in <- 6.3

# Number formats used in the tables
count <- function(v) formatC(v, format = "f", digits = 0, big.mark = ",")
dollars <- function(v) paste0("$", count(v))
percent <- function(v) paste0(formatC(100 * v, format = "f", digits = 2), "%")

# Format a black-and-white table that fits the page width
format_table <- function(data, widths, caption, right_columns = integer(0)) {
  stopifnot(abs(sum(widths) - page_width_in) < 0.01)
  line <- fp_border(color = "black", width = 0.75)
  table <- flextable(data) %>%
    theme_booktabs() %>%
    set_caption(caption) %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>%
    color(color = "black", part = "all") %>%
    bg(bg = "white", part = "all") %>%
    bold(part = "header") %>%
    border_inner_h(border = line, part = "body") %>%
    set_table_properties(layout = "fixed") %>%
    width(width = widths)
  if (length(right_columns) > 0) {
    table <- align(table, j = right_columns, align = "right", part = "all")
  }
  table
}

# Read the saved solutions and count the variables and constraints
solutions <- readRDS("prescriptive_solutions.rds")
n_x <- length(solutions$ilp$x)
n_u <- length(solutions$ilp$u)
n_m <- length(solutions$ilp$m)
n_flow <- nrow(solutions$ilp$x) * (ncol(solutions$ilp$x) - 1)

# Table of decision variables
variables <- data.frame(
  Variable = c("x(z,h)", "m(e,h)", "u(z,h)"),
  Meaning = c("Taxis in zone z during hour h",
              "Taxis moved along allowed move e from hour h to hour h+1",
              "Pickups in zone z and hour h that no taxi serves"),
  Type = c("Integer", "Integer", "Real"),
  Bounds = c("x \u2265 0; x(z,0) fixed to the start allocation", "m \u2265 0", "u \u2265 0"),
  Count = count(c(n_x, n_m, n_u)))
variables_table <- format_table(variables, c(0.8, 2.1, 0.8, 1.9, 0.7),
                                "Decision variables of the allocation model", 5)

# Table of constraints
constraints <- data.frame(
  Group = c("Service", "Flow balance", "Departures"),
  Form = c("\u2265", "=", "\u2265"),
  Count = count(c(n_x, n_flow, n_flow)),
  Statement = c("u(z,h) + 1.5 x(z,h) \u2265 D(z,h)",
                "x(z,h+1) \u2212 x(z,h) + moves leaving z \u2212 moves entering z = 0",
                "x(z,h) \u2212 moves leaving z \u2265 0"))
constraints_table <- format_table(constraints, c(1.3, 0.8, 0.7, 3.5),
                                  "Constraints of the allocation model", 3)

# Table of results for the linear and integer programs
lp <- solutions$lp_summary$totals
ip <- solutions$ilp_summary$totals
results <- data.frame(
  Measure = c("Total cost", "Cost of unmet pickups", "Cost of moving taxis",
              "Unmet pickups", "Share of predicted pickups unmet",
              "Lowest possible unmet pickups", "Taxis moved", "Miles driven while moving"),
  `Linear program` = c(dollars(lp["objective"]), dollars(lp["unmet_cost"]),
                       dollars(lp["move_cost"]), count(lp["unmet"]), percent(lp["unmet_share"]),
                       count(lp["floor_unmet"]), count(lp["taxis_moved"]),
                       count(lp["taxi_miles"])),
  `Integer program` = c(dollars(ip["objective"]), dollars(ip["unmet_cost"]),
                        dollars(ip["move_cost"]), count(ip["unmet"]), percent(ip["unmet_share"]),
                        count(ip["floor_unmet"]), count(ip["taxis_moved"]),
                        count(ip["taxi_miles"])),
  check.names = FALSE)
results_table <- format_table(results, c(3.3, 1.5, 1.5),
                              "Linear program and integer program compared", c(2, 3))

# Save the three tables in one Word file
doc <- read_docx()
for (table in list(variables_table, constraints_table, results_table)) {
  doc <- body_add_flextable(doc, table)
  doc <- body_add_par(doc, "")
}
print(doc, target = "Prescriptive_Model_Tables.docx")
cat("Saved Prescriptive_Model_Tables.docx\n")









#Step 5: compare the optimized plan with a fixed allocation


setwd("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset")


for (p in c("flextable", "officer")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}

page_width_in <- 6.3

# Number formats used in the table
count <- function(v) formatC(v, format = "f", digits = 0, big.mark = ",")
dollars <- function(v) paste0("$", count(v))

# Format a black-and-white table that fits the page width
format_table <- function(data, widths, caption, right_columns = integer(0)) {
  stopifnot(abs(sum(widths) - page_width_in) < 0.01)
  line <- fp_border(color = "black", width = 0.75)
  table <- flextable(data) %>%
    theme_booktabs() %>%
    set_caption(caption) %>%
    font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = 10, part = "all") %>%
    color(color = "black", part = "all") %>%
    bg(bg = "white", part = "all") %>%
    bold(part = "header") %>%
    border_inner_h(border = line, part = "body") %>%
    set_table_properties(layout = "fixed") %>%
    width(width = widths)
  if (length(right_columns) > 0) {
    table <- align(table, j = right_columns, align = "right", part = "all")
  }
  table
}

# Fixed plan: every taxi stays in its start zone all day and no taxi moves
fixed_plan <- function(model) {
  a <- model$inputs$assumptions
  x <- matrix(model$start, model$n_zones, n_hours)
  u <- pmax(model$inputs$demand - a$pickups_per_taxi_hour * x, 0)
  list(status = "no moves", seconds = 0, x = x, u = u,
       m = matrix(0, model$n_edges, n_hours - 1),
       objective = sum(u) * a$fare_per_pickup)
}

# Percent change from the fixed plan to the optimized plan
pct_change <- function(before, after) {
  ifelse(before == 0, "not applicable",
         paste0(ifelse(after < before, "\u2212", "+"),
                formatC(100 * abs(after - before) / before, format = "f", digits = 1), "%"))
}

# Rebuild the model data, read the Step 4 solutions and evaluate the fixed plan
inputs <- load_inputs()
start_taxis <- readRDS("prescriptive_start_allocation.rds")
model <- build_model(inputs, start_taxis)
solutions <- readRDS("prescriptive_solutions.rds")
fixed <- fixed_plan(model)
fixed_summary <- report_solution(fixed, model, "Fixed allocation")

# Table that compares the fixed plan with the optimized integer plan
fx <- fixed_summary$totals
ip <- solutions$ilp_summary$totals
total_demand <- sum(inputs$demand)
measure <- c("Total cost", "Cost of unmet pickups", "Cost of moving taxis", "Unmet pickups",
             "Pickups served", "Taxis moved", "Miles driven while moving")
before <- c(fx["objective"], fx["unmet_cost"], fx["move_cost"], fx["unmet"],
            total_demand - fx["unmet"], fx["taxis_moved"], fx["taxi_miles"])
after <- c(ip["objective"], ip["unmet_cost"], ip["move_cost"], ip["unmet"],
           total_demand - ip["unmet"], ip["taxis_moved"], ip["taxi_miles"])
show <- function(v) ifelse(seq_along(v) <= 3, dollars(v), count(v))
comparison <- data.frame(Measure = measure, `Fixed allocation` = show(before),
                         `Optimized plan` = show(after), Change = pct_change(before, after),
                         check.names = FALSE)
cat("\nFixed allocation compared with the optimized integer plan\n")
print(comparison, row.names = FALSE)

# Unmet pickups by hour for both plans
hourly <- data.frame(hour = 0:(n_hours - 1), demand = colSums(inputs$demand),
                     unmet_fixed = colSums(fixed$u), unmet_optimized = colSums(solutions$ilp$u),
                     taxis_moved = c(colSums(solutions$ilp$m), 0))
cat("\nUnmet pickups by hour\n")
print(hourly %>% mutate(across(-hour, round)), row.names = FALSE)

# Save the results and the Word table
saveRDS(list(fixed = fixed, fixed_summary = fixed_summary, comparison = comparison,
             hourly = hourly), "prescriptive_comparison.rds")
comparison_table <- format_table(comparison, c(2.7, 1.2, 1.2, 1.2),
                                 "Fixed allocation and optimized plan compared", c(2, 3, 4))
doc <- body_add_flextable(read_docx(), comparison_table)
print(doc, target = "Prescriptive_Comparison_Table.docx")
cat("\nSaved prescriptive_comparison.rds and Prescriptive_Comparison_Table.docx\n")











# Step 6: methods tried, linear, integer and non-linear programming

setwd("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset")

for (p in c("flextable", "officer")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}

# Unmet pickups with diminishing returns: demand * exp(-pickups per taxi * taxis / demand)
diminishing_unmet <- function(x, demand, s) {
  demand * exp(-s * x / pmax(demand, 1e-9))
}

# True cost of a plan when pickups served follow the diminishing-returns curve
nonlinear_cost <- function(solution, model, s) {
  a <- model$inputs$assumptions
  unmet <- sum(diminishing_unmet(solution$x, model$inputs$demand, s))
  a$fare_per_pickup * unmet + a$cost_per_mile * sum(solution$m * model$inputs$moves$miles)
}

# Add one tangent line of the curve for each listed zone and hour, taken at x0 taxis
add_tangent_cuts <- function(model, hits, x0, s) {
  idx <- variable_index(model$n_zones, model$n_edges)
  demand <- model$inputs$demand[hits]
  slope <- exp(-s * x0 / demand)
  keep <- slope > 1e-6
  hits <- hits[keep, , drop = FALSE]
  x0 <- x0[keep]
  slope <- slope[keep]
  demand <- demand[keep]
  k <- nrow(hits)
  if (k == 0) return(model)
  cuts <- sparseMatrix(i = rep(seq_len(k), 2),
                       j = c(idx$x(hits[, 1], hits[, 2]), idx$u(hits[, 1], hits[, 2])),
                       x = c(s * slope, rep(1, k)), dims = c(k, ncol(model$A)))
  model$A <- rbind(model$A, cuts)
  model$lhs <- c(model$lhs, slope * (demand + s * x0))
  model$rhs <- c(model$rhs, rep(Inf, k))
  model
}

# Start with tangent lines at several fleet sizes relative to the taxis a zone needs
seed_cuts <- function(model, s, multiples = c(0.25, 0.5, 1, 1.5, 2, 3)) {
  hits <- which(model$inputs$demand > 0.01, arr.ind = TRUE)
  for (k in multiples) {
    model <- add_tangent_cuts(model, hits, k * model$inputs$demand[hits] / s, s)
  }
  model
}

# Solve the non-linear model by adding tangent lines until the bounds are close
solve_nonlinear <- function(model, s, tolerance = 0.005, max_rounds = 30) {
  model <- seed_cuts(model, s)
  best <- NULL
  best_cost <- Inf
  for (round in seq_len(max_rounds)) {
    solution <- solve_model(model, use_integers = FALSE)
    cost <- nonlinear_cost(solution, model, s)
    if (cost < best_cost) {
      best <- solution
      best_cost <- cost
    }
    gap <- (best_cost - solution$objective) / best_cost
    cat(sprintf("Round %2d: lower bound %s, plan cost %s, gap %.2f%%\n", round,
                dollars(solution$objective), dollars(best_cost), 100 * gap))
    hits <- which(diminishing_unmet(solution$x, model$inputs$demand, s) - solution$u > 0.001,
                  arr.ind = TRUE)
    if (gap < tolerance || nrow(hits) == 0) break
    model <- add_tangent_cuts(model, hits, solution$x[hits], s)
  }
  list(solution = best, cost = best_cost, lower = solution$objective, gap = gap, rounds = round)
}

# Keep only the chosen zones and the moves between them
subset_inputs <- function(inputs, keep) {
  zone_ids <- inputs$zone_ids[inputs$zone_ids %in% keep]
  moves <- inputs$moves %>%
    filter(from %in% zone_ids, to %in% zone_ids) %>%
    mutate(from_index = match(from, zone_ids), to_index = match(to, zone_ids))
  list(zone_ids = zone_ids, moves = moves, assumptions = inputs$assumptions,
       demand = inputs$demand[match(zone_ids, inputs$zone_ids), , drop = FALSE])
}

# One row of results for a plan, measured with both service rules
plan_row <- function(label, solution, model, s) {
  demand <- model$inputs$demand
  data.frame(Plan = label, moved = sum(solution$m),
             unmet_linear = sum(pmax(demand - s * solution$x, 0)),
             unmet_nonlinear = sum(diminishing_unmet(solution$x, demand, s)),
             cost = nonlinear_cost(solution, model, s))
}

# Load the inputs and build the small case: Manhattan zones only
inputs <- load_inputs()
start_taxis <- readRDS("prescriptive_start_allocation.rds")
s <- inputs$assumptions$pickups_per_taxi_hour
borough <- readRDS("prescriptive_day_demand.rds") %>% distinct(zone, Borough)
small_inputs <- subset_inputs(inputs, borough$zone[borough$Borough == "Manhattan"])
small_start <- start_taxis[match(small_inputs$zone_ids, inputs$zone_ids)]
small_inputs$assumptions$on_road_fleet <- sum(small_start)
small_model <- build_model(small_inputs, small_start)
cat("Small case: Manhattan,", small_model$n_zones, "zones,", small_model$n_edges,
    "allowed moves,", sum(small_start), "taxis\n")

# Solve the small case: fixed plan, linear program and non-linear program
small_fixed <- fixed_plan(small_model)
small_linear <- solve_model(small_model, use_integers = FALSE)
check_solution(small_linear, small_model)
nonlinear <- solve_nonlinear(small_model, s)
check_solution(nonlinear$solution, small_model)
cat("Non-linear program: ", nonlinear$rounds, " rounds, final gap ",
    sprintf("%.2f%%", 100 * nonlinear$gap), "\n", sep = "")

# Table of the three plans on the small case
small_plans <- rbind(plan_row("Fixed allocation", small_fixed, small_model, s),
                     plan_row("Linear program", small_linear, small_model, s),
                     plan_row("Non-linear program", nonlinear$solution, small_model, s))
small_table <- data.frame(Plan = small_plans$Plan, `Taxis moved` = count(small_plans$moved),
                          `Unmet pickups, linear service` = count(small_plans$unmet_linear),
                          `Unmet pickups, non-linear service` = count(small_plans$unmet_nonlinear),
                          `Total cost, non-linear service` = dollars(small_plans$cost),
                          check.names = FALSE)
print(small_table, row.names = FALSE)

# Table of the three methods on the whole city, from the saved solutions
solutions <- readRDS("prescriptive_solutions.rds")
fx <- readRDS("prescriptive_comparison.rds")$fixed_summary$totals
lp <- solutions$lp_summary$totals
ip <- solutions$ilp_summary$totals
pick <- function(name) unname(c(fx[name], lp[name], ip[name]))
methods <- data.frame(
  Method = c("Fixed allocation", "Linear program (real-valued)", "Integer program (whole taxis)"),
  `Total cost` = dollars(pick("objective")), `Unmet pickups` = count(pick("unmet")),
  `Taxis moved` = count(pick("taxis_moved")),
  `Solving time` = c("none", paste(round(solutions$lp$seconds), "seconds"),
                     paste(round(solutions$ilp$seconds), "seconds")),
  check.names = FALSE)
print(methods, row.names = FALSE)

# Save the results and the Word tables
saveRDS(list(methods = methods, small_plans = small_plans, small_table = small_table,
             nonlinear = nonlinear[c("cost", "lower", "gap", "rounds")]),
        "prescriptive_methods.rds")
methods_table <- format_table(methods, c(2.3, 1.0, 1.0, 0.9, 1.1),
                              "Methods tried on the whole city", 2:5)
small_word_table <- format_table(small_table, c(1.9, 0.9, 1.2, 1.2, 1.1),
                                 "Linear and non-linear models on the Manhattan case", 2:5)
doc <- body_add_flextable(read_docx(), methods_table)
doc <- body_add_par(doc, "")
doc <- body_add_flextable(doc, small_word_table)
print(doc, target = "Prescriptive_Methods_Tables.docx")
cat("\nSaved prescriptive_methods.rds and Prescriptive_Methods_Tables.docx\n")





# Step 7: sensitivity analysis and higher-demand scenarios

setwd("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset")

# Prediction RMSE by borough on the test period (Table 19), used for the demand scenarios
borough_rmse <- c(Manhattan = 17.90, Queens = 7.44, Brooklyn = 2.63, Bronx = 1.21,
                  EWR = 1.09, `Staten Island` = 0.24)

# Assumptions to change one at a time, with the values tested
grid <- list(
  `Active taxis` = list(arg = "active_fleet", values = c(8000, 9000, 10520, 12000, 13587)),
  `Share of taxis on the road` = list(arg = "on_road_share", values = c(0.4, 0.5, 0.6, 0.8, 1)),
  `Pickups served per taxi per hour` = list(arg = "pickups_per_taxi_hour",
                                            values = c(1, 1.25, 1.5, 1.75, 2)),
  `Time allowed for one move` = list(arg = "move_time_limit_min", values = c(15, 20, 25, 30)),
  `Zones a taxi can move to` = list(arg = "nearest_zones", values = c(5, 8, 10, 12)),
  `Cost of moving a taxi` = list(arg = "cost_per_mile", values = c(0.35, 0.70, 1.05, 1.40)),
  `Demand higher than predicted` = list(arg = "rmse_multiple", values = c(0, 1, 2)))

# Demand of every zone raised by the chosen multiple of its borough RMSE (on average)
scale_demand <- function(base, multiple) {
  rmse <- unname(borough_rmse[base$borough_of])
  rmse[is.na(rmse)] <- 0
  average <- ave(rowMeans(base$demand), base$borough_of)
  base$demand * (1 + multiple * rmse / pmax(average, 1e-9))
}

# Remember the start allocation of each fleet size, so that each is computed once
start_cache <- new.env()
start_for <- function(zone_ids, fleet) {
  key <- as.character(fleet)
  if (!exists(key, envir = start_cache, inherits = FALSE)) {
    assign(key, start_allocation(zone_ids, fleet), envir = start_cache)
  }
  get(key, envir = start_cache)
}

# Build the model for the base case with the listed changes
make_scenario <- function(base, change) {
  a <- modifyList(base$assumptions, change[setdiff(names(change), "rmse_multiple")])
  a$on_road_fleet <- round(a$active_fleet * a$on_road_share)
  a$max_move_miles <- a$average_speed_mph * a$move_time_limit_min / 60
  moves <- allowed_moves(base$miles, a$nearest_zones, a$max_move_miles) %>%
    mutate(from_index = match(from, base$zone_ids), to_index = match(to, base$zone_ids))
  multiple <- if (is.null(change$rmse_multiple)) 0 else change$rmse_multiple
  inputs <- list(zone_ids = base$zone_ids, demand = scale_demand(base, multiple),
                 moves = moves, assumptions = a)
  build_model(inputs, start_for(base$zone_ids, a$on_road_fleet))
}

# Text label of a tested value
value_label <- function(arg, value) {
  switch(arg,
         active_fleet = count(value),
         on_road_share = paste0(100 * value, "%"),
         move_time_limit_min = paste(value, "minutes"),
         cost_per_mile = sprintf("$%.2f", value),
         rmse_multiple = ifelse(value == 0, "Predicted", paste0("+", value, " RMSE")),
         as.character(value))
}

# One row of results for a solved scenario, with the fixed allocation for comparison
scenario_row <- function(group, arg, value, model, solution) {
  totals <- summarise_solution(solution, model)$totals
  fixed_cost <- fixed_plan(model)$objective
  data.frame(group = group, arg = arg, value = value, demand = sum(model$inputs$demand),
             cost = unname(totals["objective"]), unmet = unname(totals["unmet"]),
             unmet_share = unname(totals["unmet_share"]), moved = unname(totals["taxis_moved"]),
             fixed_cost = fixed_cost, saving = 1 - unname(totals["objective"]) / fixed_cost,
             seconds = solution$seconds)
}

# Solve one scenario, check the constraints and print one line
run_scenario <- function(group, arg, value) {
  model <- make_scenario(base, setNames(list(value), arg))
  solution <- solve_model(model, use_integers = FALSE)
  invisible(capture.output(check_solution(solution, model)))
  row <- scenario_row(group, arg, value, model, solution)
  cat(sprintf("%-34s %-14s cost %9s  unmet %7s  %4.0f seconds\n", group,
              value_label(arg, value), dollars(row$cost), count(row$unmet), row$seconds))
  row
}

# Base inputs: demand, assumptions, distances and the borough of each zone
inputs <- load_inputs()
borough <- readRDS("prescriptive_day_demand.rds") %>% distinct(zone, Borough)
base <- c(inputs, list(miles = readRDS("prescriptive_distance_miles.rds"),
                       borough_of = as.character(borough$Borough[match(inputs$zone_ids, borough$zone)])))
base_values <- c(base$assumptions[c("active_fleet", "on_road_share", "pickups_per_taxi_hour",
                                    "move_time_limit_min", "nearest_zones", "cost_per_mile")],
                 rmse_multiple = 0)

# Solve the base case once, then every scenario that differs from it
base_row <- run_scenario("Base case", "active_fleet", base_values$active_fleet)
scenarios <- do.call(rbind, lapply(names(grid), function(g) {
  data.frame(group = g, arg = grid[[g]]$arg, value = grid[[g]]$values)
}))
rows <- lapply(seq_len(nrow(scenarios)), function(i) {
  scenario <- scenarios[i, ]
  if (isTRUE(all.equal(scenario$value, base_values[[scenario$arg]]))) {
    transform(base_row, group = scenario$group, arg = scenario$arg, value = scenario$value)
  } else {
    run_scenario(scenario$group, scenario$arg, scenario$value)
  }
})
results <- do.call(rbind, rows)

# Lowest and highest result of each assumption
print(results %>% group_by(group) %>%
        summarise(lowest_unmet = min(unmet), highest_unmet = max(unmet),
                  lowest_cost = min(cost), highest_cost = max(cost), .groups = "drop") %>%
        mutate(across(-group, round)), n = Inf)

# Table for the memo
is_base <- mapply(function(arg, value) isTRUE(all.equal(value, base_values[[arg]])),
                  results$arg, results$value)
labels <- unname(mapply(value_label, results$arg, results$value))
sensitivity_table <- data.frame(
  Assumption = results$group, Value = ifelse(is_base, paste(labels, "(base)"), labels),
  `Total cost` = dollars(results$cost), `Unmet pickups` = count(results$unmet),
  `Taxis moved` = count(results$moved),
  `Saving against fixed allocation` = paste0(formatC(100 * results$saving, format = "f", digits = 1), "%"),
  check.names = FALSE)
print(sensitivity_table, row.names = FALSE)

# Save the results and the Word table
saveRDS(list(results = results, table = sensitivity_table), "prescriptive_sensitivity.rds")
sensitivity_word_table <- format_table(sensitivity_table, c(1.7, 1.1, 1.0, 0.9, 0.8, 0.8),
                                       "Sensitivity of the optimized plan to each assumption", 3:6)
print(body_add_flextable(read_docx(), sensitivity_word_table),
      target = "Prescriptive_Sensitivity_Table.docx")
cat("\nSaved prescriptive_sensitivity.rds and Prescriptive_Sensitivity_Table.docx\n")



results %>% filter(arg == "rmse_multiple") %>%
  transmute(value, demand = round(demand), increase = paste0(round(100 * (demand / demand[1] - 1), 1), "%"))










# Step 8: maps and charts


setwd("D:/Fall 2026/Operational Analytics DSCI 726/Project/dataset")

for (p in c("ggplot2", "scales", "sf", "officer")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}

# Black-and-white theme for all charts
chart_theme <- theme_bw(base_size = 10, base_family = "serif") +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        legend.title = element_blank(), strip.text = element_text(face = "bold"),
        strip.background = element_rect(fill = "white", colour = "black"))

# Theme for maps: no axes, no grid, white background
map_theme <- theme_void(base_family = "serif", base_size = 10) +
  theme(legend.position = "bottom", strip.text = element_text(face = "bold"),
        panel.border = element_rect(colour = "black", fill = NA),
        plot.background = element_rect(fill = "white", colour = NA))

# Save a figure as a PNG file 6.3 inches wide and return its name
save_figure <- function(plot, name, height) {
  path <- paste0(name, ".png")
  ggsave(path, plot, width = 6.3, height = height, dpi = 300)
  path
}

# Figure 1: pickups, unmet pickups and taxis moved by hour
hourly_figure <- function(hourly) {
  panels <- c("Predicted pickups", "Unmet pickups", "Taxis moved to the next hour")
  part <- function(panel, plan, value) {
    data.frame(hour = hourly$hour, panel = panel, plan = plan, value = value)
  }
  long <- rbind(part(panels[1], "Predicted pickups", hourly$demand),
                part(panels[2], "Fixed allocation", hourly$unmet_fixed),
                part(panels[2], "Optimized plan", hourly$unmet_optimized),
                part(panels[3], "Optimized plan", hourly$taxis_moved))
  long$panel <- factor(long$panel, levels = panels)
  ggplot(long, aes(hour, value, linetype = plan, shape = plan, colour = plan)) +
    geom_line() + geom_point(size = 1.5) +
    facet_wrap(~ panel, ncol = 1, scales = "free_y") +
    scale_x_continuous(breaks = seq(0, 23, 3)) + scale_y_continuous(labels = comma) +
    scale_colour_manual(values = c("Predicted pickups" = "grey45", "Fixed allocation" = "black",
                                   "Optimized plan" = "black")) +
    scale_linetype_manual(values = c("Predicted pickups" = "solid", "Fixed allocation" = "dashed",
                                     "Optimized plan" = "solid")) +
    scale_shape_manual(values = c("Predicted pickups" = 15, "Fixed allocation" = 1,
                                  "Optimized plan" = 16)) +
    labs(x = "Hour of the day", y = NULL) + chart_theme
}

# Figure 2: cost of each plan, split into unmet pickups and moving taxis
cost_figure <- function(totals) {
  cost <- do.call(rbind, lapply(names(totals), function(p) {
    data.frame(plan = p, part = c("Unmet pickups", "Moving taxis"),
               cost = unname(totals[[p]][c("unmet_cost", "move_cost")]))
  }))
  cost$plan <- factor(cost$plan, levels = names(totals))
  cost$part <- factor(cost$part, levels = c("Moving taxis", "Unmet pickups"))
  sums <- aggregate(cost ~ plan, cost, sum)
  ggplot(cost, aes(plan, cost, fill = part)) +
    geom_col(width = 0.6, colour = "black") +
    geom_text(data = sums, aes(plan, cost, label = dollars(cost)), vjust = -0.5,
              family = "serif", size = 3.2, inherit.aes = FALSE) +
    scale_fill_manual(values = c("Unmet pickups" = "grey70", "Moving taxis" = "white")) +
    scale_y_continuous(labels = label_dollar(), expand = expansion(mult = c(0, 0.1))) +
    labs(x = NULL, y = "Cost per day") + chart_theme
}

# Zone boundaries in light grey, shared by both maps
zone_layer <- function(shapes) {
  geom_sf(data = shapes, fill = "grey95", colour = "grey65", linewidth = 0.1)
}

# Figure 3: unmet pickups by zone for the fixed and the optimized plan
unmet_map <- function(shapes, centers, zone_ids, fixed_unmet, optimized_unmet) {
  points <- rbind(data.frame(zone = zone_ids, plan = "Fixed allocation", unmet = fixed_unmet),
                  data.frame(zone = zone_ids, plan = "Optimized plan", unmet = optimized_unmet))
  points <- merge(points, centers[, c("zone", "x_feet", "y_feet")], by = "zone")
  points <- points[points$unmet >= 10, ]
  ggplot() + zone_layer(shapes) +
    geom_point(data = points, aes(x_feet, y_feet, size = unmet), shape = 21,
               fill = "black", colour = "white", alpha = 0.85) +
    scale_size_area(max_size = 7, name = "Unmet pickups per day") +
    facet_wrap(~ plan) + coord_sf(datum = NA) + map_theme
}

# Figure 4: change in taxis by zone at one hour, compared with the start allocation
change_map <- function(shapes, centers, zone_ids, taxis, start_taxis) {
  change <- merge(data.frame(zone = zone_ids, change = taxis - start_taxis),
                  centers[, c("zone", "x_feet", "y_feet")], by = "zone")
  change <- change[abs(change$change) >= 3, ]
  change$direction <- ifelse(change$change > 0, "Taxis added", "Taxis removed")
  ggplot() + zone_layer(shapes) +
    geom_point(data = change, aes(x_feet, y_feet, size = abs(change), shape = direction),
               colour = "black", stroke = 0.7, alpha = 0.85) +
    scale_shape_manual(values = c("Taxis added" = 16, "Taxis removed" = 1), name = NULL) +
    scale_size_area(max_size = 7, name = "Number of taxis") +
    coord_sf(datum = NA) + map_theme
}

# Axis labels with thousands separators and no rounding of decimals
axis_labels <- function(x) format(x, big.mark = ",", trim = TRUE, drop0trailing = TRUE)

# Figures 5 and 6: total cost for each tested value of an assumption
sensitivity_chart <- function(data, columns, free_scales = "free", y_limits = NULL) {
  ggplot(data, aes(x, cost)) + geom_line() + geom_point(aes(shape = is_base), size = 2.2) +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 17),
                       labels = c("Tested value", "Base case")) +
    facet_wrap(~ panel, scales = free_scales, ncol = columns) +
    scale_x_continuous(labels = axis_labels, expand = expansion(mult = 0.08)) +
    scale_y_continuous(labels = label_dollar(), limits = y_limits,
                       expand = expansion(mult = 0.08)) +
    labs(x = NULL, y = "Total cost per day") + chart_theme
}

# Read the saved results and the zone shapes
solutions <- readRDS("prescriptive_solutions.rds")
comparison <- readRDS("prescriptive_comparison.rds")
sensitivity <- readRDS("prescriptive_sensitivity.rds")
inputs <- load_inputs()
zone_ids <- inputs$zone_ids
centers <- readRDS("prescriptive_zone_centers.rds")
start_taxis <- readRDS("prescriptive_start_allocation.rds")
shapes <- read_zone_shapes(zone_ids)

# Data for the sensitivity charts
panel_names <- c(active_fleet = "Active taxis", on_road_share = "Share of taxis on the road (%)",
                 pickups_per_taxi_hour = "Pickups served per taxi per hour",
                 rmse_multiple = "Demand increase (multiples of RMSE)",
                 move_time_limit_min = "Time allowed for one move (minutes)",
                 nearest_zones = "Zones a taxi can move to",
                 cost_per_mile = "Cost of moving a taxi ($ per mile)")
sens <- sensitivity$results
sens$is_base <- grepl("(base)", sensitivity$table$Value, fixed = TRUE)
sens$x <- ifelse(sens$arg == "on_road_share", 100 * sens$value, sens$value)
sens$panel <- factor(panel_names[sens$arg], levels = panel_names)
large_effect <- c("active_fleet", "on_road_share", "pickups_per_taxi_hour", "rmse_multiple")

# Build and save the six figures
peak_hour <- 18
figures <- data.frame(
  file = c(
    save_figure(hourly_figure(comparison$hourly), "Prescriptive_Figure_1_Hourly", 7),
    save_figure(cost_figure(list("Fixed allocation" = comparison$fixed_summary$totals,
                                 "Linear program" = solutions$lp_summary$totals,
                                 "Integer program" = solutions$ilp_summary$totals)),
                "Prescriptive_Figure_2_Cost", 3.8),
    save_figure(unmet_map(shapes, centers, zone_ids, rowSums(comparison$fixed$u),
                          rowSums(solutions$ilp$u)), "Prescriptive_Figure_3_Unmet_Map", 4.2),
    save_figure(change_map(shapes, centers, zone_ids, solutions$ilp$x[, peak_hour + 1],
                           start_taxis), "Prescriptive_Figure_4_Change_Map", 5.5),
    save_figure(sensitivity_chart(sens[sens$arg %in% large_effect, ], 2),
                "Prescriptive_Figure_5_Sensitivity_Large", 5.5),
    save_figure(sensitivity_chart(sens[!sens$arg %in% large_effect, ], 2, "free_x",
                                  c(0, 100000)), "Prescriptive_Figure_6_Sensitivity_Small", 4.5)),
  height = c(7, 3.8, 4.2, 5.5, 5.5, 4.5),
  caption = c("Figure 1. Predicted pickups, unmet pickups and taxis moved, by hour",
              "Figure 2. Cost per day of the fixed allocation, the linear program and the integer program",
              "Figure 3. Unmet pickups by zone, fixed allocation and optimized plan",
              paste0("Figure 4. Change in taxis by zone at ", peak_hour,
                     ":00, optimized plan compared with the start allocation"),
              "Figure 5. Sensitivity of the cost to the number of taxis, the service rate and demand",
              "Figure 6. Sensitivity of the cost to the move time, the nearest zones and the cost per mile, on the same vertical scale"))

# Collect the figures and captions in one Word file
doc <- read_docx()
for (i in seq_len(nrow(figures))) {
  doc <- body_add_img(doc, src = figures$file[i], width = 6.3, height = figures$height[i])
  doc <- body_add_par(doc, figures$caption[i])
  doc <- body_add_par(doc, "")
}
print(doc, target = "Prescriptive_Figures.docx")
cat("Saved", nrow(figures), "figures and Prescriptive_Figures.docx\n")

