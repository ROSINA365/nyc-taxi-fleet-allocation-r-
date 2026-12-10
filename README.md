
# Predicting and Optimizing NYC Yellow Taxi Fleet Allocation by Zone and Hour

Where should a taxi fleet place its cars each hour so that fewer passengers go unserved?

R · Gradient boosting · Linear and integer programming · 75 million trips

New York City Yellow Taxis made 48.7 million trips in 2025. Demand changes sharply by place and by hour, but a fleet cannot be in every zone at once. When too few taxis wait where passengers appear, requests go unserved and the fleet loses the fare. This project predicts how many passengers will ask for a taxi in each of 260 city zones in each hour, and then uses those predictions to decide where to place the taxis that are on the road.

Final project for DSCI 726 Operational Analytics, MS in Business Analytics, Beacom School of Business, University of South Dakota (Fall 2026), under the guidance of Dr. Yi Liu.

![Forecast error of each model and daily cost of the fixed and optimized taxi plans](figures/00_forecast_error_and_daily_cost.png)

## Contents
- [The problem](#the-problem)
- [Research questions](#research-questions)
- [Data](#data)
- [Methodology](#methodology)
- [Results](#results)
- [Recommendations](#recommendations)
- [Limitations](#limitations)
- [Repository contents](#repository-contents)
- [How to run the code](#how-to-run-the-code)

## The problem
A fleet manager has a fixed number of taxis on the road. If the taxis stay where they are all day, busy zones run short while quiet zones have idle cars. The question is whether a fleet manager can predict hourly pickups in each zone, and whether those predictions can decide where to place a limited fleet.

## Research questions
| # | Question | Stage |
|---|---|---|
| 1 | How does taxi demand vary by zone and by hour? | Descriptive |
| 2 | Which model predicts the pickups of the next hour best? | Predictive |
| 3 | How many taxis should stay in or move to each zone in each hour? | Prescriptive |

![The three stages of the project](figures/01_project_stages.png)

## Data
| 75.1 million | 19 | 260 | 2.3 million |
|---|---|---|---|
| Yellow Taxi trips | monthly files: Jan to Dec 2025 and Jan to Jul 2026 | taxi zones in the analysis | zone-hours in the 2025 table |

| Source | Use in this project |
|---|---|
| [TLC Yellow Taxi trip records](https://www.nyc.gov/site/tlc/about/tlc-trip-record-data.page) (Parquet) | Pickup counts by zone and hour, trip duration, average fare |
| TLC taxi zone lookup table | Borough and name of each zone |
| TLC taxi zone shapefile | Zone centers, distances between zones and maps |
| TLC Factbook, September 2025 | 10,520 active Yellow Taxis (fleet size) |

**Cleaning (2025):** 48,722,602 trips → removed 32,360 trips dated outside 2025 and 102,938 trips with placeholder zone codes 264 and 265 → **48,587,304 trips in 260 zones**. Three real zones (103, 104, 110) had no pickups and were left out.

## Methodology
| Step | What I did |
|---|---|
| 1. Build the table | One row for every zone and every hour (260 zones × 8,760 hours = 2,277,600 rows). Hours with no trips are set to 0, and the 1,820 zone-hours with no trips anywhere in the city (daylight saving change) are flagged. |
| 2. Engineer predictors | True time lags looked up by timestamp (1 hour, 24 hours, 168 hours), a 24-hour rolling mean, hour, day, month, holiday and borough. Trip duration uses only trips completed **before** the hour starts, so the model never sees the answer (no data leakage). |
| 3. Explore | Distributions, busiest zones, hourly and monthly patterns, Spearman correlations, outlier checks (z-score and 1.5 × IQR), missing values. |
| 4. Predict | Train on 2025, test on January to July 2026. Rolling cross-validation inside 2025 (validate on September, October, November). Compare 3 simple rules with linear regression (bias corrected), Poisson regression, random forest and gradient boosting (XGBoost). |
| 5. Optimize | An integer program (HiGHS solver) chooses how many taxis stay in or move to one of the 8 nearest zones in each hour of a typical weekday (Tuesday, 20 January 2026). It minimizes lost fares ($20.03 per unmet pickup) plus the cost of empty moves ($0.70 per mile). |
| 6. Test the plan | Compare with a fixed allocation (no moves), a linear program and a non-linear check on Manhattan, then run sensitivity tests and demand stress tests. |

**Tools:** R · arrow · dplyr · lubridate · ggplot2 · sf · car · ranger (random forest) · xgboost (gradient boosting) · Matrix · highs (optimization) · flextable

## Results

### Descriptive: demand is skewed and concentrated
- The median zone-hour has **1 pickup**, but the mean is 21.35 and the maximum is 1,300. **37.87%** of zone-hours have no pickups.
- **Manhattan** has 86.0% of all pickups, and the 15 busiest zones have 47.2%.
- Weekday demand peaks at **18:00**; weekend demand stays high after midnight.

![Average pickups per zone-hour by hour of day](figures/02_pickups_by_hour.png)
![The 15 busiest zones in 2025](figures/03_busiest_zones.png)

### Predictive: gradient boosting predicts best
| Model | CV RMSE | Test RMSE | Test MAE |
|---|---|---|---|
| **Gradient boosting** | **11.06** | **9.96** | **3.56** |
| Random forest | 11.49 | 10.49 | 3.63 |
| Poisson regression | 12.92 | 12.15 | 4.18 |
| Linear regression (bias corrected) | 13.11 | 12.40 | 4.18 |
| Baseline: last hour | 17.82 | 16.20 | 5.48 |
| Baseline: same hour last week | 17.23 | 16.55 | 5.21 |
| Baseline: same hour yesterday | 24.27 | 22.70 | 6.58 |

Errors are in pickups per zone-hour. On 2026 data the models never saw, gradient boosting lowers the RMSE by **39%** and the MAE by **32%** compared with the best simple rule, and by 20% compared with linear regression. The test errors are close to the cross-validation errors, so the model does not overfit.

![Rolling cross-validation folds](figures/04_cross_validation_folds.png)
![Test errors of all models](figures/05_model_test_errors.png)

**What drives the predictions:** demand in the same zone one hour earlier (47.2%), one week earlier (46.6%) and one day earlier (4.4%) supplies 98% of the model's gain.

![Variable importance of the gradient boosting model](figures/06_variable_importance.png)

### Prescriptive: moving taxis cuts the daily cost by 65%
| Measure | Fixed allocation | Optimized plan | Change |
|---|---|---|---|
| Total cost per day | $279,477 | $96,692 | −65.4% |
| Unmet pickups | 13,951 | 4,513 | −67.6% |
| Pickups served | 113,631 | 123,068 | +8.3% |
| Taxis moved | 0 | 9,431 | |
| Cost of moving taxis | $0 | $6,276 | |

With the same 5,260 taxis on the road, the optimized plan serves **9,437 more passengers** on a typical weekday. The linear program (fractions of a taxi) solves in 16 seconds; the integer program (whole taxis) solves in 55 seconds and costs only 4.5% more.

![Daily cost of each plan](figures/08_daily_cost_by_plan.png)
![Predicted pickups, unmet pickups and taxis moved by hour](figures/07_hourly_demand_unmet_moves.png)
![Unmet pickups by zone, fixed allocation and optimized plan](figures/09_unmet_pickups_map.png)

**Where demand is still unmet:** 3,566 of the 4,513 unmet pickups (79%) happen at 17:00 and 18:00, mostly in Manhattan. The busiest hour needs about 6,681 taxis, but only 5,260 are on the road. Better placement helps a lot, but it has a ceiling: at the evening peak, only more taxis can serve the demand.

### Sensitivity: fleet size matters most
| Assumption changed | Total cost | Unmet pickups |
|---|---|---|
| Base case (linear program) | $92,490 | 4,372 |
| 8,000 active taxis | $446,170 | 22,030 |
| 13,587 active taxis | $2,573 | 2 |
| 1.0 pickup per taxi per hour | $670,493 | 33,196 |
| Demand +1 RMSE | $680,993 | 33,621 |
| Moves limited to 15 minutes | $93,268 | 4,414 |

The number of taxis on the road and the pickups each taxi serves change the result the most. The rules for moving taxis (time allowed, nearest zones, cost per mile) change the cost by 5.3% or less.

![Sensitivity of the cost to fleet size, service rate and demand](figures/10_sensitivity.png)

## Recommendations
| Recommendation | Why |
|---|---|
| **Run a pilot** on part of the fleet, with a control group | The 65.4% saving is measured against a fixed benchmark, not real driver behavior |
| **Re-plan every hour** with the latest data | The model predicts one hour ahead |
| **Add capacity at 17:00 and 18:00** (longer shifts or incentives) | Placement cannot serve demand above the fleet's capacity |
| **Confirm two assumptions** with fleet operators and the TLC | Taxis on the road and pickups per taxi per hour drive the results |

## Limitations
- The predictions look one hour ahead, but the plan uses them for a full day.
- The data record only completed trips, so they miss passengers who did not find a taxi.
- Demand in 2026 ran 5.7% below 2025, and the test covers only January to July 2026.
- Fleet size (10,520 taxis, half on the road) and 1.5 pickups per taxi per hour are assumptions.
- Distances are straight lines between zone centers, and I optimized one typical weekday.
- The model ignores drop-offs: a taxi that ends a trip in another zone becomes available there without an empty move. Adding this is the next step.

## Repository contents
| File / folder | What it is |
|---|---|
| `code/01_Descriptive_Analysis.R` | Loading the 2025 Parquet files, building the zone-hour table, descriptive statistics, charts, outliers, missing values, and Corrections 1 to 5 (zero-filled grid, true time lags, leak-free trip duration) |
| `code/02_Predictive_Analysis.R` | Final modeling table (2025 and 2026), collinearity and VIF, baselines, linear and Poisson regression, random forest, gradient boosting, model comparison |
| `code/03_Prescriptive_Analysis.R` | Typical weekday demand, assumptions, zone distances and allowed moves, the linear and integer programs, fixed-plan comparison, non-linear check, sensitivity analysis, maps and charts |
| `reports/NYC_Taxi_Final_Report.pdf` | Final analysis report (33 pages) |
| `reports/NYC_Taxi_Executive_Summary.pdf` | One-page executive summary |
| `slides/NYC_Taxi_Presentation_Slides.pdf` | Presentation slides |
| `figures/` | Charts used in this README |

**Video presentation:** [Watch the 18-minute presentation](YOUTUBE_LINK)

## How to run the code
1. Download the Yellow Taxi trip records for **January to December 2025** and **January to July 2026** (`yellow_tripdata_YYYY-MM.parquet`), the **taxi zone lookup table** (`taxi_zone_lookup.csv`) and the **taxi zone shapefile** from the [TLC trip record data page](https://www.nyc.gov/site/tlc/about/tlc-trip-record-data.page). Put them in one data folder.
2. Install the packages:
   ```r
   install.packages(c("arrow", "dplyr", "tidyr", "lubridate", "ggplot2", "scales",
                      "flextable", "officer", "rvg", "reshape2", "sf", "car", "glmnet",
                      "ranger", "xgboost", "Matrix", "highs"))
   ```
3. In each script, change `data_folder` and `data_dir` (and the `setwd()` lines) to the folder on your computer.
4. Run the scripts in order: 01, 02, then 03.
   - In `01`, the five correction scripts must run in the same R session.
   - In `03`, run Step 4 before Steps 5 to 8 in the same R session, because those steps use the functions that Step 4 defines.
5. Each step saves its tables as Word files and its charts as PNG files in the data folder.

**Note:** the trip data are large (75 million trips). The predictive script reads one monthly file at a time to save memory, and the random forest and gradient boosting steps can take a long time on a laptop.

## Author
**Sharon Rosina Wamalwa**, MS in Business Analytics, University of South Dakota
[Portfolio](https://rosina365.github.io) · [LinkedIn](https://www.linkedin.com/in/rosina-sharon) · [GitHub](https://github.com/ROSINA365)

## Acknowledgments
Thank you to Dr. Yi Liu for guidance and feedback throughout this project.

## References
- Bergmeir, C., & Benítez, J. M. (2012). On the use of cross-validation for time series predictor evaluation. *Information Sciences, 191*, 192–213.
- Breiman, L. (2001). Random forests. *Machine Learning, 45*(1), 5–32.
- Chen, T., & Guestrin, C. (2016). XGBoost: A scalable tree boosting system. *Proceedings of the 22nd ACM SIGKDD International Conference on Knowledge Discovery and Data Mining*, 785–794.
- Duan, N. (1983). Smearing estimate: A nonparametric retransformation method. *Journal of the American Statistical Association, 78*(383), 605–610.
- Moreira-Matias, L., Gama, J., Ferreira, M., Mendes-Moreira, J., & Damas, L. (2013). Predicting taxi–passenger demand using streaming data. *IEEE Transactions on Intelligent Transportation Systems, 14*(3), 1393–1402.
- New York City Taxi & Limousine Commission. (n.d.). TLC trip record data. https://www.nyc.gov/site/tlc/about/tlc-trip-record-data.page
- Sayarshad, H. R., & Chow, J. Y. J. (2017). Non-myopic relocation of idle mobility-on-demand vehicles as a dynamic location-allocation-queueing problem. *Transportation Research Part E, 106*, 60–77.
- Zhang, R., & Pavone, M. (2016). Control of robotic mobility-on-demand systems: A queueing-theoretical perspective. *The International Journal of Robotics Research, 35*(1–3), 186–203.
