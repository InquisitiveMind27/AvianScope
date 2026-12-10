
``` r
# Install pacman if needed
if (!require("pacman")) install.packages("pacman")




# Load packages
pacman::p_load(
  tidyverse,
  ggplot2,
  dplyr,
  readr,
  broom,
  usmap,
  ranger,
  lme4
)




# MASS is only used via MASS::glm.nb() below and is deliberately NOT attached
# with library()/p_load, because MASS::select() would silently override
# dplyr::select() used throughout the rest of this document.
if (!requireNamespace("MASS", quietly = TRUE)) install.packages("MASS")
```





``` r
# Find every state/province bird-count file. Each file is summarized before
# combining them so all 7+ million source rows do not stay in memory.
state_files <- list.files(
  "datasets/States",
  pattern = "\\.csv$",
  full.names = TRUE,
  recursive = TRUE
)




# Fail with a clear message instead of a confusing join error further down.
if (length(state_files) == 0) {
  stop(
    "No CSV files found in 'datasets/States'. Check that the folder exists ",
    "relative to this .Rmd file's location (current working directory: ",
    getwd(), ") and that it contains the per-state count files."
  )
}




# Add all species together to get one total bird count per U.S. route survey.
# CountryNum 840 restricts the combined files to U.S. states.
bird_totals <- map_dfr(state_files, function(state_file) {
  read_csv(
    state_file,
    col_select = c("RouteDataID", "CountryNum", "SpeciesTotal"),
    na = c("", "NULL"),
    show_col_types = FALSE,
    progress = FALSE
  ) %>%
    filter(CountryNum == 840) %>%
    group_by(RouteDataID) %>%
    summarise(
      birds = sum(SpeciesTotal, na.rm = TRUE),
      .groups = "drop"
    )
})




vehicle_raw <- read.csv(
  "datasets/VehicleData.csv",
  na.strings = c("NULL", "")
)




# Keep all U.S. state surveys and calculate vehicle and noise totals.
# StateNum is kept (instead of dropped) so results can be broken out by state.
route_data <- vehicle_raw %>%
  filter(CountryNum == 840) %>%
  mutate(
    vehicles = rowSums(across(Car1:Car50), na.rm = TRUE),
    noisy_stops = rowSums(across(Noise1:Noise50), na.rm = TRUE)
  ) %>%
  select(RouteDataID, StateNum, Year, vehicles, noisy_stops)




# BBS StateNum codes for the U.S., taken directly from the dataset metadata
# (Hawaii and D.C. are not part of the BBS road-based sampling frame).
state_lookup <- tibble::tribble(
  ~StateNum, ~state_name,          ~state_abb,
  2,  "Alabama",        "AL",
  3,  "Alaska",         "AK",
  6,  "Arizona",        "AZ",
  7,  "Arkansas",       "AR",
  14, "California",     "CA",
  17, "Colorado",       "CO",
  18, "Connecticut",    "CT",
  21, "Delaware",       "DE",
  25, "Florida",        "FL",
  27, "Georgia",        "GA",
  33, "Idaho",          "ID",
  34, "Illinois",       "IL",
  35, "Indiana",        "IN",
  36, "Iowa",           "IA",
  38, "Kansas",         "KS",
  39, "Kentucky",       "KY",
  42, "Louisiana",      "LA",
  44, "Maine",          "ME",
  46, "Maryland",       "MD",
  47, "Massachusetts",  "MA",
  49, "Michigan",       "MI",
  50, "Minnesota",      "MN",
  51, "Mississippi",    "MS",
  52, "Missouri",       "MO",
  53, "Montana",        "MT",
  54, "Nebraska",       "NE",
  55, "Nevada",         "NV",
  58, "New Hampshire",  "NH",
  59, "New Jersey",     "NJ",
  60, "New Mexico",     "NM",
  61, "New York",       "NY",
  63, "North Carolina", "NC",
  64, "North Dakota",   "ND",
  66, "Ohio",           "OH",
  67, "Oklahoma",       "OK",
  69, "Oregon",         "OR",
  72, "Pennsylvania",   "PA",
  77, "Rhode Island",   "RI",
  80, "South Carolina", "SC",
  81, "South Dakota",   "SD",
  82, "Tennessee",      "TN",
  83, "Texas",          "TX",
  85, "Utah",           "UT",
  87, "Vermont",        "VT",
  88, "Virginia",       "VA",
  89, "Washington",     "WA",
  90, "West Virginia",  "WV",
  91, "Wisconsin",      "WI",
  92, "Wyoming",        "WY"
)




# Weather.csv supplies the official BBS data-quality flag (RunType) and start
# temperature, which is recorded in either F or C depending on the state.
weather_raw <- read.csv(
  "datasets/Weather.csv",
  na.strings = c("NULL", "")
)




weather_data <- weather_raw %>%
  filter(CountryNum == 840) %>%
  mutate(
    start_temp_f = if_else(TempScale == "C", StartTemp * 9 / 5 + 32, StartTemp)
  ) %>%
  select(RouteDataID, RunType, start_temp_f)




# Match each total bird count with the corresponding vehicle/noise survey,
# then attach the state name and weather-quality fields.
bird_data <- route_data %>%
  inner_join(bird_totals, by = "RouteDataID") %>%
  left_join(state_lookup, by = "StateNum") %>%
  left_join(weather_data, by = "RouteDataID") %>%
  mutate(
    noise_level = case_when(
      noisy_stops == 0 ~ "No noisy stops",
      noisy_stops <= 5 ~ "1-5 noisy stops",
      TRUE ~ "More than 5 noisy stops"
    )
  )
```





``` r
# Sanity-check the two fields that produced suspicious plots: absurdly high
# bird totals and impossible start temperatures.
summary(bird_data$birds)
```

```
##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
##     8.0   447.0   628.0   701.5   854.0 13628.0
```

``` r
summary(bird_data$start_temp_f)
```

```
##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max.     NAs 
##    0.00   51.00   60.00   58.99   67.00  562.00      64
```

``` r
# Show the most extreme rows so we can tell if they're real or data errors.
bird_data %>%
  arrange(desc(birds)) %>%
  select(RouteDataID, StateNum, Year, birds, vehicles, noisy_stops) %>%
  head(10)
```

```
##    RouteDataID StateNum Year birds vehicles noisy_stops
## 1      6318920       14 2010 13628       50           0
## 2      6358472       14 2015 10966       43           0
## 3      6346376       14 2012 10534       75           0
## 4      6251465       14 2006 10439       53           0
## 5      6243646       14 2002 10219       54           0
## 6      6300063       14 2008  9421       36           0
## 7      6317330       14 2010  9167      116           2
## 8      6244760       14 2001  9147       37           0
## 9      6261855       14 2007  8969       78           0
## 10     6372984       14 2019  8723       25           0
```

``` r
bird_data %>%
  arrange(desc(start_temp_f)) %>%
  select(RouteDataID, StateNum, Year, start_temp_f) %>%
  head(10)
```

```
##    RouteDataID StateNum Year start_temp_f
## 1      6344564       85 2012        562.0
## 2      6228794       25 1997        168.8
## 3      6297762       25 2005        161.6
## 4      6298084       38 2008        158.0
## 5      6225994       52 1997        149.0
## 6      6298206       72 2008        145.4
## 7      6298382       52 2008        141.8
## 8      6228465        7 1997        140.0
## 9      6229486       34 1997        140.0
## 10     6229870       67 1997        140.0
```





``` r
# Remove values that are physically implausible for an outdoor summer bird
# survey rather than guessing arbitrary cutoffs:
# - Start temperature: keep only -20F to 130F, a generous range that covers
#   every BBS region (desert routes included). Anything outside that is a
#   data-entry/unit error, not a real morning temperature.
# - Bird counts: use Tukey's 1.5*IQR rule to flag extreme outliers rather
#   than picking a number by eye. A handful of routes in the millions are
#   almost certainly errors (duplicated rows, mis-joined species files, etc.)
#   rather than real counts.
# - Years: keep observations from 1998 onward so earlier records do not enter
#   the models or visualizations.
temp_bounds <- c(-20, 130)




bird_q <- quantile(bird_data$birds, c(0.25, 0.75), na.rm = TRUE)
bird_upper <- bird_q[2] + 1.5 * (bird_q[2] - bird_q[1])




bird_data_clean <- bird_data %>%
  filter(
    Year >= 1998,
    is.na(start_temp_f) | between(start_temp_f, temp_bounds[1], temp_bounds[2]),
    birds <= bird_upper
  )




cat(
  "Rows before cleaning:", nrow(bird_data), "\n",
  "Rows after cleaning:", nrow(bird_data_clean), "\n",
  "Rows removed:", nrow(bird_data) - nrow(bird_data_clean), "\n",
  "Rows before 1998 removed:", sum(bird_data$Year < 1998, na.rm = TRUE), "\n",
  "Bird-count outlier cutoff (upper):", round(bird_upper), "\n"
)
```

```
## Rows before cleaning: 68860 
##  Rows after cleaning: 63815 
##  Rows removed: 5045 
##  Rows before 1998 removed: 2471 
##  Bird-count outlier cutoff (upper): 1464
```




# Exploratory Data Analysis (EDA)


## Distribution of state-year bird counts


Each observation below is one state in one year. `Total_birds` adds the
cleaned route-level bird counts within that state and year. Because states with
more surveyed routes can have larger totals, the accompanying table also keeps
the number of route surveys and the mean and median count per route.



``` r
state_year_bird_counts <- bird_data_clean %>%
  filter(!is.na(state_name)) %>%
  group_by(Year, StateNum, state_name, state_abb) %>%
  summarise(
    Total_birds = sum(birds),
    Routes_surveyed = n_distinct(RouteDataID),
    Mean_birds_per_route = mean(birds),
    Median_birds_per_route = median(birds),
    .groups = "drop"
  ) %>%
  arrange(Year, state_name)




# This table contains one row for every available state-year combination.
state_year_bird_counts
```

```
## # A tibble: 1,272 × 8
##     Year StateNum state_name  state_abb Total_birds Routes_surveyed
##    <int>    <dbl> <chr>       <chr>           <dbl>           <int>
##  1  1998        2 Alabama     AL              43572              71
##  2  1998        3 Alaska      AK              31781              65
##  3  1998        6 Arizona     AZ              18991              32
##  4  1998        7 Arkansas    AR              19658              30
##  5  1998       14 California  CA              74416             116
##  6  1998       17 Colorado    CO              59267              96
##  7  1998       18 Connecticut CT               9201              12
##  8  1998       21 Delaware    DE               4232               5
##  9  1998       25 Florida     FL              46580              67
## 10  1998       27 Georgia     GA              27982              45
## # ℹ 1,262 more rows
## # ℹ 2 more variables: Mean_birds_per_route <dbl>, Median_birds_per_route <dbl>
```





``` r
# Put every state-year total into one common distribution. Each row in
# state_year_bird_counts contributes one observation to this histogram.
state_year_bird_summary <- state_year_bird_counts %>%
  summarise(
    Number_of_state_years = n(),
    Mean_birds_count = mean(Total_birds),
    SD_birds_count = sd(Total_birds)
  )




state_year_bird_summary
```

```
## # A tibble: 1 × 3
##   Number_of_state_years Mean_birds_count SD_birds_count
##                   <int>            <dbl>          <dbl>
## 1                  1272           32456.         18975.
```

``` r
mean_birds_count <- state_year_bird_summary$Mean_birds_count
sd_birds_count <- state_year_bird_summary$SD_birds_count




ggplot(state_year_bird_counts, aes(x = Total_birds)) +
  geom_histogram(
    bins = 30,
    boundary = 0,
    color = "white",
    fill = "#4C78A8",
    alpha = 0.85
  ) +
  geom_vline(
    xintercept = mean_birds_count,
    color = "#D55E00",
    linewidth = 0.9,
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = c(
      mean_birds_count - sd_birds_count,
      mean_birds_count + sd_birds_count
    ),
    color = "#009E73",
    linewidth = 0.8,
    linetype = "dotted"
  ) +
  scale_x_continuous(labels = scales::label_number(big.mark = ",")) +
  labs(
    title = "Distribution of Bird Counts Across All State-Year Observations",
    subtitle = paste0(
      "Each observation is one state's cleaned total for one year; ",
      "orange = mean, green = mean +/- 1 SD"
    ),
    x = "Bird count for one state-year",
    y = "Number of state-year observations",
    caption = paste0(
      "State totals are influenced by both bird abundance and the number ",
      "of routes surveyed; consult the state-year table above."
    )
  ) +
  theme_minimal(base_size = 12)
```

![plot of chunk eda-state-year-bird-count-histogram](figures/eda-state-year-bird-count-histogram-1.png)



## Route-survey bird-count distributions by state



``` r
# For each state, calculate the median birds value across route surveys.
# Print every state, ordered from the highest median to the lowest.
state_median_bird_counts <- bird_data_clean %>%
  filter(!is.na(state_name), !is.na(state_abb)) %>%
  group_by(state_name, state_abb) %>%
  summarise(
    Median_birds_per_route_survey = median(birds),
    Route_surveys = n_distinct(RouteDataID),
    Years_available = n_distinct(Year),
    .groups = "drop"
  ) %>%
  arrange(desc(Median_birds_per_route_survey))




print(state_median_bird_counts, n = Inf)
```

```
## # A tibble: 49 × 5
##    state_name     state_abb Median_birds_per_rou…¹ Route_surveys Years_available
##    <chr>          <chr>                      <dbl>         <int>           <int>
##  1 North Dakota   ND                          976.           552              26
##  2 Delaware       DE                          922            147              26
##  3 Indiana        IN                          884           1109              26
##  4 Illinois       IL                          857           1985              26
##  5 Iowa           IA                          839            595              26
##  6 Ohio           OH                          832           1161              26
##  7 Kentucky       KY                          798            802              26
##  8 Maryland       MD                          781           1190              26
##  9 Wisconsin      WI                          772           2064              26
## 10 Kansas         KS                          766           1167              26
## 11 Nebraska       NE                          749            920              26
## 12 South Dakota   SD                          742            977              26
## 13 Pennsylvania   PA                          739           2432              26
## 14 Missouri       MO                          738.          1368              26
## 15 Rhode Island   RI                          720             44              24
## 16 Minnesota      MN                          703           1562              26
## 17 Tennessee      TN                          689            941              26
## 18 Oklahoma       OK                          669           1075              26
## 19 New York       NY                          665           1695              26
## 20 Michigan       MI                          658           1414              26
## 21 North Carolina NC                          650           1849              26
## 22 Louisiana      LA                          644           1176              26
## 23 New Jersey     NJ                          630.           494              26
## 24 Connecticut    CT                          626.           284              26
## 25 Georgia        GA                          621           1509              26
## 26 West Virginia  WV                          620           1097              26
## 27 Alabama        AL                          605           1907              26
## 28 Massachusetts  MA                          597            467              26
## 29 Texas          TX                          592.          3676              26
## 30 Washington     WA                          586           1711              26
## 31 Montana        MT                          585           1603              26
## 32 Mississippi    MS                          581            851              26
## 33 South Carolina SC                          560            701              26
## 34 Virginia       VA                          560.          1332              26
## 35 Arkansas       AR                          553            864              26
## 36 California     CA                          534.          2950              26
## 37 Florida        FL                          528.          1834              26
## 38 Colorado       CO                          527           2756              26
## 39 New Hampshire  NH                          518.           576              26
## 40 Vermont        VT                          495            455              26
## 41 Idaho          ID                          475           1145              26
## 42 Oregon         OR                          458           1960              26
## 43 Alaska         AK                          457           1820              26
## 44 Maine          ME                          438.           830              26
## 45 Wyoming        WY                          434           1637              26
## 46 Arizona        AZ                          434.          1140              26
## 47 New Mexico     NM                          394.          1496              26
## 48 Nevada         NV                          353            617              26
## 49 Utah           UT                          336           1878              26
## # ℹ abbreviated name: ¹​Median_birds_per_route_survey
```




## Mean bird count per route survey by year



``` r
# Each yearly mean gives every cleaned route survey equal weight.
annual_mean_route_birds <- bird_data_clean %>%
  group_by(Year) %>%
  summarise(
    Mean_birds_per_route_survey = mean(birds),
    SD_birds_per_route_survey = sd(birds),
    Route_surveys = n_distinct(RouteDataID),
    Standard_error = SD_birds_per_route_survey / sqrt(Route_surveys),
    CI_lower = Mean_birds_per_route_survey -
      qt(0.975, df = Route_surveys - 1) * Standard_error,
    CI_upper = Mean_birds_per_route_survey +
      qt(0.975, df = Route_surveys - 1) * Standard_error,
    .groups = "drop"
  ) %>%
  arrange(Year)




annual_mean_route_birds
```

```
## # A tibble: 26 × 7
##     Year Mean_birds_per_route_survey SD_birds_per_route_survey Route_surveys
##    <int>                       <dbl>                     <dbl>         <int>
##  1  1998                        677.                      284.          2149
##  2  1999                        681.                      283.          2213
##  3  2000                        682.                      294.          2257
##  4  2001                        675.                      289.          2398
##  5  2002                        672.                      293.          2324
##  6  2003                        668.                      294.          2424
##  7  2004                        661.                      286.          2441
##  8  2005                        666.                      284.          2495
##  9  2006                        664.                      280.          2468
## 10  2007                        666.                      285.          2495
## # ℹ 16 more rows
## # ℹ 3 more variables: Standard_error <dbl>, CI_lower <dbl>, CI_upper <dbl>
```





``` r
ggplot(
  annual_mean_route_birds,
  aes(x = Year, y = Mean_birds_per_route_survey)
) +
  geom_ribbon(
    aes(ymin = CI_lower, ymax = CI_upper),
    fill = "#56B4E9",
    alpha = 0.22
  ) +
  geom_line(color = "#0072B2", linewidth = 1.1) +
  geom_point(color = "#0072B2", size = 2) +
  scale_x_continuous(
    breaks = seq(
      min(annual_mean_route_birds$Year),
      max(annual_mean_route_birds$Year),
      by = 2
    )
  ) +
  scale_y_continuous(labels = scales::label_number(big.mark = ",")) +
  labs(
    title = "Mean Bird Count per Route Survey by Year",
    subtitle = "Shaded area represents the 95% confidence interval for the mean",
    x = "Year",
    y = "Mean bird count per route survey",
    caption = "Each observation is one cleaned RouteDataID."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
```

![plot of chunk eda-annual-mean-route-survey-line-graph](figures/eda-annual-mean-route-survey-line-graph-1.png)




# Vehicle–Bird Relationships in the Three Highest-Median States


The three states are selected automatically from the state-level median table
above. Within each selected state, the analysis returns to route-survey-level
data and fits a separate exploratory model of `birds ~ vehicles`.




``` r
# Fit birds ~ vehicles separately within each of the three selected states.
top_three_state_vehicle_data <- bird_data_clean %>%
  semi_join(
    state_median_bird_counts %>%
      slice_head(n = 3) %>%
      select(state_name, state_abb),
    by = c("state_name", "state_abb")
  )




top_state_vehicle_lm_results <- top_three_state_vehicle_data %>%
  group_by(state_name, state_abb) %>%
  group_modify(~ {
    state_fit <- lm(birds ~ vehicles, data = .x)
    slope_result <- broom::tidy(state_fit) %>%
      filter(term == "vehicles")
    fit_result <- broom::glance(state_fit)

    tibble(
      Intercept = unname(coef(state_fit)[1]),
      Vehicle_slope = slope_result$estimate,
      Slope_standard_error = slope_result$std.error,
      Slope_p_value = slope_result$p.value,
      R_squared = fit_result$r.squared,
      Observations = nrow(.x)
    )
  }) %>%
  ungroup()




print(top_state_vehicle_lm_results)
```

```
## # A tibble: 3 × 8
##   state_name   state_abb Intercept Vehicle_slope Slope_standard_error
##   <chr>        <chr>         <dbl>         <dbl>                <dbl>
## 1 Delaware     DE             919.        0.0315                0.207
## 2 Indiana      IN             883.        0.0801                0.171
## 3 North Dakota ND             988.       -1.22                  0.582
## # ℹ 3 more variables: Slope_p_value <dbl>, R_squared <dbl>, Observations <int>
```




# Multiple Linear Models



``` r
# Model the total bird count while accounting for survey year.
fit <- lm(
  birds ~ vehicles + noisy_stops + factor(Year),
  data = bird_data_clean
)




summary(fit)
```

```
## 
## Call:
## lm(formula = birds ~ vehicles + noisy_stops + factor(Year), data = bird_data_clean)
## 
## Residuals:
##      Min       1Q   Median       3Q      Max 
## -1232.79  -205.14   -34.92   170.10   911.41 
## 
## Coefficients:
##                   Estimate Std. Error t value Pr(>|t|)    
## (Intercept)      667.74593    6.02218 110.881  < 2e-16 ***
## vehicles           0.28042    0.01105  25.369  < 2e-16 ***
## noisy_stops       -2.98656    0.27085 -11.027  < 2e-16 ***
## factor(Year)1999   3.40014    8.38676   0.405 0.685172    
## factor(Year)2000   5.86527    8.34635   0.703 0.482224    
## factor(Year)2001  -1.44199    8.22576  -0.175 0.860844    
## factor(Year)2002  -3.47288    8.28783  -0.419 0.675193    
## factor(Year)2003  -7.82009    8.20564  -0.953 0.340587    
## factor(Year)2004 -14.70133    8.19153  -1.795 0.072707 .  
## factor(Year)2005  -9.92438    8.15009  -1.218 0.223342    
## factor(Year)2006 -11.35192    8.17083  -1.389 0.164740    
## factor(Year)2007  -9.65883    8.15006  -1.185 0.235973    
## factor(Year)2008 -28.42747    8.18319  -3.474 0.000513 ***
## factor(Year)2009 -12.40545    8.10405  -1.531 0.125831    
## factor(Year)2010 -25.35695    8.10928  -3.127 0.001767 ** 
## factor(Year)2011 -37.67052    8.11531  -4.642 3.46e-06 ***
## factor(Year)2012 -40.53257    8.11422  -4.995 5.89e-07 ***
## factor(Year)2013 -49.38065    8.08551  -6.107 1.02e-09 ***
## factor(Year)2014 -50.15001    8.08741  -6.201 5.65e-10 ***
## factor(Year)2015 -31.59324    8.08970  -3.905 9.42e-05 ***
## factor(Year)2016 -31.57231    8.08856  -3.903 9.50e-05 ***
## factor(Year)2017 -42.55674    8.03430  -5.297 1.18e-07 ***
## factor(Year)2018 -54.10299    8.04008  -6.729 1.72e-11 ***
## factor(Year)2019 -58.25742    8.08311  -7.207 5.77e-13 ***
## factor(Year)2021 -73.17763    8.24378  -8.877  < 2e-16 ***
## factor(Year)2022 -63.08146    8.25121  -7.645 2.12e-14 ***
## factor(Year)2023 -48.55489    8.32019  -5.836 5.38e-09 ***
## factor(Year)2024 -41.24058    8.34771  -4.940 7.82e-07 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 276.9 on 63787 degrees of freedom
## Multiple R-squared:  0.017,	Adjusted R-squared:  0.01659 
## F-statistic: 40.86 on 27 and 63787 DF,  p-value: < 2.2e-16
```





``` r
# Partial F tests compare the full model with a reduced model that omits one
# predictor. Thus each test controls for the other predictor and survey year,
# unlike sequential (Type I) ANOVA, whose result depends on term order.
fit_without_vehicles <- update(fit, . ~ . - vehicles)
fit_without_noisy_stops <- update(fit, . ~ . - noisy_stops)




partial_anova_row <- function(reduced_fit, term_name, full_fit) {
  full_rss <- deviance(full_fit)
  reduced_rss <- deviance(reduced_fit)
  numerator_df <- df.residual(reduced_fit) - df.residual(full_fit)
  denominator_df <- df.residual(full_fit)
  term_sum_squares <- reduced_rss - full_rss
  f_statistic <- (term_sum_squares / numerator_df) /
    (full_rss / denominator_df)


  tibble(
    Predictor = term_name,
    Sum_Squares = term_sum_squares,
    Df = numerator_df,
    F_statistic = f_statistic,
    P_value = pf(
      f_statistic,
      df1 = numerator_df,
      df2 = denominator_df,
      lower.tail = FALSE
    ),
    Partial_eta_squared = term_sum_squares /
      (term_sum_squares + full_rss)
  )
}




first_model_anova <- bind_rows(
  partial_anova_row(fit_without_vehicles, "vehicles", fit),
  partial_anova_row(fit_without_noisy_stops, "noisy_stops", fit)
) %>%
  mutate(
    Significant_at_0.05 = P_value < 0.05
  )




cat(
  "\nPARTIAL ANOVA FOR THE FIRST MULTIPLE LINEAR REGRESSION\n",
  "Full model: birds ~ vehicles + noisy_stops + factor(Year)\n",
  "Each test controls for the other predictor and Year.\n",
  strrep("-", 88),
  "\n",
  sprintf(
    "%-14s %4s %16s %12s %14s\n",
    "Predictor", "Df", "Sum of Squares", "F statistic", "p-value"
  ),
  strrep("-", 88),
  "\n",
  sep = ""
)
```

```
## 
## PARTIAL ANOVA FOR THE FIRST MULTIPLE LINEAR REGRESSION
## Full model: birds ~ vehicles + noisy_stops + factor(Year)
## Each test controls for the other predictor and Year.
## ----------------------------------------------------------------------------------------
## Predictor        Df   Sum of Squares  F statistic        p-value
## ----------------------------------------------------------------------------------------
```

``` r
for (i in seq_len(nrow(first_model_anova))) {
  cat(
    sprintf(
      "%-14s %4d %16.2f %12.3f %14.3e \n",
      first_model_anova$Predictor[i],
      first_model_anova$Df[i],
      first_model_anova$Sum_Squares[i],
      first_model_anova$F_statistic[i],
      first_model_anova$P_value[i]
    )
  )
}
```

```
## vehicles          1      49350172.60      643.563     2.829e-141 
## noisy_stops       1       9323454.60      121.585      3.018e-28
```

``` r
cat(
  strrep("-", 88),
  "\nSignificance level: alpha = 0.05\n",
  sep = ""
)
```

```
## ----------------------------------------------------------------------------------------
## Significance level: alpha = 0.05
```

``` r
for (i in seq_len(nrow(first_model_anova))) {
  significance_text <- if (
    first_model_anova$Significant_at_0.05[i]
  ) {
    "statistically significant"
  } else {
    "not statistically significant"
  }


  cat(
    sprintf(
      "Conclusion for %s: %s after controlling for Year and the other predictor.\n",
      first_model_anova$Predictor[i],
      significance_text
    )
  )
}
```

```
## Conclusion for vehicles: statistically significant after controlling for Year and the other predictor.
## Conclusion for noisy_stops: statistically significant after controlling for Year and the other predictor.
```

``` r
cat("\n")
```







``` r
# One data point is one matched route survey (one RouteDataID). Comparing the
# row count with unique RouteDataIDs also reveals any accidental duplicates.
counts_before_cleaning <- bird_data %>%
  filter(Year >= 1998) %>%
  group_by(Year) %>%
  summarise(
    Points_before_cleaning = n(),
    Unique_route_surveys_before = n_distinct(RouteDataID),
    .groups = "drop"
  )




counts_after_cleaning <- bird_data_clean %>%
  group_by(Year) %>%
  summarise(
    Points_after_cleaning = n(),
    Unique_route_surveys_after = n_distinct(RouteDataID),
    .groups = "drop"
  )




yearly_point_counts <- counts_before_cleaning %>%
  full_join(counts_after_cleaning, by = "Year") %>%
  mutate(
    across(-Year, ~ replace_na(.x, 0L)),
    Points_removed = Points_before_cleaning - Points_after_cleaning,
    Duplicate_rows_after = Points_after_cleaning - Unique_route_surveys_after
  ) %>%
  arrange(Year)




# Full annual table; the second output makes the recent years easy to inspect.
yearly_point_counts
```

```
## # A tibble: 26 × 7
##     Year Points_before_cleaning Unique_route_surveys_bef…¹ Points_after_cleaning
##    <int>                  <int>                      <int>                 <int>
##  1  1998                   2273                       2273                  2149
##  2  1999                   2333                       2333                  2213
##  3  2000                   2379                       2379                  2257
##  4  2001                   2525                       2525                  2398
##  5  2002                   2456                       2456                  2324
##  6  2003                   2552                       2552                  2424
##  7  2004                   2559                       2559                  2441
##  8  2005                   2619                       2619                  2495
##  9  2006                   2597                       2597                  2468
## 10  2007                   2607                       2607                  2495
## # ℹ 16 more rows
## # ℹ abbreviated name: ¹​Unique_route_surveys_before
## # ℹ 3 more variables: Unique_route_surveys_after <int>, Points_removed <int>,
## #   Duplicate_rows_after <int>
```

``` r
yearly_point_counts %>% filter(Year %in% 2022:2024)
```

```
## # A tibble: 3 × 7
##    Year Points_before_cleaning Unique_route_surveys_before Points_after_cleaning
##   <int>                  <int>                       <int>                 <int>
## 1  2022                   2422                        2422                  2368
## 2  2023                   2350                        2350                  2287
## 3  2024                   2314                        2314                  2256
## # ℹ 3 more variables: Unique_route_surveys_after <int>, Points_removed <int>,
## #   Duplicate_rows_after <int>
```





``` r
# Show the two partial effects from the first model for 2022-2024. Points and
# fitted lines from the same year share a color. In each panel, the predictor
# not shown on the x-axis is held at its pooled 2022-2024 median.
effect_years <- 2022:2024
effect_colors <- c(
  "2022" = "#0072B2",
  "2023" = "#E69F00",
  "2024" = "#009E73"
)




effect_year_data <- bird_data_clean %>%
  filter(Year %in% effect_years) %>%
  drop_na(birds, vehicles, noisy_stops)




missing_effect_years <- setdiff(effect_years, unique(effect_year_data$Year))
if (length(missing_effect_years) > 0) {
  stop(
    "No complete observations are available for: ",
    paste(missing_effect_years, collapse = ", ")
  )
}




# Use the same held-constant values and plotting ranges for all three years so
# differences between their fitted lines are directly comparable.
median_vehicles <- median(effect_year_data$vehicles)
median_noisy_stops <- median(effect_year_data$noisy_stops)




# Restrict the vehicle axis to its central 96% so extreme traffic values do not
# compress the portion of the plot containing most observations.
vehicle_limits <- quantile(
  effect_year_data$vehicles,
  probs = c(0.02, 0.98),
  na.rm = TRUE
)




effect_predictions <- map_dfr(effect_years, function(plot_year) {
  noisy_effect <- tibble(
    Panel = "Effect of noisy stops",
    x_value = seq(
      min(effect_year_data$noisy_stops),
      max(effect_year_data$noisy_stops),
      length.out = 100
    ),
    noisy_stops = x_value,
    vehicles = median_vehicles,
    Year = plot_year
  )


  vehicle_effect <- tibble(
    Panel = "Effect of vehicles",
    x_value = seq(vehicle_limits[1], vehicle_limits[2], length.out = 100),
    noisy_stops = median_noisy_stops,
    vehicles = x_value,
    Year = plot_year
  )


  bind_rows(noisy_effect, vehicle_effect)
}) %>%
  mutate(
    predicted_birds = predict(fit, newdata = .),
    Year = factor(Year, levels = effect_years)
  )




effect_observations <- effect_year_data %>%
  select(Year, birds, noisy_stops, vehicles) %>%
  pivot_longer(
    cols = c(noisy_stops, vehicles),
    names_to = "Panel",
    values_to = "x_value"
  ) %>%
  mutate(
    Panel = recode(
      Panel,
      noisy_stops = "Noisy stops",
      vehicles = "Vehicles"
    ),
    Year = factor(Year, levels = effect_years)
  ) %>%
  filter(
    Panel != "Vehicles" |
      between(x_value, vehicle_limits[1], vehicle_limits[2])
  )




ggplot() +
  geom_point(
    data = effect_observations,
    aes(x = x_value, y = birds, color = Year),
    alpha = 0.18,
    size = 1
  ) +
  geom_line(
    data = effect_predictions,
    aes(x = x_value, y = predicted_birds, color = Year),
    linewidth = 1.2
  ) +
  facet_wrap(
    ~ Panel,
    scales = "free_x",
    strip.position = "bottom"
  ) +
  scale_color_manual(values = effect_colors) +
  labs(
    title = "Modeled Effects on Bird Count, 2022-2024",
    subtitle = paste0(
      "Points are observations and lines are predictions from the first ",
      "linear model; the other predictor is held at its pooled median"
    ),
    x = NULL,
    y = "Bird count",
    color = "Year"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.placement = "outside",
    strip.background = element_blank()
  )
```

![plot of chunk two-dimensional-model-effects-2022-2024](figures/two-dimensional-model-effects-2022-2024-1.png)









``` r
# Add state and start temperature as controls, since both habitat (state)
# and weather can independently affect how many birds are detected.
fit_controlled <- lm(
  birds ~ vehicles + noisy_stops + start_temp_f + state_name + factor(Year),
  data = bird_data_clean
)




summary(fit_controlled)
```

```
## 
## Call:
## lm(formula = birds ~ vehicles + noisy_stops + start_temp_f + 
##     state_name + factor(Year), data = bird_data_clean)
## 
## Residuals:
##     Min      1Q  Median      3Q     Max 
## -1053.4  -174.7   -32.1   142.6  1094.7 
## 
## Coefficients:
##                            Estimate Std. Error t value Pr(>|t|)    
## (Intercept)               607.64462   11.46491  53.000  < 2e-16 ***
## vehicles                    0.25569    0.01049  24.381  < 2e-16 ***
## noisy_stops                -2.21933    0.24317  -9.126  < 2e-16 ***
## start_temp_f                0.61832    0.12624   4.898 9.72e-07 ***
## state_nameAlaska         -120.68429    8.44470 -14.291  < 2e-16 ***
## state_nameArizona        -124.40555    9.28550 -13.398  < 2e-16 ***
## state_nameArkansas         22.74136   10.08048   2.256  0.02408 *  
## state_nameCalifornia      -33.97393    7.44650  -4.562 5.07e-06 ***
## state_nameColorado        -40.25664    7.69449  -5.232 1.68e-07 ***
## state_nameConnecticut      25.13247   15.68524   1.602  0.10909    
## state_nameDelaware        292.58361   21.09303  13.871  < 2e-16 ***
## state_nameFlorida         -74.32922    8.13312  -9.139  < 2e-16 ***
## state_nameGeorgia          10.09729    8.47342   1.192  0.23341    
## state_nameIdaho           -53.10492    9.55013  -5.561 2.70e-08 ***
## state_nameIllinois        256.16356    7.90244  32.416  < 2e-16 ***
## state_nameIndiana         273.02670    9.31699  29.304  < 2e-16 ***
## state_nameIowa            224.25301   11.56587  19.389  < 2e-16 ***
## state_nameKansas          170.95560    9.15440  18.675  < 2e-16 ***
## state_nameKentucky        195.45711   10.35027  18.884  < 2e-16 ***
## state_nameLouisiana        77.88512    9.12514   8.535  < 2e-16 ***
## state_nameMaine          -157.72964   10.36458 -15.218  < 2e-16 ***
## state_nameMaryland        204.57626    9.09332  22.497  < 2e-16 ***
## state_nameMassachusetts     8.32266   12.75092   0.653  0.51395    
## state_nameMichigan         72.76415    8.77290   8.294  < 2e-16 ***
## state_nameMinnesota       126.20405    8.52890  14.797  < 2e-16 ***
## state_nameMississippi     -12.64625   10.13716  -1.248  0.21221    
## state_nameMissouri        144.52335    8.72580  16.563  < 2e-16 ***
## state_nameMontana           8.86282    8.65289   1.024  0.30572    
## state_nameNebraska        178.23431    9.93118  17.947  < 2e-16 ***
## state_nameNevada         -212.17585   11.57114 -18.337  < 2e-16 ***
## state_nameNew Hampshire   -97.76700   11.78701  -8.294  < 2e-16 ***
## state_nameNew Jersey       10.14161   12.47297   0.813  0.41617    
## state_nameNew Mexico     -178.23276    8.62952 -20.654  < 2e-16 ***
## state_nameNew York         75.55972    8.31648   9.086  < 2e-16 ***
## state_nameNorth Carolina   48.76282    8.02970   6.073 1.26e-09 ***
## state_nameNorth Dakota    366.61606   11.99637  30.561  < 2e-16 ***
## state_nameOhio            232.99519    9.18681  25.362  < 2e-16 ***
## state_nameOklahoma         79.14724    9.38443   8.434  < 2e-16 ***
## state_nameOregon          -97.76944    8.29065 -11.793  < 2e-16 ***
## state_namePennsylvania    145.85301    7.62706  19.123  < 2e-16 ***
## state_nameRhode Island    165.49741   37.46370   4.418 1.00e-05 ***
## state_nameSouth Carolina  -51.15372   10.85780  -4.711 2.47e-06 ***
## state_nameSouth Dakota    143.49316    9.79730  14.646  < 2e-16 ***
## state_nameTennessee        76.85884    9.79022   7.851 4.21e-15 ***
## state_nameTexas             3.92773    6.94011   0.566  0.57143    
## state_nameUtah           -215.51488    8.22429 -26.205  < 2e-16 ***
## state_nameVermont         -96.87085   12.95185  -7.479 7.57e-14 ***
## state_nameVirginia        -19.28375    8.79333  -2.193  0.02831 *  
## state_nameWashington       18.05384    8.45214   2.136  0.03268 *  
## state_nameWest Virginia    27.80302    9.37304   2.966  0.00302 ** 
## state_nameWisconsin       190.25233    7.95282  23.923  < 2e-16 ***
## state_nameWyoming        -118.98891    8.60859 -13.822  < 2e-16 ***
## factor(Year)1999            3.18006    7.44215   0.427  0.66916    
## factor(Year)2000            1.57104    7.40707   0.212  0.83203    
## factor(Year)2001           -7.64256    7.29963  -1.047  0.29511    
## factor(Year)2002           -8.09046    7.35726  -1.100  0.27149    
## factor(Year)2003          -13.52997    7.28498  -1.857  0.06328 .  
## factor(Year)2004          -17.68638    7.27078  -2.433  0.01500 *  
## factor(Year)2005          -13.78433    7.23356  -1.906  0.05671 .  
## factor(Year)2006          -15.23943    7.25113  -2.102  0.03559 *  
## factor(Year)2007          -15.81154    7.23251  -2.186  0.02881 *  
## factor(Year)2008          -35.87610    7.26758  -4.936 7.98e-07 ***
## factor(Year)2009          -19.53741    7.19275  -2.716  0.00660 ** 
## factor(Year)2010          -33.84343    7.20191  -4.699 2.62e-06 ***
## factor(Year)2011          -49.18842    7.20604  -6.826 8.81e-12 ***
## factor(Year)2012          -52.77898    7.20244  -7.328 2.36e-13 ***
## factor(Year)2013          -60.77152    7.17741  -8.467  < 2e-16 ***
## factor(Year)2014          -59.71750    7.17892  -8.318  < 2e-16 ***
## factor(Year)2015          -42.47573    7.18237  -5.914 3.36e-09 ***
## factor(Year)2016          -41.67825    7.18098  -5.804 6.51e-09 ***
## factor(Year)2017          -51.17576    7.13193  -7.176 7.28e-13 ***
## factor(Year)2018          -65.54822    7.14333  -9.176  < 2e-16 ***
## factor(Year)2019          -69.32500    7.17600  -9.661  < 2e-16 ***
## factor(Year)2021          -81.76526    7.32006 -11.170  < 2e-16 ***
## factor(Year)2022          -73.61232    7.32532 -10.049  < 2e-16 ***
## factor(Year)2023          -57.81512    7.38970  -7.824 5.21e-15 ***
## factor(Year)2024          -49.36352    7.41249  -6.660 2.77e-11 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 245.6 on 63716 degrees of freedom
##   (22 observations deleted due to missingness)
## Multiple R-squared:  0.2276,	Adjusted R-squared:  0.2267 
## F-statistic:   247 on 76 and 63716 DF,  p-value: < 2.2e-16
```





``` r
# RunType == 1 marks surveys that met all official BBS date/time/weather/
# route-completion criteria (see RunType.pdf). Re-fitting on just this subset
# checks whether the noise-bird relationship holds up in the highest-quality data.
fit_quality <- lm(
  birds ~ vehicles + noisy_stops + factor(Year),
  data = bird_data_clean %>% filter(RunType == 1)
)




summary(fit_quality)
```

```
## 
## Call:
## lm(formula = birds ~ vehicles + noisy_stops + factor(Year), data = bird_data_clean %>% 
##     filter(RunType == 1))
## 
## Residuals:
##     Min      1Q  Median      3Q     Max 
## -953.33 -204.67  -31.68  171.15  889.69 
## 
## Coefficients:
##                   Estimate Std. Error t value Pr(>|t|)    
## (Intercept)      682.54324    6.41074 106.469  < 2e-16 ***
## vehicles           0.24058    0.01166  20.637  < 2e-16 ***
## noisy_stops       -2.38806    0.29748  -8.028 1.01e-15 ***
## factor(Year)1999   1.56313    8.91637   0.175 0.860837    
## factor(Year)2000   4.22017    8.86586   0.476 0.634074    
## factor(Year)2001  -2.94866    8.74604  -0.337 0.736010    
## factor(Year)2002  -5.80890    8.78902  -0.661 0.508662    
## factor(Year)2003  -9.38726    8.72655  -1.076 0.282061    
## factor(Year)2004 -15.67866    8.73646  -1.795 0.072719 .  
## factor(Year)2005 -12.63719    8.68926  -1.454 0.145856    
## factor(Year)2006 -12.04560    8.71097  -1.383 0.166729    
## factor(Year)2007 -12.68895    8.67082  -1.463 0.143361    
## factor(Year)2008 -29.77752    8.75901  -3.400 0.000675 ***
## factor(Year)2009 -16.93553    8.62865  -1.963 0.049685 *  
## factor(Year)2010 -27.27196    8.67272  -3.145 0.001664 ** 
## factor(Year)2011 -40.24861    8.68255  -4.636 3.57e-06 ***
## factor(Year)2012 -40.99817    8.64975  -4.740 2.14e-06 ***
## factor(Year)2013 -50.67743    8.62778  -5.874 4.28e-09 ***
## factor(Year)2014 -48.98667    8.66140  -5.656 1.56e-08 ***
## factor(Year)2015 -28.80244    8.66009  -3.326 0.000882 ***
## factor(Year)2016 -30.96892    8.58674  -3.607 0.000311 ***
## factor(Year)2017 -42.44459    8.52899  -4.977 6.49e-07 ***
## factor(Year)2018 -55.05507    8.51663  -6.464 1.03e-10 ***
## factor(Year)2019 -58.69129    8.56996  -6.848 7.54e-12 ***
## factor(Year)2021 -75.42809    8.72002  -8.650  < 2e-16 ***
## factor(Year)2022 -63.37240    8.74194  -7.249 4.24e-13 ***
## factor(Year)2023 -47.31128    8.81784  -5.365 8.11e-08 ***
## factor(Year)2024 -44.55752    8.82596  -5.048 4.47e-07 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 276.7 on 56194 degrees of freedom
## Multiple R-squared:  0.01403,	Adjusted R-squared:  0.01356 
## F-statistic: 29.62 on 27 and 56194 DF,  p-value: < 2.2e-16
```





``` r
# A random forest doesn't assume the linear, additive relationship our
# regression models do — it can pick up interactions (e.g. "noise matters
# more in some states than others") automatically. We compare it here as a
# robustness check: does a more flexible model still rank noisy_stops as an
# important predictor of bird counts?
set.seed(42)




rf_data <- bird_data_clean %>%
  filter(!is.na(start_temp_f), !is.na(state_name)) %>%
  mutate(
    Year = factor(Year),
    state_name = factor(state_name)
  ) %>%
  select(birds, vehicles, noisy_stops, start_temp_f, state_name, Year)




rf_fit <- ranger(
  birds ~ vehicles + noisy_stops + start_temp_f + state_name + Year,
  data = rf_data,
  num.trees = 500,
  importance = "permutation",
  seed = 42
)




rf_fit
```

```
## Ranger result
## 
## Call:
##  ranger(birds ~ vehicles + noisy_stops + start_temp_f + state_name +      Year, data = rf_data, num.trees = 500, importance = "permutation",      seed = 42) 
## 
## Type:                             Regression 
## Number of trees:                  500 
## Sample size:                      63793 
## Number of independent variables:  5 
## Mtry:                             2 
## Target node size:                 5 
## Variable importance mode:         permutation 
## Splitrule:                        variance 
## OOB prediction error (MSE):       58336.08 
## R squared (OOB):                  0.2518075
```

``` r
# R-squared, for a direct comparison against the linear models above.
cat("Random forest R-squared (OOB):", round(rf_fit$r.squared, 4), "\n")
```

```
## Random forest R-squared (OOB): 0.2518
```





``` r
# Permutation importance: how much worse the model's predictions get when
# each variable is randomly shuffled. Higher = more important to the model.
importance_df <- tibble::enframe(
  ranger::importance(rf_fit),
  name = "variable",
  value = "importance"
) %>%
  arrange(importance)




ggplot(importance_df, aes(x = reorder(variable, importance), y = importance)) +
  geom_col(fill = "darkseagreen4") +
  coord_flip() +
  labs(
    title = "Random Forest Variable Importance for Predicting Bird Counts",
    x = NULL,
    y = "Permutation Importance"
  ) +
  theme_minimal()
```

![plot of chunk random-forest-importance](figures/random-forest-importance-1.png)





``` r
# The random forest showed state explains far more variance than any other
# variable. A mixed-effects model handles this properly: instead of treating
# every state as its own fixed predictor (49 extra coefficients, as in
# linear-regression-controlled), it treats state as a random effect —
# essentially "give each state its own baseline bird count, then estimate
# one shared effect of noise/vehicles/temperature across all of them."
# This directly answers: does noise still matter WITHIN a typical state,
# once each state's own baseline is accounted for?
fit_mixed <- lmer(
  birds ~ vehicles + noisy_stops + start_temp_f + (1 | state_name) + (1 | Year),
  data = bird_data_clean %>% filter(!is.na(state_name), !is.na(start_temp_f))
)




summary(fit_mixed)
```

```
## Linear mixed model fit by REML ['lmerMod']
## Formula: birds ~ vehicles + noisy_stops + start_temp_f + (1 | state_name) +  
##     (1 | Year)
##    Data: bird_data_clean %>% filter(!is.na(state_name), !is.na(start_temp_f))
## 
## REML criterion at convergence: 883574.7
## 
## Scaled residuals: 
##     Min      1Q  Median      3Q     Max 
## -4.2954 -0.7118 -0.1309  0.5815  4.4522 
## 
## Random effects:
##  Groups     Name        Variance Std.Dev.
##  state_name (Intercept) 19061.7  138.06  
##  Year       (Intercept)   627.9   25.06  
##  Residual               60297.2  245.55  
## Number of obs: 63793, groups:  state_name, 49; Year, 26
## 
## Fixed effects:
##               Estimate Std. Error t value
## (Intercept)  615.34305   21.71047  28.343
## vehicles       0.25566    0.01049  24.382
## noisy_stops   -2.22947    0.24316  -9.169
## start_temp_f   0.62742    0.12611   4.975
## 
## Correlation of Fixed Effects:
##             (Intr) vehcls nsy_st
## vehicles    -0.011              
## noisy_stops -0.023 -0.166       
## start_tmp_f -0.344 -0.033  0.001
```





``` r
# Bird counts are non-negative, right-skewed integers — not the kind of
# data ordinary linear regression (lm) is designed for. Negative binomial
# regression is built for exactly this kind of overdispersed count data,
# and is the more statistically appropriate model for this outcome.
fit_nb <- MASS::glm.nb(
  birds ~ vehicles + noisy_stops + start_temp_f + state_name + factor(Year),
  data = bird_data_clean %>% filter(!is.na(state_name), !is.na(start_temp_f))
)




summary(fit_nb)
```

```
## 
## Call:
## MASS::glm.nb(formula = birds ~ vehicles + noisy_stops + start_temp_f + 
##     state_name + factor(Year), data = bird_data_clean %>% filter(!is.na(state_name), 
##     !is.na(start_temp_f)), init.theta = 6.251291209, link = log)
## 
## Coefficients:
##                            Estimate Std. Error z value Pr(>|z|)    
## (Intercept)               6.443e+00  1.877e-02 343.286  < 2e-16 ***
## vehicles                  4.436e-04  1.714e-05  25.876  < 2e-16 ***
## noisy_stops              -4.032e-03  3.982e-04 -10.126  < 2e-16 ***
## start_temp_f              4.525e-04  2.067e-04   2.189 0.028605 *  
## state_nameAlaska         -2.314e-01  1.383e-02 -16.725  < 2e-16 ***
## state_nameArizona        -2.345e-01  1.521e-02 -15.415  < 2e-16 ***
## state_nameArkansas        3.821e-02  1.650e-02   2.316 0.020576 *  
## state_nameCalifornia     -6.894e-02  1.219e-02  -5.655 1.56e-08 ***
## state_nameColorado       -7.931e-02  1.260e-02  -6.296 3.06e-10 ***
## state_nameConnecticut     3.303e-02  2.567e-02   1.287 0.198180    
## state_nameDelaware        3.837e-01  3.448e-02  11.130  < 2e-16 ***
## state_nameFlorida        -1.179e-01  1.332e-02  -8.852  < 2e-16 ***
## state_nameGeorgia         1.920e-02  1.387e-02   1.384 0.166326    
## state_nameIdaho          -1.044e-01  1.564e-02  -6.674 2.48e-11 ***
## state_nameIllinois        3.458e-01  1.293e-02  26.751  < 2e-16 ***
## state_nameIndiana         3.658e-01  1.524e-02  24.007  < 2e-16 ***
## state_nameIowa            3.099e-01  1.891e-02  16.384  < 2e-16 ***
## state_nameKansas          2.457e-01  1.498e-02  16.405  < 2e-16 ***
## state_nameKentucky        2.756e-01  1.693e-02  16.282  < 2e-16 ***
## state_nameLouisiana       1.199e-01  1.493e-02   8.032 9.60e-16 ***
## state_nameMaine          -3.033e-01  1.699e-02 -17.858  < 2e-16 ***
## state_nameMaryland        2.814e-01  1.487e-02  18.921  < 2e-16 ***
## state_nameMassachusetts   1.129e-02  2.087e-02   0.541 0.588622    
## state_nameMichigan        1.018e-01  1.436e-02   7.093 1.31e-12 ***
## state_nameMinnesota       1.827e-01  1.396e-02  13.089  < 2e-16 ***
## state_nameMississippi    -1.932e-02  1.660e-02  -1.164 0.244402    
## state_nameMissouri        2.115e-01  1.428e-02  14.816  < 2e-16 ***
## state_nameMontana         6.005e-03  1.417e-02   0.424 0.671621    
## state_nameNebraska        2.542e-01  1.625e-02  15.650  < 2e-16 ***
## state_nameNevada         -4.421e-01  1.898e-02 -23.291  < 2e-16 ***
## state_nameNew Hampshire  -1.782e-01  1.931e-02  -9.230  < 2e-16 ***
## state_nameNew Jersey      9.517e-03  2.041e-02   0.466 0.641070    
## state_nameNew Mexico     -3.508e-01  1.414e-02 -24.804  < 2e-16 ***
## state_nameNew York        1.100e-01  1.361e-02   8.080 6.49e-16 ***
## state_nameNorth Carolina  6.980e-02  1.314e-02   5.311 1.09e-07 ***
## state_nameNorth Dakota    4.693e-01  1.961e-02  23.933  < 2e-16 ***
## state_nameOhio            3.157e-01  1.503e-02  21.008  < 2e-16 ***
## state_nameOklahoma        1.228e-01  1.536e-02   7.996 1.28e-15 ***
## state_nameOregon         -1.863e-01  1.358e-02 -13.723  < 2e-16 ***
## state_namePennsylvania    2.064e-01  1.248e-02  16.541  < 2e-16 ***
## state_nameRhode Island    2.331e-01  6.127e-02   3.804 0.000142 ***
## state_nameSouth Carolina -8.556e-02  1.778e-02  -4.812 1.49e-06 ***
## state_nameSouth Dakota    2.086e-01  1.603e-02  13.014  < 2e-16 ***
## state_nameTennessee       1.132e-01  1.602e-02   7.067 1.58e-12 ***
## state_nameTexas           7.294e-03  1.136e-02   0.642 0.520842    
## state_nameUtah           -4.440e-01  1.348e-02 -32.933  < 2e-16 ***
## state_nameVermont        -1.845e-01  2.122e-02  -8.694  < 2e-16 ***
## state_nameVirginia       -3.416e-02  1.440e-02  -2.373 0.017659 *  
## state_nameWashington      1.642e-02  1.384e-02   1.187 0.235207    
## state_nameWest Virginia   4.214e-02  1.534e-02   2.747 0.006020 ** 
## state_nameWisconsin       2.643e-01  1.301e-02  20.312  < 2e-16 ***
## state_nameWyoming        -2.299e-01  1.410e-02 -16.302  < 2e-16 ***
## factor(Year)1999          5.989e-03  1.218e-02   0.492 0.622937    
## factor(Year)2000         -5.977e-04  1.212e-02  -0.049 0.960676    
## factor(Year)2001         -1.466e-02  1.195e-02  -1.227 0.219726    
## factor(Year)2002         -1.819e-02  1.204e-02  -1.511 0.130816    
## factor(Year)2003         -2.627e-02  1.192e-02  -2.203 0.027569 *  
## factor(Year)2004         -3.019e-02  1.190e-02  -2.537 0.011192 *  
## factor(Year)2005         -2.375e-02  1.184e-02  -2.006 0.044824 *  
## factor(Year)2006         -2.409e-02  1.187e-02  -2.029 0.042408 *  
## factor(Year)2007         -2.744e-02  1.184e-02  -2.318 0.020453 *  
## factor(Year)2008         -5.704e-02  1.190e-02  -4.795 1.62e-06 ***
## factor(Year)2009         -3.131e-02  1.177e-02  -2.660 0.007816 ** 
## factor(Year)2010         -5.301e-02  1.179e-02  -4.497 6.88e-06 ***
## factor(Year)2011         -7.873e-02  1.180e-02  -6.675 2.48e-11 ***
## factor(Year)2012         -8.739e-02  1.179e-02  -7.413 1.24e-13 ***
## factor(Year)2013         -9.955e-02  1.175e-02  -8.474  < 2e-16 ***
## factor(Year)2014         -9.392e-02  1.175e-02  -7.992 1.33e-15 ***
## factor(Year)2015         -5.988e-02  1.176e-02  -5.094 3.51e-07 ***
## factor(Year)2016         -6.288e-02  1.175e-02  -5.349 8.82e-08 ***
## factor(Year)2017         -7.826e-02  1.167e-02  -6.704 2.03e-11 ***
## factor(Year)2018         -1.006e-01  1.169e-02  -8.607  < 2e-16 ***
## factor(Year)2019         -1.057e-01  1.175e-02  -8.997  < 2e-16 ***
## factor(Year)2021         -1.311e-01  1.198e-02 -10.938  < 2e-16 ***
## factor(Year)2022         -1.145e-01  1.199e-02  -9.549  < 2e-16 ***
## factor(Year)2023         -9.053e-02  1.210e-02  -7.484 7.21e-14 ***
## factor(Year)2024         -7.538e-02  1.213e-02  -6.213 5.20e-10 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## (Dispersion parameter for Negative Binomial(6.2513) family taken to be 1)
## 
##     Null deviance: 83008  on 63792  degrees of freedom
## Residual deviance: 65603  on 63716  degrees of freedom
## AIC: 880891
## 
## Number of Fisher Scoring iterations: 1
## 
## 
##               Theta:  6.2513 
##           Std. Err.:  0.0346 
## 
##  2 x log-likelihood:  -880735.2900
```

``` r
# Coefficients from glm.nb are on the log scale. Exponentiating noisy_stops
# gives a directly interpretable multiplier: the estimated % change in
# expected bird count per additional noisy stop.
cat(
  "Estimated multiplicative effect of one additional noisy stop on expected birds:",
  round(exp(coef(fit_nb)["noisy_stops"]), 4),
  "\n"
)
```

```
## Estimated multiplicative effect of one additional noisy stop on expected birds: 0.996
```






``` r
# Check whether unusual years in the histogram (e.g. 1997) reflect more birds
# or simply more/fewer routes surveyed that year.
routes_per_year <- bird_data_clean %>%
  count(Year, name = "routes_surveyed")




ggplot(routes_per_year, aes(x = Year, y = routes_surveyed)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Number of Routes Surveyed per Year",
    x = NULL,
    y = "Routes Surveyed"
  ) +
  theme_minimal()
```

![plot of chunk routes-per-year](figures/routes-per-year-1.png)

``` r
routes_per_year %>% arrange(desc(routes_surveyed)) %>% head(5)
```

```
##   Year routes_surveyed
## 1 2017            2658
## 2 2018            2649
## 3 2019            2589
## 4 2013            2584
## 5 2014            2581
```





``` r
bird_data_clean %>%
  ggplot(aes(x = birds, fill = noise_level)) +
  geom_histogram(
    bins = 20,
    position = "identity",
    alpha = 0.6
  ) +
  facet_wrap(~ Year) +
  scale_x_continuous(labels = scales::comma) +
  labs(
    title = "Total Bird Counts per Route Across U.S. States by Year and Noise Level",
    x = "Birds Observed per Route",
    y = "Number of Route Surveys",
    fill = "Excessive Noise"
  ) +
  theme_minimal()
```

![plot of chunk histogram](figures/histogram-1.png)





``` r
# Fit a separate noise-birds correlation for each state so the strength and
# direction of the relationship can be compared across the country.
state_correlations <- bird_data_clean %>%
  filter(!is.na(state_name)) %>%
  group_by(state_name, state_abb) %>%
  filter(n() >= 10) %>% # skip states with too few surveys to trust a correlation
  summarise(
    correlation = cor(noisy_stops, birds, use = "complete.obs"),
    routes_surveyed = n(),
    mean_birds = mean(birds),
    .groups = "drop"
  ) %>%
  arrange(correlation)




state_correlations
```

```
## # A tibble: 49 × 5
##    state_name     state_abb correlation routes_surveyed mean_birds
##    <chr>          <chr>           <dbl>           <int>      <dbl>
##  1 Rhode Island   RI             -0.477              44       778.
##  2 New Hampshire  NH             -0.338             576       520.
##  3 Vermont        VT             -0.297             455       510.
##  4 Montana        MT             -0.291            1603       605.
##  5 North Carolina NC             -0.206            1849       677.
##  6 Idaho          ID             -0.187            1145       546.
##  7 Washington     WA             -0.182            1711       627.
##  8 North Dakota   ND             -0.176             552       972.
##  9 New York       NY             -0.161            1695       694.
## 10 West Virginia  WV             -0.160            1097       643.
## # ℹ 39 more rows
```





``` r
# Same state-level correlations, but restricted to RunType == 1 (official
# quality) surveys only, as a check on whether the pattern above holds up
# once low-quality survey runs are excluded.
state_correlations_quality <- bird_data_clean %>%
  filter(!is.na(state_name), RunType == 1) %>%
  group_by(state_name, state_abb) %>%
  filter(n() >= 10) %>%
  summarise(
    correlation = cor(noisy_stops, birds, use = "complete.obs"),
    routes_surveyed = n(),
    .groups = "drop"
  ) %>%
  arrange(correlation)




ggplot(
  state_correlations_quality,
  aes(x = reorder(state_name, correlation), y = correlation, fill = correlation)
) +
  geom_col() +
  coord_flip() +
  scale_fill_viridis_c() +
  labs(
    title = "Correlation Between Noisy Stops and Bird Counts by State (Quality-Filtered)",
    subtitle = "RunType == 1 surveys only",
    x = NULL,
    y = "Correlation (Noisy Stops vs. Birds Observed)",
    fill = "Correlation"
  ) +
  theme_minimal()
```

![plot of chunk state-summary-quality](figures/state-summary-quality-1.png)





``` r
# Sorted bar chart: which states show the strongest positive or negative
# noise-bird relationship?
ggplot(
  state_correlations,
  aes(x = reorder(state_name, correlation), y = correlation, fill = correlation)
) +
  geom_col() +
  coord_flip() +
  scale_fill_viridis_c() +
  labs(
    title = "Correlation Between Noisy Stops and Bird Counts by State",
    x = NULL,
    y = "Correlation (Noisy Stops vs. Birds Observed)",
    fill = "Correlation"
  ) +
  theme_minimal()
```

![plot of chunk state-bar-chart](figures/state-bar-chart-1.png)





``` r
# Choropleth version of the same state-level correlations.
plot_usmap(
  data = state_correlations %>% rename(state = state_abb),
  values = "correlation",
  color = "white"
) +
  scale_fill_viridis_c(name = "Correlation") +
  labs(title = "Noise-Bird Correlation by State") +
  theme(legend.position = "right")
```

![plot of chunk state-map](figures/state-map-1.png)





``` r
# "A few other things": check whether start temperature also relates to how
# many birds are detected, since cooler/warmer mornings can affect bird activity.
bird_data_clean %>%
  filter(!is.na(start_temp_f)) %>%
  ggplot(aes(x = start_temp_f, y = birds)) +
  geom_point(alpha = 0.04, size = 0.8) +
  geom_smooth(method = "lm", color = "firebrick") +
  labs(
    title = "Start Temperature and Bird Counts per Route",
    x = "Start Temperature (\u00b0F)",
    y = "Birds Observed per Route"
  ) +
  theme_minimal()
```

```
## `geom_smooth()` using formula = 'y ~ x'
```

![plot of chunk temperature-check](figures/temperature-check-1.png)




## Does region change the vehicle-bird relationship?

The random forest identified `state_name` as its most important predictor.
That does not mean state boundaries cause differences in bird counts. State
can represent broader regional differences in habitat, climate, development,
and bird communities. The analysis below groups states into the four U.S.
Census regions and tests whether the relationship between vehicle activity
and bird counts changes by region.





``` r
region_lookup <- tibble(
  state_name = state.name,
  region = state.region
)




region_interaction_data <- bird_data_clean %>%
  filter(Year %in% 2022:2024) %>%
  inner_join(region_lookup, by = "state_name") %>%
  filter(
    complete.cases(
      birds,
      vehicles,
      noisy_stops,
      start_temp_f,
      Year,
      region
    )
  ) %>%
  mutate(
    region = recode(region, "North Central" = "Midwest"),
    region = factor(
      region,
      levels = c("Northeast", "Midwest", "South", "West")
    )
  )




# The additive model allows regions to have different baseline bird counts.
region_additive_model <- lm(
  birds ~ vehicles + region + noisy_stops +
    start_temp_f + factor(Year),
  data = region_interaction_data
)




# The interaction model also allows the vehicle slope to differ by region.
region_interaction_model <- lm(
  birds ~ vehicles * region + noisy_stops +
    start_temp_f + factor(Year),
  data = region_interaction_data
)




# A small p-value for the model comparison indicates that the regional
# vehicle slopes collectively improve the model.
region_interaction_test <- anova(
  region_additive_model,
  region_interaction_model
)




region_interaction_test
```

```
## Analysis of Variance Table
## 
## Model 1: birds ~ vehicles + region + noisy_stops + start_temp_f + factor(Year)
## Model 2: birds ~ vehicles * region + noisy_stops + start_temp_f + factor(Year)
##   Res.Df       RSS Df Sum of Sq      F    Pr(>F)    
## 1   6902 426368452                                  
## 2   6899 424280074  3   2088379 11.319 2.103e-07 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

``` r
# Plot adjusted predictions across a common, representative vehicle range.
# The upper 5% of vehicle counts are omitted from the display so a few extreme
# routes do not compress the main pattern; all observations remain in the model.
regional_prediction_grid <- tidyr::expand_grid(
  vehicles = seq(
    0,
    quantile(region_interaction_data$vehicles, 0.95),
    length.out = 100
  ),
  region = levels(region_interaction_data$region),
  noisy_stops = median(region_interaction_data$noisy_stops),
  start_temp_f = median(region_interaction_data$start_temp_f),
  Year = max(region_interaction_data$Year)
)




regional_prediction_intervals <- predict(
  region_interaction_model,
  newdata = regional_prediction_grid,
  interval = "confidence"
)




regional_predictions <- bind_cols(
  regional_prediction_grid,
  as_tibble(regional_prediction_intervals)
)




ggplot(
  regional_predictions,
  aes(
    x = vehicles,
    y = fit,
    color = region,
    fill = region
  )
) +
  geom_ribbon(
    aes(ymin = lwr, ymax = upr),
    alpha = 0.12,
    color = NA
  ) +
  geom_line(linewidth = 1.2) +
  scale_color_viridis_d(end = 0.9) +
  scale_fill_viridis_d(end = 0.9) +
  scale_x_continuous(labels = scales::comma) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Does Region Change the Vehicle-Bird Relationship?",
    subtitle = paste0(
      "Adjusted predictions for 2024 using 2022-2024 data; ",
      "noise and temperature held at their medians"
    ),
    x = "Vehicles Recorded per Survey Route",
    y = "Predicted Bird Count per Route",
    color = "U.S. region",
    fill = "U.S. region",
    caption = paste0(
      "Different line heights show regional baseline differences; ",
      "different slopes indicate a vehicle-by-region interaction."
    )
  ) +
  theme_minimal(base_size = 12)
```

![plot of chunk regional-vehicle-interaction](figures/regional-vehicle-interaction-1.png)



# Additional EDA and Route-Level Analysis

## Log-transform bird counts and attach route characteristics

Bird counts are nonnegative and right-skewed, so the analyses below use
`log(1 + birds)`. The logarithm reduces the influence of unusually large
counts while retaining routes where zero birds were observed.

`RouteDataID` identifies one survey event, not the same physical route across
years. A stable route is identified by the combination of `StateNum` and
`Route`. The local `Routes.csv` file supplies latitude, longitude, ecological
stratum, Bird Conservation Region (`BCR`), and route type for that location.





``` r
route_characteristics <- read.csv(
  "datasets/Routes.csv",
  strip.white = TRUE
) %>%
  filter(CountryNum == 840) %>%
  select(
    StateNum,
    Route,
    RouteName,
    Latitude,
    Longitude,
    Stratum,
    BCR,
    RouteTypeID
  ) %>%
  distinct(StateNum, Route, .keep_all = TRUE)




# Recover the stable route number for each annual RouteDataID.
route_id_crosswalk <- vehicle_raw %>%
  filter(CountryNum == 840) %>%
  select(RouteDataID, StateNum, Route) %>%
  distinct()




route_analysis_data <- bird_data_clean %>%
  left_join(
    route_id_crosswalk,
    by = c("RouteDataID", "StateNum")
  ) %>%
  left_join(
    route_characteristics,
    by = c("StateNum", "Route")
  ) %>%
  left_join(region_lookup, by = "state_name") %>%
  mutate(
    region = recode(region, "North Central" = "Midwest"),
    region = factor(
      region,
      levels = c("Northeast", "Midwest", "South", "West")
    ),
    route_key = interaction(StateNum, Route, drop = TRUE),
    log_birds = log1p(birds),
    log_vehicles = log1p(vehicles),
    Year = factor(Year),
    BCR = factor(BCR),
    Stratum = factor(Stratum),
    RouteTypeID = factor(RouteTypeID)
  )




route_characteristic_coverage <- route_analysis_data %>%
  summarise(
    cleaned_surveys = n(),
    surveys_with_coordinates = sum(
      complete.cases(Latitude, Longitude)
    ),
    physical_routes = n_distinct(route_key)
  )




route_characteristic_coverage
```

```
##   cleaned_surveys surveys_with_coordinates physical_routes
## 1           63815                    63815            3906
```




## Original and logged bird-count distributions





``` r
bird_count_scale_data <- bind_rows(
  route_analysis_data %>%
    transmute(
      scale = "Original bird count",
      value = birds
    ),
  route_analysis_data %>%
    transmute(
      scale = "log(1 + bird count)",
      value = log_birds
    )
) %>%
  mutate(
    scale = factor(
      scale,
      levels = c(
        "Original bird count",
        "log(1 + bird count)"
      )
    )
  )




ggplot(bird_count_scale_data, aes(x = value, fill = scale)) +
  geom_histogram(
    bins = 35,
    color = "white",
    alpha = 0.85
  ) +
  facet_wrap(~ scale, scales = "free_x") +
  scale_fill_viridis_d(end = 0.85, guide = "none") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Bird Counts Before and After the Log Transformation",
    subtitle = "The log scale compresses the long right tail of route-level counts",
    x = NULL,
    y = "Number of Route Surveys"
  ) +
  theme_minimal(base_size = 12)
```

![plot of chunk logged-bird-count-eda](figures/logged-bird-count-eda-1.png)




## Logged bird counts by region

This box plot provides geographic context. Differences between regions may
reflect habitat, climate, development, and bird-community composition; they
should not be interpreted as effects caused by region labels.





``` r
region_colors <- c(
  "Northeast" = "#440154",
  "Midwest" = "#31688E",
  "South" = "#35B779",
  "West" = "#FDE725"
)




ggplot(
  route_analysis_data %>% filter(!is.na(region)),
  aes(x = region, y = log_birds, fill = region)
) +
  geom_boxplot(
    width = 0.68,
    alpha = 0.85,
    outlier.alpha = 0.08
  ) +
  scale_fill_manual(values = region_colors, guide = "none") +
  labs(
    title = "Logged Bird Counts by U.S. Region",
    subtitle = "Each observation is one cleaned route survey from 1998 onward",
    x = "U.S. Region",
    y = "log(1 + Bird Count)"
  ) +
  theme_minimal(base_size = 12)
```

![plot of chunk logged-birds-region-boxplot](figures/logged-birds-region-boxplot-1.png)




## Which measured variables are most important?

The expanded random forest adds the route characteristics available locally.
`RouteDataID` is deliberately excluded: treating nearly every survey ID as a
factor would create thousands of categories and would mostly memorize the
sample. State is also omitted from this model so that region, coordinates,
`BCR`, and ecological stratum can represent geographic context more directly.





``` r
expanded_rf_data <- route_analysis_data %>%
  filter(
    complete.cases(
      log_birds,
      log_vehicles,
      noisy_stops,
      start_temp_f,
      Latitude,
      Longitude,
      BCR,
      Stratum,
      RouteTypeID,
      region,
      Year
    )
  ) %>%
  select(
    log_birds,
    log_vehicles,
    noisy_stops,
    start_temp_f,
    Latitude,
    Longitude,
    BCR,
    Stratum,
    RouteTypeID,
    region,
    Year
  )




set.seed(42)
expanded_rf_fit <- ranger(
  log_birds ~ log_vehicles + noisy_stops + start_temp_f +
    Latitude + Longitude + BCR + Stratum +
    RouteTypeID + region + Year,
  data = expanded_rf_data,
  num.trees = 500,
  importance = "permutation",
  seed = 42
)




expanded_importance_df <- tibble::enframe(
  ranger::importance(expanded_rf_fit),
  name = "variable",
  value = "importance"
) %>%
  arrange(importance)




expanded_importance_df
```

```
## # A tibble: 10 × 2
##    variable     importance
##    <chr>             <dbl>
##  1 RouteTypeID    0.000375
##  2 noisy_stops    0.0151  
##  3 Year           0.0250  
##  4 start_temp_f   0.0259  
##  5 log_vehicles   0.0634  
##  6 region         0.0695  
##  7 BCR            0.127   
##  8 Stratum        0.174   
##  9 Latitude       0.176   
## 10 Longitude      0.214
```

``` r
ggplot(
  expanded_importance_df,
  aes(
    x = reorder(variable, importance),
    y = importance,
    fill = importance
  )
) +
  geom_col() +
  coord_flip() +
  scale_fill_viridis_c(guide = "none") +
  labs(
    title = "Expanded Random Forest Variable Importance",
    subtitle = "Outcome: log(1 + bird count); route ID is not included",
    x = NULL,
    y = "Permutation Importance"
  ) +
  theme_minimal(base_size = 12)
```

![plot of chunk expanded-route-random-forest](figures/expanded-route-random-forest-1.png)




## Within-route vehicle effect using demeaning

Adding a factor for every route would require thousands of coefficients.
Instead, the data are demeaned within each physical route. Every value becomes
its deviation from that route's own long-run average. This removes all
unchanging route characteristics—including state, region, average habitat,
and fixed geography—without estimating a separate route coefficient.

The resulting vehicle coefficient answers:

> In years when a given route has more vehicles than usual, does that same
> route also have a different logged bird count than usual?





``` r
within_route_data <- route_analysis_data %>%
  filter(
    complete.cases(
      log_birds,
      vehicles,
      noisy_stops,
      start_temp_f,
      Year,
      route_key
    )
  ) %>%
  group_by(route_key) %>%
  filter(n() >= 2) %>%
  mutate(
    log_birds_deviation = log_birds - mean(log_birds),
    vehicles_deviation = vehicles - mean(vehicles),
    noisy_stops_deviation = noisy_stops - mean(noisy_stops),
    temperature_deviation = start_temp_f - mean(start_temp_f)
  ) %>%
  ungroup()




route_demeaned_model <- lm(
  log_birds_deviation ~ vehicles_deviation +
    noisy_stops_deviation + temperature_deviation +
    Year,
  data = within_route_data
)




route_demeaned_vehicle_result <- broom::tidy(
  route_demeaned_model,
  conf.int = TRUE
) %>%
  filter(term == "vehicles_deviation") %>%
  mutate(
    approximate_percent_change_per_vehicle =
      100 * (exp(estimate) - 1)
  )




route_demeaned_vehicle_result
```

```
## # A tibble: 1 × 8
##   term                estimate std.error statistic    p.value conf.low conf.high
##   <chr>                  <dbl>     <dbl>     <dbl>      <dbl>    <dbl>     <dbl>
## 1 vehicles_deviation 0.0000973 0.0000198      4.91    9.03e-7  5.85e-5  0.000136
## # ℹ 1 more variable: approximate_percent_change_per_vehicle <dbl>
```

``` r
vehicle_deviation_limits <- quantile(
  within_route_data$vehicles_deviation,
  c(0.01, 0.99)
)




ggplot(
  within_route_data,
  aes(
    x = vehicles_deviation,
    y = log_birds_deviation
  )
) +
  geom_point(
    color = "#31688E",
    alpha = 0.06,
    size = 0.7
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    color = "#35B779",
    fill = "#FDE725",
    linewidth = 1,
    se = TRUE
  ) +
  coord_cartesian(xlim = vehicle_deviation_limits) +
  labs(
    title = "Within-Route Vehicle Effect on Logged Bird Counts",
    subtitle = paste0(
      "Both axes are deviations from each physical route's own average; ",
      "the model also controls for noise, temperature, and year"
    ),
    x = "Vehicles Above or Below the Route's Average",
    y = "Logged Bird Count Above or Below the Route's Average",
    caption = paste0(
      "Route demeaning removes fixed state and route differences. ",
      "The relationship remains observational, not causal."
    )
  ) +
  theme_minimal(base_size = 12)
```

![plot of chunk demeaned-within-route-model](figures/demeaned-within-route-model-1.png)




## Census location characteristics: required next data merge

The local files contain route coordinates and ecological characteristics, but
they do **not** contain Census tract identifiers or Census demographic
variables. `StateNum` alone is too broad for a route-level Census merge.
A valid extension should:

1. Spatially match each route's latitude and longitude to a Census tract or
   county GEOID.
2. Download ACS characteristics for that GEOID, such as population density,
   median household income, urbanization, commuting patterns, and vehicle
   availability.
3. Join those characteristics to `route_analysis_data` by GEOID.
4. Refit the expanded random forest and within-route model.

No Census values are generated or imputed here because no Census dataset is
currently present in the local `datasets` folder. The following table is the
merge-ready route-location crosswalk that a tract or county file would use.





``` r
census_merge_ready_routes <- route_characteristics %>%
  transmute(
    StateNum,
    Route,
    RouteName,
    Latitude,
    Longitude,
    BCR,
    Stratum
  )




head(census_merge_ready_routes, 10)
```

```
##    StateNum Route       RouteName Latitude Longitude BCR Stratum
## 1         2     1      ST FLORIAN 34.87326 -87.60422  27      14
## 2         2     2       HILLSBORO 34.63867 -87.19129  24      14
## 3         2     3        FLORENCE 34.80000 -87.73333  24      14
## 4         2     4           TRADE 34.02979 -87.05924  28      13
## 5         2     5         SUMMITT 34.20167 -86.49341  28      13
## 6         2     6 VALHERMOSO SPGS 34.50129 -86.68555  24      14
## 7         2     7           SWAIM 34.86804 -86.20304  24      14
## 8         2     8      PINE GROVE 34.02781 -85.71104  28      13
## 9         2     9          DAWSON 34.30395 -85.92676  28      13
## 10        2    10     MILLERVILLE 33.19135 -85.92584  29      11
```




## Predictive model comparison

The comparison below refits each model using the same `log(1 + bird count)`
outcome and the same complete observations. Entire physical routes, rather
than individual survey-years, are assigned to either training or testing so
information from one route cannot appear in both sets.





``` r
model_comparison_data <- route_analysis_data %>%
  filter(
    complete.cases(
      log_birds,
      log_vehicles,
      noisy_stops,
      start_temp_f,
      Latitude,
      Longitude,
      BCR,
      Stratum,
      RouteTypeID,
      region,
      Year,
      route_key
    )
  )




set.seed(2024)
comparison_routes <- unique(model_comparison_data$route_key)
training_routes <- sample(
  comparison_routes,
  size = floor(0.80 * length(comparison_routes))
)




comparison_train <- model_comparison_data %>%
  filter(route_key %in% training_routes)




comparison_test <- model_comparison_data %>%
  filter(!route_key %in% training_routes)




baseline_prediction <- rep(
  mean(comparison_train$log_birds),
  nrow(comparison_test)
)




automotive_linear_model <- lm(
  log_birds ~ log_vehicles + noisy_stops +
    start_temp_f + Year,
  data = comparison_train
)




geographic_linear_model <- lm(
  log_birds ~ log_vehicles + noisy_stops +
    start_temp_f + Latitude + Longitude +
    BCR + Stratum + RouteTypeID + region + Year,
  data = comparison_train
)




regional_interaction_comparison_model <- lm(
  log_birds ~ log_vehicles * region + noisy_stops +
    start_temp_f + Latitude + Longitude +
    BCR + Stratum + RouteTypeID + Year,
  data = comparison_train
)




set.seed(2024)
comparison_random_forest <- ranger(
  log_birds ~ log_vehicles + noisy_stops +
    start_temp_f + Latitude + Longitude +
    BCR + Stratum + RouteTypeID + region + Year,
  data = comparison_train,
  num.trees = 300,
  seed = 2024
)




comparison_predictions <- list(
  "Mean-only baseline" = baseline_prediction,
  "Automotive linear model" = predict(
    automotive_linear_model,
    newdata = comparison_test
  ),
  "Geographic linear model" = predict(
    geographic_linear_model,
    newdata = comparison_test
  ),
  "Vehicle-by-region linear model" = predict(
    regional_interaction_comparison_model,
    newdata = comparison_test
  ),
  "Geographic random forest" = predict(
    comparison_random_forest,
    data = comparison_test
  )$predictions
)




comparison_metrics <- function(model_name, predicted_values) {
  actual_values <- comparison_test$log_birds

  tibble(
    Model = model_name,
    Test_routes = n_distinct(comparison_test$route_key),
    Test_surveys = length(actual_values),
    RMSE = sqrt(mean((actual_values - predicted_values)^2)),
    MAE = mean(abs(actual_values - predicted_values)),
    R_squared = 1 -
      sum((actual_values - predicted_values)^2) /
      sum((actual_values - mean(actual_values))^2)
  )
}




model_comparison_results <- purrr::imap_dfr(
  comparison_predictions,
  ~ comparison_metrics(.y, .x)
) %>%
  arrange(RMSE)




model_comparison_results
```

```
## # A tibble: 5 × 6
##   Model                          Test_routes Test_surveys  RMSE   MAE R_squared
##   <chr>                                <int>        <int> <dbl> <dbl>     <dbl>
## 1 Geographic random forest               782        12514 0.376 0.286   0.445  
## 2 Vehicle-by-region linear model         782        12514 0.389 0.295   0.404  
## 3 Geographic linear model                782        12514 0.390 0.295   0.404  
## 4 Automotive linear model                782        12514 0.487 0.367   0.0688 
## 5 Mean-only baseline                     782        12514 0.505 0.382  -0.00142
```

``` r
ggplot(
  model_comparison_results,
  aes(
    x = reorder(Model, R_squared),
    y = R_squared,
    fill = R_squared
  )
) +
  geom_col(width = 0.72) +
  coord_flip() +
  geom_text(
    aes(label = sprintf("%.3f", R_squared)),
    hjust = -0.12,
    size = 3.8
  ) +
  scale_fill_viridis_c(guide = "none") +
  scale_y_continuous(
    limits = c(
      min(0, min(model_comparison_results$R_squared)),
      max(model_comparison_results$R_squared) * 1.12
    )
  ) +
  labs(
    title = "Held-Out Model Comparison",
    subtitle = paste0(
      "Outcome: log(1 + bird count); ",
      "all surveys from each physical route remain in one split"
    ),
    x = NULL,
    y = expression("Test " * R^2),
    caption = paste0(
      "Higher R-squared and lower RMSE/MAE indicate better prediction ",
      "on routes not used to fit the model."
    )
  ) +
  theme_minimal(base_size = 12)
```

![plot of chunk comparable-model-test](figures/comparable-model-test-1.png)



# Additional Analyses from the New Code

## Average vehicle and noise activity by year





``` r
annual_car_eda <- bird_data_clean %>%
  group_by(Year) %>%
  summarise(
    surveys = n(),
    mean_cars_per_survey = mean(vehicles),
    sd_cars_per_survey = sd(vehicles),
    se_cars_per_survey = sd_cars_per_survey / sqrt(surveys),
    t_critical = qt(0.975, df = pmax(surveys - 1, 1)),
    ci_low = mean_cars_per_survey -
      t_critical * se_cars_per_survey,
    ci_high = mean_cars_per_survey +
      t_critical * se_cars_per_survey,
    .groups = "drop"
  )




ggplot(
  annual_car_eda,
  aes(x = Year, y = mean_cars_per_survey)
) +
  geom_ribbon(
    aes(ymin = ci_low, ymax = ci_high),
    fill = "#56B4E9",
    alpha = 0.25
  ) +
  geom_line(color = "#0072B2", linewidth = 1) +
  geom_point(color = "#0072B2", size = 2) +
  scale_x_continuous(
    breaks = scales::breaks_pretty(n = 12)
  ) +
  labs(
    title = "Average Number of Vehicles per Survey by Year",
    subtitle = "Points are annual means; shading is the 95% confidence interval",
    x = "Year",
    y = "Mean Vehicles per Route Survey",
    caption = paste0(
      "Each survey is one RouteDataID; vehicles are summed ",
      "across its 50 stops."
    )
  ) +
  theme_minimal(base_size = 12)
```

![plot of chunk annual-vehicle-activity](figures/annual-vehicle-activity-1.png)

``` r
annual_car_eda
```

```
## # A tibble: 26 × 8
##     Year surveys mean_cars_per_survey sd_cars_per_survey se_cars_per_survey
##    <int>   <int>                <dbl>              <dbl>              <dbl>
##  1  1998    2149                 55.9              107.                2.30
##  2  1999    2213                 59.5              150.                3.19
##  3  2000    2257                 55.2              115.                2.42
##  4  2001    2398                 53.3              113.                2.30
##  5  2002    2324                 52.6              114.                2.37
##  6  2003    2424                 54.8              113.                2.30
##  7  2004    2441                 51.8              109.                2.21
##  8  2005    2495                 53.4              114.                2.27
##  9  2006    2468                 53.5               95.5               1.92
## 10  2007    2495                 53.8               87.9               1.76
## # ℹ 16 more rows
## # ℹ 3 more variables: t_critical <dbl>, ci_low <dbl>, ci_high <dbl>
```





``` r
annual_noise_eda <- bird_data_clean %>%
  group_by(Year) %>%
  summarise(
    surveys = n(),
    mean_noise_per_survey = mean(noisy_stops),
    sd_noise_per_survey = sd(noisy_stops),
    se_noise_per_survey = sd_noise_per_survey / sqrt(surveys),
    t_critical = qt(0.975, df = pmax(surveys - 1, 1)),
    ci_low = mean_noise_per_survey -
      t_critical * se_noise_per_survey,
    ci_high = mean_noise_per_survey +
      t_critical * se_noise_per_survey,
    .groups = "drop"
  )




ggplot(
  annual_noise_eda,
  aes(x = Year, y = mean_noise_per_survey)
) +
  geom_ribbon(
    aes(ymin = ci_low, ymax = ci_high),
    fill = "#E69F00",
    alpha = 0.25
  ) +
  geom_line(color = "#D55E00", linewidth = 1) +
  geom_point(color = "#D55E00", size = 2) +
  scale_x_continuous(
    breaks = scales::breaks_pretty(n = 12)
  ) +
  labs(
    title = "Average Number of Noisy Stops per Survey by Year",
    subtitle = "Points are annual means; shading is the 95% confidence interval",
    x = "Year",
    y = "Mean Noisy Stops per Route Survey",
    caption = paste0(
      "Each survey is one RouteDataID; noise is the number ",
      "of its 50 stops marked as noisy."
    )
  ) +
  theme_minimal(base_size = 12)
```

![plot of chunk annual-noise-activity](figures/annual-noise-activity-1.png)

``` r
annual_noise_eda
```

```
## # A tibble: 26 × 8
##     Year surveys mean_noise_per_survey sd_noise_per_survey se_noise_per_survey
##    <int>   <int>                 <dbl>               <dbl>               <dbl>
##  1  1998    2149                  2.09                4.08              0.0880
##  2  1999    2213                  2.28                3.94              0.0837
##  3  2000    2257                  2.28                4.01              0.0845
##  4  2001    2398                  2.22                3.83              0.0781
##  5  2002    2324                  2.39                4.26              0.0883
##  6  2003    2424                  2.53                4.21              0.0855
##  7  2004    2441                  2.22                4.10              0.0830
##  8  2005    2495                  2.35                3.98              0.0797
##  9  2006    2468                  2.40                4.16              0.0837
## 10  2007    2495                  2.34                3.93              0.0787
## # ℹ 16 more rows
## # ℹ 3 more variables: t_critical <dbl>, ci_low <dbl>, ci_high <dbl>
```




## Adjusted noise effect from the mixed-effects model

This plot uses the mixed-effects model already fitted above. Vehicles and
temperature are held at their medians, while the state and year random effects
are set to zero. The line therefore represents the model's population-level
noise relationship for a typical state and year.





``` r
mixed_model_data <- model.frame(fit_mixed)




mixed_noise_predictions <- tibble(
  noisy_stops = seq(
    quantile(mixed_model_data$noisy_stops, 0.01),
    quantile(mixed_model_data$noisy_stops, 0.99),
    length.out = 200
  ),
  vehicles = median(mixed_model_data$vehicles),
  start_temp_f = median(mixed_model_data$start_temp_f),
  state_name = mixed_model_data$state_name[1],
  Year = mixed_model_data$Year[1]
)




fixed_effect_terms <- delete.response(
  terms(
    birds ~ vehicles + noisy_stops + start_temp_f
  )
)




fixed_effect_matrix <- model.matrix(
  fixed_effect_terms,
  data = mixed_noise_predictions
)




fixed_effect_matrix <- fixed_effect_matrix[
  ,
  names(lme4::fixef(fit_mixed)),
  drop = FALSE
]




fixed_effect_covariance <- as.matrix(vcov(fit_mixed))




mixed_noise_predictions <- mixed_noise_predictions %>%
  mutate(
    predicted_birds = as.numeric(
      fixed_effect_matrix %*% lme4::fixef(fit_mixed)
    ),
    prediction_se = sqrt(
      rowSums(
        (fixed_effect_matrix %*% fixed_effect_covariance) *
          fixed_effect_matrix
      )
    ),
    conf_low = predicted_birds - 1.96 * prediction_se,
    conf_high = predicted_birds + 1.96 * prediction_se
  )




ggplot(
  mixed_noise_predictions,
  aes(x = noisy_stops, y = predicted_birds)
) +
  geom_ribbon(
    aes(ymin = conf_low, ymax = conf_high),
    fill = "#56B4E9",
    alpha = 0.25
  ) +
  geom_line(color = "#0072B2", linewidth = 1.2) +
  labs(
    title = "Adjusted Noise Effect from the Mixed-Effects Model",
    subtitle = paste0(
      "Vehicles and temperature held at their medians; ",
      "state and year represented by random intercepts"
    ),
    x = "Number of Noisy Stops",
    y = "Predicted Birds per Route",
    caption = "Blue ribbon: 95% confidence interval for the fixed-effect mean"
  ) +
  theme_minimal(base_size = 12)
```

![plot of chunk current-mixed-effects-noise-plot](figures/current-mixed-effects-noise-plot-1.png)




## Adjusted effects from the negative-binomial model

The three curves below use the negative-binomial model already fitted in this
report. Each curve changes one predictor while holding the other continuous
predictors at their medians and holding state and year at their most common
observed values.





``` r
nb_model_data <- bird_data_clean %>%
  filter(
    complete.cases(
      birds,
      vehicles,
      noisy_stops,
      start_temp_f,
      state_name,
      Year
    )
  )




nb_reference_state <- names(
  sort(table(nb_model_data$state_name), decreasing = TRUE)
)[1]




nb_reference_year <- as.numeric(
  names(sort(table(nb_model_data$Year), decreasing = TRUE))[1]
)




nb_reference_values <- nb_model_data %>%
  summarise(
    vehicles = median(vehicles),
    noisy_stops = median(noisy_stops),
    start_temp_f = median(start_temp_f)
  )




make_nb_curve <- function(variable, panel_label) {
  variable_range <- quantile(
    nb_model_data[[variable]],
    c(0.02, 0.98)
  )

  variable_values <- seq(
    variable_range[1],
    variable_range[2],
    length.out = 100
  )

  if (variable == "noisy_stops") {
    variable_values <- unique(round(variable_values))
  }

  prediction_data <- tibble(
    vehicles = nb_reference_values$vehicles,
    noisy_stops = nb_reference_values$noisy_stops,
    start_temp_f = nb_reference_values$start_temp_f,
    state_name = nb_reference_state,
    Year = nb_reference_year
  ) %>%
    slice(rep(1, length(variable_values)))

  prediction_data[[variable]] <- variable_values

  prediction_data %>%
    mutate(
      focal_value = variable_values,
      predicted_birds = as.numeric(
        predict(
          fit_nb,
          newdata = prediction_data,
          type = "response"
        )
      ),
      Panel = panel_label
    ) %>%
    select(Panel, focal_value, predicted_birds)
}




nb_effect_curves <- bind_rows(
  make_nb_curve("vehicles", "Vehicles"),
  make_nb_curve("noisy_stops", "Noisy stops"),
  make_nb_curve("start_temp_f", "Start temperature")
)




ggplot(
  nb_effect_curves,
  aes(x = focal_value, y = predicted_birds)
) +
  geom_line(color = "#0072B2", linewidth = 1.2) +
  facet_wrap(~ Panel, scales = "free_x") +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "Adjusted Negative-Binomial Predictor Effects",
    subtitle = paste0(
      "Other predictors held at typical values; reference state: ",
      nb_reference_state,
      ", reference year: ",
      nb_reference_year
    ),
    x = NULL,
    y = "Predicted Birds per Route",
    caption = "Curves show modeled associations, not causal effects."
  ) +
  theme_minimal(base_size = 12)
```

![plot of chunk current-negative-binomial-effect-plots](figures/current-negative-binomial-effect-plots-1.png)




## Bird Conservation Regions in the United States

The BCR polygons supplied in the local geodatabase cover North America. The
map below intersects those polygons with U.S. state boundaries so Canadian
and Mexican portions are excluded. Because the BBS road-based dataset used in
this project does not include Hawaii, this display focuses on the contiguous
United States.





``` r
if (!requireNamespace("sf", quietly = TRUE)) {
  stop("The sf package is required to read and map the BCR geodatabase.")
}




bcr_zip_files <- list.files(
  "datasets",
  pattern = "^BCR.*\\.zip$",
  full.names = TRUE
)




if (length(bcr_zip_files) != 1) {
  stop(
    "Expected exactly one BCR ZIP file in datasets, but found ",
    length(bcr_zip_files),
    "."
  )
}




# Find the File Geodatabase directory stored inside the ZIP archive.
bcr_archive_contents <- utils::unzip(
  bcr_zip_files,
  list = TRUE
)$Name




bcr_gdb_directory <- unique(
  sub(
    "/.*$",
    "",
    grep(
      "^[^/]+\\.gdb/",
      bcr_archive_contents,
      value = TRUE
    )
  )
)




if (length(bcr_gdb_directory) != 1) {
  stop("Could not identify one File Geodatabase inside the BCR ZIP file.")
}




# GDAL's /vsizip/ path reads the geodatabase without extracting another copy.
bcr_data_source <- paste0(
  "/vsizip/",
  normalizePath(bcr_zip_files),
  "/",
  bcr_gdb_directory
)




bcr_north_america <- sf::st_read(
  bcr_data_source,
  layer = "BCR_Terrestrial_Master",
  quiet = TRUE
)




# maps::map("state") supplies the contiguous U.S. state polygons. Transforming
# both layers to the same Albers projection makes clipping and plotting stable.
us_state_boundaries <- sf::st_as_sf(
  maps::map(
    "state",
    fill = TRUE,
    plot = FALSE
  )
) %>%
  sf::st_transform(5070) %>%
  sf::st_make_valid()




previous_s2_setting <- sf::sf_use_s2()
sf::sf_use_s2(FALSE)




contiguous_us_outline <- sf::st_union(us_state_boundaries)




bcr_us_candidates <- bcr_north_america %>%
  sf::st_transform(5070) %>%
  sf::st_crop(sf::st_bbox(contiguous_us_outline)) %>%
  sf::st_make_valid()




bcr_us_regions <- suppressWarnings(
  sf::st_intersection(
    bcr_us_candidates,
    contiguous_us_outline
  )
) %>%
  group_by(bcr_label, bcr_label_name) %>%
  summarise(.groups = "drop") %>%
  arrange(readr::parse_number(bcr_label)) %>%
  mutate(
    bcr_label = factor(
      bcr_label,
      levels = unique(bcr_label)
    )
  )




sf::sf_use_s2(previous_s2_setting)




bcr_label_locations <- suppressWarnings(
  sf::st_point_on_surface(bcr_us_regions)
)




ggplot() +
  geom_sf(
    data = bcr_us_regions,
    aes(fill = bcr_label),
    color = "white",
    linewidth = 0.3
  ) +
  geom_sf(
    data = us_state_boundaries,
    fill = NA,
    color = "gray30",
    linewidth = 0.22
  ) +
  geom_sf_text(
    data = bcr_label_locations,
    aes(label = bcr_label),
    color = "black",
    size = 3
  ) +
  scale_fill_viridis_d(
    option = "C",
    guide = "none"
  ) +
  labs(
    title = "Bird Conservation Regions of the Contiguous United States",
    subtitle = "White boundaries and labels identify the Bird Conservation Regions",
    caption = paste0(
      "BCR polygons are clipped to U.S. state boundaries; ",
      "numbers correspond to the lookup table below."
    )
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    panel.background = element_rect(
      fill = "white",
      color = NA
    ),
    plot.title = element_text(face = "bold")
  )
```

![plot of chunk us-bird-conservation-region-map](figures/us-bird-conservation-region-map-1.png)

``` r
bcr_us_lookup <- bcr_us_regions %>%
  sf::st_drop_geometry() %>%
  transmute(
    BCR = as.character(bcr_label),
    Bird_Conservation_Region = bcr_label_name
  )




bcr_us_lookup
```

```
## # A tibble: 32 × 2
##    BCR   Bird_Conservation_Region              
##    <chr> <chr>                                 
##  1 5     Northern Pacific Rainforest           
##  2 6S    Boreal Plains                         
##  3 9     Great Basin                           
##  4 10    Northern Rockies                      
##  5 11    Prairie Potholes                      
##  6 12    Boreal Hardwood Transition            
##  7 13    Lower Great lakes / St. Lawrence Plain
##  8 14    Atlantic Northern Forest              
##  9 15    Sierra Nevada                         
## 10 16    Southern Rockies/Colorado Plateau     
## # ℹ 22 more rows
```




## Bird Counts, Noise, and Their Relationship by BCR

The BBS data contain observed bird counts rather than complete estimates of
the true bird population. The map below therefore summarizes mean observed
birds per route survey. The accompanying model tests whether the association
between noisy stops and observed birds differs among BCRs.










``` r
bcr_map_labels <- as.character(bcr_us_regions$bcr_label)








bcr_analysis_data <- route_analysis_data %>%
 mutate(
   bcr_label = as.character(BCR)
 ) %>%
 filter(
   bcr_label %in% bcr_map_labels,
   complete.cases(
     birds,
     log_birds,
     vehicles,
     log_vehicles,
     noisy_stops,
     start_temp_f,
     Year
   )
 ) %>%
 mutate(
   BCR = droplevels(factor(bcr_label)),
   Year = droplevels(factor(Year))
 )








# The additive model permits different baseline bird counts among BCRs.
bcr_additive_model <- lm(
 log_birds ~ noisy_stops + log_vehicles +
   start_temp_f + BCR + Year,
 data = bcr_analysis_data
)








# The interaction model also permits a different noise slope in each BCR.
bcr_noise_interaction_model <- lm(
 log_birds ~ noisy_stops * BCR + log_vehicles +
   start_temp_f + Year,
 data = bcr_analysis_data
)








bcr_noise_interaction_test <- anova(
 bcr_additive_model,
 bcr_noise_interaction_model
)








bcr_noise_interaction_test
```

```
## Analysis of Variance Table
## 
## Model 1: log_birds ~ noisy_stops + log_vehicles + start_temp_f + BCR + 
##     Year
## Model 2: log_birds ~ noisy_stops * BCR + log_vehicles + start_temp_f + 
##     Year
##   Res.Df   RSS Df Sum of Sq      F    Pr(>F)    
## 1  62347 10335                                  
## 2  62318 10303 29    31.994 6.6727 < 2.2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

``` r
bcr_summary_metrics <- bcr_analysis_data %>%
 group_by(bcr_label) %>%
 summarise(
   route_surveys = n(),
   physical_routes = n_distinct(route_key),
   mean_bird_count = mean(birds),
   mean_noisy_stops = mean(noisy_stops),
   noise_bird_correlation = if (
     sd(noisy_stops) > 0 &&
       sd(birds) > 0
   ) {
     cor(
       noisy_stops,
       birds,
       method = "spearman"
     )
   } else {
     NA_real_
   },
   .groups = "drop"
 )








bcr_summary_metrics
```

```
## # A tibble: 30 × 6
##    bcr_label route_surveys physical_routes mean_bird_count mean_noisy_stops
##    <chr>             <int>           <int>           <dbl>            <dbl>
##  1 10                 3168             212            478.             3.37
##  2 11                 1658             116            848.             1.65
##  3 12                 2103             121            609.             1.61
##  4 13                 1206              74            810.             2.27
##  5 14                 2103             138            498.             3.64
##  6 15                  633              37            491.             3.13
##  7 16                 3868             220            412.             2.45
##  8 17                 1743             131            704.             1.42
##  9 18                 2237             130            655.             1.64
## 10 19                 1812             121            744.             1.66
## # ℹ 20 more rows
## # ℹ 1 more variable: noise_bird_correlation <dbl>
```

``` r
bcr_us_metrics <- bcr_us_regions %>%
 mutate(
   bcr_label = as.character(bcr_label)
 ) %>%
 left_join(
   bcr_summary_metrics,
   by = "bcr_label"
 )








bcr_metric_label_locations <- suppressWarnings(
 sf::st_point_on_surface(bcr_us_metrics)
)
```



``` r
ggplot() +
 geom_sf(
   data = bcr_us_metrics,
   aes(fill = mean_bird_count),
   color = "white",
   linewidth = 0.3
 ) +
 geom_sf(
   data = us_state_boundaries,
   fill = NA,
   color = "gray30",
   linewidth = 0.22
 ) +
 geom_sf_text(
   data = bcr_metric_label_locations,
   aes(label = bcr_label),
   color = "black",
   size = 3
 ) +
 scale_fill_viridis_c(
   option = "D",
   direction = -1,
   na.value = "gray85",
   name = "Mean birds\nper survey",
   labels = scales::comma
 ) +
 labs(
   title = "Mean Observed Bird Count by Bird Conservation Region",
   subtitle = "Average cleaned route-survey bird count from 1998 onward",
   caption = paste0(
     "Gray indicates a BCR without matched route surveys. ",
     "This map shows observed counts, not causal effects or complete populations."
   )
 ) +
 theme_void() +
 theme(
   plot.background = element_rect(fill = "white", color = NA),
   panel.background = element_rect(fill = "white", color = NA),
   plot.title = element_text(face = "bold"),
   legend.position = "right"
 )
```

![plot of chunk bcr-bird-count-heat-map](figures/bcr-bird-count-heat-map-1.png)
























## Relationship Between BCR Region and Bird Count

BCR is categorical, so its region number should not be correlated with bird
count as though BCR 20 were twice BCR 10. The correlation ratio below measures
how strongly differences among BCRs are associated with log bird counts
overall. The per-region values compare surveys inside each BCR with surveys in
all other BCRs.





``` r
# One-way model for the overall association between BCR and bird count.
bcr_bird_region_model <- lm(
  log_birds ~ BCR,
  data = bcr_analysis_data
)




bcr_region_anova <- anova(bcr_bird_region_model)




# Eta-squared is the proportion of log-count variation associated with BCR.
# Eta is the corresponding correlation ratio.
bcr_eta_squared <- bcr_region_anova["BCR", "Sum Sq"] /
  sum(bcr_region_anova[, "Sum Sq"])
bcr_eta <- sqrt(bcr_eta_squared)




bcr_overall_association <- tibble(
  measure = c(
    "Correlation ratio (eta)",
    "Variation associated with BCR (eta-squared)",
    "ANOVA p-value"
  ),
  value = c(
    bcr_eta,
    bcr_eta_squared,
    bcr_region_anova["BCR", "Pr(>F)"]
  )
)




bcr_overall_association
```

```
## # A tibble: 3 × 2
##   measure                                     value
##   <chr>                                       <dbl>
## 1 Correlation ratio (eta)                     0.520
## 2 Variation associated with BCR (eta-squared) 0.271
## 3 ANOVA p-value                               0
```

``` r
# Point-biserial correlation for each BCR versus all other BCRs.
bcr_bird_region_correlations <- lapply(
  levels(bcr_analysis_data$BCR),
  function(current_bcr) {
    in_current_bcr <- as.numeric(
      bcr_analysis_data$BCR == current_bcr
    )
    correlation_test <- cor.test(
      in_current_bcr,
      bcr_analysis_data$log_birds,
      method = "pearson"
    )

    tibble(
      bcr_label = current_bcr,
      route_surveys = sum(in_current_bcr),
      mean_bird_count = mean(
        bcr_analysis_data$birds[in_current_bcr == 1]
      ),
      region_bird_correlation = unname(correlation_test$estimate),
      p_value = correlation_test$p.value
    )
  }
) %>%
  bind_rows() %>%
  left_join(
    bcr_us_lookup,
    by = c("bcr_label" = "BCR")
  ) %>%
  mutate(
    bcr_display = paste0(
      "BCR ",
      bcr_label,
      " — ",
      Bird_Conservation_Region
    )
  ) %>%
  arrange(desc(region_bird_correlation))




bcr_bird_region_correlations
```

```
## # A tibble: 30 × 7
##    bcr_label route_surveys mean_bird_count region_bird_correlation   p_value
##    <chr>             <dbl>           <dbl>                   <dbl>     <dbl>
##  1 22                 4475            855.                  0.187  0        
##  2 23                 2659            868.                  0.147  1.75e-297
##  3 11                 1658            848.                  0.108  2.01e-161
##  4 24                 2763            765.                  0.0948 1.37e-124
##  5 26                  935            847.                  0.0792 2.67e- 87
##  6 13                 1206            810.                  0.0778 2.73e- 84
##  7 37                  492            919.                  0.0726 9.62e- 74
##  8 30                 2102            736.                  0.0642 4.64e- 58
##  9 19                 1812            744.                  0.0559 1.96e- 44
## 10 32                 1137            756.                  0.0477 8.34e- 33
## # ℹ 20 more rows
## # ℹ 2 more variables: Bird_Conservation_Region <chr>, bcr_display <chr>
```





``` r
ggplot(
  bcr_bird_region_correlations,
  aes(
    x = region_bird_correlation,
    y = reorder(bcr_display, region_bird_correlation),
    color = region_bird_correlation
  )
) +
  geom_vline(
    xintercept = 0,
    color = "gray55",
    linetype = "dashed"
  ) +
  geom_segment(
    aes(
      x = 0,
      xend = region_bird_correlation,
      yend = reorder(bcr_display, region_bird_correlation)
    ),
    linewidth = 0.8
  ) +
  geom_point(size = 3) +
  scale_color_gradient2(
    low = "#3B4CC0",
    mid = "white",
    high = "#F4A259",
    midpoint = 0,
    name = "Correlation"
  ) +
  labs(
    title = "Association Between Each BCR and Observed Bird Count",
    subtitle = paste0(
      "Point-biserial correlation of BCR membership with log bird count; ",
      "each BCR is compared with all other BCRs"
    ),
    x = "Region–bird correlation",
    y = "Bird Conservation Region (BCR)",
    caption = paste0(
      "Positive values indicate higher counts relative to other BCRs; ",
      "negative values indicate lower counts. These are descriptive associations."
    )
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.y = element_blank(),
    legend.position = "right"
  )
```

![plot of chunk bcr-bird-region-correlation-plot](figures/bcr-bird-region-correlation-plot-1.png)





``` r
# Rescale the mean observed bird count so the lowest BCR equals 0 and the
# highest BCR equals 1. All other regions fall proportionally between them.
bcr_normalized_bird_map <- bcr_us_metrics %>%
  mutate(
    normalized_bird_count = scales::rescale(
      mean_bird_count,
      to = c(0, 1)
    )
  )




bcr_normalized_bird_labels <- suppressWarnings(
  sf::st_point_on_surface(bcr_normalized_bird_map)
)




ggplot() +
  geom_sf(
    data = bcr_normalized_bird_map,
    aes(fill = normalized_bird_count),
    color = "white",
    linewidth = 0.3
  ) +
  geom_sf(
    data = us_state_boundaries,
    fill = NA,
    color = "gray30",
    linewidth = 0.22
  ) +
  geom_sf_text(
    data = bcr_normalized_bird_labels,
    aes(label = bcr_label),
    color = "black",
    size = 3
  ) +
  scale_fill_viridis_c(
    option = "D",
    direction = -1,
    limits = c(0, 1),
    breaks = seq(0, 1, by = 0.25),
    na.value = "gray85",
    name = "Normalized mean\nbird count (0–1)"
  ) +
  labs(
    title = "Normalized Mean Observed Bird Count by Region",
    subtitle = paste0(
      "Mean bird count per route survey rescaled from 0 ",
      "(lowest BCR) to 1 (highest BCR)"
    ),
    caption = paste0(
      "The scale compares observed survey counts among BCRs; ",
      "it is not an estimate of each region's complete bird population."
    )
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )
```

![plot of chunk bcr-normalized-bird-count-map](figures/bcr-normalized-bird-count-map-1.png)
