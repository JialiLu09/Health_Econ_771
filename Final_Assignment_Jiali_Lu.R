library(tidyverse)
library(knitr)
library(scales)
library(fixest)
library(modelsummary)
library(did)
library(HonestDiD)

# Load Datasets 
hcris_data     <- read_tsv("/Users/jialilu/Downloads/HCRIS_Data.txt")
pos_data       <- read_tsv("/Users/jialilu/Downloads/pos-data-combined.txt")
expansion_data <- read_csv("/Users/jialilu/Downloads/KFF_medicaid_expansion_2019.csv")

# Standardize IDs 
st_crosswalk <- tibble(state_abb = state.abb, state_full = state.name) %>%
  add_row(state_abb = "DC", state_full = "District of Columbia")

hcris_clean <- hcris_clean %>%
  left_join(st_crosswalk, by = c("state" = "state_abb")) %>%
  mutate(state = ifelse(!is.na(state_full), state_full, state)) %>%
  select(-state_full) 

pos_clean <- pos_data %>%
  rename(provider_number = provider) %>%
  mutate(provider_number = str_pad(as.character(provider_number), 6, pad = "0"))

# The Three-Way Merge 

# Prepare the expansion data by defining the expansion_year
# Most early-adopter states implemented Medicaid expansion in 2014
# Clean Expansion Data
expansion_data_cleaned <- expansion_data %>%
  rename(state = State) %>%
  mutate(expansion_year = case_when(
    `Expansion Status` == "Adopted and Implemented" ~ 2014,
    TRUE ~ NA_real_
  ))

# Execute the Triple Join
final_analysis <- hcris_clean %>%
  # Join with POS (Hospital characteristics)
  left_join(pos_clean %>% select(provider_number, year, own_type, profit_status, category), 
            by = c("provider_number", "year")) %>%
  # Join with Policy (Medicaid Expansion)
  left_join(expansion_data_cleaned, by = "state") %>%
  # Construct Variables
  mutate(
    uncomp_share = uncomp_care / tot_charges,
    treated = ifelse(!is.na(expansion_year), 1, 0),
    post = ifelse(treated == 1 & year >= expansion_year, 1, 0)
  ) %>%
  filter(tot_charges > 0, uncomp_share >= 0 & uncomp_share <= 1)

final_analysis %>% 
  filter(!is.na(expansion_year)) %>% 
  select(state, expansion_year) %>% 
  distinct()


# Check Sample Size
final_analysis %>% 
  group_by(year, treated) %>% 
  tally() %>% 
  pivot_wider(names_from = treated, values_from = n, names_prefix = "Group_")



# Question 1
summary_stats_table <- final_analysis %>%
  filter(year >= 2003 & year <= 2019) %>%
  group_by(year) %>%
  summarize(
    # Total Revenue (using Net Patient Revenue as the standard measure)
    rev_mean = mean(net_pat_rev, na.rm = TRUE),
    rev_sd   = sd(net_pat_rev, na.rm = TRUE),
    rev_min  = min(net_pat_rev, na.rm = TRUE),
    rev_max  = max(net_pat_rev, na.rm = TRUE),
    
    # Uncompensated Care
    uc_mean  = mean(uncomp_care, na.rm = TRUE),
    uc_sd    = sd(uncomp_care, na.rm = TRUE),
    uc_min   = min(uncomp_care, na.rm = TRUE),
    uc_max   = max(uncomp_care, na.rm = TRUE)
  )

# Display the table 
kable(summary_stats_table, 
      digits = 0, 
      caption = "Summary Statistics: Hospital Revenue and Uncompensated Care (2003-2019)",
      col.names = c("Year", "Mean Rev", "SD Rev", "Min Rev", "Max Rev", 
                    "Mean UC", "SD UC", "Min UC", "Max UC"))

# Question 2
# Prepare data with the correct strings
ownership_plot_data <- final_analysis %>%
  filter(year >= 2003 & year <= 2019) %>%
  filter(profit_status %in% c("Non Profit", "For Profit")) %>% 
  group_by(year, profit_status) %>%
  summarize(mean_uc = mean(uncomp_care, na.rm = TRUE), .groups = "drop")

# Create the Figure
ggplot(ownership_plot_data, aes(x = year, y = mean_uc, color = profit_status)) +
  geom_line(linewidth = 1) +
  geom_point() +
  geom_vline(xintercept = 2013.5, linetype = "dashed", color = "red") +
  theme_minimal() +
  labs(
    title = "Mean Hospital Uncompensated Care by Ownership Type",
    subtitle = "2003-2019 (Red line indicates 2014 Medicaid Expansion)",
    x = "Year",
    y = "Mean Uncompensated Care ($)",
    color = "Ownership Type"
  ) +
  scale_y_continuous(labels = scales::comma)

# Question 3

# Update expansion data with specific cohort years
expansion_data_cleaned <- expansion_data %>%
  rename(state = State) %>%
  mutate(expansion_year = case_when(
    # 2014 Cohort (The majority)
    `Expansion Status` == "Adopted and Implemented" & 
      !state %in% c("Alaska", "Pennsylvania", "Indiana", "Louisiana", "Montana") ~ 2014,
    
    # 2015 Cohort
    state %in% c("Alaska", "Pennsylvania", "Indiana", "Montana") ~ 2015,
    
    # 2016 Cohort
    state == "Louisiana" ~ 2016,
    
    TRUE ~ NA_real_
  ))

# RE-MERGE 
final_analysis <- hcris_clean %>%
  left_join(pos_clean %>% select(provider_number, year, own_type, profit_status, category), 
            by = c("provider_number", "year")) %>%
  left_join(expansion_data_cleaned, by = "state") %>%
  mutate(
    uncomp_share = uncomp_care / tot_charges,
    treated = ifelse(!is.na(expansion_year), 1, 0),
    post = ifelse(treated == 1 & year >= expansion_year, 1, 0)
  ) %>%
  filter(tot_charges > 0, uncomp_share >= 0 & uncomp_share <= 1)

# Model 1: Full Sample 
# Includes everyone regardless of when they expanded
mod_full <- feols(uncomp_share ~ post | provider_number + year, data = final_analysis)

# Model 2: 2014 Cohort vs. Never Treated 
data_2014 <- final_analysis %>% 
  filter(expansion_year == 2014 | is.na(expansion_year))
mod_2014 <- feols(uncomp_share ~ post | provider_number + year, data = data_2014)

# Model 3 
data_2015 <- final_analysis %>% filter(expansion_year == 2015 | is.na(expansion_year))
mod_2015 <- feols(uncomp_share ~ post | provider_number + year, data = data_2015)

# Model 4 
data_2016 <- final_analysis %>% filter(expansion_year == 2016 | is.na(expansion_year))
mod_2016 <- feols(uncomp_share ~ post | provider_number + year, data = data_2016)

# View results
etable(mod_full, mod_2014, mod_2015, mod_2016)


# Question 4

# Prepare data for the Event Study
# Assign a placeholder value (-99) to Never-treated states so they act as the control group
es_data <- final_analysis %>%
  mutate(time_to_treat = ifelse(is.na(expansion_year), -99, year - expansion_year)) %>%
  # Focus on a window of 5 years before and after treatment, while keeping the control group (-99)
  filter((time_to_treat >= -5 & time_to_treat <= 5) | time_to_treat == -99)

# Estimate the Event Study for the Full Sample
# The 'ref' argument excludes both the baseline year (-1) and the control group (-99) 
# to avoid multicollinearity
es_full <- feols(uncomp_share ~ i(time_to_treat, ref = c(-1, -99)) | provider_number + year, 
                 data = es_data)

# Estimate for the 2014 Cohort specifically
# Filters data to compare the 2014 expansion group against the never-treated group
es_2014 <- feols(uncomp_share ~ i(time_to_treat, ref = c(-1, -99)) | provider_number + year, 
                 data = es_data %>% filter(expansion_year == 2014 | is.na(expansion_year)))

# Plot the results
# Displays coefficients for both models to compare full sample vs. 2014 cohort
iplot(list(es_full, es_2014), sep = 0.2, main = "Event Study Results")

# Question 5
# Run the Sun and Abraham (2021) estimation using the sunab function
# Observations where expansion_year is 0 or NA are automatically identified 
# as the control group (Never-treated)
res_sa = feols(uncomp_share ~ sunab(expansion_year, year) | provider_number + year, 
               data = final_analysis)

# Extract and display the summary table
# We focus on the cohorts for 2014, 2015, and 2016 to observe treatment effects
summary(res_sa)

# Export post-policy effects (tau >= 0) for the 2014-2016 cohorts
# Using etable to format the results for a professional table output
etable(res_sa, dict = c("expansion_year" = "Cohort", "year" = "Year"))

# Question 6: Visualize the Event Study
# iplot is the specific function designed for fixest objects to visualize dynamic effects
iplot(res_sa, 
      main = "Event Study: Sun and Abraham (2021) Estimator",
      xlab = "Years Relative to Medicaid Expansion",
      ylab = "Estimated Impact on Uncompensated Care Share",
      grid = TRUE,
      pt.join = TRUE,   # Connects the point estimates for trend visualization
      ref.line = TRUE)  # Draws a vertical reference line at year -1 (baseline)


# Question 7
# Data Pre-processing
# Convert provider_number to numeric and handle expansion year mapping
final_analysis_cs <- final_analysis %>%
  mutate(
    provider_number_num = as.numeric(provider_number),
    # Map NA expansion years to 0 for the 'did' package requirements
    expansion_year_cs = ifelse(is.na(expansion_year), 0, expansion_year)
  ) %>%
  # Filter for major cohorts to ensure sufficient sample size per group
  filter(expansion_year_cs %in% c(0, 2014, 2015, 2016)) %>%
  filter(!is.na(uncomp_share))

# Define Treatment Cohorts (First Treatment Year)
# Explicitly mapping states to their respective expansion years
mcaid_2014 <- c("AZ", "AR", "CA", "CO", "CT", "DE", "DC", "HI", "IL", "IA", "KY", 
                "MD", "MA", "MI", "MN", "NV", "NH", "NJ", "NM", "NY", "ND", "OH", 
                "OR", "RI", "VT", "WA", "WV")

final_analysis_cs <- final_analysis_cs %>%
  mutate(first_treat = case_when(
    state %in% mcaid_2014 ~ 2014,
    state == "PA" ~ 2015,
    state == "AK" ~ 2015,
    state == "MT" ~ 2016,
    state == "LA" ~ 2016,
    TRUE ~ 0  # 0 represents the Never-Treated control group
  ))

# Verify cohort distribution
table(final_analysis_cs$first_treat)

# Execute Callaway and Sant’Anna (CS) ATT Estimation
# Using att_gt to calculate group-time average treatment effects
# Note: panel = FALSE is used if the data is treated as repeated cross-sections
mod_cs <- att_gt(yname = "uncomp_share",
                 tname = "year",
                 idname = "provider_number_num",
                 gname = "expansion_year_cs",
                 data = final_analysis_cs,
                 panel = FALSE,                # Set to FALSE for repeated cross-sections
                 allow_unbalanced_panel = TRUE, # Account for hospitals not appearing in all years
                 control_group = "nevertreated",
                 bstrap = TRUE)

# Dynamic Aggregation (Event Study)
# Aggregate group-time effects into an event-study format (relative time)
es_cs <- aggte(mod_cs, type = "dynamic", na.rm = TRUE)

# Visualize the CS Event Study
# Generate the plot using the ggdid wrapper for ggplot2
ggdid(es_cs) + 
  ggtitle("Event Study: Callaway & Sant'Anna (2021) Estimator") +
  xlab("Years Relative to Expansion") +
  ylab("Impact on Uncompensated Care Share")

# Question 8


# Extract Coefficients and Standard Errors from es_cs
betahat <- as.numeric(es_cs$att.egt)
se <- as.numeric(es_cs$se.egt)

# Manually Construct the Covariance Matrix (Diagonal)
# This bypasses the NULL V.egt issue by using SE^2 as the variance
sigma <- diag(se^2)

# Define Pre- and Post-treatment Periods
# Based on your event study scale (-12 to 4)
n_pre <- sum(es_cs$egt < 0)  # 12 periods
n_post <- sum(es_cs$egt >= 0) # 5 periods

# Run HonestDiD Sensitivity Analysis
hd_results <- HonestDiD::createSensitivityResults(
  betahat = betahat,
  sigma = sigma,
  numPrePeriods = n_pre,
  numPostPeriods = n_post,
  Mvec = seq(0, 0.02, by = 0.005) # Adjust range based on your ATT magnitude (~-0.019)
)

# Extract Results and Clean Data for Plotting
if ("confs" %in% names(hd_results)) {
  lb <- hd_results$confs$lb
  ub <- hd_results$confs$ub
} else {
  lb <- hd_results$lb
  ub <- hd_results$ub
}

# Construct the plotting data frame
plot_df <- data.frame(
  M = seq(0, 0.02, length.out = length(lb)), 
  lb = lb,
  ub = ub
)

# Generate the Manual Plot using ggplot2
ggplot(plot_df, aes(x = M)) +
  geom_ribbon(aes(ymin = lb, ymax = ub), fill = "steelblue", alpha = 0.2) +
  geom_line(aes(y = lb), color = "steelblue", linetype = "dashed") +
  geom_line(aes(y = ub), color = "steelblue", linetype = "dashed") +
  geom_line(aes(y = (lb + ub)/2), color = "darkblue", size = 1) + 
  geom_hline(yintercept = 0, color = "red", linetype = "solid") +
  labs(
    title = "HonestDiD Sensitivity Analysis",
    subtitle = "Robustness of ATT to Violations of the Parallel Trends Assumption",
    x = "M (Magnitude of Potential Trend Violation)",
    y = "Estimated ATT & 95% Confidence Interval"
  ) +
  theme_minimal()