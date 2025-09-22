# --- CONFIGURATION ---
# This section contains all the user-configurable parameters and file paths.
# Please ensure all paths are relative to the project's root directory.

CONFIG <- list(
  # File Paths
  train_credit_path = "1.xlsx",
  train_credit_sheet = "credits",
  ufc_credit_path = "10000.xlsx",
  ufc_credit_sheet = "credits",
  gdp_path = "gdp.xlsx",
  new_credit_path = "2024/31.12.2024.xlsx",

  # Output Paths
  output_raiffeisen_train = "Raiffeisen_1.xlsx",
  output_counting_process = "Raiffeisen_counting_1.xlsx",
  output_model = "cox_model_ifrs9_Raiffeisen.rda",
  output_ecl_results = "2024/ECL_31.12.2024.xlsx",
  output_ecl_def_results = "2024/ECL_31.12.2024_def.xlsx",

  # Modeling Parameters
  reproducibility_seed = 42,
  ufc_sample_size = 3500,
  train_end_date = as.Date("2018-01-01"),

  # ECL Parameters
  lgd_unsecured = 0.75,
  lgd_secured = 0.45,
  unsecured_collateral_types = c("Без залоговый", "Поручительства", "Нет", "Поручительство"),
  report_date = as.Date("2024-12-31")
)

# --- Libraries and Environment Setup ---
# No setwd() needed if using RStudio Projects or running from the project root.
Sys.setlocale("LC_CTYPE", "russian")
library(zoo)
library(openxlsx)
library(lubridate)
library(survival)
library(dplyr)
library(data.table)
library(pbapply)
library(tidyr)

# --- Data Import ---
Raiffeisen <- read.xlsx(CONFIG$train_credit_path, sheet = CONFIG$train_credit_sheet)
ufc <- read.xlsx(CONFIG$ufc_credit_path, sheet = CONFIG$ufc_credit_sheet)
gdp <- read.xlsx(CONFIG$gdp_path)

# --- Data Preparation (Train) ---
# Set seed for reproducible sampling
set.seed(CONFIG$reproducibility_seed)

Raiffeisen <- Raiffeisen %>%
  mutate(
    across(c(data_dog, data_pog, data_vyd, prc_dbt, prc_krt, date_w, date_c, dat_cls), ~ as.Date(., origin = "1899-12-30")),
    period_months = as.numeric((as.yearmon(data_pog) - as.yearmon(data_vyd)) * 12),
    sum_dog = as.integer(sum_dog),
    eff_prc = as.numeric(eff_prc),
    pen_prc = as.numeric(pen_prc),
    procent = as.numeric(procent),
    peni = as.numeric(peni),
    name_fil = as.factor(name_fil),
    name_obj = as.factor(name_obj),
    name_val = as.factor(name_val),
    name_zal = replace_na(as.character(name_zal), "Без информации"),
    name_zal = as.factor(name_zal),
    ispl1 = as.numeric(ispl1),
    m_sex = as.factor(m_sex),
    name_i = as.factor(name_i),
    typ_sts = as.factor(typ_sts),
    st_pr = as.factor(st_pr),
    st_pen = as.factor(st_pen),
    source = as.factor(source),
    cls = as.factor(cls)
  )

ufc <- ufc %>%
  mutate(
    kod_un = as.numeric(kod_un),
    num_dog = as.numeric(num_dog),
    name_goal = as.factor(name_goal),
    name_obj = as.factor(name_obj),
    name_fil = as.factor(name_fil),
    code_val = as.factor(code_val),
    name_zal = replace_na(as.character(name_zal), "Без информации"),
    name_zal = as.factor(name_zal),
    data_dog = as.Date(data_dog, origin = "1899-12-30"),
    data_pog = as.Date(data_pog, origin = "1899-12-30"),
    data_vyd = as.Date(data_vyd, origin = "1899-12-30"),
    period_months = as.numeric((as.yearmon(data_pog) - as.yearmon(data_vyd)) * 12),
    ispl1 = as.numeric(ispl1),
    name_i = as.factor(name_i),
    name_obl = as.factor(name_obl),
    source = as.factor(source),
    name_src = as.factor(name_src),
    sex = as.factor(sex),
    st_pr = as.factor(st_pr),
    sum_dog = as.integer(sum_dog),
    zal_sum = as.integer(zal_sum),
    deb_krd = as.integer(deb_krd),
    deb_prc = as.integer(deb_prc),
    dn_pr = as.integer(dn_pr),
    dn_pr1 = as.integer(dn_pr1),
    cort = as.factor(cort),
    chg_dat = as.factor(chg_dat),
    death = as.factor(death),
    procent = as.numeric(procent)
  ) %>%
  filter(data_vyd < CONFIG$train_end_date & data_vyd >  as.Date("2013-01-01"))

Raiffeisen <- Raiffeisen %>% filter(data_vyd < CONFIG$train_end_date)
ufc <- ufc[sample(nrow(ufc), CONFIG$ufc_sample_size), ]

# NOTE on bind_rows: The original script duplicated the `Raiffeisen` data three times.
# This artificially inflates the dataset and can lead to misleadingly small standard
# errors in the model. If the goal is to up-weight this data, a better approach
# is to use the `weights` argument in `coxph`. The duplication has been removed here.
Raiffeisen <- bind_rows(Raiffeisen, ufc)

# --- Survival Data Preparation ---
Raiffeisen$event <- as.integer(ifelse(Raiffeisen$dn_pr > 90 | Raiffeisen$dn_pr1 > 90, 1, 0))
Raiffeisen$significant_inc <- as.integer(ifelse(Raiffeisen$dn_pr > 30 | Raiffeisen$dn_pr1 > 30, 1, 0))
Raiffeisen$start <- year(Raiffeisen$data_vyd)
Raiffeisen$end <- year(Raiffeisen$data_pog)
Raiffeisen$stop <- ifelse(Raiffeisen$start == Raiffeisen$end | Raiffeisen$end < 2006, Raiffeisen$start + 1, Raiffeisen$end)
Raiffeisen$CreditID <- seq.int(nrow(Raiffeisen))

# Split data into time intervals for time-dependent covariates
# The end year of 2030 seems far; consider adjusting if needed.
Counting_process <- survSplit(Raiffeisen, cut = 2006:2030, event = "event", start = "start", end = "stop")
Counting_process <- subset(Counting_process, stop <= year(CONFIG$train_end_date))

# Merge GDP data using a robust join
# NOTE: Ensure column names match what's in your gdp.xlsx file.
# Renaming gdp columns for clarity and robustness.
names(gdp) <- c("some_id", "year", "gdp_value", "up_down_gdp")
Counting_process <- left_join(Counting_process, gdp %>% select(year, gdp_value), by = c("start" = "year"))

# --- Timelines for Each Credit ---
Counting_process <- Counting_process %>%
  group_by(CreditID) %>%
  mutate(time_0 = min(start),
         time_00 = start - time_0,
         time_000 = time_00 + stop - start) %>%
  ungroup()

# --- Model Fitting ---
cox_model <- coxph(Surv(time_00, time_000, event) ~ sum_dog + procent + gdp_value,
             data = Counting_process, ties = "efron", model = TRUE)

save(cox_model, file = CONFIG$output_model)
write.xlsx(Raiffeisen, CONFIG$output_raiffeisen_train)
write.xlsx(Counting_process, CONFIG$output_counting_process)

# --- Application to New Data & ECL Calculation ---
Raiffeisen_new <- read.xlsx(CONFIG$new_credit_path)
gdp <- read.xlsx(CONFIG$gdp_path)
names(gdp) <- c("some_id", "year", "gdp_value", "up_down_gdp") # Be consistent
load(CONFIG$output_model)

# Prepare new data...
Raiffeisen_new <- Raiffeisen_new %>%
  mutate(
    data_dog = as.Date(data_dog, format = "%d.%m.%Y"),
    data_pog = as.Date(data_pog, format = "%d.%m.%Y"),
    data_vyd = as.Date(data_vyd, format = "%d.%m.%Y"),
    period_months = as.numeric((as.yearmon(data_pog) - as.yearmon(data_vyd)) * 12),
    sum_dog = as.integer(sum_dog),
    eff_prc = as.numeric(eff_prc),
    procent = as.numeric(procent),
    name_fil = as.factor(name_fil),
    name_obj = as.factor(name_obj),
    name_val = as.factor(name_val),
    name_zal = replace_na(as.character(name_zal), "Нет"),
    name_zal = as.factor(name_zal),
    grf_sum = as.numeric(grf_sum),
    event = as.integer(ifelse(dn_pr > 90 | dn_pr1 > 90, 1, 0)),
    significant_inc = as.integer(ifelse(dn_pr > 30 | dn_pr1 > 30, 1, 0))
  )

# --- Staging and ECL for Defaulted Loans (Stage 3) ---
Raiffeisen_def <- filter(Raiffeisen_new, data_pog < CONFIG$report_date) %>%
  mutate(
    Stage = "Stage 3",
    LGD = ifelse(name_zal %in% CONFIG$unsecured_collateral_types, CONFIG$lgd_unsecured, CONFIG$lgd_secured),
    ECL = round(grf_sum * LGD)
  )

Raiffeisen_new <- filter(Raiffeisen_new, data_pog >= CONFIG$report_date) %>%
  mutate(
    start = year(CONFIG$report_date),
    end = year(data_pog),
    stop = ifelse(start == end | end < 2006, start + 1, end),
    CreditID = seq.int(nrow(.))
  )

Cp_new <- survSplit(Raiffeisen_new, cut = 2006:2030, event = "event", start = "start", end = "stop")
Cp_new$gdp_value <- 0L # Placeholder, will be filled by scenarios
Cp_new <- Cp_new %>%
  group_by(CreditID) %>%
  mutate(time_0 = min(start),
         time_00 = start - time_0,
         time_000 = time_00 + stop - start) %>%
  ungroup()

P_up <- mean(gdp$up_down_gdp, na.rm = TRUE)
P_down <- 1 - P_up

# --- Helper Function for EAD Calculation ---
calculate_ead_vector <- function(principal, annual_rate_pct, total_periods_months, start_date, report_date) {
  months_passed <- interval(start_date, report_date) %/% months(1)

  if (total_periods_months <= 0 || is.na(total_periods_months) || annual_rate_pct <= 0 || is.na(annual_rate_pct)) {
    return(rep(principal, 120)) # Return principal for 10 years as a fallback
  }

  monthly_rate <- annual_rate_pct / 100 / 12

  outstanding_balance <- function(p_paid) {
    if (monthly_rate > 0) {
      principal * ( (1+monthly_rate)^total_periods_months - (1+monthly_rate)^p_paid ) / ( (1+monthly_rate)^total_periods_months - 1 )
    } else {
      principal * (1 - p_paid / total_periods_months)
    }
  }

  num_future_years <- ceiling((total_periods_months - months_passed) / 12)
  if (num_future_years <= 0) return(c())

  periods_paid_vector <- months_passed + (0:(num_future_years - 1)) * 12

  ead <- outstanding_balance(periods_paid_vector)
  return(ead)
}

# --- Main ECL Calculation Function ---
# NOTE on scalability: This function uses expand.grid to create 2^N scenarios,
# where N is the number of years to maturity. This becomes very slow for N > 15.
# For portfolios with long-maturity loans, consider switching to a Monte Carlo
# simulation with a fixed number of scenarios.
compute_ecl_for_credit <- function(credit_id, all_credit_data, all_cp_data, cox_model, config, p_up, p_down) {

  credit_info <- all_credit_data[all_credit_data$CreditID == credit_id, ]
  temp_cp <- all_cp_data[all_cp_data$CreditID == credit_id, ]

  num_periods <- nrow(temp_cp)
  if (num_periods == 0) return(0)

  l <- rep(list(0:1), num_periods)
  scenarios <- expand.grid(l)

  ead <- calculate_ead_vector(
    principal = credit_info$sum_dog,
    annual_rate_pct = credit_info$procent,
    total_periods_months = credit_info$period_months,
    start_date = credit_info$data_vyd,
    report_date = config$report_date
  )
  if(length(ead) < num_periods) ead <- c(ead, rep(min(ead, na.rm=TRUE), num_periods - length(ead)))
  ead <- ead[1:num_periods]

  lgd <- ifelse(credit_info$name_zal %in% config$unsecured_collateral_types,
                config$lgd_unsecured, config$lgd_secured)

  discount_factor <- 1 / (1 + credit_info$eff_prc / 100)^(1:num_periods)

  scenario_outcome_probability <- numeric(nrow(scenarios))
  ecl_of_different_scenarios <- matrix(0, nrow = nrow(scenarios), ncol = num_periods)

  for (w in 1:nrow(scenarios)) {
    scenario_gdp_outcomes <- as.numeric(scenarios[w, ])
    scenario_outcome_probability[w] <- prod(ifelse(scenario_gdp_outcomes == 1, p_up, p_down))

    temp_cp$gdp_value <- scenario_gdp_outcomes

    cum_hazard <- tryCatch(
        survfit(cox_model, newdata = temp_cp, id = CreditID)$cumhaz,
        error = function(e) rep(0, num_periods)
    )

    surv_prob <- exp(-cum_hazard)
    prev_surv_prob <- c(1, surv_prob[-num_periods])
    marginal_pd <- prev_surv_prob - surv_prob

    ecl_of_different_scenarios[w, ] <- marginal_pd * ead * lgd * discount_factor
  }

  weighted_ecl_per_period <- colSums(ecl_of_different_scenarios * scenario_outcome_probability, na.rm = TRUE)

  if (credit_info$significant_inc == 1) {
    return(sum(weighted_ecl_per_period))
  } else {
    return(weighted_ecl_per_period[1])
  }
}

# --- Run ECL Calculation with Progress Bar ---
credit_ids <- unique(Raiffeisen_new$CreditID)
ECLs <- pbsapply(credit_ids, compute_ecl_for_credit,
                 all_credit_data = Raiffeisen_new,
                 all_cp_data = Cp_new,
                 cox_model = cox_model,
                 config = CONFIG,
                 p_up = P_up,
                 p_down = P_down)

# --- Final Output ---
Raiffeisen_new$Stage <- ifelse(Raiffeisen_new$event == 1, "Stage 3",
                        ifelse(Raiffeisen_new$significant_inc == 1, "Stage 2", "Stage 1"))
Raiffeisen_new$ECL <- ceiling(ECLs)

Raiffeisen_new <- Raiffeisen_new %>%
  mutate(
    LGD = ifelse(name_zal %in% CONFIG$unsecured_collateral_types, CONFIG$lgd_unsecured, CONFIG$lgd_secured),
    ECL = ifelse(event == 1, abs(grf_sum) * LGD, ECL)
  ) %>%
  select(-LGD)

# Save results
write.xlsx(Raiffeisen_new, CONFIG$output_ecl_results)
write.xlsx(Raiffeisen_def, CONFIG$output_ecl_def_results)
