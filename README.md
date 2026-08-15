# School Immunization Analysis

This project analyzes school immunization coverage, exemption trends, and measles outbreak risk using R.

## Methods
- Data cleaning and restructuring
- Descriptive statistics
- Enrollment-weighted MMR coverage estimates
- Medical and religious exemption trends
- School-level risk classification
- Data visualization
- Effective reproduction number (Re) estimation
- SEIR transmission modeling

## Tools
- R
- dplyr
- ggplot2
- readxl
- deSolve

## Data Privacy
The original dataset is not included in this repository. The analysis code is provided for portfolio and reproducibility purposes.

# ============================================================
# School Immunization Analysis
# MMR Coverage, Exemption Trends, and Measles Risk Modeling
# ============================================================


# ------------------------------------------------------------
# 1. Install packages if needed
# ------------------------------------------------------------

packages <- c(
  "readxl",
  "dplyr",
  "tidyr",
  "ggplot2",
  "scales",
  "stringr",
  "deSolve"
)

installed <- rownames(installed.packages())

for (pkg in packages) {
  if (!(pkg %in% installed)) {
    install.packages(pkg)
  }
}


# ------------------------------------------------------------
# 2. Load packages
# ------------------------------------------------------------

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(stringr)
library(deSolve)


# ------------------------------------------------------------
# 3. Import data
# ------------------------------------------------------------

# Select the Excel workbook when prompted
file_path <- file.choose()

# Kindergarten data
kg_raw <- read_excel(
  file_path,
  sheet = "KG",
  skip = 8
)

# 7th and 12th grade data
hs_raw <- read_excel(
  file_path,
  sheet = "7th and 12th",
  skip = 2
)


# ------------------------------------------------------------
# 4. Assign consistent variable names
# ------------------------------------------------------------

colnames(kg_raw) <- c(
  "Year",
  "Grade",
  "Stratum",
  "County",
  "School",
  "Enrollment",
  "UTD_DTaP",
  "UTD_IPV",
  "UTD_HepB",
  "UTD_HepA",
  "UTD_MMR",
  "UTD_Var",
  "MedEx_Any",
  "MedEx_DTaP",
  "MedEx_IPV",
  "MedEx_HepB",
  "MedEx_HepA",
  "MedEx_MMR",
  "MedEx_Var",
  "RelEx_Any",
  "RelEx_DTaP",
  "RelEx_IPV",
  "RelEx_HepB",
  "RelEx_HepA",
  "RelEx_MMR",
  "RelEx_Var",
  "Ex_Total",
  "Var_Disease",
  "Cond_Enrolled",
  "Non_Compliant"
)

colnames(hs_raw) <- c(
  "Year",
  "Grade",
  "Stratum",
  "County",
  "School",
  "Enrollment",
  "UTD_MenACWY",
  "UTD_Var",
  "UTD_Tdap",
  "UTD_MMR",
  "UTD_HepA",
  "MedEx_Any",
  "MedEx_MenACWY",
  "MedEx_Var",
  "MedEx_Tdap",
  "MedEx_MMR",
  "MedEx_HepA",
  "RelEx_Any",
  "RelEx_MenACWY",
  "RelEx_Var",
  "RelEx_Tdap",
  "RelEx_MMR",
  "RelEx_HepA",
  "Cond_Enrolled",
  "Non_Compliant"
)


# ------------------------------------------------------------
# 5. Clean data
# ------------------------------------------------------------

# Keep rows containing school-year values
kg <- kg_raw %>%
  filter(grepl("\\d{4}-\\d{4}", as.character(Year)))

hs <- hs_raw %>%
  filter(grepl("\\d{4}-\\d{4}", as.character(Year)))

# Convert numeric variables
kg[, 6:ncol(kg)] <- lapply(
  kg[, 6:ncol(kg)],
  as.numeric
)

hs[, 6:ncol(hs)] <- lapply(
  hs[, 6:ncol(hs)],
  as.numeric
)

# Standardize school type
kg$Stratum <- tools::toTitleCase(
  trimws(tolower(kg$Stratum))
)

hs$Stratum <- tools::toTitleCase(
  trimws(tolower(hs$Stratum))
)

# Standardize grade labels
kg$Grade <- "KG"
hs$Grade <- as.character(hs$Grade)


# ------------------------------------------------------------
# 6. Basic quality checks
# ------------------------------------------------------------

dim(kg)
dim(hs)

names(kg)
names(hs)

summary(kg$Enrollment)
summary(hs$Enrollment)

sum(is.na(kg$UTD_MMR))
sum(is.na(hs$UTD_MMR))


# ------------------------------------------------------------
# 7. Calculate MMR coverage and exemption percentages
# ------------------------------------------------------------

kg <- kg %>%
  mutate(
    MMR_pct =
      UTD_MMR / Enrollment * 100,

    MedEx_pct =
      MedEx_MMR / Enrollment * 100,

    RelEx_pct =
      RelEx_MMR / Enrollment * 100
  )

hs <- hs %>%
  mutate(
    MMR_pct =
      UTD_MMR / Enrollment * 100,

    MedEx_pct =
      MedEx_MMR / Enrollment * 100,

    RelEx_pct =
      RelEx_MMR / Enrollment * 100
  )


# ------------------------------------------------------------
# 8. Combine all grades
# ------------------------------------------------------------

keep_vars <- c(
  "Year",
  "Grade",
  "Stratum",
  "School",
  "Enrollment",
  "UTD_MMR",
  "MedEx_MMR",
  "MedEx_Any",
  "RelEx_MMR",
  "RelEx_Any",
  "MMR_pct",
  "MedEx_pct",
  "RelEx_pct"
)

all_grades <- bind_rows(
  kg[, keep_vars],
  hs[, keep_vars]
)

all_grades <- all_grades %>%
  mutate(
    Grade = factor(
      Grade,
      levels = c("KG", "7", "12")
    ),
    Year = factor(Year)
  )


# ------------------------------------------------------------
# 9. Enrollment-weighted yearly summary
# ------------------------------------------------------------

yearly_summary <- all_grades %>%
  group_by(
    Year,
    Grade
  ) %>%
  summarise(
    Total_Enrollment =
      sum(Enrollment, na.rm = TRUE),

    Total_UTD_MMR =
      sum(UTD_MMR, na.rm = TRUE),

    Total_MedEx =
      sum(MedEx_MMR, na.rm = TRUE),

    Total_RelEx =
      sum(RelEx_MMR, na.rm = TRUE),

    MMR_coverage_pct =
      Total_UTD_MMR /
      Total_Enrollment * 100,

    MedEx_rate_pct =
      Total_MedEx /
      Total_Enrollment * 100,

    RelEx_rate_pct =
      Total_RelEx /
      Total_Enrollment * 100,

    .groups = "drop"
  )

print(yearly_summary)


# ------------------------------------------------------------
# 10. Descriptive statistics
# ------------------------------------------------------------

kg_descriptive <- kg %>%
  summarise(
    N = n(),

    Mean_MMR =
      mean(MMR_pct, na.rm = TRUE),

    SD_MMR =
      sd(MMR_pct, na.rm = TRUE),

    Median_MMR =
      median(MMR_pct, na.rm = TRUE),

    Q1 =
      quantile(
        MMR_pct,
        0.25,
        na.rm = TRUE
      ),

    Q3 =
      quantile(
        MMR_pct,
        0.75,
        na.rm = TRUE
      ),

    Minimum =
      min(MMR_pct, na.rm = TRUE),

    Maximum =
      max(MMR_pct, na.rm = TRUE)
  )

print(kg_descriptive)


# ------------------------------------------------------------
# 11. Summary by school type
# ------------------------------------------------------------

stratum_summary <- kg %>%
  group_by(
    Year,
    Stratum
  ) %>%
  summarise(
    Enrollment =
      sum(Enrollment, na.rm = TRUE),

    UTD_MMR =
      sum(UTD_MMR, na.rm = TRUE),

    Medical_Exemptions =
      sum(MedEx_MMR, na.rm = TRUE),

    Religious_Exemptions =
      sum(RelEx_MMR, na.rm = TRUE),

    MMR_coverage_pct =
      UTD_MMR /
      Enrollment * 100,

    MedEx_pct =
      Medical_Exemptions /
      Enrollment * 100,

    RelEx_pct =
      Religious_Exemptions /
      Enrollment * 100,

    .groups = "drop"
  )

print(stratum_summary)


# ------------------------------------------------------------
# 12. School-level risk classification
# ------------------------------------------------------------

school_risk <- all_grades %>%
  mutate(
    Risk_Category =
      case_when(
        MMR_pct >= 95 ~ "95% or higher",
        MMR_pct >= 90 ~ "90-94.9%",
        MMR_pct >= 80 ~ "80-89.9%",
        MMR_pct < 80  ~ "Below 80%",
        TRUE ~ NA_character_
      )
  )

risk_table <- school_risk %>%
  count(
    Grade,
    Risk_Category
  )

print(risk_table)


# ------------------------------------------------------------
# 13. Identify records below 95% coverage
# ------------------------------------------------------------

below_95 <- school_risk %>%
  filter(
    !is.na(MMR_pct),
    MMR_pct < 95
  ) %>%
  arrange(
    MMR_pct
  ) %>%
  select(
    Year,
    Grade,
    Stratum,
    School,
    Enrollment,
    MMR_pct,
    MedEx_pct,
    RelEx_pct,
    Risk_Category
  )

print(below_95)


# ------------------------------------------------------------
# 14. Plot: MMR coverage by grade
# ------------------------------------------------------------

ggplot(
  yearly_summary,
  aes(
    x = Year,
    y = MMR_coverage_pct,
    group = Grade,
    shape = Grade,
    linetype = Grade
  )
) +
  geom_line(
    linewidth = 1
  ) +
  geom_point(
    size = 3
  ) +
  geom_hline(
    yintercept = 95,
    linetype = "dashed"
  ) +
  labs(
    title = "MMR Vaccination Coverage by Grade",
    subtitle = "Enrollment-weighted estimates by school year",
    x = "School Year",
    y = "MMR Coverage (%)",
    shape = "Grade",
    linetype = "Grade"
  ) +
  theme_minimal() +
  theme(
    axis.text.x =
      element_text(
        angle = 45,
        hjust = 1
      )
  )


# ------------------------------------------------------------
# 15. Plot: Exemption trends
# ------------------------------------------------------------

exemption_long <- yearly_summary %>%
  select(
    Year,
    Grade,
    MedEx_rate_pct,
    RelEx_rate_pct
  ) %>%
  pivot_longer(
    cols = c(
      MedEx_rate_pct,
      RelEx_rate_pct
    ),
    names_to = "Exemption_Type",
    values_to = "Rate"
  )

ggplot(
  exemption_long,
  aes(
    x = Year,
    y = Rate,
    group = interaction(
      Grade,
      Exemption_Type
    ),
    linetype = Grade,
    shape = Exemption_Type
  )
) +
  geom_line(
    linewidth = 0.9
  ) +
  geom_point(
    size = 2.5
  ) +
  labs(
    title = "MMR Exemption Trends",
    x = "School Year",
    y = "Exemption Rate (%)",
    linetype = "Grade",
    shape = "Exemption Type"
  ) +
  theme_minimal() +
  theme(
    axis.text.x =
      element_text(
        angle = 45,
        hjust = 1
      )
  )


# ------------------------------------------------------------
# 16. Plot: Kindergarten MMR coverage by school type
# ------------------------------------------------------------

ggplot(
  stratum_summary,
  aes(
    x = Year,
    y = MMR_coverage_pct,
    group = Stratum,
    linetype = Stratum,
    shape = Stratum
  )
) +
  geom_line(
    linewidth = 1
  ) +
  geom_point(
    size = 3
  ) +
  geom_hline(
    yintercept = 95,
    linetype = "dashed"
  ) +
  labs(
    title = "Kindergarten MMR Coverage by School Type",
    x = "School Year",
    y = "MMR Coverage (%)",
    linetype = "School Type",
    shape = "School Type"
  ) +
  theme_minimal() +
  theme(
    axis.text.x =
      element_text(
        angle = 45,
        hjust = 1
      )
  )


# ------------------------------------------------------------
# 17. Plot: Distribution of kindergarten MMR coverage
# ------------------------------------------------------------

ggplot(
  kg,
  aes(
    x = MMR_pct
  )
) +
  geom_histogram(
    bins = 15
  ) +
  labs(
    title = "Distribution of Kindergarten MMR Coverage",
    x = "MMR Coverage (%)",
    y = "Number of School-Year Records"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# 18. Plot: MMR coverage by school type
# ------------------------------------------------------------

ggplot(
  kg,
  aes(
    x = Stratum,
    y = MMR_pct
  )
) +
  geom_boxplot() +
  labs(
    title = "Kindergarten MMR Coverage by School Type",
    x = "School Type",
    y = "MMR Coverage (%)"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# 19. Effective reproduction number estimation
# ------------------------------------------------------------

# Assumptions:
# R0 for measles = 15
# Two-dose MMR vaccine effectiveness = 97%

R0_measles <- 15
mmr_effectiveness <- 0.97

kg_re <- kg %>%
  group_by(
    Year
  ) %>%
  summarise(
    Enrollment =
      sum(Enrollment, na.rm = TRUE),

    Vaccinated =
      sum(UTD_MMR, na.rm = TRUE),

    MMR_coverage =
      Vaccinated /
      Enrollment,

    Effective_immune_proportion =
      MMR_coverage *
      mmr_effectiveness,

    Re =
      R0_measles *
      (
        1 -
          Effective_immune_proportion
      ),

    .groups = "drop"
  )

kg_re <- kg_re %>%
  mutate(
    MMR_coverage_pct =
      MMR_coverage * 100,

    Transmission_Status =
      ifelse(
        Re > 1,
        "Potential for sustained transmission",
        "Re below epidemic threshold"
      )
  )

print(kg_re)


# ------------------------------------------------------------
# 20. Herd immunity threshold estimate
# ------------------------------------------------------------

herd_immunity_threshold <- (
  1 -
    1 / R0_measles
) / mmr_effectiveness

herd_immunity_threshold_pct <-
  herd_immunity_threshold * 100

print(
  herd_immunity_threshold_pct
)


# ------------------------------------------------------------
# 21. Plot: Effective reproduction number by year
# ------------------------------------------------------------

ggplot(
  kg_re,
  aes(
    x = Year,
    y = Re
  )
) +
  geom_col() +
  geom_hline(
    yintercept = 1,
    linetype = "dashed"
  ) +
  labs(
    title = "Estimated Effective Reproduction Number for Measles",
    subtitle = "Kindergarten cohort",
    x = "School Year",
    y = "Effective Reproduction Number (Re)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x =
      element_text(
        angle = 45,
        hjust = 1
      )
  )


# ------------------------------------------------------------
# 22. SEIR transmission model
# ------------------------------------------------------------

# Epidemiologic assumptions
latent_period <- 10
infectious_period <- 13

sigma <- 1 / latent_period
gamma <- 1 / infectious_period
beta <- R0_measles * gamma


seir_model <- function(
  time,
  state,
  parameters
) {

  with(
    as.list(
      c(
        state,
        parameters
      )
    ),
    {

      dS <-
        -beta *
        S *
        I /
        N

      dE <-
        beta *
        S *
        I /
        N -
        sigma *
        E

      dI <-
        sigma *
        E -
        gamma *
        I

      dR <-
        gamma *
        I

      list(
        c(
          dS,
          dE,
          dI,
          dR
        )
      )
    }
  )
}


# ------------------------------------------------------------
# 23. SEIR simulation function
# ------------------------------------------------------------

N <- 1000

times <- seq(
  0,
  365,
  by = 1
)

parameters <- c(
  beta = beta,
  sigma = sigma,
  gamma = gamma
)


run_seir <- function(
  coverage_pct
) {

  vaccinated_proportion <-
    coverage_pct / 100

  immune_proportion <-
    vaccinated_proportion *
    mmr_effectiveness

  susceptible_proportion <-
    1 -
    immune_proportion

  S0 <-
    N *
    susceptible_proportion

  E0 <- 1

  I0 <- 0

  R0_state <-
    N -
    S0 -
    E0 -
    I0

  initial_state <- c(
    S = S0,
    E = E0,
    I = I0,
    R = R0_state
  )

  output <- ode(
    y = initial_state,
    times = times,
    func = seir_model,
    parms = parameters
  )

  as.data.frame(
    output
  )
}


# ------------------------------------------------------------
# 24. Compare lowest- and highest-coverage years
# ------------------------------------------------------------

lowest_coverage_year <- kg_re %>%
  slice_min(
    MMR_coverage_pct,
    n = 1
  )

highest_coverage_year <- kg_re %>%
  slice_max(
    MMR_coverage_pct,
    n = 1
  )


seir_low <- run_seir(
  lowest_coverage_year$MMR_coverage_pct
)

seir_high <- run_seir(
  highest_coverage_year$MMR_coverage_pct
)


max(
  seir_low$I
)

max(
  seir_high$I
)


# ------------------------------------------------------------
# 25. Prepare SEIR results for visualization
# ------------------------------------------------------------

seir_low$Scenario <- paste0(
  "Lower coverage: ",
  lowest_coverage_year$Year
)

seir_high$Scenario <- paste0(
  "Higher coverage: ",
  highest_coverage_year$Year
)

seir_comparison <- bind_rows(
  seir_low,
  seir_high
)


# ------------------------------------------------------------
# 26. Plot: Infectious individuals under both scenarios
# ------------------------------------------------------------

ggplot(
  seir_comparison,
  aes(
    x = time,
    y = I,
    linetype = Scenario
  )
) +
  geom_line(
    linewidth = 1
  ) +
  labs(
    title = "SEIR Simulation: Lower vs Higher MMR Coverage",
    x = "Day",
    y = "Simulated Infectious Individuals",
    linetype = "Scenario"
  ) +
  theme_minimal()


# ------------------------------------------------------------
# 27. Optional exploratory regression
# ------------------------------------------------------------

# Examine the association between exemption rates
# and school-level MMR coverage.

coverage_model <- lm(
  MMR_pct ~
    MedEx_pct +
    RelEx_pct +
    Stratum +
    Year,
  data = kg
)

summary(
  coverage_model
)


# ------------------------------------------------------------
# 28. Export portfolio-safe summary files
# ------------------------------------------------------------

write.csv(
  yearly_summary,
  "mmr_yearly_summary.csv",
  row.names = FALSE
)

write.csv(
  stratum_summary,
  "mmr_school_type_summary.csv",
  row.names = FALSE
)

write.csv(
  kg_re,
  "measles_Re_estimates.csv",
  row.names = FALSE
)

# Do not publicly export or upload school-level data
# unless redistribution is explicitly permitted.
