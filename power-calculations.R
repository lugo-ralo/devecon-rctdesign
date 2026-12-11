## Power calculations for theoretical Sembrando Vida (SV) program RCT evaluation (Mexico) ##
## Creation date: 14-Nov-2026
## Goals:
  # Obtain sample sizes of theoretical RCT in the state of Guanajuato
  # Sample data accordingly

## AI DISCLAIMER ##
# AI was utilised for debugging select parts of this code. The affected lines are:
  # Lines 113-114
  # Lines 225-229
# All other code was written without assistance of AI.

# Necessary libraries
library(tidyverse)
library(CRTSize) # For clustered treatment arm calculations
library(Hmisc) # For weighted std. deviation; see https://www.rdocumentation.org/packages/Hmisc/versions/5.3-0/topics/wtd.stats 
library(stargazer)
  ## Hlavac, Marek (2022). stargazer: Well-Formatted Regression and Summary Statistics Tables.
  ## R package version 5.2.3. https://CRAN.R-project.org/package=stargazer 

# Set a seed (for replicability)
set.seed(2026)

# Load data
localities_df <- read_csv("data/localities_df.csv") |>
  janitor::clean_names()

guanajuato_df <- localities_df |>
  filter(entidad_federativa == "Guanajuato",
         datos_ambito == "RURAL") # Only rural municipalities in guanajuato

## Part 1: Create samples ##
municipalities <- guanajuato_df |>
  group_by(datos_cve_mun) |>
  summarise(rural_localities = n(),
            population = sum(datos_pob_total),
            households = sum(datos_total_viviendas_habitadas))

# Obtain pure control municipalities
pure_control_df <- municipalities |>
  slice_sample(n = 22)

# Obtain municipalities where treatment will be assigned
mun_treat <- municipalities |>
  anti_join(pure_control_df, join_by(datos_cve_mun))

# Pure control municipalities have 18718 households across 673 localities
pure_control_df |>
  summarise(households = sum(households),
            rural_localities = sum(rural_localities))

# Treatment elegible municipalities have 23638 households across 734 localities
mun_treat |>
  summarise(households = sum(households),
            rural_localities = sum(rural_localities))

# Add information to main df
guanajuato_df <- guanajuato_df |>
  mutate(pure_control = case_when(datos_cve_mun %in% pure_control_df$datos_cve_mun ~ TRUE,
                                  .default = FALSE))

# Now onto getting samples for treatment and spillover
treatment_loc <- guanajuato_df |>
  filter(pure_control == FALSE) |>
  slice_sample(n = 367)

spillover_loc <- guanajuato_df |>
  anti_join(treatment_loc, join_by(clave_localidad)) |>
  filter(pure_control == FALSE)

# Treatment localities have 12286 households across 367 localities
treatment_loc |>
  summarise(households = sum(datos_total_viviendas_habitadas))

# 25% quantile of households per locality in treatment group is 6
quantile(treatment_loc$datos_total_viviendas_habitadas, na.rm = TRUE)

treatment_loc |>
  filter(datos_total_viviendas_habitadas >= 6) |>
  summarise(households = sum(datos_total_viviendas_habitadas))

treatment_loc |>
  group_by(municipio) |>
  summarise(households = sum(datos_total_viviendas_habitadas)) |>
  select(households) |>
  as.vector() |>
  unlist() |>
  quantile()

# Spillover localities have 10752 households across 367 localities
spillover_loc |>
  summarise(households = sum(datos_total_viviendas_habitadas))

# Add information to main df
guanajuato_df <- guanajuato_df |>
  mutate(spillover = case_when(clave_localidad %in% spillover_loc$clave_localidad ~ TRUE,
                               .default = FALSE),
         treatment = case_when(clave_localidad %in% treatment_loc$clave_localidad ~ TRUE,
                               .default = FALSE))

guanajuato_df |> write_csv("data/guanajuato_df.csv") # write data

## Part 2: calculate sample size for main treatment arm ##

# Main interest variable: income
# Average and sd of variable to be obtained from INEGI's 2024 national survey of 
# household income and expenditure (ENIGH)

# The ID variable for this survey ("folioviv") has:
# First two digits: state identifier (for guanajuato this is 11)
# Third digit: for rural households this is "6"
# Source: https://www.inegi.org.mx/contenidos/programas/enigh/nc/2024/microdatos/889463924494.pdf 
enigh_df <- read_csv("data/conjunto_de_datos_ingresos_enigh2024_ns.csv") |>
  mutate(guanajuato = case_when(str_sub(folioviv, 1, 2) == "11" ~ TRUE, 
                                .default = FALSE),
         rural = case_when(str_sub(folioviv, 3, 3) == "6" ~ TRUE,
                           .default = FALSE))

# Filter for rural observations in guanajuato
enigh_df <- enigh_df |> 
  filter(guanajuato == TRUE & rural == TRUE) 

## Part 2.1: Obtain mean and sd of income ##
enigh_df <- enigh_df |>
  drop_na(any_of(c("ing_1", "ing_2", "ing_3", "ing_4", "ing_5", "ing_6"))) 

enigh_df <- enigh_df |>
  mutate(avg_income = round(rowMeans(pick(ing_1:ing_6), na.rm = TRUE), 2)) # six monthly measures are averaged into one monthly avg

# Because SV is targeted at localities with IRS of very high, high, and medium, and excludes those with low and very low values,
# we use the 60% quantile as a proxy cutoff for those households which would likely be eligible
quantile(enigh_df$avg_income, probs = seq(0, 1, 0.2)) # cutoff is 4666.67 MXN

enigh_df <- enigh_df |>
  filter(avg_income < 4667)

# Construct descriptives
  # NOTE: Because households can appear more than once under different people or income streams, we need to ensure that
  # HH values across rows are summed, and because the survey assigns weights to observations, we need to use weighted statistics
descriptives <- enigh_df |>
  group_by(folioviv) |>
  summarise(total_h_income = sum(avg_income)) |> 
  left_join(enigh_df, join_by(folioviv)) |>
  select(folioviv, total_h_income, factor, entidad) |>
  group_by(folioviv) |> # Filter out repeated observations per household
  mutate(counter = seq_along(folioviv)) |>
  filter(counter == 1) |>
  group_by(entidad) 

descriptives|>
  summarise(mean_income_guanajuato = weighted.mean(total_h_income, factor),
            std_deviation = sqrt(wtd.var(total_h_income, factor)))

# The mean monthly income for a rural low-middle income HH in Guanajuato is 4168 MXN with a std. deviation of 3168

## Part 3: calculate number of clusters for within-municipality effect ##
  ## 3.1: Model 2 ##

# First, we calculate for the treatment - spillover specification (within-municipality effect; model 2). Values specified as follows:
  # Effect size obtained from Crosta et al (2026); lower bound taken from income effect of monthly tranche 100 USD transfer (table 1, p. 32)
  # Std. deviation taken from the calculations above
  # m taken as the 25th quantile for number of households per locality in treatment group
  # Variable ICC values since it is not feasible to estimate ex ante

# Obtaining different intracluster correlation sizes
icc_levels <- seq(0.1, 1, by=0.1)

clust_samples <- map(icc_levels, \(x) n4means(delta = 890,
                                              sigma = 3168, # From previous exercise
                                              m = 6, 
                                              ICC = x, 
                                              AR = 1,
                                              alpha = 0.05,
                                              power = 0.80)) 

# Creating data frame with sample sizes per icc level
sample_sizes <- vector(mode = "numeric", length = length(clust_samples))

sample_sizes_df <- data.frame(icc_level = icc_levels,
                              total_sample_size = sample_sizes)

for(i in seq_along(clust_samples)){
  sample_sizes_df[[2]][[i]] <- ceiling(pluck(clust_samples[[i]][["n"]])) * 2
}

# Saving sample sizes table
sample_sizes_df <- sample_sizes_df |>
  mutate(icc_level = as.character(icc_level)) |>
  rename("ICC" = icc_level,
         "Sample size (Model 2)" = total_sample_size) 

  ## 3.2: Model 1 ##
clust_samples_model1 <- map(icc_levels, \(x) n4means(delta = 1360,
                                              sigma = 3168, 
                                              m = 64, 
                                              ICC = x, 
                                              AR = 1,
                                              alpha = 0.05,
                                              power = 0.80)) 

# Creating data frame with sample sizes per icc level
sample_sizes_model1 <- vector(mode = "numeric", length = length(clust_samples_model1))

sample_sizes_model1_df <- data.frame(icc_level = icc_levels,
                              total_sample_size = sample_sizes_model1)

for(i in seq_along(clust_samples_model1)){
  sample_sizes_model1_df[[2]][[i]] <- ceiling(pluck(clust_samples_model1[[i]][["n"]])) * 2
}

# Saving sample sizes table
sample_sizes_model1_df <- sample_sizes_model1_df |>
  mutate(icc_level = as.character(icc_level)) |>
  rename("ICC" = icc_level,
         "Sample size (Model 1)" = total_sample_size) 

final_output <- sample_sizes_model1_df |>
  left_join(sample_sizes_df, join_by(ICC))

stargazer(final_output, type = "html", out = "output/power.html", 
          summary = FALSE, rownames = FALSE, style = "qje",
          title = "Table 2: Minimum cluster sample size by intracluster correlation level for Models 1 and 2")

## NOTE: this style tweaking is AI generated (otherwise the table's title wrapped awkwardly)
html <- readLines("output/power.html")
html <- sub("<table style=\"text-align:center\"",
            "<table style=\"text-align:center; width:30%; margin:auto;\"",
            html, fixed = TRUE)
writeLines(html, "output/power.html")
