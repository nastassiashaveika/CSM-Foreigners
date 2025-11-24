# Install required packages if not already installed
required_packages <- c("Synth", "tidyverse", "readxl")

# Install missing packages
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
  }
}

# Load required libraries
library(Synth)
library(tidyverse)
library(readxl)

# Step 1: Load all sheets into a combined dataset
file_path <- "C:/Users/PC/Downloads/Trump on Foreigners.xlsx"  # Update this with your file path
sheet_names <- excel_sheets(file_path)

# Combine all sheets into one dataset
data_list <- lapply(sheet_names, function(sheet) {
  read_excel(file_path, sheet = sheet) %>% mutate(Country = sheet)
})
data <- bind_rows(data_list)
colnames(data)
head(data)

# Step 2: Normalize `total_foreigners` by `total_population`
data <- data %>%
  mutate(foreigners_per_capita = total_foreigners / total_population)

# Step 3: Prepare data for SCM
treated_unit <- "USA"  # Treated country
donor_units <- c("JPN", "KOR", "DEU", "FRA", "AUS")  # Donor pool countries

# Ensure necessary columns exist and filter for relevant countries
data <- data %>%
  filter(Country %in% c(treated_unit, donor_units)) %>%
  select(year, Country, foreigners_per_capita, gdp_per_capita, inflation, unemployment, pop_growth, hdi, median_age)

# Add a numeric identifier for each country
data <- data %>%
  mutate(Country_ID = as.numeric(factor(Country)))

# Confirm treatment identifier
unique(data$Country_ID[data$Country == "USA"])

# Confirm control identifiers
unique(data$Country_ID[data$Country %in% c("JPN", "KOR", "DEU", "FRA", "AUS")])


print(str(data))  # Ensure `Country_ID
colnames(data)
head(data)

# Keep year as numeric if it already is. If your year column is not numeric, 
# convert it properly. For example, if it's a character, do:

range(data$year) 

summary(data)

data %>%
  complete(Country_ID, year) %>%
  filter(is.na(foreigners_per_capita)) %>%
  print()

data <- as.data.frame(data)

# Step 4: Use dataprep to format data for SCM
synth_data <- dataprep(
  foo = data,
  predictors = c("gdp_per_capita", "inflation", "unemployment", "pop_growth", "hdi", "median_age"),
  predictors.op = "mean",
  dependent = "foreigners_per_capita",
  unit.variable = "Country_ID",         # Use the fixed Country_ID
  time.variable = "year",               # Use year column
  treatment.identifier = unique(data$Country_ID[data$Country == "USA"]),  # Numeric ID for USA
  controls.identifier = unique(data$Country_ID[data$Country %in% c("JPN", "KOR", "DEU", "FRA", "AUS")]),  # Donor pool
  time.predictors.prior = 2000:2016,
  time.optimize.ssr = 2000:2016,
  time.plot = 2000:2021
)

# Step 5: Run the SCM model
synth_out <- synth(synth_data)

# Step 6: Visualize results
# Plot actual vs. synthetic for normalized `foreigners_per_capita`
path.plot(synth.res = synth_out, dataprep.res = synth_data,
          Ylab = "Foreigners per Capita",
          Xlab = "Year",
          Legend = c("USA", "Synthetic USA"))
abline(v = 2017, lty = 2, col = "black") 
abline(v = 2021, lty = 2, col = "black")


# Plot the gap between actual and synthetic
gaps.plot(synth.res = synth_out, dataprep.res = synth_data,
          Ylab = "Foreigners per Capita",
          Xlab = "Year")



# Step 7: Results on table
synth_table <- synth.tab(dataprep.res = synth_data, synth.res = synth_out)
print(synth_table)

# Step 8: Isolating treatment effect year by year
# Assuming synth_data and synth_out are obtained from the Synth procedure
# and time.plot = 2000:2021 was used in dataprep()
# Assuming synth_data and synth_out are already computed
# and year range is 2000:2021

# Extract the actual treated unit outcome
Y1 <- synth_data$Y1plot

# Compute the synthetic control outcome
Y0_synth <- synth_data$Y0plot %*% synth_out$solution.w

# Calculate the treatment effect (gap) for each year
treatment_effects <- Y1 - Y0_synth

# Print treatment effects
print(treatment_effects)

# Specify your treatment start year and post-treatment period
treatment_start_year <- 2017
post_treatment_years <- treatment_start_year:2021

# Identify indices corresponding to those years
# Assuming your time.plot = 2000:2023 as in previous examples
year_range <- 2000:2023
post_treatment_indices <- which(year_range %in% post_treatment_years)

# Calculate average treatment effect during post-treatment period
average_treatment_effect <- mean(treatment_effects[post_treatment_indices])

cat("Average Treatment Effect (2017-2021):", average_treatment_effect, "\n")



# Step 9: Post-treatment analysis
# Calculate average gap during the treatment period (2017-2021)
post_treatment_years <- 2017:2021
post_treatment_gap <- mean(gap[post_treatment_years - 2000 + 1])
cat("Average Gap (2017-2021):", post_treatment_gap, "\n")


# Step 10: Run placebo test
install.packages("SCtools")
library(SCtools)
# Generate placebo tests
tdf <- generate.placebos(dataprep.out = synth_data,
                         synth.out = synth_out,
                         strategy = "multisession")

# Plot the spaghetti graph for placebos
plot_placebos(tdf, main = "Placebo Test: Treated vs. Placebos", xlab = "Year", ylab = "Effect")

# Add a custom legend to the plot
legend("topright",                        # Position of the legend
       legend = c("Treated Unit", "Placebo Units"), # Labels
       col = c("red", "gray"),            # Colors matching the plot
       lty = 1,                           # Line type
       lwd = 2,                           # Line width
       bty = "n")                         # No border around the legend



# pre/post Mean Squared Prediction Error (MSPE)
ratio <- mspe.test(tdf)
ratio$p.val

mspe.plot(tdf, discard.extreme = FALSE)
