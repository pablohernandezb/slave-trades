#### Loading Libraries and Datasets ####

library(ggplot2) 
library(haven)   
library(dplyr)   
library(naniar)  
library(scales)
library(purrr)
library(tidyr)

setwd("D:/Projects/slave-trades")

# 1. Load the dataset (replace path if needed)
data <- read.csv("datasets/all-voyages.csv", stringsAsFactors = FALSE)
data_sample <- read.csv("datasets/sample-voyages.csv", stringsAsFactors = FALSE)
data_intra_american <- read.csv("datasets/intra-american-ids.csv", stringsAsFactors = FALSE)
data_trans_atlantic <- read.csv("datasets/trans-atlantic-ids.csv", stringsAsFactors = FALSE)

# Ensure id column matches type
data$id <- as.character(data$id)
data_intra_american$id <- as.character(data_intra_american$id)
data_trans_atlantic$id <- as.character(data_trans_atlantic$id)

# Create transatlantic variable
data$transatlantic <- ifelse((data$id %in% data_trans_atlantic$id), 1, 0)
data$intraamerican <- ifelse((data$id %in% data_intra_american$id), 1, 0)

# Quick check
table(data$transatlantic)
table(data$intraamerican)
table(data$transatlantic,data$intraamerican)

# Create intraamerican and transatlantic datasets
data_transatlantic <- subset(data, transatlantic == 1)
data_intraamerican <- subset(data, intraamerican == 1)
data_transatlantic_sample <- subset(data_sample, transatlantic == 1)
data_intraamerican_sample <- subset(data_sample, intraamerican == 1)

data_1689_sample <- subset(data_sample, voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year < 1690)
table(data_1689_sample$transatlantic)
table(data_1689_sample)

# Dataset of observations not categorized on either dataset (81 observations)
data_uncategorized <- subset(data, transatlantic == 0 & intraamerican == 0)

# Removing them from the dataset
data <- data[!data$id %in% data_uncategorized$id, ]

#### Generating Missing Values Report ####

# 1. Function to count "0" or real NA as missing
is_missing <- function(x) {
  # For numeric or character: treat 0 or NA as missing
  if (is.numeric(x)) {
    return(sum(is.na(x) | x == 0))
  } else {
    return(sum(is.na(x) | x == "0" | x == ""))
  }
}

# 2. Count missing per variable
missing_table <- data %>%
  select(-transatlantic) %>%   # <---- exclude column here
  summarise(across(everything(), is_missing)) %>%
  tidyr::pivot_longer(cols = everything(),
                      names_to = "Variable",
                      values_to = "Missing_Count") %>%
  mutate(Total = nrow(data),
         Missing_Percent = round(Missing_Count / Total * 100, 2)) %>%
  arrange(desc(Missing_Percent))

# View table
print(missing_table)

# 3. Overall missingness
total_missing <- sum(missing_table$Missing_Count)
total_cells <- nrow(data) * ncol(data)
overall_missing_percent <- round(total_missing / total_cells * 100, 2)

cat("Total missing values (counting 0 as missing):", total_missing, "\n")
cat("Overall missing percentage:", overall_missing_percent, "%\n")

# 4. Visualization (barplot)

# Define categories of variables
var_categories <- list(
  Identification = c("id", "voyage_id"),
  Dates = c(
    "voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year",
    "voyage_dates__length_middle_passage_days",
    "voyage_dates__imp_length_home_to_disembark",
    "voyage_dates__slave_purchase_began_sparsedate__month",
    "voyage_dates__voyage_completed_sparsedate__month",
    "voyage_dates__date_departed_africa_sparsedate__month",
    "voyage_dates__voyage_began_sparsedate__month",
    "voyage_dates__first_dis_of_slaves_sparsedate__month",
    "voyage_dates__departure_last_place_of_landing_sparsedate__month"
  ),
  ShipCrew = c(
    "voyage_ship__tonnage_mod",
    "voyage_ship__rig_of_vessel__name",
    "voyage_ship__imputed_nationality__name",
    "voyage_crew__crew_first_landing",
    "voyage_crew__crew_voyage_outset"
  ),
  Itinerary = c(
    "voyage_itinerary__imp_region_voyage_begin__name",
    "voyage_itinerary__imp_port_voyage_begin__name",
    "voyage_itinerary__imp_broad_region_voyage_begin__name",
    "voyage_itinerary__imp_principal_region_of_slave_purchase__name",
    "voyage_itinerary__imp_principal_place_of_slave_purchase__name",
    "voyage_itinerary__imp_broad_region_of_slave_purchase__name",
    "voyage_itinerary__imp_principal_region_slave_dis__name",
    "voyage_itinerary__imp_principal_port_slave_dis__name",
    "voyage_itinerary__imp_broad_region_slave_dis__name",
    "voyage_itinerary__place_voyage_ended__name",
    "voyage_itinerary__region_of_return__name"
  ),
  EnslavedPeople = c(
    "voyage_slaves_numbers__imp_total_num_slaves_embarked",
    "voyage_slaves_numbers__imp_total_num_slaves_disembarked",
    "voyage_slaves_numbers__imp_mortality_ratio",
    "voyage_slaves_numbers__imp_jamaican_cash_price",
    "voyage_slaves_numbers__percentage_men",
    "voyage_slaves_numbers__percentage_women",
    "voyage_slaves_numbers__percentage_women_among_embarked_slaves",
    "voyage_slaves_numbers__percentage_boy",
    "voyage_slaves_numbers__percentage_girl",
    "voyage_slaves_numbers__percentage_child",
    "voyage_slaves_numbers__percentage_male",
    "voyage_slaves_numbers__percentage_female"
  ),
  Outcomes = c(
    "voyage_outcome__particular_outcome__name",
    "voyage_outcome__outcome_slaves__name",
    "voyage_outcome__outcome_owner__name",
    "voyage_outcome__vessel_captured_outcome__name",
    "voyage_outcome__resistance__name"
  ),
  SourcesPeople = c("voyage_sources", "enslavers")
)

# Flatten into a vector in the right order
ordered_vars <- unlist(var_categories)

# Reorder factor levels in missing_table
missing_table$Variable <- factor(missing_table$Variable, 
                                 levels = ordered_vars)

label_map <- c(
  # Identification
  "id" = "Row ID",
  "voyage_id" = "Voyage ID",
  
  # Dates
  "voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year" = "Year of Arrival (Imputed)",
  "voyage_dates__length_middle_passage_days" = "Middle Passage Length (days)",
  "voyage_dates__imp_length_home_to_disembark" = "Voyage Length Home → Disembark (Imputed)",
  "voyage_dates__slave_purchase_began_sparsedate__month" = "Month Slave Purchase Began",
  "voyage_dates__voyage_completed_sparsedate__month" = "Month Voyage Completed",
  "voyage_dates__date_departed_africa_sparsedate__month" = "Month Departed Africa",
  "voyage_dates__voyage_began_sparsedate__month" = "Month Voyage Began",
  "voyage_dates__first_dis_of_slaves_sparsedate__month" = "Month of First Slave Disembarkation",
  "voyage_dates__departure_last_place_of_landing_sparsedate__month" = "Month of Last Departure",
  
  # Ship & Crew
  "voyage_ship__tonnage_mod" = "Ship Tonnage (Standardized)",
  "voyage_ship__rig_of_vessel__name" = "Rig of Vessel",
  "voyage_ship__imputed_nationality__name" = "Ship Nationality (Imputed)",
  "voyage_crew__crew_first_landing" = "Crew at First Landing",
  "voyage_crew__crew_voyage_outset" = "Crew at Outset",
  
  # Itinerary
  "voyage_itinerary__imp_region_voyage_begin__name" = "Region Voyage Began (Imputed)",
  "voyage_itinerary__imp_port_voyage_begin__name" = "Port Voyage Began (Imputed)",
  "voyage_itinerary__imp_broad_region_voyage_begin__name" = "Broad Region Voyage Began",
  "voyage_itinerary__imp_principal_region_of_slave_purchase__name" = "Principal Slave Purchase Region",
  "voyage_itinerary__imp_principal_place_of_slave_purchase__name" = "Principal Slave Purchase Place",
  "voyage_itinerary__imp_broad_region_of_slave_purchase__name" = "Broad Region Slave Purchase",
  "voyage_itinerary__imp_principal_region_slave_dis__name" = "Principal Slave Disembarkation Region",
  "voyage_itinerary__imp_principal_port_slave_dis__name" = "Principal Slave Disembarkation Port",
  "voyage_itinerary__imp_broad_region_slave_dis__name" = "Broad Region Slave Disembarkation",
  "voyage_itinerary__place_voyage_ended__name" = "Place Voyage Ended",
  "voyage_itinerary__region_of_return__name" = "Region of Return",
  
  # Enslaved People
  "voyage_slaves_numbers__imp_total_num_slaves_embarked" = "Slaves Embarked (Imputed)",
  "voyage_slaves_numbers__imp_total_num_slaves_disembarked" = "Slaves Disembarked (Imputed)",
  "voyage_slaves_numbers__imp_mortality_ratio" = "Mortality Ratio (Imputed)",
  "voyage_slaves_numbers__imp_jamaican_cash_price" = "Jamaican Cash Price (Imputed)",
  "voyage_slaves_numbers__percentage_men" = "Percentage Men",
  "voyage_slaves_numbers__percentage_women" = "Percentage Women",
  "voyage_slaves_numbers__percentage_women_among_embarked_slaves" = "Percentage Women (Embarked)",
  "voyage_slaves_numbers__percentage_boy" = "Percentage Boys",
  "voyage_slaves_numbers__percentage_girl" = "Percentage Girls",
  "voyage_slaves_numbers__percentage_child" = "Percentage Children",
  "voyage_slaves_numbers__percentage_male" = "Percentage Male",
  "voyage_slaves_numbers__percentage_female" = "Percentage Female",
  
  # Outcomes
  "voyage_outcome__particular_outcome__name" = "Particular Voyage Outcome",
  "voyage_outcome__outcome_slaves__name" = "Slave Outcome",
  "voyage_outcome__outcome_owner__name" = "Owner Outcome",
  "voyage_outcome__vessel_captured_outcome__name" = "Vessel Capture Outcome",
  "voyage_outcome__resistance__name" = "Resistance/Revolt",
  
  # Sources & People
  "voyage_sources" = "Sources",
  "enslavers" = "Enslavers"
)

# Add human-readable labels to missing_table
missing_table <- missing_table %>%
  mutate(Variable_Label = dplyr::recode(Variable, !!!label_map))

# Add a Category column for coloring
missing_table$Category <- NA
for (cat in names(var_categories)) {
  missing_table$Category[missing_table$Variable %in% var_categories[[cat]]] <- cat
}

# Plot with categories
ggplot(missing_table, aes(x = Variable_Label, y = Missing_Percent, fill = Category)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "Missing Values by Variable",
       x = "Variable", 
       y = "Percent Missing") +
  theme_minimal() +
  theme(legend.position = "bottom")

###### Sample ######

# 2. Count missing per variable
missing_table <- data_sample %>%
  select(-transatlantic) %>%   # <---- exclude column here
  summarise(across(everything(), is_missing)) %>%
  tidyr::pivot_longer(cols = everything(),
                      names_to = "Variable",
                      values_to = "Missing_Count") %>%
  mutate(Total = nrow(data_sample),
         Missing_Percent = round(Missing_Count / Total * 100, 2)) %>%
  arrange(desc(Missing_Percent))

# View table
print(missing_table)

# 3. Overall missingness
total_missing <- sum(missing_table$Missing_Count)
total_cells <- nrow(data_sample) * ncol(data_sample)
overall_missing_percent <- round(total_missing / total_cells * 100, 2)

cat("Total missing values (counting 0 as missing):", total_missing, "\n")
cat("Overall missing percentage:", overall_missing_percent, "%\n")

# 4. Visualization (barplot)

# Define categories of variables
var_categories <- list(
  Identification = c("id", "voyage_id"),
  Dates = c(
    "voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year",
    "voyage_dates__length_middle_passage_days",
    "voyage_dates__imp_length_home_to_disembark",
    "voyage_dates__slave_purchase_began_sparsedate__month",
    "voyage_dates__voyage_completed_sparsedate__month",
    "voyage_dates__date_departed_africa_sparsedate__month",
    "voyage_dates__voyage_began_sparsedate__month",
    "voyage_dates__first_dis_of_slaves_sparsedate__month",
    "voyage_dates__departure_last_place_of_landing_sparsedate__month"
  ),
  ShipCrew = c(
    "voyage_ship__tonnage_mod",
    "voyage_ship__rig_of_vessel__name",
    "voyage_ship__imputed_nationality__name",
    "voyage_crew__crew_first_landing",
    "voyage_crew__crew_voyage_outset"
  ),
  Itinerary = c(
    "voyage_itinerary__imp_region_voyage_begin__name",
    "voyage_itinerary__imp_port_voyage_begin__name",
    "voyage_itinerary__imp_broad_region_voyage_begin__name",
    "voyage_itinerary__imp_principal_region_of_slave_purchase__name",
    "voyage_itinerary__imp_principal_place_of_slave_purchase__name",
    "voyage_itinerary__imp_broad_region_of_slave_purchase__name",
    "voyage_itinerary__imp_principal_region_slave_dis__name",
    "voyage_itinerary__imp_principal_port_slave_dis__name",
    "voyage_itinerary__imp_broad_region_slave_dis__name",
    "voyage_itinerary__place_voyage_ended__name",
    "voyage_itinerary__region_of_return__name"
  ),
  EnslavedPeople = c(
    "voyage_slaves_numbers__imp_total_num_slaves_embarked",
    "voyage_slaves_numbers__imp_total_num_slaves_disembarked",
    "voyage_slaves_numbers__imp_mortality_ratio",
    "voyage_slaves_numbers__imp_jamaican_cash_price",
    "voyage_slaves_numbers__percentage_men",
    "voyage_slaves_numbers__percentage_women",
    "voyage_slaves_numbers__percentage_women_among_embarked_slaves",
    "voyage_slaves_numbers__percentage_boy",
    "voyage_slaves_numbers__percentage_girl",
    "voyage_slaves_numbers__percentage_child",
    "voyage_slaves_numbers__percentage_male",
    "voyage_slaves_numbers__percentage_female"
  ),
  Outcomes = c(
    "voyage_outcome__particular_outcome__name",
    "voyage_outcome__outcome_slaves__name",
    "voyage_outcome__outcome_owner__name",
    "voyage_outcome__vessel_captured_outcome__name",
    "voyage_outcome__resistance__name"
  ),
  SourcesPeople = c("voyage_sources", "enslavers")
)

# Flatten into a vector in the right order
ordered_vars <- unlist(var_categories)

# Reorder factor levels in missing_table
missing_table$Variable <- factor(missing_table$Variable, 
                                 levels = ordered_vars)

label_map <- c(
  # Identification
  "id" = "Row ID",
  "voyage_id" = "Voyage ID",
  
  # Dates
  "voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year" = "Year of Arrival (Imputed)",
  "voyage_dates__length_middle_passage_days" = "Middle Passage Length (days)",
  "voyage_dates__imp_length_home_to_disembark" = "Voyage Length Home → Disembark (Imputed)",
  "voyage_dates__slave_purchase_began_sparsedate__month" = "Month Slave Purchase Began",
  "voyage_dates__voyage_completed_sparsedate__month" = "Month Voyage Completed",
  "voyage_dates__date_departed_africa_sparsedate__month" = "Month Departed Africa",
  "voyage_dates__voyage_began_sparsedate__month" = "Month Voyage Began",
  "voyage_dates__first_dis_of_slaves_sparsedate__month" = "Month of First Slave Disembarkation",
  "voyage_dates__departure_last_place_of_landing_sparsedate__month" = "Month of Last Departure",
  
  # Ship & Crew
  "voyage_ship__tonnage_mod" = "Ship Tonnage (Standardized)",
  "voyage_ship__rig_of_vessel__name" = "Rig of Vessel",
  "voyage_ship__imputed_nationality__name" = "Ship Nationality (Imputed)",
  "voyage_crew__crew_first_landing" = "Crew at First Landing",
  "voyage_crew__crew_voyage_outset" = "Crew at Outset",
  
  # Itinerary
  "voyage_itinerary__imp_region_voyage_begin__name" = "Region Voyage Began (Imputed)",
  "voyage_itinerary__imp_port_voyage_begin__name" = "Port Voyage Began (Imputed)",
  "voyage_itinerary__imp_broad_region_voyage_begin__name" = "Broad Region Voyage Began",
  "voyage_itinerary__imp_principal_region_of_slave_purchase__name" = "Principal Slave Purchase Region",
  "voyage_itinerary__imp_principal_place_of_slave_purchase__name" = "Principal Slave Purchase Place",
  "voyage_itinerary__imp_broad_region_of_slave_purchase__name" = "Broad Region Slave Purchase",
  "voyage_itinerary__imp_principal_region_slave_dis__name" = "Principal Slave Disembarkation Region",
  "voyage_itinerary__imp_principal_port_slave_dis__name" = "Principal Slave Disembarkation Port",
  "voyage_itinerary__imp_broad_region_slave_dis__name" = "Broad Region Slave Disembarkation",
  "voyage_itinerary__place_voyage_ended__name" = "Place Voyage Ended",
  "voyage_itinerary__region_of_return__name" = "Region of Return",
  
  # Enslaved People
  "voyage_slaves_numbers__imp_total_num_slaves_embarked" = "Slaves Embarked (Imputed)",
  "voyage_slaves_numbers__imp_total_num_slaves_disembarked" = "Slaves Disembarked (Imputed)",
  "voyage_slaves_numbers__imp_mortality_ratio" = "Mortality Ratio (Imputed)",
  "voyage_slaves_numbers__imp_jamaican_cash_price" = "Jamaican Cash Price (Imputed)",
  "voyage_slaves_numbers__percentage_men" = "Percentage Men",
  "voyage_slaves_numbers__percentage_women" = "Percentage Women",
  "voyage_slaves_numbers__percentage_women_among_embarked_slaves" = "Percentage Women (Embarked)",
  "voyage_slaves_numbers__percentage_boy" = "Percentage Boys",
  "voyage_slaves_numbers__percentage_girl" = "Percentage Girls",
  "voyage_slaves_numbers__percentage_child" = "Percentage Children",
  "voyage_slaves_numbers__percentage_male" = "Percentage Male",
  "voyage_slaves_numbers__percentage_female" = "Percentage Female",
  
  # Outcomes
  "voyage_outcome__particular_outcome__name" = "Particular Voyage Outcome",
  "voyage_outcome__outcome_slaves__name" = "Slave Outcome",
  "voyage_outcome__outcome_owner__name" = "Owner Outcome",
  "voyage_outcome__vessel_captured_outcome__name" = "Vessel Capture Outcome",
  "voyage_outcome__resistance__name" = "Resistance/Revolt",
  
  # Sources & People
  "voyage_sources" = "Sources",
  "enslavers" = "Enslavers"
)

# Add human-readable labels to missing_table
missing_table <- missing_table %>%
  mutate(Variable_Label = dplyr::recode(Variable, !!!label_map))

# Add a Category column for coloring
missing_table$Category <- NA
for (cat in names(var_categories)) {
  missing_table$Category[missing_table$Variable %in% var_categories[[cat]]] <- cat
}

# Filter out rows with NA category before plotting
missing_table_plot <- missing_table %>%
  filter(!is.na(Category))

# Plot with categories
ggplot(missing_table_plot, aes(x = Variable_Label, y = Missing_Percent, fill = Category)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "Missing Values by Variable",
       x = "Variable", 
       y = "Percent Missing") +
  theme_minimal() +
  theme(legend.position = "bottom")


#### Plotting some variables ####

##### Count Voyages per Year and Plot #####

###### All ######

# 1. Count arrivals per year and voyage type
arrivals_per_year <- data %>%
  group_by(
    Year = voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year,
    transatlantic
  ) %>%
  summarise(Number_of_Arrivals = n(), .groups = "drop") %>%
  filter(!is.na(Year) & Year != 0)

# 2. Replace 0/1 with labels
arrivals_per_year$Voyage_Type <- ifelse(arrivals_per_year$transatlantic == 1,
                                        "Trans-Atlantic",
                                        "Intra-American")

# 3. Line plot with ticks every 25 years
ggplot(arrivals_per_year, aes(x = Year, y = Number_of_Arrivals, 
                              color = Voyage_Type)) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = unique(c(seq(min(arrivals_per_year$Year, na.rm = TRUE), max(arrivals_per_year$Year, na.rm = TRUE), by = 25), max(arrivals_per_year$Year, na.rm = TRUE), by = 25))) +
  labs(title = "Number of Slave Trade Arrivals per Year",
       x = "Year",
       y = "Number of Arrivals",
       color = "Voyage Type") +
  theme_minimal()

###### Sample ######

# 1. Count arrivals per year and voyage type
arrivals_per_year <- data_sample %>%
  group_by(
    Year = voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year,
    transatlantic
  ) %>%
  summarise(Number_of_Arrivals = n(), .groups = "drop") %>%
  filter(!is.na(Year) & Year != 0)

# 2. Replace 0/1 with labels
arrivals_per_year$Voyage_Type <- ifelse(arrivals_per_year$transatlantic == 1,
                                        "Trans-Atlantic",
                                        "Intra-American")

# 3. Line plot with ticks every 25 years
ggplot(arrivals_per_year, aes(x = Year, y = Number_of_Arrivals, 
                              color = Voyage_Type)) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = unique(c(seq(min(arrivals_per_year$Year, na.rm = TRUE), max(arrivals_per_year$Year, na.rm = TRUE), by = 25), max(arrivals_per_year$Year, na.rm = TRUE), by = 25))) +
  labs(title = "Number of Slave Trade Arrivals per Year",
       x = "Year",
       y = "Number of Arrivals",
       color = "Voyage Type") +
  theme_minimal()

###### 1689 ######

# 1. Count arrivals per year and voyage type
arrivals_per_year <- data_1689_sample %>%
  group_by(
    Year = voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year,
    transatlantic
  ) %>%
  summarise(Number_of_Arrivals = n(), .groups = "drop") %>%
  filter(!is.na(Year) & Year != 0)

# 2. Replace 0/1 with labels
arrivals_per_year$Voyage_Type <- ifelse(arrivals_per_year$transatlantic == 1,
                                        "Trans-Atlantic",
                                        "Intra-American")

# 3. Line plot with ticks every 25 years
ggplot(arrivals_per_year, aes(x = Year, y = Number_of_Arrivals, 
                              color = Voyage_Type)) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = unique(c(seq(min(arrivals_per_year$Year, na.rm = TRUE), max(arrivals_per_year$Year, na.rm = TRUE), by = 25), max(arrivals_per_year$Year, na.rm = TRUE), by = 25))) +
  labs(title = "Number of Slave Trade Arrivals per Year",
       x = "Year",
       y = "Number of Arrivals",
       color = "Voyage Type") +
  theme_minimal()

###### By Port of Disembarkation ######

# Get a list of unique principal ports of disembarkation
unique_ports <- unique(data_sample$voyage_itinerary__imp_principal_port_slave_dis__name)

# Create a for loop to generate and save a plot for each port
for (port_name in unique_ports) {
  
  # 1. Filter the data for the current port, then count arrivals per year and voyage type
  arrivals_per_year <- data_sample %>%
    filter(voyage_itinerary__imp_principal_port_slave_dis__name == port_name) %>%
    group_by(
      Year = voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year,
      transatlantic
    ) %>%
    summarise(Number_of_Arrivals = n(), .groups = "drop") %>%
    filter(!is.na(Year) & Year != 0)
  
  # If there is no data for this port, skip to the next one
  if (nrow(arrivals_per_year) == 0) {
    next
  }
  
  # 2. Replace 0/1 with labels
  arrivals_per_year$Voyage_Type <- ifelse(arrivals_per_year$transatlantic == 1,
                                          "Trans-Atlantic",
                                          "Intra-American")
  
  # 3. Create the line plot with ticks every 25 years
  plot_port <- ggplot(arrivals_per_year, aes(x = Year, y = Number_of_Arrivals, 
                                             color = Voyage_Type)) +
    geom_line(size = 1) +
    scale_x_continuous(breaks = unique(c(seq(min(arrivals_per_year$Year, na.rm = TRUE), max(arrivals_per_year$Year, na.rm = TRUE), by = 25), max(arrivals_per_year$Year, na.rm = TRUE)))) +
    labs(title = paste("Number of Slave Trade Arrivals per Year in", port_name),
         x = "Year",
         y = "Number of Arrivals",
         color = "Voyage Type") +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      axis.text.y = element_text(size = 9),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
  
  # Clean the port name for use in the file name
  safe_port_name <- gsub(" ", "_", port_name)
  safe_port_name <- gsub("/", "_", safe_port_name)
  
  # Save the plot to a file
  ggsave(
    filename = paste0("plots/ports_temporal/arrivals_per_year_", safe_port_name, ".png"),
    plot = plot_port,
    width = 10,
    height = 8,
    units = "in",
    dpi = 300
  )
}

##### Count Voyages by Region of Disembark and Year #####

###### All ######

# 1. Filter out regions with the value "0" and then
#    count the number of arrivals per year and region
arrivals_per_year <- data %>%
  filter(voyage_itinerary__imp_broad_region_slave_dis__name != "0") %>%
  group_by(
    Year = voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year,
    voyage_itinerary__imp_broad_region_slave_dis__name
  ) %>%
  summarise(Number_of_Arrivals = n(), .groups = "drop") %>%
  filter(!is.na(Year))

# 2. Line plot with ticks every 25 years
ggplot(arrivals_per_year, aes(x = Year, y = Number_of_Arrivals, 
                              color = voyage_itinerary__imp_broad_region_slave_dis__name)) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = unique(c(seq(min(arrivals_per_year$Year, na.rm = TRUE), max(arrivals_per_year$Year, na.rm = TRUE), by = 25), max(arrivals_per_year$Year, na.rm = TRUE)))) +
  labs(title = "Number of Slave Trade Arrivals per Year by Broad Disembarkation Region",
       x = "Year",
       y = "Number of Arrivals",
       color = "Broad Region of Slave Disembarkation") +
  theme_minimal()

###### Sample ######

# 1. Filter out regions with the value "0" and then
#    count the number of arrivals per year and region
arrivals_per_year <- data_sample %>%
  filter(voyage_itinerary__imp_principal_region_slave_dis__name != "0") %>%
  group_by(
    Year = voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year,
    voyage_itinerary__imp_principal_region_slave_dis__name
  ) %>%
  summarise(Number_of_Arrivals = n(), .groups = "drop") %>%
  filter(!is.na(Year))

# 2. Line plot with ticks every 25 years
ggplot(arrivals_per_year, aes(x = Year, y = Number_of_Arrivals, 
                              color = voyage_itinerary__imp_principal_region_slave_dis__name)) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = unique(c(seq(min(arrivals_per_year$Year, na.rm = TRUE), max(arrivals_per_year$Year, na.rm = TRUE), by = 25), max(arrivals_per_year$Year, na.rm = TRUE)))) +
  labs(title = "Number of Slave Trade Arrivals per Year by Principal Region Disembarkation Region",
       x = "Year",
       y = "Number of Arrivals",
       color = "Principal Region of Slave Disembarkation") +
  theme_minimal()

# 1. Filter out regions with the value "0" and then
#    count the number of arrivals per year and region
arrivals_per_year <- data_sample %>%
  filter(voyage_itinerary__imp_broad_region_slave_dis__name != "0") %>%
  group_by(
    Year = voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year,
    voyage_itinerary__imp_broad_region_slave_dis__name
  ) %>%
  summarise(Number_of_Arrivals = n(), .groups = "drop") %>%
  filter(!is.na(Year))

# 2. Line plot with ticks every 25 years
ggplot(arrivals_per_year, aes(x = Year, y = Number_of_Arrivals, 
                              color = voyage_itinerary__imp_broad_region_slave_dis__name)) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = unique(c(seq(min(arrivals_per_year$Year, na.rm = TRUE), max(arrivals_per_year$Year, na.rm = TRUE), by = 25), max(arrivals_per_year$Year, na.rm = TRUE)))) +
  labs(title = "Number of Slave Trade Arrivals per Year by Broad Disembarkation Region",
       x = "Year",
       y = "Number of Arrivals",
       color = "Broad Region of Slave Disembarkation") +
  theme_minimal()

##### Count Slaves Disembarked per Year and Type of Voyage #####

###### All ######

# 1. Count the total number of disembarked slaves per year and voyage type
slaves_disembarked_per_year <- data %>%
  group_by(
    Year = voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year,
    transatlantic
  ) %>%
  summarise(Total_Slaves_Disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE), .groups = "drop") %>%
  filter(!is.na(Year) & Year != 0)

# 2. Replace 0/1 with labels
slaves_disembarked_per_year$Voyage_Type <- ifelse(slaves_disembarked_per_year$transatlantic == 1,
                                                  "Trans-Atlantic",
                                                  "Intra-American")

# 3. Line plot with ticks every 25 years
ggplot(slaves_disembarked_per_year, aes(x = Year, y = Total_Slaves_Disembarked, 
                                        color = Voyage_Type)) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = unique(c(seq(min(slaves_disembarked_per_year$Year, na.rm = TRUE), max(slaves_disembarked_per_year$Year, na.rm = TRUE), by = 25), max(slaves_disembarked_per_year$Year, na.rm = TRUE)))) +
  labs(title = "Total Slaves Disembarked per Year",
       x = "Year",
       y = "Total Slaves Disembarked",
       color = "Voyage Type") +
  theme_minimal()

###### Sample ######

# 1. Count the total number of disembarked slaves per year and voyage type
slaves_disembarked_per_year <- data_sample %>%
  group_by(
    Year = voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year,
    transatlantic
  ) %>%
  summarise(Total_Slaves_Disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE), .groups = "drop") %>%
  filter(!is.na(Year) & Year != 0)

# 2. Replace 0/1 with labels
slaves_disembarked_per_year$Voyage_Type <- ifelse(slaves_disembarked_per_year$transatlantic == 1,
                                                  "Trans-Atlantic",
                                                  "Intra-American")

# 3. Line plot with ticks every 25 years
ggplot(slaves_disembarked_per_year, aes(x = Year, y = Total_Slaves_Disembarked, 
                                        color = Voyage_Type)) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = unique(c(seq(min(slaves_disembarked_per_year$Year, na.rm = TRUE), max(slaves_disembarked_per_year$Year, na.rm = TRUE), by = 25), max(slaves_disembarked_per_year$Year, na.rm = TRUE)))) +
  labs(title = "Total Slaves Disembarked per Year",
       x = "Year",
       y = "Total Slaves Disembarked",
       color = "Voyage Type") +
  theme_minimal()

##### Total Number of Slaves by Broad Region and Year #####

###### All ######

# 1. Filter out regions with the value "0" and then
#    count the total number of disembarked slaves per year and region
slaves_disembarked_per_year <- data %>%
  filter(voyage_itinerary__imp_broad_region_slave_dis__name != "0") %>%
  group_by(
    Year = voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year,
    voyage_itinerary__imp_broad_region_slave_dis__name
  ) %>%
  summarise(Total_Slaves_Disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE), .groups = "drop") %>%
  filter(!is.na(Year))

# 2. Line plot with ticks every 25 years
ggplot(slaves_disembarked_per_year, aes(x = Year, y = Total_Slaves_Disembarked, 
                                        color = voyage_itinerary__imp_broad_region_slave_dis__name)) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = unique(c(seq(min(slaves_disembarked_per_year$Year, na.rm = TRUE), max(slaves_disembarked_per_year$Year, na.rm = TRUE), by = 25), max(slaves_disembarked_per_year$Year, na.rm = TRUE)))) +
  labs(title = "Total Slaves Disembarked per Year by Broad Disembarkation Region",
       x = "Year",
       y = "Total Slaves Disembarked",
       color = "Broad Region of Slave Disembarkation") +
  theme_minimal()

###### Sample ######

# 1. Filter out regions with the value "0" and then
#    count the total number of disembarked slaves per year and region
slaves_disembarked_per_year <- data_sample %>%
  filter(voyage_itinerary__imp_broad_region_slave_dis__name != "0") %>%
  group_by(
    Year = voyage_dates__imp_arrival_at_port_of_dis_sparsedate__year,
    voyage_itinerary__imp_broad_region_slave_dis__name
  ) %>%
  summarise(Total_Slaves_Disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE), .groups = "drop") %>%
  filter(!is.na(Year))

# 2. Line plot with ticks every 25 years
ggplot(slaves_disembarked_per_year, aes(x = Year, y = Total_Slaves_Disembarked, 
                                        color = voyage_itinerary__imp_broad_region_slave_dis__name)) +
  geom_line(size = 1) +
  scale_x_continuous(breaks = unique(c(seq(min(slaves_disembarked_per_year$Year, na.rm = TRUE), max(slaves_disembarked_per_year$Year, na.rm = TRUE), by = 25), max(slaves_disembarked_per_year$Year, na.rm = TRUE)))) +
  labs(title = "Total Slaves Disembarked per Year by Broad Disembarkation Region",
       x = "Year",
       y = "Total Slaves Disembarked",
       color = "Broad Region of Slave Disembarkation") +
  theme_minimal()

##### Principal Region of Slave Disembark #####

###### All ######

# Filter the data to remove "0", "Non-geographical", and all values with "Other" from the
# principal region variable.
# Then, count the number of voyages for each region and journey type.
voyage_counts <- data %>%
  filter(!voyage_itinerary__imp_principal_region_slave_dis__name %in% c("0", "Non-geographical"),
         !grepl("Other", voyage_itinerary__imp_principal_region_slave_dis__name)) %>%
  group_by(transatlantic, voyage_itinerary__imp_principal_region_slave_dis__name) %>%
  summarise(n = n(), .groups = "drop")

# Convert the principal region variable to a factor with levels sorted alphabetically
voyage_counts$voyage_itinerary__imp_principal_region_slave_dis__name <- factor(
  voyage_counts$voyage_itinerary__imp_principal_region_slave_dis__name,
  levels = sort(unique(voyage_counts$voyage_itinerary__imp_principal_region_slave_dis__name))
)

# Create the horizontal bar plot
ggplot(voyage_counts, aes(x = n, y = voyage_itinerary__imp_principal_region_slave_dis__name)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  
  # Create a separate panel for each type of journey
  facet_wrap(~ transatlantic,
             labeller = as_labeller(c('0' = "Intra-American Voyages", '1' = "Trans-Atlantic Voyages"))) +
  
  # Add clear and descriptive labels
  labs(
    title = "Slave Disembarkation Regions by Type of Journey",
    x = "Number of Voyages",
    y = "Principal Region of Slave Disembarkation"
  ) +
  
  # Apply a clean theme and adjust text for better readability
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    strip.text = element_text(face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank()
  )

####### Sample #######

voyage_counts <- data_sample %>%
  filter(!voyage_itinerary__imp_principal_region_slave_dis__name %in% c("0", "Non-geographical"),
         !grepl("Other", voyage_itinerary__imp_principal_region_slave_dis__name)) %>%
  group_by(transatlantic, voyage_itinerary__imp_principal_region_slave_dis__name) %>%
  summarise(n = n(), .groups = "drop")

# Convert the principal region variable to a factor with levels sorted alphabetically
voyage_counts$voyage_itinerary__imp_principal_region_slave_dis__name <- factor(
  voyage_counts$voyage_itinerary__imp_principal_region_slave_dis__name,
  levels = sort(unique(voyage_counts$voyage_itinerary__imp_principal_region_slave_dis__name))
)

# Create the horizontal bar plot
ggplot(voyage_counts, aes(x = n, y = voyage_itinerary__imp_principal_region_slave_dis__name)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  
  # Create a separate panel for each type of journey
  facet_wrap(~ transatlantic,
             labeller = as_labeller(c('0' = "Intra-American Voyages", '1' = "Trans-Atlantic Voyages"))) +
  
  # Add clear and descriptive labels
  labs(
    title = "Slave Disembarkation Regions by Type of Journey",
    x = "Number of Voyages",
    y = "Principal Region of Slave Disembarkation"
  ) +
  
  # Apply a clean theme and adjust text for better readability
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    strip.text = element_text(face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank()
  )

##### Disembarked Slaves by Region #####

###### All ######

# Group by both principal region and broad region
total_disembarked_by_region <- data %>%
  filter(voyage_itinerary__imp_principal_region_slave_dis__name != "0") %>%
  group_by(
    voyage_itinerary__imp_principal_region_slave_dis__name,
    voyage_itinerary__imp_broad_region_slave_dis__name
  ) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Bar plot colored by broad region
ggplot(total_disembarked_by_region, 
       aes(x = voyage_itinerary__imp_principal_region_slave_dis__name, 
           y = total_disembarked, 
           fill = voyage_itinerary__imp_broad_region_slave_dis__name)) +
  geom_bar(stat = "identity") +
  
  # Labels
  labs(
    title = "Total Number of Slaves Disembarked by Region",
    x = "Principal Region of Slave Disembarkation",
    y = "Total Number of Slaves Disembarked",
    fill = "Broad Region"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

###### Sample ######

# Group by both principal region and broad region
total_disembarked_by_region <- data_sample %>%
  filter(voyage_itinerary__imp_principal_region_slave_dis__name != "0") %>%
  group_by(
    voyage_itinerary__imp_principal_region_slave_dis__name,
    voyage_itinerary__imp_broad_region_slave_dis__name
  ) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Bar plot colored by broad region
ggplot(total_disembarked_by_region, 
       aes(x = voyage_itinerary__imp_principal_region_slave_dis__name, 
           y = total_disembarked, 
           fill = voyage_itinerary__imp_broad_region_slave_dis__name)) +
  geom_bar(stat = "identity") +
  
  # Labels
  labs(
    title = "Total Number of Slaves Disembarked by Region",
    x = "Principal Region of Slave Disembarkation",
    y = "Total Number of Slaves Disembarked",
    fill = "Broad Region"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

##### Disembarked slaves by Principal Place of Purchase #####

###### All ######

# Filter out invalid purchase places and summarise totals
summarised_data <- data_transatlantic %>%
  filter(voyage_itinerary__imp_principal_place_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_place_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
transatlantic_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_place_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#619CFF") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Principal Place of Purchase (Trans-Atlantic Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the plot
print(transatlantic_plot)

# --- Plot for Intra-American Voyages (transatlantic == 0) ---

# Filter out invalid purchase places and summarise totals
summarised_data <- data_intraamerican %>%
  filter(voyage_itinerary__imp_principal_place_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_place_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
intraamerican_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_place_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#F8766D") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Principal Place of Purchase (Trans-Atlantic Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the second plot
print(intraamerican_plot)

# Saving the plots

ggsave("plots/transatlantic_voyages_plot.png", 
       plot = transatlantic_plot, 
       width = 14, 
       height = 24, 
       units = "in", 
       dpi = 300)

ggsave("plots/intraamerican_voyages_plot.png", 
       plot = intraamerican_plot, 
       width = 14, 
       height = 38, 
       units = "in", 
       dpi = 300)

###### Sample ######

# Filter out invalid purchase places and summarise totals
summarised_data <- data_transatlantic_sample %>%
  filter(voyage_itinerary__imp_principal_place_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_place_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
transatlantic_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_place_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#619CFF") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Principal Place of Purchase (Trans-Atlantic Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the plot
print(transatlantic_plot)

# --- Plot for Intra-American Voyages (transatlantic == 0) ---

# Filter out invalid purchase places and summarise totals
summarised_data <- data_intraamerican %>%
  filter(voyage_itinerary__imp_principal_place_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_place_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
intraamerican_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_place_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#F8766D") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Principal Place of Purchase (Trans-Atlantic Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the second plot
print(intraamerican_plot)

# Saving the plots

ggsave("plots/transatlantic_voyages_plot.png", 
       plot = transatlantic_plot, 
       width = 14, 
       height = 24, 
       units = "in", 
       dpi = 300)

ggsave("plots/intraamerican_voyages_plot.png", 
       plot = intraamerican_plot, 
       width = 14, 
       height = 38, 
       units = "in", 
       dpi = 300)

##### Disembarked slaves by Principal Region of Purchase #####

###### All ######

# Filter out invalid purchase places and summarise totals
summarised_data <- data_transatlantic %>%
  filter(voyage_itinerary__imp_principal_region_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_region_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
transatlantic_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_region_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#619CFF") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Set the x-axis labels to a readable format (e.g., millions)
  scale_x_continuous(labels = scales::label_number(scale_cut = scales::cut_long_scale())) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Region of Purchase (Trans-Atlantic Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the plot
print(transatlantic_plot)

# --- Plot for Intra-American Voyages (transatlantic == 0) ---

# Filter out invalid purchase places and summarise totals
summarised_data <- data_intraamerican %>%
  filter(voyage_itinerary__imp_principal_region_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_region_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
intraamerican_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_region_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#F8766D") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Set the x-axis labels to a readable format (e.g., millions)
  scale_x_continuous(labels = scales::label_number(scale_cut = scales::cut_long_scale())) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Region of Purchase (Intra-American Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the second plot
print(intraamerican_plot)

# Saving the plots

ggsave("plots/transatlantic_voyages_plot.png", 
       plot = transatlantic_plot, 
       width = 14, 
       height = 24, 
       units = "in", 
       dpi = 300)

ggsave("plots/intraamerican_voyages_plot.png", 
       plot = intraamerican_plot, 
       width = 14, 
       height = 38, 
       units = "in", 
       dpi = 300)

###### Sample ######

# Filter out invalid purchase places and summarise totals
summarised_data <- data_transatlantic_sample %>%
  filter(voyage_itinerary__imp_principal_region_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_region_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
transatlantic_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_region_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#619CFF") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Set the x-axis labels to a readable format (e.g., millions)
  scale_x_continuous(labels = scales::label_number(scale_cut = scales::cut_long_scale())) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Region of Purchase (Trans-Atlantic Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the plot
print(transatlantic_plot)

# --- Plot for Intra-American Voyages (transatlantic == 0) ---

# Filter out invalid purchase places and summarise totals
summarised_data <- data_intraamerican_sample %>%
  filter(voyage_itinerary__imp_principal_region_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_region_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
intraamerican_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_region_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#F8766D") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Set the x-axis labels to a readable format (e.g., millions)
  scale_x_continuous(labels = scales::label_number(scale_cut = scales::cut_long_scale())) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Region of Purchase (Intra-American Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the second plot
print(intraamerican_plot)

# Saving the plots

ggsave("plots/transatlantic_voyages_plot.png", 
       plot = transatlantic_plot, 
       width = 14, 
       height = 24, 
       units = "in", 
       dpi = 300)

ggsave("plots/intraamerican_voyages_plot.png", 
       plot = intraamerican_plot, 
       width = 14, 
       height = 38, 
       units = "in", 
       dpi = 300)

# Filter out invalid purchase places and summarise totals
summarised_data <- data_intraamerican_sample %>%
  filter(voyage_itinerary__imp_principal_region_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_region_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
intraamerican_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_region_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#F8766D") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Set the x-axis labels to a readable format (e.g., millions)
  scale_x_continuous(labels = scales::label_number(scale_cut = scales::cut_long_scale())) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Region of Purchase (Intra-American Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the second plot
print(intraamerican_plot)

# Saving the plots

ggsave("plots/transatlantic_voyages_plot.png", 
       plot = transatlantic_plot, 
       width = 14, 
       height = 24, 
       units = "in", 
       dpi = 300)

ggsave("plots/intraamerican_voyages_plot.png", 
       plot = intraamerican_plot, 
       width = 14, 
       height = 38, 
       units = "in", 
       dpi = 300)

##### Disembarked slaves by Principal Region of Purchase (by Port of Disembarkation) #####

###### All ######

# Filter out invalid purchase places and summarise totals
summarised_data <- data_transatlantic %>%
  filter(voyage_itinerary__imp_principal_region_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_region_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
transatlantic_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_region_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#619CFF") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Set the x-axis labels to a readable format (e.g., millions)
  scale_x_continuous(labels = scales::label_number(scale_cut = scales::cut_long_scale())) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Region of Purchase (Trans-Atlantic Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the plot
print(transatlantic_plot)

# --- Plot for Intra-American Voyages (transatlantic == 0) ---

# Filter out invalid purchase places and summarise totals
summarised_data <- data_intraamerican %>%
  filter(voyage_itinerary__imp_principal_region_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_region_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
intraamerican_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_region_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#F8766D") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Set the x-axis labels to a readable format (e.g., millions)
  scale_x_continuous(labels = scales::label_number(scale_cut = scales::cut_long_scale())) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Region of Purchase (Intra-American Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the second plot
print(intraamerican_plot)

# Saving the plots

ggsave("plots/transatlantic_voyages_plot.png", 
       plot = transatlantic_plot, 
       width = 14, 
       height = 24, 
       units = "in", 
       dpi = 300)

ggsave("plots/intraamerican_voyages_plot.png", 
       plot = intraamerican_plot, 
       width = 14, 
       height = 38, 
       units = "in", 
       dpi = 300)



##### Outcome for the Slaves by Type of Voyages #####

###### All ######

# 1. Filter out outcome values with "0"
# 2. Group by transatlantic and outcome, then count the number of occurrences
# 3. Ungroup, then re-group by transatlantic to calculate the percentage for each outcome
voyage_outcome_counts <- data %>%
  filter(voyage_outcome__outcome_slaves__name != "0") %>%
  group_by(transatlantic, voyage_outcome__outcome_slaves__name) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(transatlantic) %>%
  mutate(percentage = n / sum(n)) %>%
  ungroup()

# 2. Create the horizontal bar plot with percentage labels and colors
ggplot(voyage_outcome_counts, aes(x = percentage, y = voyage_outcome__outcome_slaves__name, fill = as.factor(transatlantic))) +
  geom_bar(stat = "identity") +
  # Add the percentage labels on the bars
  geom_text(aes(label = scales::percent(percentage, accuracy = 0.1)), hjust = -0.1, size = 3) +
  
  # Set the fill colors manually
  scale_fill_manual(values = c("0" = "#F8766D", "1" = "#619CFF")) +
  
  # Create a separate panel for each type of journey
  facet_wrap(~ transatlantic,
             labeller = as_labeller(c('0' = "Intra-American Voyages", '1' = "Trans-Atlantic Voyages"))) +
  
  # Add clear and descriptive labels
  labs(
    title = "Voyage Outcomes by Type of Journey",
    x = "Percentage of Voyages",
    y = "Voyage Outcome"
  ) +
  
  # Apply a clean theme, adjust text for better readability, and remove the legend
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    strip.text = element_text(face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = "none" # This line removes the legend
  )

# Filter out invalid purchase places and summarise totals
summarised_data <- data_intraamerican_sample %>%
  filter(voyage_itinerary__imp_principal_region_of_slave_purchase__name != "0") %>%
  group_by(voyage_itinerary__imp_principal_region_of_slave_purchase__name) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE)) %>%
  ungroup()

# Create the plot for Trans-Atlantic Voyages with labels
intraamerican_plot <- ggplot(summarised_data, 
                             aes(x = total_disembarked, 
                                 y = reorder(voyage_itinerary__imp_principal_region_of_slave_purchase__name, total_disembarked))) +
  geom_bar(stat = "identity", fill = "#F8766D") +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Set the x-axis labels to a readable format (e.g., millions)
  scale_x_continuous(labels = scales::label_number(scale_cut = scales::cut_long_scale())) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Region of Purchase (Intra-American Voyages)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Place of Slave Purchase"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Print the second plot
print(intraamerican_plot)

# Saving the plots

ggsave("plots/transatlantic_voyages_plot.png", 
       plot = transatlantic_plot, 
       width = 14, 
       height = 24, 
       units = "in", 
       dpi = 300)

ggsave("plots/intraamerican_voyages_plot.png", 
       plot = intraamerican_plot, 
       width = 14, 
       height = 38, 
       units = "in", 
       dpi = 300)

###### Sample ######

# 1. Filter out outcome values with "0"
# 2. Group by transatlantic and outcome, then count the number of occurrences
# 3. Ungroup, then re-group by transatlantic to calculate the percentage for each outcome
voyage_outcome_counts <- data_sample %>%
  filter(voyage_outcome__outcome_slaves__name != "0") %>%
  group_by(transatlantic, voyage_outcome__outcome_slaves__name) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(transatlantic) %>%
  mutate(percentage = n / sum(n)) %>%
  ungroup()

# 2. Create the horizontal bar plot with percentage labels and colors
ggplot(voyage_outcome_counts, aes(x = percentage, y = voyage_outcome__outcome_slaves__name, fill = as.factor(transatlantic))) +
  geom_bar(stat = "identity") +
  # Add the percentage labels on the bars
  geom_text(aes(label = scales::percent(percentage, accuracy = 0.1)), hjust = -0.1, size = 3) +
  
  # Set the fill colors manually
  scale_fill_manual(values = c("0" = "#F8766D", "1" = "#619CFF")) +
  
  # Create a separate panel for each type of journey
  facet_wrap(~ transatlantic,
             labeller = as_labeller(c('0' = "Intra-American Voyages", '1' = "Trans-Atlantic Voyages"))) +
  
  # Add clear and descriptive labels
  labs(
    title = "Voyage Outcomes by Type of Journey",
    x = "Percentage of Voyages",
    y = "Voyage Outcome"
  ) +
  
  # Apply a clean theme, adjust text for better readability, and remove the legend
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    strip.text = element_text(face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = "none" # This line removes the legend
  )

# Filter out invalid places and summarise totals for both voyage types at once
summarised_data <- data %>%
  filter(voyage_itinerary__imp_principal_port_slave_dis__name != "0") %>%
  group_by(
    transatlantic,
    voyage_itinerary__imp_principal_port_slave_dis__name
  ) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE), .groups = "drop")

# Create a single plot with two panels
ggplot(summarised_data, aes(x = total_disembarked, y = reorder(voyage_itinerary__imp_principal_port_slave_dis__name, total_disembarked))) +
  geom_bar(stat = "identity", aes(fill = as.factor(transatlantic))) +
  
  # Add the labels on the bars
  geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
  
  # Set the x-axis labels to a readable format (e.g., millions)
  scale_x_continuous(labels = scales::label_number(scale_cut = scales::cut_long_scale())) +
  
  # Set the fill colors manually
  scale_fill_manual(values = c("0" = "#F8766D", "1" = "#619CFF")) +
  
  # Create a separate panel for each type of journey
  facet_wrap(~ transatlantic,
             scales = "free_y",
             labeller = as_labeller(c('0' = "Intra-American Voyages", '1' = "Trans-Atlantic Voyages"))) +
  
  # Labels
  labs(
    title = "Total Slaves Disembarked by Principal Port (by Voyage Type)",
    x = "Total Number of Slaves Disembarked",
    y = "Principal Port of Slave Disembarkation"
  ) +
  
  # Theme
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    strip.text = element_text(face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    legend.position = "none" # Remove the legend as requested previously
  )

#### Counting the number of ships by natio

##### All #####

# 1. Filter out invalid nationality values
# 2. Group by transatlantic and nationality, then count the number of occurrences
# 3. Ungroup, then re-group by transatlantic to calculate the percentage for each nationality
voyage_nationality_counts <- data %>%
  filter(voyage_ship__imputed_nationality__name != "0") %>%
  group_by(transatlantic, voyage_ship__imputed_nationality__name) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(transatlantic) %>%
  mutate(percentage = n / sum(n)) %>%
  ungroup()

# 2. Create the horizontal bar plot with percentage labels and colors
ggplot(voyage_nationality_counts, aes(x = percentage, y = reorder(voyage_ship__imputed_nationality__name, percentage), fill = as.factor(transatlantic))) +
  geom_bar(stat = "identity") +
  # Add the percentage labels on the bars
  geom_text(aes(label = scales::percent(percentage, accuracy = 0.1)), hjust = -0.1, size = 3) +
  
  # Set the fill colors manually
  scale_fill_manual(values = c("0" = "#F8766D", "1" = "#619CFF")) +
  
  # Create a separate panel for each type of journey
  facet_wrap(~ transatlantic,
             labeller = as_labeller(c('0' = "Intra-American Voyages", '1' = "Trans-Atlantic Voyages"))) +
  
  # Add clear and descriptive labels
  labs(
    title = "Voyage Nationality by Type of Journey",
    x = "Percentage of Voyages",
    y = "Nationality"
  ) +
  
  # Apply a clean theme, adjust text for better readability, and remove the legend
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    strip.text = element_text(face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = "none" # This line removes the legend
  )

##### Sample #####

# 1. Filter out invalid nationality values
# 2. Group by transatlantic and nationality, then count the number of occurrences
# 3. Ungroup, then re-group by transatlantic to calculate the percentage for each nationality
voyage_nationality_counts <- data_sample %>%
  filter(voyage_ship__imputed_nationality__name != "0") %>%
  group_by(transatlantic, voyage_ship__imputed_nationality__name) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(transatlantic) %>%
  mutate(percentage = n / sum(n)) %>%
  ungroup()

# 2. Create the horizontal bar plot with percentage labels and colors
ggplot(voyage_nationality_counts, aes(x = percentage, y = reorder(voyage_ship__imputed_nationality__name, percentage), fill = as.factor(transatlantic))) +
  geom_bar(stat = "identity") +
  # Add the percentage labels on the bars
  geom_text(aes(label = scales::percent(percentage, accuracy = 0.1)), hjust = -0.1, size = 3) +
  
  # Set the fill colors manually
  scale_fill_manual(values = c("0" = "#F8766D", "1" = "#619CFF")) +
  
  # Create a separate panel for each type of journey
  facet_wrap(~ transatlantic,
             labeller = as_labeller(c('0' = "Intra-American Voyages", '1' = "Trans-Atlantic Voyages"))) +
  
  # Add clear and descriptive labels
  labs(
    title = "Voyage Nationality by Type of Journey",
    x = "Percentage of Voyages",
    y = "Nationality"
  ) +
  
  # Apply a clean theme, adjust text for better readability, and remove the legend
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    strip.text = element_text(face = "bold"),
    axis.text.y = element_text(size = 9),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    legend.position = "none" # This line removes the legend
  )

#### Creating plots by port of disembarkation (Sample) ####

# Filter out invalid places and summarise totals for each port, type of voyage, and place of purchase
summarised_data <- data_sample %>%
  filter(voyage_itinerary__imp_principal_place_of_slave_purchase__name != "0") %>%
  group_by(
    voyage_itinerary__imp_principal_port_slave_dis__name,
    transatlantic,
    voyage_itinerary__imp_principal_place_of_slave_purchase__name
  ) %>%
  summarise(total_disembarked = sum(voyage_slaves_numbers__imp_total_num_slaves_disembarked, na.rm = TRUE), .groups = "drop")

# Get a list of unique ports to loop through
unique_ports <- unique(summarised_data$voyage_itinerary__imp_principal_port_slave_dis__name)

# Create a for loop to generate and save a plot for each port
for (port_name in unique_ports) {
  
  # Filter the data for the current port
  port_data <- summarised_data %>%
    filter(voyage_itinerary__imp_principal_port_slave_dis__name == port_name)
  
  # Create the plot
  plot_port <- ggplot(port_data, aes(x = total_disembarked, 
                                     y = reorder(voyage_itinerary__imp_principal_place_of_slave_purchase__name, total_disembarked), 
                                     fill = as.factor(transatlantic))) +
    geom_bar(stat = "identity") +
    geom_text(aes(label = total_disembarked), hjust = -0.1, size = 3) +
    
    scale_fill_manual(values = c("0" = "#F8766D", "1" = "#619CFF"),
                      labels = c("Intra-American Voyages", "Trans-Atlantic Voyages")) +
    
    labs(
      title = paste("Slaves Disembarked by Place of Purchase for ", port_name),
      x = "Total Number of Slaves Disembarked",
      y = "Principal Place of Slave Purchase",
      fill = "Voyage Type"
    ) +
    
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      legend.position = "bottom",
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
  
  # Clean the port name for use in the file name
  safe_port_name <- gsub(" ", "_", port_name)
  
  # Save the plot to a file
  ggsave(
    filename = paste0("plots/ports/slaves_disembarked_", safe_port_name, ".png"),
    plot = plot_port,
    width = 12,
    height = 8,
    units = "in",
    dpi = 300
  )
}

#### Saving dataframes on CSV files ####

# Save CSV files
write.csv(data, "datasets/all-voyages.csv", row.names = FALSE)
write.csv(data_intraamerican, "datasets/intra-american.csv", row.names = FALSE)
write.csv(data_transatlantic, "datasets/trans-atlantic.csv", row.names = FALSE)
write.csv(data_sample, "datasets/sample-voyages.csv", row.names = FALSE)
write.csv(missing_table, "missing_values_report.csv", row.names = FALSE)