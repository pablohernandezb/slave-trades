# Trans-Atlantic & Intra-American Slave Voyages Analysis in the Southern Caribbean

This repository is a research project designed to explore and analyze the history of the slave trade in the Souther Caribbean using the Trans-Atlantic Slave Voyages dataset. The project combines exploratory data analysis, data visualization, and descriptive statistics to understand patterns of trade, ports of embarkation and disembarkation, enslaved populations, and voyage outcomes. This analysis serves as basis for an anthropologic analysis on how slave trades happened in this region and analyze trends from the 1500s to the 1800s.

## Research & Learning Objectives

### Research Focus
- Examine the geographic distribution of embarkation and disembarkation ports.
- Compare Trans-Atlantic and Intra-American slave trades.
- Explore mortality, voyage duration, and disembarked population patterns.
- Investigate missing data structures to understand biases in historical records.

### Learning Goals
- Gain hands-on experience in historical data preprocessing and cleaning.
- Develop robust data visualization skills in R (ggplot2).
- Perform descriptive statistics to uncover trends across time and space.
- Work with hierarchical categorical variables (e.g., principal place, region, broad region).

## Data Source

The dataset comes from the Trans-Atlantic Slave Voyages Database, one of the most comprehensive historical archives of the slave trade, covering both Atlantic crossings and Intra-American movements.

## Features

### Data Collection & Preprocessing
- Load data in `.sav`, `.csv`, and `.ods` formats.
- Treat 0 values as missing.
- Generate structured reports on missingness by categories: Identification, Dates, Ship & Crew, Itinerary, Enslaved People, Outcomes, Sources & People.

### Exploratory Analysis
- **Voyage Counts:** Line plots of arrivals by year, separated by Trans-Atlantic vs. Intra-American.
- **Slave Disembarkations:** Summaries and bar plots by region and place.
- **Itinerary Mapping:** Identification of trade routes through embarkation and disembarkation variables.

### Missing Data Visualization
- Custom missingness plots with human-readable variable labels.
- Grouping by analytic categories for interpretation.

### Comparative Analysis
- Classification of voyages as Trans-Atlantic or Intra-American.
- Filtering voyages by sample ports of disembarkation.
- Subsets for regional or port-specific analysis.

### Data Description

The dataset contains detailed records of **74,117 slave voyages** in the Southern Caribbean and surrounding regions, spanning from the 1500s to the 1800s. Each voyage entry includes information on ports of embarkation and disembarkation, dates, ship and crew details, numbers and demographics of enslaved people, voyage outcomes, and source documentation.

  - **Intra-American Voyages:** 37,777  
    Voyages that occurred within the Americas, often between Caribbean islands or between mainland ports and islands.
  - **Trans-Atlantic Voyages:** 36,340  
    Voyages that crossed the Atlantic Ocean, typically from West and East Africa to the Americas.

This rich dataset enables comparative analysis of intra-American and trans-Atlantic slave trades, investigation of missing data patterns, and exploration of historical trends in the movement and fate of enslaved populations.

## Project Structure

```
slave-trades/
│
├── caribbean_slaves_trade_analysis.R           # Main R file for data analysis
├── datasets/                                   # Datasets used on the project
├── plots/                                      # Folder for generated plots
└── README.md                                   # Project Docummentation
```

### Key Visualizations
- **Arrivals by Year:** Trans-Atlantic vs. Intra-American line plots (ticks every 25 years).
- **Disembarkations by Region:** Total enslaved disembarked, colored by broad region.
- **Disembarkations by Place:** Principal places of purchase, labeled totals.
- **Missing Values Report:** Category-colored bar chart of missingness across variables.

### Preliminary Results

The plots shown here from the preliminary analysis of the dataset are from the sample corresponding from the Southern Caribbean ports which includes 40 ports, and 4,502 voyages, 2794 transatlantic and 1708 intraamerican.

- **Missing values by variables**
  ![Missing values by variables](plots/plot_missing_values_by_variable.png)  

- **Arrivals by Voyage Type**
  ![Arrivals by Voyage Type](plots/plot_arrivals_per_year_by_transatlantic.png)

- **Slaves Arrivals by Region of Disembarkation**  
  ![Slaves Arrivals by Region of Disembarkation](plots/plot_slave_arrivals_by_region.png) 

- **Flag Vessel by Voyage Type**  
  ![Flag Vessel by Voyage Type](plots/plot_flag_vessel_by_voyage_type.png) 

## R Setup & Dependencies

This project is developed in R (≥ 4.2) with the following key packages:

```r
install.packages(c("tidyr", "ggplot2", "dplyr", "haven", "naniar", "scales", "purrr"))
```

## How to Run the Analysis

Clone the repository:

```sh
git clone https://github.com/<your-username>/slave-trades.git
cd slave-trades
```

Load the dataset (`all_voyages.csv`) and run the scripts in order from the `scripts/` folder.

Plots and results will be saved to the `plots/` folder.

## Skills Demonstrated

- Data Cleaning & Preprocessing: Handling missing values, recoding, filtering.
- Data Visualization: Bar charts, line plots, faceting by categories.
- Historical Data Analysis: Interpreting structured datasets on the slave trade.
- Reproducible Research in R: Modular scripts and outputs organized for reuse.
- Cross-discipinary collaboration between Data Science and Anthropology studies.

## License

This project is for academic and research purposes. Please cite the Trans-Atlantic Slave Voyages Database