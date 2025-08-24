# Trans-Atlantic & Intra-American Slave Voyages Analysis in the Southern Caribbean

This repository is a research project designed to explore and analyze the history of the slave trade in the Souther Caribbean using the Trans-Atlantic Slave Voyages dataset. The project combines exploratory data analysis, data visualization, and descriptive statistics to understand patterns of trade, ports of embarkation and disembarkation, enslaved populations, and voyage outcomes. This analysis serves as basis for an anthropologic analysis on how slave trades happened in this region and analyze trends from the 1500s to 1800s.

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

## Project Structure

```
slave-trades/
│
├── caribbean_slaves_trade_analysis.R           # Main R file for data analysis
├── datasets/                                   # Datasets used on the project
├── plots/                                      # Folder for generated plots
└── README.md                                   # Project Docummentation

## Results

### Key Visualizations
- **Arrivals by Year:** Trans-Atlantic vs. Intra-American line plots (ticks every 25 years).
- **Disembarkations by Region:** Total enslaved disembarked, colored by broad region.
- **Disembarkations by Place:** Principal places of purchase, labeled totals.
- **Missing Values Report:** Category-colored bar chart of missingness across variables.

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