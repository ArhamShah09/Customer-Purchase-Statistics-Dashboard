# Customer Purchase Statistics Dashboard

An interactive **R Shiny** dashboard developed for a Probability and Statistics course project in Semester 3. The application explores customer purchase data using descriptive statistics, distribution visualizations, grouped comparisons, and frequency distributions.

## Features

- Upload a CSV file or load generated sample customer-purchase data.
- Dynamically select the numeric purchase-amount column.
- Optionally group analysis by a categorical column, such as customer segment.
- Display mean, median, mode, standard deviation, variance, interquartile range (IQR), coefficient of variation, count, minimum, maximum, range, and skewness.
- Explore purchase amounts using histograms with an optional density overlay.
- View boxplots overall or grouped by category.
- Configure histogram and frequency-distribution bin counts.
- Inspect interactive data and frequency tables.
- Download the generated sample dataset.

## Technology Stack

- **R**
- **Shiny** and **shinydashboard** – interactive dashboard interface
- **ggplot2** – statistical plots
- **dplyr** and **readr** – data handling and CSV import
- **DT** – interactive tables
- **e1071** – skewness calculation

## Repository Structure

```text
Customer-Purchase-Statistics-Dashboard/
├── App/
│   └── app.R
├── Data/
│   ├── sample_customer_purchases.csv
│   └── sample_customer_purchases_INR.csv
└── README.md
```

## Run the Application

1. Install R and preferably RStudio.
2. Install the required packages in the R console:

```r
install.packages(c(
  "shiny",
  "shinydashboard",
  "ggplot2",
  "dplyr",
  "readr",
  "DT",
  "e1071"
))
```

3. Open `App/app.R` in RStudio.
4. Set the working directory to the repository root, or open the app file and run it.
5. Click **Run App**.

The app also generates a sample dataset when started, so the dashboard can be explored without uploading a CSV. The two CSV files in `Data/` are supplied example datasets and can also be uploaded through the dashboard.

## Dashboard Sections

### Summary Statistics
Shows measures of central tendency, variability, and other descriptive statistics, alongside a browsable data table.

### Distribution
Displays a histogram of the selected numeric variable, with optional density overlay, mean/median reference lines when no grouping column is selected, and a boxplot. A log-scale option is available.

### Frequency
Builds a binned frequency table with counts and percentages, together with a frequency bar chart.

## Data Notes

The repository contains two sample customer-purchase CSV datasets:

- `sample_customer_purchases.csv` – includes `customer_id`, `segment`, `purchase_amount`, and `purchase_date`.
- `sample_customer_purchases_INR.csv` – includes `customer_id`, `segment`, `purchase_amount_in_INR`, and `purchase_date`.

The Shiny app's built-in sample generator creates 500 synthetic records. The CSV examples supplied with the project contain 50 records each. These are sample datasets, not evidence of a real commercial customer database.

## Scope

This repository documents the available R Shiny application and its accompanying sample datasets. No separate project report, presentation, or additional analysis files were included in the supplied archive.
