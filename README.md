
# diseaseWatch Package

## Introduction

diseaseWatch is an R package designed to help public health analysts in 
preparing, analyzing, and reporting infectious disease data. This package 
provides tools for cleaning datasets, calculating metrics, creating data
visualizations, and generating HTML reports. 

## Installation

``` r
# install.packages("devtools")
devtools::install_github("avantika-sahoo/diseaseWatch")
```

Load the package with:

``` r
library(diseaseWatch)
```

## Included Dataset

The package includes `covid_worldwide`, a dataset of reported COVID-19 
infromation for 231 countries and other areas. There are eight variables, such 
as cases, deaths, recoveries, active cases, testing counts, and population.

The original dataset can be found on Kaggle:

[COVID Cases and Deaths Worldwide](https://www.kaggle.com/datasets/themrityunjaypathak/covid-cases-and-deaths-worldwide)

## Functions
The functions provided in this package are:

| Function | Description |
|---|---|
| `prepare_data()` | Cleans and standardizes datasets, handles missing values, 
  converts numerical data types, and removes duplicate values. |
| `calculate_metrics()` | Calculates statistics for selected numerical 
  columns. |
| `visualize_data()` | Generates histograms, box plots, scatter plots, 
  bar charts, and choropleth maps. |
| `create_section()` | Creates custom report sections containing visualizations 
  and text. |
| `generate_report()` | Combines disease statistics and custom sections into an 
  HTML report. |

## Examples

### Data Preparation

Clean and standardize the dataset.

```r
covid_clean <- prepare_data(covid_worldwide)

head(covid_clean)
```

### Statistical Analysis

Calculate statistics for the data.

```r
calculate_metrics(covid_clean)
)
```

### Data Visualization

Create a histogram of reported COVID-19 cases.

```r
p_histogram <- visualize_data(
  covid_clean,
  type = "histogram",
  x = "total_cases",
  title = "Distribution of Reported COVID-19 Cases",
  x_label = "Total Cases",
  y_label = "Frequency"
)

p_histogram
```

### Creating Report Sections

Combine visualizations and text into report sections.

```r
section1 <- create_section(
  heading = "Distribution of COVID-19 Cases",
  plot = p_histogram,
  text = paste(
    "The distribution of reported COVID-19 cases is",
    "right-skewed, with a small number of countries",
    "reporting much higher case counts."
    )
)
```

### Report Generation

Generate an HTML report containing statistics and sections.

```r
report <- generate_report(
  covid_clean,
  title = "COVID-19 Analysis Report",
  columns = c("total_cases", "total_deaths"),
  sections = list(section1),
  output_file = "covid_report.html"
)

browseURL(report)
```

## Details

More details about each function are available in the package documentation
and vignette.

Package documentation can be found with:
```r
?prepare_data
?calculate_metrics
?visualize_data
?create_section
?generate_report
```

To access the vignette:

```r
browseVignettes("diseaseWatch")
```
