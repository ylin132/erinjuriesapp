# erinjuriesapp

`erinjuriesapp` is an R package containing a Shiny app for exploring the 2017 ER injuries data from Chapter 4 of *Mastering Shiny*. The data come from the National Electronic Injury Surveillance System (NEISS).

## Features

- Summary dashboard for product-specific ER injuries
- Weighted tables for diagnosis, body part, and injury location
- Age-sex plots of estimated injury counts
- Narrative browser by injury body part
- Extra tab for injury rates per 10,000 people

## Installation

You can install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("YOUR_GITHUB_USERNAME/erinjuriesapp")
```

## Usage

After installing the package, launch the Shiny app with:

```r
library(erinjuriesapp)
run_app()
```

## Data source

This app uses the NEISS injuries data from the *Mastering Shiny* case study.

## Author

Ying Lin
