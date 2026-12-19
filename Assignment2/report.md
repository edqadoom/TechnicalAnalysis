# Technical Analysis Using R — Preliminary Stage
BDA400 Assignment 2 | Eman D. M. Qadoom | CDI College

Repository: https://github.com/edqadoom/TechnicalAnalysis

## Setup
The public repository uses main and Assignment2. Install Git, R from https://cran.r-project.org/ and RStudio Desktop from https://posit.co/download/rstudio-desktop/. Open the assignment directory and run `source("display.R")`. The scripts install missing quantmod, TTR and zoo packages. The archived execution used Linux; local PC installation screenshots are not available.

## Data and methods
The portfolio contains AAPL, MSFT and IBM, with 12 monthly adjusted USD prices each for 2021. Source: Yahoo Finance via Matplotlib sample Stocks.csv. `analysis.R` imports the CSVs using quantmod, validates dates and computes mean, median, mode, sample standard deviation and three-month SMA. `display.R` prints and exports data and charts.

## Independently verified results
| Stock | Mean | Median | Mode | SD | Dec SMA | Jan–Dec change |
|---|---:|---:|---|---:|---:|---:|
| AAPL | 140.86 | 138.54 | None | 17.59 | 163.62 | 35.39% |
| MSFT | 276.02 | 274.44 | None | 39.87 | 330.98 | 46.21% |
| IBM | 122.07 | 127.77 | None | 9.83 | 119.51 | 23.28% |

All three December prices exceeded their trailing averages. Microsoft had the largest January–December percentage increase. The first two SMA values are unavailable because the window is incomplete. See [verification](verification.md) and [numerical check](statistics_check.csv). The updated R scripts have not been rerun in R.
