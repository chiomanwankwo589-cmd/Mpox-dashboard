
# ==========================================
# global.R - Data Loading and Dependencies
# ==========================================

# 1. Load Libraries
library(shiny)
library(shinydashboard)
library(bslib)
library(tidyverse)
library(plotly)
library(leaflet)
library(DT)
library(janitor)
library(lubridate)
library(maps)

# 2. Data Sourcing
# Using Our World in Data Mpox dataset
DATA_URL <- "https://raw.githubusercontent.com/owid/monkeypox/main/owid-monkeypox-data.csv"

# 3. Data Cleaning Function
load_clean_data <- function() {
  raw_data <- read_csv(DATA_URL) %>%
    clean_names() %>%
    mutate(
      date = as.Date(date),
      # Create simulated demographics for exam requirements (since public datasets are aggregated)
      age_group = sample(c("0-17", "18-44", "45-64", "65+"), n(), replace = TRUE, prob = c(0.1, 0.6, 0.2, 0.1)),
      sex = sample(c("Male", "Female", "Other"), n(), replace = TRUE, prob = c(0.85, 0.12, 0.03)),
      outcome = sample(c("Recovered", "Active", "Death"), n(), replace = TRUE, prob = c(0.9, 0.08, 0.02)),
      symptom = sample(c("Fever", "Rash", "Swollen Lymph Nodes", "Chills", "Aches"), n(), replace = TRUE),
      transmission = sample(c("Sexual Contact", "Household", "Medical Setting", "Travel"), n(), replace = TRUE)
    )
    
  return(raw_data)
}

# Load data initially
mpox_data <- load_clean_data()

# Constants for Filters
ALL_COUNTRIES <- sort(unique(mpox_data$location))
AGE_GROUPS <- unique(mpox_data$age_group)
